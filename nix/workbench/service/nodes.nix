{
  pkgs,
  # The workbench's curated dependency list (../default.nix).
  # This file names what it needs; the list says where that lives. No package
  # path is ever spelled out here, so the list stays the single place to look.
  workbenchDependencies,
  # The workbench derivation: the one thing here that is not a dependency of
  # what this file EMITS. `topologiesJsonPaths` below runs `wb topology
  # projection-for`, so it is an input of a derivation, not of a generated
  # script -- as is the `build` group of the list above, used there.
  workbench,
  ## The cardano-node config used as baseline:
  baseNodeConfig,
  backend,
  profile,
  eraName, # Workbench's long-form ledger era name (`conway`, `babbage`, ...).
  profiling,
  nodeSpecs,
  # Derivations used to generate the topology projections
  profileJsonPath,
  topologyJsonPath,
  # Bean node override:
  # `nodeImpl` selects the node binary ("cardano" | "bean");
  # `beanNodePackage` is the bean node derivation (`bean.packages.<system>.cardano-node`);
  # `beanJavaOpts` is a list of extra JVM flags for bean nodes.
  nodeImpl        ? "cardano",
  beanJavaOpts    ? [],
  beanNodePackage ? null,
}:
with pkgs.lib; let

  # What the `start` script this module emits needs at run time: every external
  # command it calls, picked by name from the workbench's curated list
  # (nix/workbench/default.nix). The node's own shell comes from
  # `pkgs.stdenv.shell` further down, as it always has.
  runtimeDeps =
    { pkgs    = { inherit (workbenchDependencies.runtime.pkgs) jq; };
      cardano = { inherit (workbenchDependencies.runtime.cardano) cardano-node; };
    }
  ;

  readJSONMay = fp: let
    fv = __tryEval (__readFile fp);
  in
    if fv.success
    then __fromJSON fv.value
    else {};

  profileName = profile.name;

  eras = [
    ## This defines the order of eras -- which is important.
    ## Keys are the long-form ledger era names (matching ERA in the Makefile
    ## and the `eraName` runner parameter).
    "byron"
    "shelley"
    "allegra"
    "mary"
    "alonzo"
    "babbage"
    "conway"
    "dijkstra"
  ];

  configHardforksIntoEra = era: let
    ## Per-era step: `acc -> acc`. Each step either throws (when a
    ## profile-level prerequisite for the era is missing) or returns the
    ## accumulator with the era's HF flag merged in.
    ##
    ## We MUST NOT activate an era if its genesis parameters are not present
    ## because, as the node always needs valid config file for that genesis in
    ## its config, genesis.sh will create one, a stub/all zeros genesis file.
    ## If that era is not activated with its respective TestXXXHardForkAtEpoch
    ## the dummy config file is not a problem, otherwise the chain would run
    ## with, for example, zero Plutus V3 cost models or broken governance.
    eraSetup = {
      byron = acc:
        if (profile.genesis.byron or null) == null
        then throw "configHardforksIntoEra: eraName reaches 'byron' but profile.genesis.byron is null"
        else acc;
      shelley = acc:
        if (profile.genesis.shelley or null) == null
        then throw "configHardforksIntoEra: eraName reaches 'shelley' but profile.genesis.shelley is null"
        else acc // {TestShelleyHardForkAtEpoch = 0;};
      allegra = acc: acc // {TestAllegraHardForkAtEpoch = 0;};
      mary = acc: acc // {TestMaryHardForkAtEpoch = 0;};
      alonzo = acc:
        if (profile.genesis.alonzo or null) == null
        then throw "configHardforksIntoEra: eraName reaches 'alonzo' but profile.genesis.alonzo is null"
        else acc // {TestAlonzoHardForkAtEpoch = 0;};
      babbage = acc: acc // {TestBabbageHardForkAtEpoch = 0;};
      conway = acc:
      # A null or empty profile.genesis.conway will use an inert ("zero") genesis.
        acc // {TestConwayHardForkAtEpoch = 0;};
      dijkstra = acc:
      # A null or empty profile.genesis.dijkstra will use an inert ("zero") genesis.
        acc // {TestDijkstraHardForkAtEpoch = 0;};
    };

    ## Walk `eras` in order, applying each step until we've consumed the
    ## target era. `done` short-circuits all subsequent steps.
    folded =
      foldl' (
        {
          acc,
          done,
        }: curEra:
          if done
          then {inherit acc done;}
          else {
            acc = eraSetup.${curEra} acc;
            done = curEra == era;
          }
      ) {
        acc = {};
        done = false;
      }
      eras;
  in
    if folded.done
    then folded.acc
    else throw "configHardforksIntoEra: unknown era '${era}'";

  liveTablesPath = i:
    if (profile.node ? "ssd_directory" && profile.node.ssd_directory != null)
    then "${profile.node.ssd_directory}/node-${toString i}"
    else null;

  ## Whether the nodes write ledger snapshots: yes, unless the profile sets
  ## .node.ledger_snapshots to false. The config has no key that turns them
  ## off, so "off" is a schedule whose first point no run reaches: both
  ## `snapshotSlotOffset` and `snapshotIntervalSlots` become
  ## `snapshotSlotNever`.
  ledgerSnapshots = profile.node.ledger_snapshots or true;

  ## 2^53 - 1: the largest integer a JSON number keeps exactly wherever it
  ## goes, jq included. As a slot it is over 280,000 years away even at
  ## 1 ms slots.
  snapshotSlotNever = 9007199254740991;

  ## Wall clock seconds between two ledger snapshots.
  snapshotIntervalSeconds = 4230;

  ## First point of the ledger snapshot schedule. Later points follow every
  ## `snapshotIntervalSlots` slots after it, and no point comes before it.
  ##
  ## A point fires only once a block earlier than it is immutable, and a
  ## missed point is never retried: for the first point to fire, the offset
  ## must exceed the slot where the cluster actually starts forging, plus
  ## margin for the first block to appear.
  ##
  ## Deliberately set at 1000 based on pre 11.1.0 "value" runs. Never leave
  ## it unset, the default is Mithril's 388800, unreachable on most cluster
  ## runs. Node 11.0.X and earlier ignore it.
  snapshotSlotOffset =
    if ledgerSnapshots
    then 1000
    else snapshotSlotNever;

  ##
  # Bean node override: which nodes run bean. PRODUCERS ONLY, by
  # deliberate choice: the benchmark measures bean block forging while the
  # explorer, relays, generator and tracer tooling stay on the reference
  # implementation (cardano-cli tip queries, log/trace analysis and tx
  # submission are cardano-node-specific). Swapping non-forging nodes adds
  # build/run cost without benchmark signal, and would break analysis that
  # parses cardano-node log formats.
  isBeanNode = nodeSpec: nodeImpl == "bean" && (nodeSpec.isProducer or false);

  beanNodeDrv =
    if beanNodePackage == null
    then throw "NODE=bean but no bean node package was provided: point the `bean` flake input at a bean flake exposing `packages.<system>.cardano-node` (see flake.nix)"
    else beanNodePackage;

  # JVM flags for bean nodes, from two channels that both work without
  # editing this patch: (1) BEAN_JAVA_OPTS at shell entry (make/env), split
  # on whitespace in shell.nix; (2) an optional profile key
  # `node.bean_java_opts_override` in the profile JSON (forward-compatible:
  # cardano-profile does not emit it yet, so `or []` keeps all current
  # profiles working). Delivered via BEAN_JAVA_OPTS in the start script,
  # never via argv: a JVM launcher requires -D... before the main class,
  # while node extraArgs are appended after the `run` subcommand.
  beanJavaFlags = beanJavaOpts ++ (profile.node.bean_java_opts_override or []);

  # Exported at the top of every bean producer start script. The bean
  # launcher puts $BEAN_JAVA_OPTS on the java command line, after the JVM has
  # read any inherited JAVA_TOOL_OPTIONS, so these flags win over it; an
  # inherited JAVA_TOOL_OPTIONS is left untouched. Eval-time flags come first
  # and a runtime `$BEAN_JAVA_OPTS` (set inside the shell, for a single run
  # without re-entering it) follows, so the runtime value wins. Make's
  # BEAN_JAVA_OPTS reaches only the eval-time list: lib.mk unsets it for the
  # nix-shell call, so it is not applied twice. The launcher splits the value
  # on whitespace, so a flag must not contain any.
  beanJavaFlagEscaped = flag:
    if builtins.match ".*[[:space:]].*" flag != null
    then throw "bean JVM flag must not contain whitespace: ${flag}"
    else escape [ "\\" "\"" "$" "`" ] flag;

  # The config a bean producer reads. Bean's `cardano-node` shim reads the
  # flat config format only: it looks for the `*GenesisFile` keys and the
  # `Test*HardForkAtEpoch` schedule at the top level, where the enveloped
  # `config.json` has them under `Configuration.Protocol` and
  # `Configuration.Testing`. The start script writes this file from
  # `config.json`, once the genesis hashes are in, with those two sections
  # lifted to the top level. Every other key is one the shim ignores. The
  # relative genesis paths stay valid: both files are in the node's run
  # directory.
  beanConfigFile = "config-bean.json";

  # `BEAN_LOCLI_TRACE=stdout` has bean write its trace lines, in the node's
  # format, to stdout: the node writes its own there with trace forwarding
  # on or off (tracing.nix), and the analysis reads them from there. Bean's
  # shim sets it only when it gets a tracer socket flag, which the start
  # script passes only with trace forwarding on, so set it here for either.
  # The node name the trace lines carry comes from
  # TRACE_DISPATCHER_LOGGING_HOSTNAME, which every start script exports.
  beanJavaPrelude = ''
    # Bean node override (NODE=bean): JVM flags for the bean node.
    export BEAN_JAVA_OPTS="${concatStringsSep " " (map beanJavaFlagEscaped beanJavaFlags)}''${BEAN_JAVA_OPTS:+ $BEAN_JAVA_OPTS}"
    # Bean node override: trace lines to stdout, trace forwarding or not.
    export BEAN_LOCLI_TRACE=stdout
  '';

  ##############################################################################
  ## The parameters.
  ##
  ## Every value the workbench puts in a node's config is named here, once.
  ## The two builders below are these values under the key names their format
  ## uses, so neither can drift from the other.
  ##############################################################################

  ## A profile either names a preset, whose config is taken undisturbed, or
  ## hardforks its way into the target era. Exactly one of these is non-empty.
  presetConfig =
    if __hasAttr "preset" profile && profile.preset != null
    then readJSONMay (../profile/presets + "/${profile.preset}/config.json")
    else {}
  ;
  hardforks =
    if __hasAttr "preset" profile && profile.preset != null
    then {}
    else configHardforksIntoEra eraName
  ;

  ## The genesis hashes neither config states: the genesis files are built by
  ## the genesis backend, after this config, so nothing here knows their
  ## hashes. A preset, whose genesis is a published one, states its own.
  ##
  ## `config.json` makes each one mandatory beside the file it names. The
  ## genesis backend writes them to `config-hashes.json` when it derives the
  ## run's genesis (`genesis_write_config_hashes`, genesis/genesis.sh), and
  ## the node's start script merges that file into `config.json`.
  ##
  ## Split by the section that owns each: the enveloped config keeps the four
  ## era hashes under `Protocol`, and the experimental era's under `Testing`,
  ## beside the `DijkstraGenesisFile` it goes with.
  protocolGenesisHashKeys = [
    "ByronGenesisHash"
    "ShelleyGenesisHash"
    "AlonzoGenesisHash"
    "ConwayGenesisHash"
  ];
  testingGenesisHashKeys = [
    "DijkstraGenesisHash"
  ];

  ## Where each era's genesis lands, relative to a node's run directory.
  ##
  ## Conway and Dijkstra are always named even when the profile leaves
  ## .genesis.conway or .genesis.dijkstra null: cardano-node's config parser
  ## requires both keys unconditionally. The referenced files are left for
  ## stub placeholders to be generated by the genesis backend. If the node
  ## never activates that era the stub is inert.
  genesisFiles = {
    byron    = "../genesis/genesis.byron.json";
    shelley  = "../genesis/genesis.shelley.json";
    alonzo   = "../genesis/genesis.alonzo.json";
    conway   = "../genesis/genesis.conway.json";
    dijkstra = "../genesis/genesis.dijkstra.json";
  };

  experimentalHardForksEnabled = true;
  experimentalProtocolsEnabled = true;
  chainSyncIdleTimeout         = 0;
  peerSharing                  = false;

  ## How many peers a node aims to keep, given the valency of its topology.
  ##
  ## Defaults taken from:
  ## ouroboros-network/src/Ouroboros/Network/Diffusion/Configuration.hs
  ## NB. the following inequality must hold: known >= established >= active >= 0
  targetNumberOfActivePeers      = valency: max 15 valency;
  targetNumberOfEstablishedPeers = valency: max 40 valency;

  ## Seconds a node waits before asking a new peer for transactions; the
  ## default is 60 (ouroboros-network's defaultTxSubmissionInitDelay). In a
  ## fresh cluster every connection is new, so for a minute a submitted
  ## transaction stays in one mempool, and is lost if the block it goes into
  ## loses a slot battle.
  txSubmissionInitDelay = 1;

  ## Slots between two ledger snapshots: the schedule is
  ## `snapshotSlotOffset + n * snapshotIntervalSlots`, and the node snapshots
  ## the last immutable ledger state before each point.
  ##
  ## Before node 11.1.X the workbench requested a snapshot every
  ## `snapshotIntervalSeconds` of wall clock time. The option counts slots
  ## now, so that cadence is converted using the profile slot duration.
  ## Adding 0.5 before flooring rounds to the nearest slot, avoiding float
  ## division artifacts when slot_duration is fractional.
  snapshotIntervalSlots =
    if ledgerSnapshots
    then builtins.floor
           (snapshotIntervalSeconds / profile.genesis.slot_duration + 0.5)
    else snapshotSlotNever;

  ## Disable the minimum wall clock period between two written snapshots: the
  ## policy this schedule replaced had no such check.
  snapshotRateLimit = 0;

  ## Disable the randomised delay for kicking off snapshots: for benchmarks,
  ## exact timing needs to be reproducible, and identical for all nodes.
  snapshotMinDelay = 0;
  snapshotMaxDelay = 0;

  ## The keys the enveloped format's one tracing key, `HermodTracing`, owns.
  ## Its own spelling is flat, so these are the names either config uses.
  hermodTracingKeys = [
    "TraceOptions"
    "TraceOptionForwarder"
    "TraceOptionNodeName"
    "TraceOptionMetricsPrefix"
    "TraceOptionResourceFrequency"
    "TraceOptionLedgerMetricsFrequency"
    "TracePrometheusSimpleRun"
  ];

  ## The node's tracing configuration.
  ##
  ## `./tracing.nix` is a config-to-config function, written for the flat
  ## format: handed `baseNodeConfig`, which carries the logging defaults, it
  ## returns it with the tracing keys set. Only those keys are kept.
  tracingConfig = nodeSpec:
    filterAttrs
      (name: _: __elem name hermodTracingKeys)
      (import ./tracing.nix
        { inherit (pkgs) lib;
          inherit nodeSpec;
          inherit (profile.node) tracing_backend tracer;
          ekg_backend = profile.node.ekg_backend or true;
          trace_options = profile.node.trace_options or {};
        }
        baseNodeConfig);

  ## Whether a node keeps its UTxO in an on-disk (LSM-tree) directory. Local
  ## clusters can have several of those in the same physical ssd_directory;
  ## non-block producers (like the explorer node) keep the in-memory backend.
  withLsmt = isProducer: profile.node.utxo_lsmt && isProducer;

  ##############################################################################
  ## The enveloped config: `config.json`, as IntersectMBO/cardano-config reads
  ## it -- https://github.com/IntersectMBO/cardano-config
  ##
  ## The parameters above, grouped under the section that owns each key. Where
  ## it differs from the flat format the node read before, the difference is
  ## the format's and not the workbench's:
  ##
  ##  * `Protocol` (the selector) and `LastKnownBlockVersion-*` are gone, as
  ##    consensus defaults, and `EnableP2P` with them: P2P is the only mode.
  ##  * the superseded logging keys `baseNodeConfig` carries went with the
  ##    system that read them. Tracing is not a section: it is the single
  ##    `HermodTracing` key, which keeps its keys' flat spelling.
  ##  * `TargetNumberOf*` is spelled `DeadlineTargetNumberOf*`.
  ##  * the snapshot options are `Interval` and `Offset`, and the on-disk
  ##    backend is the tagged `Backend.LSM` form.
  ##  * the deprecated top level `SnapshotInterval`, in seconds, has no key
  ##    here: the nodes that read it predate this format.
  ##
  ## `cardano-node/test/cardano-config-compare/config/` holds the two formats
  ## of one configuration side by side, which is where each of those came
  ## from.
  ##
  ## This is what a node reads: `nodeServiceConfig` points the start script's
  ## `--config` at `config.json`, and the node tells the two formats apart by
  ## the `Configuration` key this one has
  ## (`Cardano.Node.Configuration.CardanoConfigResolve`). So does the
  ## generator, whose `nodeConfigFile` names it too.
  ##
  ## NOTE: what comes out of here does not resolve on its own. The format
  ## makes every `*GenesisHash` mandatory beside the file it names, and
  ## nothing at evaluation time can state them: the genesis files do not
  ## exist until the genesis backend has run. The start script fills them
  ## in once they do -- see `protocolGenesisHashKeys` above.
  ##############################################################################

  ## The format version this is written for, and the schema describing it.
  ## The schema is pinned to the `vN` tag of the version, which is what makes
  ## its address immutable (cardano-config's `Cardano.Configuration.Schema`).
  envelopeVersion = 2;
  envelopeSchema =
    "https://raw.githubusercontent.com/IntersectMBO/cardano-config/v${toString envelopeVersion}/schemas/config.schema.json";

  ## The file `HermodTracing` names, beside the configuration that names it.
  ##
  ## That key takes the tracing configuration inline *or* a path to a file
  ## holding it, and tells the two apart by the JSON shape alone: a string is
  ## a path, an object is the configuration (cardano-config's
  ## `Cardano.Configuration.File.Tracing`, `TracingConfigSource`). The path is
  ## resolved against the directory of the configuration file naming it --
  ## the same base the `*GenesisFile` keys use -- so a bare name is the file
  ## next to it.
  ##
  ## Naming it rather than carrying it is what keeps `config.json` to the
  ## node's own configuration: the tracing object is the larger part of the
  ## document, and the one part cardano-config does not read -- it hands it
  ## to `trace-dispatcher`, which owns its schema. The flat document keeps
  ## the same object inline, at the top level, where that format has always
  ## had it.
  tracingConfigFile = "hermod-tracing.json";

  ## A preset is a legacy document, so only the keys the `Protocol` section
  ## owns are carried across. What a preset holds besides them -- `Protocol`
  ## and `LastKnownBlockVersion-Major` -- this format dropped.
  presetProtocol =
    filterAttrs
      (name: _: __elem name ([ "RequiresNetworkMagic" ] ++ protocolGenesisHashKeys))
      presetConfig;
  presetTesting =
    filterAttrs (name: _: __elem name testingGenesisHashKeys) presetConfig;

  mkNodeConfig = { i, isProducer, ... } @ nodeSpec: valency:
    {
      "$schema" = envelopeSchema;
      Version   = envelopeVersion;

      Configuration = recursiveUpdate {

        Protocol =
          {
            ## This and `tracingConfig` above are the whole of what
            ## `baseNodeConfig` still reaches: the rest of it is the keys
            ## this format dropped.
            inherit (baseNodeConfig) RequiresNetworkMagic;

            ByronGenesisFile   = genesisFiles.byron;
            ShelleyGenesisFile = genesisFiles.shelley;
            AlonzoGenesisFile  = genesisFiles.alonzo;
            ConwayGenesisFile  = genesisFiles.conway;

            ## The four `*GenesisHash` keys this section requires are
            ## filled in by the backend: see `protocolGenesisHashKeys`
            ## above. A preset states its own.
          }
          // presetProtocol;

        Network = {
          ChainSyncIdleTimeout         = chainSyncIdleTimeout;
          PeerSharing                  = peerSharing;
          ExperimentalProtocolsEnabled = experimentalProtocolsEnabled;

          SyncTargetNumberOfActivePeers          = targetNumberOfActivePeers valency;
          SyncTargetNumberOfEstablishedPeers     = targetNumberOfEstablishedPeers valency;
          DeadlineTargetNumberOfActivePeers      = targetNumberOfActivePeers valency;
          DeadlineTargetNumberOfEstablishedPeers = targetNumberOfEstablishedPeers valency;

          TxSubmissionInitDelay = txSubmissionInitDelay;
        };

        Storage.LedgerDB =
          {
            Snapshots = {
              Interval  = snapshotIntervalSlots;
              Offset    = snapshotSlotOffset;
              RateLimit = snapshotRateLimit;
              MinDelay  = snapshotMinDelay;
              MaxDelay  = snapshotMaxDelay;
            };
          }
          ## `Backend`, when absent, defaults to "V2InMemory".
          // optionalAttrs (withLsmt isProducer) {
            Backend.LSM.DatabasePath = liveTablesPath i;
          };

        ## The experimental era travels with the hardfork flags that reach it.
        Testing =
          {
            ExperimentalHardForksEnabled = experimentalHardForksEnabled;
            DijkstraGenesisFile          = genesisFiles.dijkstra;
          }
          // hardforks
          // presetTesting;

        ## Not the tracing configuration but the name of the file holding
        ## it, materialised beside this one -- see `tracingConfigFile`.
        HermodTracing = tracingConfigFile;
      }
      ## The profile's `.node.verbatim`, applied last: sections and keys
      ## as this format spells them.
      profile.node.verbatim;
    };

  ##
  ## nodeServiceConfig :: NodeSpec -> ServiceConfig
  ##
  nodeServiceConfig = {
    name,
    i,
    kind,
    port,
    isProducer,
    ...
  } @ nodeSpec: valency: let
    isBean = isBeanNode nodeSpec;
  in {
      inherit port;
      # RTS flags are GHC-only; the JVM bean node must not receive them.
      rts_flags_override = if isBean then [] else profile.node.rts_flags_override;

      nodeId = i;
      databasePath = "db";
      socketPath = "node.socket";
      topology = "topology.json";
      ## What `--config` points at: the enveloped document, which the node
      ## tells from the flat one by its `Configuration` key -- see
      ## `mkNodeConfig` above and `wb backend allocate-run`.
      nodeConfigFile = if isBean then beanConfigFile else "config.json";

      # Allow for local clusters to have multiple on-disk (LSM-tree) directories in the same physical ssd_directory;
      # non-block producers (like the explorer node) keep using the in-memory backend
      withUtxoHdLsmt   = profile.node.utxo_lsmt && isProducer;
      lsmDatabasePath  = liveTablesPath i;

      ## With `nodeConfigFile` set, the module reads nothing of this but
      ## `Protocol`, to pick the key arguments it passes the node.
      nodeConfig = { inherit (baseNodeConfig) Protocol; };

      # Bean nodes get JVM flags via BEAN_JAVA_OPTS in the start script
      # instead (see nodeService).
      extraArgs =
        optionals (!isBean && nodeSpec.shutdown_on_block_synced != null) [
          "--shutdown-on-block-synced"
          (toString nodeSpec.shutdown_on_block_synced)
        ]
        ++ optionals (!isBean && nodeSpec.shutdown_on_slot_synced != null) [
          "--shutdown-on-slot-synced"
          (toString nodeSpec.shutdown_on_slot_synced)
        ];
    }
    // optionalAttrs (((profiling.profilingTypeParam or "none") != "none") && !isBean) {
      # Add the profiling `-h*` RTS option.
      profiling = profiling.profilingTypeParam;
    }
    // optionalAttrs ((profiling.eventlog or false) && !isBean) {
      # Add the `-l` RTS param with profiling.
      eventlog = true;
    }
    # Decide where the executable comes from:
    #########################################
    // optionalAttrs (!backend.useCabalRun && !isBean) {
      package = runtimeDeps.cardano.cardano-node.package;
    }
    // optionalAttrs (backend.useCabalRun && !isBean) {
      # Allow the shell function to take precedence: under `--cabal` the list
      # carries the bare name, which is what walks into lib-cabal.sh's functions.
      executable = runtimeDeps.cardano.cardano-node.exe;
    }
    #########################################
    # Bean node override: producers run the bean Nix store binary.
    # Bean has no cabal target in this repo, so `package` wins regardless
    # of `useCabalRun` (what `cabal run` would build is the Haskell node,
    # not bean). Prefer the -nix make variants with NODE=bean regardless.
    // optionalAttrs isBean {
      package = beanNodeDrv;
    }
    #########################################
    // optionalAttrs isProducer {
      # Key paths match create-testnet-data output layout directly.
      # create-testnet-data uses 1-indexed pool dirs (pool1, pool2, ...).
      # Dense/bulk pools and BFT nodes are not supported by create-testnet-data.
      operationalCertificate = "../genesis/pools-keys/pool${toString (i + 1)}/opcert.cert";
      kesKey = "../genesis/pools-keys/pool${toString (i + 1)}/kes.skey";
      vrfKey = "../genesis/pools-keys/pool${toString (i + 1)}/vrf.skey";
    }
    // optionalAttrs profile.node.tracer {
      tracerSocketPathConnect = mkDefault "../tracer/tracer.socket";
    };

  ## Given an env config, evaluate it and produce the node service.
  ## Call the given function on this service.
  ##
  ## evalServiceConfigToService :: NodeServiceConfig -> NodeService
  ##
  evalServiceConfigToService = serviceConfig: let
    systemdCompat.options = {
      systemd.services = mkOption {};
      systemd.sockets = mkOption {};
      users = mkOption {};
      assertions = mkOption {};
      warnings = mkOption {};
      environment = mkOption {};
    };
    eval = let
      extra = {
        services.cardano-node =
          {
            enable = true;
          }
          // serviceConfig;
      };
    in
      evalModules {
        prefix = [];
        modules =
          import ../../nixos/module-list.nix
          ++ [
            systemdCompat
            extra
            {config._module.args = {inherit pkgs;};}
          ]
        ;
      };
  in
    eval.config.services.cardano-node;

  topologiesJsonPaths = let
    projections =
      pkgs.runCommand "workbench-profile-files-${profileName}-topologies"
      {
        # A workbench with only the dependencies needed for this command.
        # No `with`: every reference has to be spelled out.
        nativeBuildInputs = [
          workbench
          workbenchDependencies.runtime.pkgs.jq.package
          workbenchDependencies.build.cardano-topology.package
        ];
      }
      ''
        mkdir "$out"
        ${
          builtins.concatStringsSep
          "\n"
          (
            pkgs.lib.mapAttrsToList
            (name: nodeSpec: ''
                wb topology projection-for     \
                "local-${nodeSpec.kind}"       \
                "${toString nodeSpec.i}"       \
                "${profileJsonPath}"           \
                "${topologyJsonPath}"          \
                "${toString backend.basePort}" \
              > "$out"/"topology-${name}.json"
            '')
            nodeSpecs
          )
        }
      '';
  in
    pkgs.lib.mapAttrs
    (name: _: "${projections}/topology-${name}.json")
    nodeSpecs;

  nodeService = { name, ... } @ nodeSpec: let

    topology =
      let JSON = topologiesJsonPaths.${name};
      in { inherit JSON;
           value = __fromJSON (__readFile JSON);
         };

    ## Peers this node is configured to keep: the valency of its first local
    ## root group, or the length of the legacy `Producers` list.
    valency =
      let topo = topology.value;
      in if hasAttr "localRoots" topo && __length topo.localRoots > 0
         then (head topo.localRoots).valency
         else length (topo.Producers or []);

    ## The service module's view of this node, and the module evaluated
    ## against it: everything below is read off `service`, or built from the
    ## same `nodeSpec` and `valency` that went into it.
    serviceConfig = nodeServiceConfig nodeSpec valency;
    service       = evalServiceConfigToService serviceConfig;

    isBean = isBeanNode nodeSpec;

    ## The node's start script, as the backend writes it to `start.sh`.
    start = ''
      #!${pkgs.stdenv.shell}

      export TRACE_DISPATCHER_LOGGING_HOSTNAME=${name}
      ${optionalString isBean beanJavaPrelude}

      ## The genesis hashes `config.json` must state. The genesis backend
      ## writes them beside the genesis files. A preset has no such file:
      ## its config states its own.
      if test -f ../genesis/config-hashes.json
      then config=$(${runtimeDeps.pkgs.jq.dir}/jq                       \
                      --slurpfile hashes ../genesis/config-hashes.json \
                      '.Configuration *= $hashes[0]'                    \
                      config.json) || exit 1
           printf '%s\n' "$config" > config.json
      fi
      ${optionalString isBean ''
      ## Bean node override: the flat config bean's shim reads, see
      ## `beanConfigFile`.
      ${runtimeDeps.pkgs.jq.dir}/jq '.Configuration | .Protocol + .Testing' \
        config.json > ${beanConfigFile} || exit 1
      ''}

      ${service.script}
    '';

    ## The node's configuration, materialised in its run directory as
    ## `config.json` (`wb backend allocate-run`).
    config = mkNodeConfig nodeSpec valency;

    ## The tracing configuration, materialised beside it: `config.json` names
    ## it instead of carrying it (`tracingConfigFile`), so it has to exist for
    ## that document to resolve.
    hermod-tracing = tracingConfig nodeSpec;

  in {
    ## Names only. Everything but `runtimeDeps` is built in this function's
    ## own `let` just above; `runtimeDeps` comes from the file's, at the top.
    inherit runtimeDeps;
    inherit start;
    ## cardano-config: the enveloped document, and the file it names.
    inherit config hermod-tracing;
    inherit topology;
  };

in

  ##
  ## node-services :: Map NodeName (Script, NodeConfig, TracingConfig, Topology)
  ##
  mapAttrs (_: nodeService) nodeSpecs
