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
}:
with pkgs.lib; let

  # What the `start` script this module emits needs at run time: every external
  # command it calls, picked by name from the workbench's curated list
  # (nix/workbench/default.nix). The node's own shell comes from
  # `pkgs.stdenv.shell` further down, as it always has.
  runtimeDeps =
    { cardano = { inherit (workbenchDependencies.runtime.cardano) cardano-node; };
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

  ## Wall clock seconds between two ledger snapshots: 4230 by default, unless
  ## the profile sets .node.snapshot_interval_override (also in seconds).
  snapshotIntervalSeconds =
    if profile.node.snapshot_interval_override or null != null
    then profile.node.snapshot_interval_override
    else 4230;

  ## First point of the ledger snapshot schedule: 1000 by default, unless the
  ## profile sets .node.slot_offset_override (also in slots). Later points
  ## follow every `snapshotIntervalSlots` slots after it.
  ##
  ## A point fires only once a block earlier than it is immutable, and a
  ## missed point is never retried: for the first point to fire, the offset
  ## must exceed the slot where the cluster actually starts forging, plus
  ## margin for the first block to appear.
  ##
  ## Deliberately set at 1000 based on pre 11.1.0 "value" runs; profiles with
  ## short durations can lower it via .node.slot_offset_override. Never leave
  ## it unset, the default is Mithril's 388800, unreachable on most cluster
  ## runs. Node 11.0.X and earlier ignore it.
  snapshotSlotOffset =
    if profile.node.slot_offset_override or null != null
    then profile.node.slot_offset_override
    else 1000;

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
  ## `config.json` needs none -- the node computes them. `config.yaml` makes
  ## each one mandatory beside the file it names. The genesis backend adds
  ## them to every `config.yaml` of the run when it derives the run's genesis
  ## (`genesis_add_config_hashes`, genesis/genesis.sh).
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
  genesisHashKeys = protocolGenesisHashKeys ++ testingGenesisHashKeys;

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
    builtins.floor
      (snapshotIntervalSeconds / profile.genesis.slot_duration + 0.5);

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
  ## `./tracing.nix` is a config-to-config function, and the only tracing keys
  ## in what the legacy config hands it come from `baseNodeConfig` -- nothing
  ## the workbench, a preset or `.node.verbatim` sets is one. So handing it
  ## `baseNodeConfig` alone and keeping the tracing keys of the result is what
  ## the legacy config ends up with, whatever `baseNodeConfig` carries.
  tracingConfig = nodeSpec:
    filterAttrs
      (name: _: __elem name hermodTracingKeys)
      (import ./tracing.nix
        { inherit (pkgs) lib;
          inherit nodeSpec;
          inherit (profile.node) tracing_backend tracer;
        }
        baseNodeConfig);

  ## Whether a node keeps its UTxO in an on-disk (LSM-tree) directory. Local
  ## clusters can have several of those in the same physical ssd_directory;
  ## non-block producers (like the explorer node) keep the in-memory backend.
  withLsmt = isProducer: profile.node.utxo_lsmt && isProducer;

  ##############################################################################
  ## The legacy config: `config.json`, flat, as the node has always read it.
  ##
  ## Four layers, applied in order: `baseNodeConfig` with the workbench's own
  ## settings on top, then either a preset or the era hardforks, then the
  ## profile's verbatim section, then the tracing backend.
  ##############################################################################

  mkNodeConfigJson = { i, isProducer, ... } @ nodeSpec: valency:
    import ./tracing.nix
    {
      inherit (pkgs) lib;
      inherit nodeSpec;
      inherit (profile.node) tracing_backend tracer;
    }
    (recursiveUpdate
      (recursiveUpdate
        (removeAttrs baseNodeConfig genesisHashKeys
          // {
            ExperimentalHardForksEnabled = experimentalHardForksEnabled;
            ExperimentalProtocolsEnabled = experimentalProtocolsEnabled;
            ChainSyncIdleTimeout         = chainSyncIdleTimeout;
            PeerSharing                  = peerSharing;

            SyncTargetNumberOfActivePeers      = targetNumberOfActivePeers valency;
            SyncTargetNumberOfEstablishedPeers = targetNumberOfEstablishedPeers valency;
            TargetNumberOfActivePeers          = targetNumberOfActivePeers valency;
            TargetNumberOfEstablishedPeers     = targetNumberOfEstablishedPeers valency;

            TxSubmissionInitDelay = txSubmissionInitDelay;

            ByronGenesisFile    = genesisFiles.byron;
            ShelleyGenesisFile  = genesisFiles.shelley;
            AlonzoGenesisFile   = genesisFiles.alonzo;
            ConwayGenesisFile   = genesisFiles.conway;
            DijkstraGenesisFile = genesisFiles.dijkstra;

            ## Deprecated top level option, in seconds: the only one node
            ## 11.0.X and earlier read from this config (they ignore the
            ## LedgerDB.Snapshots section below). Later nodes accept it
            ## with a deprecation warning, the LedgerDB.Snapshots value
            ## taking precedence.
            SnapshotInterval = snapshotIntervalSeconds;

            ## The Snapshots section applies regardless of backend choice
            ## The Backend key, when absent, defaults to "V2InMemory".
            LedgerDB =
              {
                Snapshots = {
                  SnapshotInterval = snapshotIntervalSlots;
                  SlotOffset       = snapshotSlotOffset;
                  RateLimit        = snapshotRateLimit;
                  MinDelay         = snapshotMinDelay;
                  MaxDelay         = snapshotMaxDelay;
                };
              }
              // optionalAttrs (withLsmt isProducer) {
                Backend         = "V2LSM";
                LSMDatabasePath = liveTablesPath i;
              };
          })
        (presetConfig // hardforks))
      profile.node.verbatim);

  ##############################################################################
  ## The enveloped config: `config.yaml`, as IntersectMBO/cardano-config reads
  ## it -- https://github.com/IntersectMBO/cardano-config
  ##
  ## The same parameters, grouped under the section that owns each key. Where
  ## it differs from `config.json` above, the difference is the format's and
  ## not the workbench's:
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
  ## `--config` at `config.yaml`, and the node tells the two formats apart by
  ## the `Configuration` key this one has
  ## (`Cardano.Node.Configuration.CardanoConfigResolve`). `config.json` is
  ## materialised beside it, unread by the node, for everything else that
  ## still wants the flat document -- the generator points its
  ## `nodeConfigFile` at it.
  ##
  ## NOTE: what comes out of here does not resolve on its own. The format
  ## makes every `*GenesisHash` mandatory beside the file it names, where the
  ## legacy config has the node compute them, and nothing at evaluation time
  ## can state them: the genesis files do not exist until the genesis backend
  ## has run. The backend fills them in once they do -- see
  ## `genesisHashKeys` above.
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
  ## Naming it rather than carrying it is what keeps `config.yaml` to the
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

  mkNodeConfigYaml = { i, isProducer, ... } @ nodeSpec: valency:
    {
      "$schema" = envelopeSchema;
      Version   = envelopeVersion;

      Configuration = {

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
            ## absent for the same reason they are absent from `config.json`,
            ## and are filled in by the backend: see
            ## `protocolGenesisHashKeys` above. A preset states its own.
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
      };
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
  } @ nodeSpec: valency:
    {
      inherit port;
      inherit (profile.node) rts_flags_override;

      nodeId = i;
      databasePath = "db";
      socketPath = "node.socket";
      topology = "topology.json";
      ## What `--config` points at: the enveloped document, which the node
      ## tells from the flat one by its `Configuration` key. Both are
      ## materialised next to each other -- see `mkNodeConfigYaml` above and
      ## `wb backend allocate-run`.
      nodeConfigFile = "config.yaml";

      # Allow for local clusters to have multiple on-disk (LSM-tree) directories in the same physical ssd_directory;
      # non-block producers (like the explorer node) keep using the in-memory backend
      withUtxoHdLsmt   = profile.node.utxo_lsmt && isProducer;
      lsmDatabasePath  = liveTablesPath i;

      nodeConfig = mkNodeConfigJson nodeSpec valency;


      extraArgs =
        optionals (nodeSpec.shutdown_on_block_synced != null) [
          "--shutdown-on-block-synced"
          (toString nodeSpec.shutdown_on_block_synced)
        ]
        ++ optionals (nodeSpec.shutdown_on_slot_synced != null) [
          "--shutdown-on-slot-synced"
          (toString nodeSpec.shutdown_on_slot_synced)
        ];
    }
    // optionalAttrs ((profiling.profilingTypeParam or "none") != "none") {
      # Add the profiling `-h*` RTS option.
      profiling = profiling.profilingTypeParam;
    }
    // optionalAttrs (profiling.eventlog or false) {
      # Add the `-l` RTS param with profiling.
      eventlog = true;
    }
    # Decide where the executable comes from:
    #########################################
    // optionalAttrs (!backend.useCabalRun) {
      package = runtimeDeps.cardano.cardano-node.package;
    }
    // optionalAttrs backend.useCabalRun {
      # Allow the shell function to take precedence: under `--cabal` the list
      # carries the bare name, which is what walks into lib-cabal.sh's functions.
      executable = runtimeDeps.cardano.cardano-node.exe;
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

    ## The node's start script, as the backend writes it to `start.sh`.
    start = ''
      #!${pkgs.stdenv.shell}

      export TRACE_DISPATCHER_LOGGING_HOSTNAME=${name}

      ${service.script}
    '';

    ## The node's configuration, in both formats: the flat document the node
    ## read until now, and the enveloped one it reads from here on. The same
    ## settings either way -- see the two builders above.
    ##
    ## Both are materialised, side by side in the node's run directory, as
    ## `config.json` and `config.yaml` (`wb backend allocate-run`). Only the
    ## second is read by the node.
    ##
    ## The legacy one comes back out of the module, which is where a backend
    ## service-module could still reach it; the enveloped one is built here.
    config-json = service.nodeConfig;
    config-yaml = mkNodeConfigYaml nodeSpec valency;

    ## The tracing configuration, materialised as a third file beside them:
    ## `config.yaml` names it instead of carrying it (`tracingConfigFile`),
    ## so it has to exist for that document to resolve. `config.json` carries
    ## the same object inline -- this is one configuration written twice, not
    ## two of them, which is why both come off `tracingConfig`.
    hermod-tracing = tracingConfig nodeSpec;

  in {
    ## Names only. Everything but `runtimeDeps` is built in this function's
    ## own `let` just above; `runtimeDeps` comes from the file's, at the top.
    inherit runtimeDeps;
    inherit start;
    ## Legacy: the flat document, which the node no longer reads.
    inherit config-json;
    ## cardano-config: the enveloped document, and the file it names.
    inherit config-yaml hermod-tracing;
    inherit topology;
  };

in

  ##
  ## node-services :: Map NodeName (Script, NodeConfig x2, Topology)
  ##
  mapAttrs (_: nodeService) nodeSpecs
