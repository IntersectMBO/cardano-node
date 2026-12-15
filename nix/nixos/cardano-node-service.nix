{ config
, lib
, pkgs
, ... }:

with lib; with builtins;
let
  inherit (types) attrs attrsOf bool either enum functionTo int listOf package path nullOr str;

  cfg = config.services.cardano-node;
  envConfig = cfg.environments.${cfg.environment};
  runtimeDir = i : if cfg.runtimeDir i == null then cfg.stateDir i else "${cfg.runDirBase}${removePrefix cfg.runDirBase (cfg.runtimeDir i)}";
  suffixDir = base: i: "${base}${optionalString (i != 0) "-${toString i}"}";
  nullOrStr = nullOr str;
  funcToOr = t: either t (functionTo t);

  newTopology = i: {
    localRoots = map (g: {
      accessPoints = map (e: removeAttrs e ["valency"]) g.accessPoints;
      advertise = g.advertise or false;
      valency = g.valency or (length g.accessPoints);
      trustable = g.trustable or false;
    }) (cfg.producers ++ (cfg.instanceProducers i));
    publicRoots = map (g: {
      accessPoints = map (e: removeAttrs e ["valency"]) g.accessPoints;
      advertise = g.advertise or false;
    }) (cfg.publicProducers ++ (cfg.instancePublicProducers i));
    bootstrapPeers = cfg.bootstrapPeers;
  } // optionalAttrs (cfg.useLedgerAfterSlot != null) {
    useLedgerAfterSlot = cfg.useLedgerAfterSlot;
  } // optionalAttrs (cfg.peerSnapshotFile i != null) {
    peerSnapshotFile = cfg.peerSnapshotFile i;
  };

  assertNewTopology = i:
    let topo = newTopology i; in
    assert assertMsg
    (cfg.bootstrapPeers == [] -> any (e: e.trustable == true) topo.localRoots)
    "When bootstrapPeers is an empty list, at least one localRoot must be trustable, otherwise cardano node will fail to start.";
    topo;

  selectTopology = i:
    if cfg.topology != null
    then cfg.topology
    else toFile "topology.json" (toJSON (assertNewTopology i));

  topology = i:
    if cfg.useSystemdReload
    then "/etc/cardano-node/topology-${toString i}.json"
    else selectTopology i;

  # POM reads these only as TargetNumberOf*, cardano-config only as
  # DeadlineTargetNumberOf*, so the name depends on the dialect. mkEnvelope
  # would rename the legacy spelling, but emitting the one the dialect uses
  # keeps the published config canonical and keeps a key the operator cannot
  # restate out of the rename warning below.
  deadlinePrefix = optionalString (cfg.configFormat == "enveloped") "Deadline";

  baseConfig =
    recursiveUpdate
      (cfg.nodeConfig
        // (mapAttrs' (era: epoch:
          nameValuePair "Test${era}HardForkAtEpoch" epoch
        ) cfg.forceHardForks)
        // {
          MaxConcurrencyBulkSync = 2;
        } // optionalAttrs (cfg.targetNumberOfRootPeers != null) {
          "${deadlinePrefix}TargetNumberOfRootPeers" = cfg.targetNumberOfRootPeers;
        } // optionalAttrs (cfg.targetNumberOfKnownPeers != null) {
          "${deadlinePrefix}TargetNumberOfKnownPeers" = cfg.targetNumberOfKnownPeers;
        } // optionalAttrs (cfg.targetNumberOfEstablishedPeers != null) {
          "${deadlinePrefix}TargetNumberOfEstablishedPeers" = cfg.targetNumberOfEstablishedPeers;
        } // optionalAttrs (cfg.targetNumberOfActivePeers != null) {
          "${deadlinePrefix}TargetNumberOfActivePeers" = cfg.targetNumberOfActivePeers;
        }
      ) cfg.extraNodeConfig;

  # The flat spelling is deliberate on both dialects. POM reads `Backend` as a
  # string with the LSM paths as flat siblings, so the nested `Backend.LSM` form
  # fails to parse on a legacy config; and mkEnvelope folds this one into the
  # nested form anyway, which it has to do regardless for a caller that supplies
  # the same keys through extraNodeConfig.
  #
  # So writing the nested form here is gated on no consumer still setting
  # `configFormat = "legacy"`, and at that point it is a single flip rather than
  # a branch on the dialect. Branching earlier buys nothing and makes the shape
  # a caller deep-merges against depend on the dialect.
  baseInstanceConfig =
    i:
    recursiveUpdate
    baseConfig (optionalAttrs (cfg.withUtxoHdLsmt i) {
      LedgerDB =
        {
          Backend = "V2LSM";
          LSMDatabasePath = cfg.lsmDatabasePath i;
        }
        // optionalAttrs (cfg.lsmExportPath i != null) {
          LSMExportPath = cfg.lsmExportPath i;
        };
    });

  mkInstanceConfig = i:
    recursiveUpdate (baseInstanceConfig i) (cfg.extraNodeInstanceConfig i);

  generatesEnvelope = cfg.nodeConfigFile == null && cfg.configFormat == "enveloped";

  publishedConfig = i:
    let instanceConfig = mkInstanceConfig i;
    in if generatesEnvelope
       then cfg.cardanoNodePackages.cardanoLib.mkEnvelope instanceConfig
       else instanceConfig;

  mkScript = cfg:
    i: let
    nodeConfigFile = if (cfg.nodeConfigFile != null) then cfg.nodeConfigFile
      else toFile "config-${toString cfg.nodeId}-${toString i}.json" (toJSON (publishedConfig i));
    consensusParams = {
      RealPBFT = [
        "${optionalString (cfg.signingKey != null)
          "--byron-signing-key ${cfg.signingKey}"}"
        "${optionalString (cfg.delegationCertificate != null)
          "--byron-delegation-certificate ${cfg.delegationCertificate}"}"
      ];
      TPraos = [
        "${optionalString (cfg.vrfKey != null)
          "--shelley-vrf-key ${cfg.vrfKey}"}"
        "${optionalString (cfg.kesKey != null)
          "--shelley-kes-key ${cfg.kesKey}"}"
        "${optionalString (cfg.operationalCertificate != null)
          "--shelley-operational-certificate ${cfg.operationalCertificate}"}"
        "${optionalString (cfg.shelleyKesAgentSocket != null)
          "--shelley-kes-agent-socket ${cfg.shelleyKesAgentSocket}"}"
      ];
      Cardano = [
        "${optionalString (cfg.signingKey != null)
          "--byron-signing-key ${cfg.signingKey}"}"
        "${optionalString (cfg.delegationCertificate != null)
          "--byron-delegation-certificate ${cfg.delegationCertificate}"}"
        "${optionalString (cfg.vrfKey != null)
          "--shelley-vrf-key ${cfg.vrfKey}"}"
        "${optionalString (cfg.kesKey != null)
          "--shelley-kes-key ${cfg.kesKey}"}"
        "${optionalString (cfg.operationalCertificate != null)
          "--shelley-operational-certificate ${cfg.operationalCertificate}"}"
        "${optionalString (cfg.blsKey != null)
          "--shelley-bls-key ${cfg.blsKey}"}"
        "${optionalString (cfg.shelleyKesAgentSocket != null)
          "--shelley-kes-agent-socket ${cfg.shelleyKesAgentSocket}"}"
      ];
    };

    instanceDbPath = cfg.databasePath i;
    instanceImmutableDbPath = cfg.immutableDatabasePath i;
    instanceVolatileDbPath = cfg.volatileDatabasePath i;

    # The node accepts either --database-path or both of the split paths, never
    # a mix: parseNodeDatabasePaths is `parseDbPath <|> parseMultipleDbPaths`,
    # so emitting --database-path alongside them would win and the split paths
    # would be silently ignored.
    splitDbPaths = instanceImmutableDbPath != null && instanceVolatileDbPath != null;

    dbPathArgs =
      if splitDbPaths
      then [
        "--immutable-database-path ${instanceImmutableDbPath}"
        "--volatile-database-path ${instanceVolatileDbPath}"
      ]
      else [ "--database-path ${instanceDbPath}" ];

    cmd = filter (x: x != "") ([
      "${cfg.executable} run"
      "--config ${nodeConfigFile}"
    ] ++ dbPathArgs ++ [
      "--topology ${topology i}"
    ]) ++ optionals (!cfg.systemdSocketActivation) ([
      "--host-addr ${cfg.hostAddr}"
      "--port ${if (cfg.shareIpv4port || cfg.shareIpv6port) then toString cfg.port else toString (cfg.port + i)}"
      "--socket-path ${cfg.socketPath i}"
    ] ++ optionals (cfg.ipv6HostAddr i != null) [
      "--host-ipv6-addr ${cfg.ipv6HostAddr i}"
    ]) ++ optionals (cfg.tracerSocketPathAccept i != null) [
      "--tracer-socket-path-accept ${cfg.tracerSocketPathAccept i}"
    ] ++ optionals (cfg.tracerSocketPathConnect i != null) [
      "--tracer-socket-path-connect ${cfg.tracerSocketPathConnect i}"
    ] ++ optionals (cfg.tracerSocketNetworkAccept i != null) [
      "--tracer-socket-network-accept ${cfg.tracerSocketNetworkAccept i}"
    ] ++ optionals (cfg.tracerSocketNetworkConnect i != null) [
      "--tracer-socket-network-connect ${cfg.tracerSocketNetworkConnect i}"
    ] ++ consensusParams.${cfg.nodeConfig.Protocol} ++ cfg.extraArgs ++ cfg.rtsArgs;
    in ''
      echo "Starting: ${concatStringsSep "\"\n   echo \"" cmd}"
      echo "..or, once again, in a single line:"
      echo "${toString cmd}"
      ${optionalString (i > 0) ''
      # If exist copy state from existing instance instead of syncing from scratch:
      if [ ! -d ${instanceDbPath} ] && [ -d ${cfg.databasePath 0} ]; then
        echo "Copying existing immutable db from ${cfg.databasePath 0}"
        ${pkgs.rsync}/bin/rsync --archive --ignore-errors --exclude 'clean' ${cfg.databasePath 0}/ ${instanceDbPath}/ || true
      fi
      ''}
      ${toString cmd}'';
in {
  imports = [
    # Update the option name for consistency with the cardano-node topology file key.
    (mkRenamedOptionModule
      [ "services" "cardano-node" "usePeersFromLedgerAfterSlot" ] [ "services" "cardano-node" "useLedgerAfterSlot" ])
  ];

  options = {
    services.cardano-node = {
      enable = mkOption {
        type = bool;
        default = false;
        description = ''
          Enable cardano-node, a node implementing ouroboros protocols;
          the blockchain protocols running cardano.
        '';
      };

      instances = mkOption {
        type = int;
        default = 1;
        description = ''
          Number of instances of the service to run.
        '';
      };

      script = mkOption {
        type = str;
        default = mkScript cfg 0;
      };

      profiling = mkOption {
        type = enum [
          "none"
          "time"
          "time-detail"
          "space"
          "space-bio"
          "space-closure"
          "space-cost"
          "space-heap"
          "space-info"
          "space-module"
          "space-retainer"
          "space-type"
        ];
        default = "none";
        description = ''
          Haskell profiling types which are available and will be applied to
          the cardano-node binary if declared.

          Note: the default `profilingArgs` always include the lightweight
          `--machine-readable -t...cardano-node.stats` RTS summary (written at
          exit, useful in any build). The cost-centre/heap profiling flags are
          only added when this is not "none". The `-po` output stem is added
          whenever `profilingOutputDir` is set, so a profiling flag passed by
          hand through `rtsArgs` is redirected too. Enabling `eventlog` adds
          `-l` with its own `-ol` path, since `-po` does not cover the eventlog.
        '';
      };

      eventlog = mkOption {
        type = bool;
        default = false;
        description = ''
          Whether to enable eventlog profiling.
        '';
      };

      asserts = mkOption {
        type = bool;
        default = false;
        description = ''
          Whether to use an executable with asserts enabled.
        '';
      };

      cardanoNodePackages = mkOption {
        type = attrs;
        default = pkgs.cardanoNodePackages or (import ../. { inherit (pkgs.stdenv.hostPlatform) system; }).cardanoNodePackages;
        defaultText = "cardano-node packages";
        description = ''
          The cardano-node packages and library that should be used. The main
          use case is for a sharing optimization which reduces eval time when
          cardano node packages are instantiated multiple times.
        '';
      };

      package = mkOption {
        type = package;
        default = if (cfg.profiling != "none")
          then cfg.cardanoNodePackages.cardano-node.passthru.profiled
          else if cfg.asserts then cfg.cardanoNodePackages.cardano-node.passthru.asserted
          else cfg.cardanoNodePackages.cardano-node;
        defaultText = "cardano-node";
        description = ''
          The cardano-node package that should be used.
        '';
      };

      executable = mkOption {
        type = str;
        default = "exec ${cfg.package}/bin/cardano-node";
        defaultText = "cardano-node";
        description = ''
          The cardano-node executable invocation to use.
        '';
      };

      environment = mkOption {
        type = enum (attrNames cfg.environments);
        default = "preview";
        description = ''
          The environment cardano-node will connect to.
        '';
      };

      environments = mkOption {
        type = attrs;
        default = cfg.cardanoNodePackages.cardanoLib.environments;
        description = ''
          The environments cardano-node will possibly utilize.
        '';
      };

      isProducer = mkOption {
        type = bool;
        default = false;
        description = ''
          Whether this node is intended to be a producer.
          An internal option for inter-module communication.
        '';
      };

      # Byron signing/delegation

      # Key and certificate options are `str` rather than `either str path` so a
      # nix path literal cannot type check here.  Interpolating one copies the
      # file into /nix/store, which for a key is world readable and travels in any
      # closure pushed elsewhere, and for a rotating credential pins it at eval
      # time so a KES rotation needs a redeploy rather than a file swap.  Give a
      # path as a string, absolute or relative to the node working directory.
      signingKey = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The signing key.
        '';
      };

      delegationCertificate = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The delegation certificate.
        '';
      };

      # Shelley kes/vrf keys and operation cert

      kesKey = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The KES or key evolving signature key.
        '';
      };
      vrfKey = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The VRF or verifable random function key.
        '';
      };

      operationalCertificate = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The operational certificate.
        '';
      };

      blsKey = mkOption {
        type = nullOr str;
        default = null;
        description = ''
          The Leios BLS signing key file, used alongside the KES and VRF keys
          on a producer that participates in Leios. The file is either a single
          text envelope or a JSON array of them, so a rotation pair or a bundle
          of pool keys goes in the one file; the option is not repeatable.
        '';
      };

      hostAddr = mkOption {
        type = str;
        default = "127.0.0.1";
        description = ''
          The host address to bind to.
        '';
      };

      ipv6HostAddr = mkOption {
        type = funcToOr nullOrStr;
        default = _: null;
        apply = ip: if lib.isFunction ip then ip else _: ip;
        description = ''
          The ipv6 host address to bind to. Set to null to disable.
        '';
      };

      additionalListenStream = mkOption {
        type = functionTo (listOf str);
        default = _: [];
        description = ''
          A List of additional sockets to listen to. Only available with `systemdSocketActivation`.
        '';
      };

      stateDirBase = mkOption {
        type = str;
        default = "/var/lib/";
        description = ''
          The base directory to store blockchain data.
        '';
      };

      stateDir = mkOption {
        type = funcToOr str;
        default = "${cfg.stateDirBase}cardano-node";
        apply = x : if lib.isFunction x then x else i: x;
        description = ''
          The directory to store blockchain data, for each instance.
        '';
      };

      runDirBase = mkOption {
        type = str;
        default = "/run/";
        description = ''
          The base runtime directory.
        '';
      };

      runtimeDir = mkOption {
        type = funcToOr nullOrStr;
        default = i: ''${cfg.runDirBase}${suffixDir "cardano-node" i}'';
        apply = x : if lib.isFunction x then x else if x == null then _: null else "${cfg.runDirBase}${suffixDir "cardano-node" x}";
        description = ''
          The runtime directory relative to ${cfg.runDirBase}, for each instance.
        '';
      };

      databasePath = mkOption {
        type = funcToOr str;
        default = i : "${cfg.stateDir i}/${cfg.dbPrefix i}";
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''The node database path, for each instance.'';
      };

      immutableDatabasePath = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          The node immutable database path, for each instance.
          Set this together with `volatileDatabasePath` to place the two partitions on
          separate volumes, in which case `databasePath` is not passed to the node.
        '';
      };

      volatileDatabasePath = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          The node volatile database path, for each instance.
          Set this together with `immutableDatabasePath` to place the two partitions on
          separate volumes, in which case `databasePath` is not passed to the node.
        '';
      };

      lsmDatabasePath = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else if x == null then _: null else _: x;
        description = ''
          A node UTxO-HD on-disk LSM-trees path for performant disk I/O, for each instance.
          This could point to a direct-access SSD, with a specifically created journal-less file system and optimized mount options.
        '';
      };

      lsmExportPath = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else if x == null then _: null else _: x;
        description = ''
          A node UTxO-HD on-disk LSM-trees standalone snapshot export path, for
          each instance.  The LSM backend keeps the UTxO set on disk and
          snapshots normally without this, so a node restarts without replaying;
          what it cannot do is export a standalone copy on every snapshot, which
          is what Mithril signing consumes.

          cardano-config warns when the resolved snapshot policy equals the
          Mithril one while the backend is LSM with no export path.  It compares
          the values, not the `Mithril` name, so a policy derived from the
          security parameter can match without naming it.

          Only emitted when set, and only with `withUtxoHdLsmt`.
        '';
      };

      shelleyKesAgentSocket = mkOption {
        type = nullOr (either str path);
        default = null;
        description = ''
          Path to the KES agent socket.
        '';
      };

      socketPath = mkOption {
        type = funcToOr str;
        default = i : "${runtimeDir i}/node.socket";
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''A local communication socket path, for each instance.'';
      };

      tracerSocketPathAccept = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          Listen for an incoming cardano-tracer connection on a local socket,
          for each instance.
        '';
      };

      tracerSocketPathConnect = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          Connect to a cardano-tracer listening on a local socket,
          for each instance.
        '';
      };

      tracerSocketNetworkAccept = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          Listen for an incoming cardano-tracer connection at HOST:PORT,
          for each instance.
        '';
      };

      tracerSocketNetworkConnect = mkOption {
        type = funcToOr nullOrStr;
        default = null;
        apply = x : if lib.isFunction x then x else _ : x;
        description = ''
          Connect to a cardano-tracer listening at HOST:PORT,
          for each instance.
        '';
      };

      socketGroup = mkOption {
        type = str;
        default = "cardano-node";
        description = ''
          The systemd socket group owner.
          Note: this only applies to sockets created by systemd
          (ie. when `systemdSocketActivation` is turned on).
        '';
      };

      systemdSocketActivation = mkOption {
        type = bool;
        default = false;
        description = ''Use systemd socket activation'';
      };

      extraServiceConfig = mkOption {
        type = functionTo attrs
          // {
            merge = loc: foldl' (res: def: i: recursiveUpdate (res i) (def.value i)) (i: {});
          };
        default = i: {};
        description = ''
          Extra systemd service config which applies to all instances.
        '';
      };

      extraSocketConfig = mkOption {
        type = functionTo attrs
          // {
            merge = loc: foldl' (res: def: i: recursiveUpdate (res i) (def.value i)) (i: {});
          };
        default = i: {};
        description = ''
          Extra systemd socket config which applies to all instances.
        '';
      };

      dbPrefix = mkOption {
        type = either str (functionTo str);
        default = suffixDir "db-${cfg.environment}";
        apply = x : if lib.isFunction x then x else suffixDir x;
        description = ''
          The prefix of database directories inside `stateDir`.
          (eg. for "db", there will be db-0, etc.), for each instance.
        '';
      };

      port = mkOption {
        type = either int str;
        default = 3001;
        description = ''
          The port number to listen on.
        '';
      };

      shareIpv4port = mkOption {
        type = bool;
        default = cfg.systemdSocketActivation;
        description = ''
          Whether instances on the same machine should share an ipv4 port.
          Default: true if the socket is systemd activated, otherwise false.
          If false, use port increments starting from `port`.
        '';
      };

      shareIpv6port = mkOption {
        type = bool;
        default = cfg.systemdSocketActivation;
        description = ''
          Whether instances on the same machine should share an ipv6 port.
          Default: true if the socket is systemd activated, otherwise false.
          If false, use port increments starting from `port`.
        '';
      };

      nodeId = mkOption {
        type = int;
        default = 0;
        description = ''
          The ID for this node.
        '';
      };

      publicProducers = mkOption {
        type = listOf attrs;
        default = [];
        example = [{
          accessPoints = [{
            address = envConfig.relaysNew;
            port = envConfig.edgePort;
          }];
          advertise = false;
        }];
        description = ''
          Routes to public peers. Only used if slot is less than
          useLedgerAfterSlot.

          If an address is provided without a port or a port set to null within
          the attrs, the address will be interpreted as an SRV record.
        '';
      };

      instancePublicProducers = mkOption {
        type = functionTo (listOf attrs);
        default = _: [];
        description = ''
          Routes to public peers. Only used if slot is less than
          useLedgerAfterSlot and specific to a given instance when
          multiple instances are used.

          If an address is provided without a port or a port set to null within
          the attrs, the address will be interpreted as an SRV record.
        '';
      };

      producers = mkOption {
        type = listOf attrs;
        default = [];
        example = [{
          accessPoints = [{
            address = "127.0.0.1";
            port = 3001;
          }];
          advertise = false;
          valency = 1;
        }];
        description = ''
          Static routes to local peers.

          If an address is provided without a port or a port set to null within
          the attrs, the address will be interpreted as an SRV record.
        '';
      };

      instanceProducers = mkOption {
        type = functionTo (listOf attrs);
        default = _: [];
        description = ''
          Static routes to local peers, specific to a given instance when
          multiple instances are used.

          If an address is provided without a port or a port set to null within
          the attrs, the address will be interpreted as an SRV record.
        '';
      };

      useLegacyTracing = mkOption {
        type = bool;
        default = false;
        description = ''
          Deprecated compatibility option. Legacy tracing has been removed; this
          option is still accepted, but has no effect.
        '';
      };

      useLedgerAfterSlot = mkOption {
        type = nullOr int;
        default = if cfg.kesKey != null then null
          else envConfig.useLedgerAfterSlot or null;
        description = ''
          If set, bootstraps from public roots until it reaches given slot,
          then it switches to using the ledger as a source of peers. It
          maintains a connection to its local roots. Defaults to null for block
          producers.
        '';
      };

      bootstrapPeers = mkOption {
        type = nullOr (listOf attrs);
        default =
          map (e:
            {address = e.addr;}
              // optionalAttrs (e ? port && e.port != null) {inherit (e) port;})
          envConfig.edgeNodes;
        description = ''
          If set, it will enable bootstrap peers. To disable, set this to null.
          To enable, set this to a list of attributes of address and port,
          example: [{ address = "addr"; port = 3001; }]

          If an address is provided without a port or a port set to null within
          the attrs, the address will be interpreted as an SRV record.
        '';
      };

      topology = mkOption {
        type = nullOr (either str path);
        default = null;
        description = ''
          The cluster topology. If not set the `producers` array is used to
          generate a topology file.
        '';
      };

      useSystemdReload = mkOption {
        type = bool;
        default = false;
        description = ''
          If set, systemd will reload cardano-node service units instead of restarting them
          if only the topology file has changed and p2p is in use.

          Cardano-node topology files will be stored in /etc as:
            /etc/cardano-node/topology-''${toString i}.json

          For peerSharing enabled networks, peer sharing files will be stored in /etc as:
            /etc/cardano-node/peer-sharing-''${toString i}.json

          Enabling this option will also allow direct topology edits for tests when a full
          service re-deployment is not desired.
        '';
      };

      nodeConfig = mkOption {
        type = attrs // {
          merge = loc: foldl' (res: def: recursiveUpdate res def.value) {};
        };
        default = envConfig.nodeConfig;
        description = ''The internal representation of the config.'';
      };

      targetNumberOfRootPeers = mkOption {
        type = nullOr int;
        default = null;
        description = ''
          Limits the maximum number of root peers the node will know about.
          The default value of null will use the Ouroboros-network default value.
        '';
      };

      targetNumberOfKnownPeers = mkOption {
        type = nullOr int;
        default = null;
        description = ''
          Target number for known peers (root peers + peers known through gossip).
          The default value of null will use the Ouroboros-network default value.
        '';
      };

      targetNumberOfEstablishedPeers = mkOption {
        type = nullOr int;
        default = null;
        description = ''
          Number of peers the node will be connected to, but not necessarily following their chain.
          The default value of null will use the Ouroboros-network default value.
        '';
      };

      targetNumberOfActivePeers = mkOption {
        type = nullOr int;
        default = null;
        description = ''
          Number of peers your node is actively downloading headers and blocks from.
          The default value of null will use the Ouroboros-network default value.
        '';
      };

      extraNodeConfig = mkOption {
        type = attrs // {
          merge = loc: foldl' (res: def: recursiveUpdate res def.value) {};
        };
        default = {};
        description = ''Additional node config.'';
      };

      extraNodeInstanceConfig = mkOption {
        type = functionTo attrs
          // {
            merge = loc: foldl' (res: def: i: recursiveUpdate (res i) (def.value i)) (i: {});
          };
        default = i: {};
        description = ''Additional node config for a particular instance.'';
      };

      nodeConfigFile = mkOption {
        type = nullOrStr;
        default = null;
        description = ''The actual configuration file.'';
      };

      configFormat = mkOption {
        type = enum [
          "legacy"
          "enveloped"
        ];
        default = "legacy";
        description = ''
          Which dialect the generated node config file is written in, named as
          cardano-config names them. Ignored when nodeConfigFile is set, since
          that file is used as given.

          On "enveloped" the config is wrapped with cardanoLib.mkEnvelope at the
          end, so nodeConfig, extraNodeConfig and extraNodeInstanceConfig stay
          flat and keep the key names they use today. mkEnvelope applies the
          cardano-config renames and groups each key under the section that owns
          it. A key it does not recognise is kept, but outside any section,
          where the node will not resolve it.

          An explicit section value takes precedence over the corresponding
          flat setting, including the entire object for LedgerDB or TraceOptions.
          Keep partial overrides flat to merge them with the service defaults.

          The default stays "legacy" while consumers opt in per host. Published
          configs and release artifacts are already enveloped.
        '';
      };

      forceHardForks = mkOption {
        type = attrsOf int;
        default = {};
        description = ''
          A developer-oriented dictionary option to force hard forks for given
          eras at given epochs.  Maps capitalised era names (Shelley, Allegra,
          Mary, etc) to hard fork epoch number.
        '';
      };

      withUtxoHdLsmt = mkOption {
        type = funcToOr bool;
        default = false;
        apply = x: if lib.isFunction x then x else _: x;
        description = ''
          On a UTxO-HD enabled node, the in-memory backend is the default.
          This activates the on-disk backend (LSM-Trees) instead.
          Use `extraNodeConfig.LedgerDB` for partial overrides. A sectioned
          `Configuration.Storage.LedgerDB` replaces the entire flat object.
        '';
      };

      extraArgs = mkOption {
        type = listOf str;
        default = [];
        description = ''Extra CLI args for cardano-node.'';
      };

      rts_flags_override = mkOption {
        type = listOf str;
        default = [];
        description = ''RTS flags override from profile content.'';
      };

      rtsArgs = mkOption {
        type = listOf str;
        default = [ "-N2" "-I0" "-A16m" "-qg1" "-qb1" "--disable-delayed-os-memory-return" ];
        apply = args: if (args != [] || cfg.profilingArgs != [] || cfg.rts_flags_override != []) then
          ["+RTS"] ++ cfg.profilingArgs ++ args ++ cfg.rts_flags_override ++ ["-RTS"]
          else [];
        description = ''Extra CLI args for cardano-node, to be surrounded by "+RTS"/"-RTS"'';
      };

      profilingOutputDir = mkOption {
        type = nullOrStr;
        default = null;
        description = ''
          Optional directory prefix for GHC RTS profiling output files
          (cardano-node.stats, cardano-node.prof, cardano-node.hp, etc.).
          When null, files are written relative to the working directory
          (the systemd unit's WorkingDirectory for NixOS deployments, which
          is cfg.stateDir).
        '';
      };

      profilingArgs = mkOption {
        type = listOf str;
        default = let
          prefix = if cfg.profilingOutputDir == null then "" else "${cfg.profilingOutputDir}/";
        in
             # Always emit the lightweight machine-readable RTS/GC summary at
             # exit. It works in any build, costs nothing, and is useful
             # telemetry. The OCI images use the profilingOutputDir option to
             # ensure it lands on a writable mount under a read-only-root OCI
             # image.
             [ "--machine-readable" "-t${prefix}cardano-node.stats" ]
             # Set the output stem whenever an output dir is declared, not just
             # when this module adds a profiling flag: `-po` costs nothing when
             # nothing writes those files, and this way a profiling flag passed
             # by hand through rtsArgs still lands on a writable OCI image mount.
          ++ optionals (cfg.profilingOutputDir != null) [ "-po${prefix}cardano-node" ]
             # `-po` sets the stem for .prof, .hp and .ticky only; the eventlog
             # needs its own `-ol`, and takes a full filename rather than a stem.
             # Without it the eventlog is created in the process cwd, which is /
             # for the OCI images, and the RTS aborts at startup under a
             # read-only root rather than degrading.
          ++ optionals cfg.eventlog [ "-l" "-ol${prefix}cardano-node.eventlog" ]
          ++ (
                    if cfg.profiling == "time"           then ["-p"]
               else if cfg.profiling == "time-detail"    then ["-P"]
               else if cfg.profiling == "space"          then ["-h"]
               else if cfg.profiling == "space-bio"      then ["-hb"]
               else if cfg.profiling == "space-closure"  then ["-hd"]
               else if cfg.profiling == "space-cost"     then ["-hc"]
               else if cfg.profiling == "space-heap"     then ["-hT"]
               else if cfg.profiling == "space-info"     then ["-hi"]
               else if cfg.profiling == "space-module"   then ["-hm"]
               else if cfg.profiling == "space-retainer" then ["-hr"]
               else if cfg.profiling == "space-type"     then ["-hy"]
               else []
             )
        ;
        description = ''RTS profiling options'';
      };

      peerSnapshotFile = mkOption {
        type = funcToOr nullOrStr;
        default = i:
          # As of node `10.5.0` preview and preprod will default to a
          # `ConsensusMode` of `GenesisMode` and utilize a peer snapshot.
          #
          # Mainnet does not yet require it, but declaring it will also
          # facilitate testing.
          if cfg.useSystemdReload
          then "peer-snapshot-${toString i}.json"
          else toFile "peer-snapshot.json" (toJSON (envConfig.peerSnapshot));
        example = i: "/etc/cardano-node/peer-snapshot-${toString i}.json";
        apply = x: if lib.isFunction x then x else _: x;
        description = ''
          If set, the topology file will include a peer snapshot file from the
          declared path which can be absolute or relative.  If a relative path
          is given, it will be interpreted relative to the location of the
          topology file which it is declared in.

          The peer snapshot file contains a snapshot of big ledger peers taken
          at some arbitrary slot. These are the largest pools that cumulatively
          hold 90% of total stake.

          When cardano-node `ConsensusMode` configuration is set to
          `GenesisMode` the peer snapshot file will be loaded and used.

          A peer snapshot file can be generated with a command:
            `cardano-cli query ledger-peer-snapshot`
        '';
      };
    };
  };

  config = mkIf cfg.enable ( let
    lsmPaths = filter (x: x != null) (map (e: cfg.lsmDatabasePath e) (genList trivial.id cfg.instances));
    genInstanceConf = f: listToAttrs (if cfg.instances > 1
      then genList (i: let n = "cardano-node-${toString i}"; in nameValuePair n (f n i)) cfg.instances
      else [ (nameValuePair "cardano-node" (f "cardano-node" 0)) ]); in mkMerge [
    {
      users.groups.cardano-node.gid = 10016;
      users.users.cardano-node = {
        description = "cardano-node node daemon user";
        uid = 10016;
        group = "cardano-node";
        isSystemUser = true;
      };

      environment.etc = mkMerge [
        (mkIf cfg.useSystemdReload
          (foldl'
            (acc: i: recursiveUpdate acc {"cardano-node/topology-${toString i}.json".source = selectTopology i;}) {}
          (range 0 (cfg.instances - 1)))
        )
        (mkIf cfg.useSystemdReload
          (foldl'
            (acc: i: recursiveUpdate acc (
              optionalAttrs (cfg.peerSnapshotFile i != null) {
                "cardano-node/peer-snapshot-${toString i}.json".source = toFile "peer-snapshot.json" (toJSON (envConfig.peerSnapshot));
              }
            )) {}
          (range 0 (cfg.instances - 1)))
        )
      ];

      ## TODO:  use http://hackage.haskell.org/package/systemd for:
      ##   1. only declaring success after we perform meaningful init (local state recovery)
      ##   2. heartbeat & watchdog functionality
      systemd.services = genInstanceConf (n: i: recursiveUpdate {
        description   = "cardano-node node ${toString i} service";
        after         = [ "network-online.target" ]
          ++ (optional cfg.systemdSocketActivation "${n}.socket")
          ++ (optional (cfg.instances > 1) "cardano-node.service");
        requires = optional cfg.systemdSocketActivation "${n}.socket"
          ++ (optional (cfg.instances > 1) "cardano-node.service");
        wants = [ "network-online.target" ];
        wantedBy = [ "multi-user.target" ];
        partOf = mkIf (cfg.instances > 1) ["cardano-node.service"];
        reloadTriggers = mkIf cfg.useSystemdReload [ (selectTopology i) ];
        script = mkScript cfg i;
        serviceConfig = {
          User = "cardano-node";
          Group = "cardano-node";
          ExecReload = mkIf cfg.useSystemdReload "${pkgs.coreutils}/bin/kill -HUP $MAINPID";
          Restart = "always";
          RuntimeDirectory = mkIf (!cfg.systemdSocketActivation)
            (removePrefix cfg.runDirBase (runtimeDir i));
          WorkingDirectory = cfg.stateDir i;
          # This assumes cfg.stateDirBase is a prefix of cfg.stateDir.
          # This is checked as an assertion below.
          StateDirectory =  removePrefix cfg.stateDirBase (cfg.stateDir i);
          NonBlocking = mkIf cfg.systemdSocketActivation true;
          # Time to sleep before restarting a service
          RestartSec = 1;
        };
      } (cfg.extraServiceConfig i));

      systemd.sockets = genInstanceConf (n: i: mkIf cfg.systemdSocketActivation (recursiveUpdate {
        description = "Socket of the ${n} service.";
        wantedBy = [ "sockets.target" ];
        partOf = [ "${n}.service" ];
        socketConfig = {
          ListenStream = [ "${cfg.hostAddr}:${toString (if cfg.shareIpv4port then cfg.port else cfg.port + i)}" ]
            ++ optional (cfg.ipv6HostAddr i != null) "[${cfg.ipv6HostAddr i}]:${toString (if cfg.shareIpv6port then cfg.port else cfg.port + i)}"
            ++ (cfg.additionalListenStream i)
            ++ [(cfg.socketPath i)];
          RuntimeDirectory = removePrefix cfg.runDirBase (cfg.runtimeDir i);
          NoDelay = "yes";
          ReusePort = "yes";
          SocketMode = "0660";
          SocketUser = "cardano-node";
          SocketGroup = cfg.socketGroup;
          FreeBind = "yes";
        };
      } (cfg.extraSocketConfig i)));
    }
    {
      # Oneshot service start allows to easily control all instances at once.
      systemd.services.cardano-node = mkIf (cfg.instances > 1) {
        description = "Control all ${toString cfg.instances} at once.";
        enable  = true;
        wants = genList (i: "cardano-node-${toString i}.service") cfg.instances;
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = "yes";
          User = "cardano-node";
          Group = "cardano-node";
          ExecStart = "${pkgs.coreutils}/bin/echo Starting ${toString cfg.instances} cardano-node instances";
          WorkingDirectory = cfg.stateDir i;
          StateDirectory =  removePrefix cfg.stateDirBase (cfg.stateDir i);
        };
      };
    }
    {
      # Check both spellings of a section, e.g. Network and Configuration.Network.
      # HermodTracing has no property schema, so it is absent from propertyToSection.
      warnings = let
        inherit (cfg.cardanoNodePackages.cardanoLib)
          mkEnvelope propertyToSection removedKeys renamedKeys unrecognisedKeys;
        sections = unique (attrValues propertyToSection) ++ [ "HermodTracing" ];
        bodies = genList (i: let input = mkInstanceConfig i; in
          recursiveUpdate (removeAttrs input [ "Configuration" ]) (input.Configuration or {})
        ) cfg.instances;
        flagged = unique (concatMap (unrecognisedKeys (removedKeys ++ sections)) bodies);
        stale = filter (k: renamedKeys ? ${k}) flagged;
        unknown = filter (k: !(renamedKeys ? ${k})) flagged;

        # Let mkEnvelope handle renames and tracing on each side before
        # comparing the keys. Only compare immediate children of a section.
        shadowed = i: body: let
          explicit = filterAttrs (k: v: elem k sections && isAttrs v) body;
          grouped = (mkEnvelope explicit).Configuration;
          flat = (mkEnvelope (removeAttrs body sections)).Configuration;
          paths = concatMap (section:
            map (k: "Configuration.${section}.${k}")
              (attrNames (intersectAttrs grouped.${section} (flat.${section} or {})))
          ) (attrNames explicit);
        in optional (paths != []) ''
          services.cardano-node instance ${toString i}: these section values override flat settings:
          ${concatMapStringsSep "\n" (path: "  ${path}") paths}
          This replaces entire objects. Use flat keys for partial overrides.
        '';
      in optionals generatesEnvelope (
        optional (stale != []) ''
          services.cardano-node: these config keys have been renamed by cardano-config:
          ${concatMapStringsSep "\n" (k: "  ${k} -> ${renamedKeys.${k}}") stale}
          mkEnvelope translates old names. Use the new names to match the published configs.
          ${optionalString (elem "TxSubmissionLogicVersion" stale) ''
            TxSubmissionLogic also changes the value. Use "V1" or { V2 = {}; }.
          ''}
        ''
        ++ optional (unknown != []) ''
          services.cardano-node: cardano-config does not resolve these config keys:
          ${concatMapStringsSep "\n" (k: "  ${k}") unknown}
          Enveloping keeps them outside every section, where the node ignores
          them. Remove them or check the name against the cardano-config schema.
        ''
        ++ concatLists (imap0 shadowed bodies)
      );

      # A partial sectioned LedgerDB can discard the service's flat LSM
      # settings. The node then silently defaults to the in-memory backend.
      assertions = optionals generatesEnvelope (genList (i: let
        lsm = (publishedConfig i).Configuration.Storage.LedgerDB.Backend.LSM or null;
      in {
        assertion = cfg.withUtxoHdLsmt i -> (
          isAttrs lsm
          && (cfg.lsmDatabasePath i == null || (lsm.DatabasePath or null) == cfg.lsmDatabasePath i)
          && (cfg.lsmExportPath i == null || (lsm.ExportPath or null) == cfg.lsmExportPath i)
        );
        message = ''
          services.cardano-node instance ${toString i}: the generated LedgerDB overrides
          withUtxoHdLsmt or its configured paths. Put partial overrides under
          extraNodeConfig.LedgerDB or extraNodeInstanceConfig's flat LedgerDB
          so they merge with the service's LSM settings.
        '';
      }) cfg.instances) ++ [
        {
          assertion = all (i: hasPrefix cfg.stateDirBase (cfg.stateDir i)) (genList trivial.id cfg.instances);
          message = "The option services.cardano-node.stateDir should have ${cfg.stateDirBase}
                     as a prefix, for each instance!";
        }
        {
          assertion = let
            hasKes   = cfg.kesKey != null;
            hasVrf   = cfg.vrfKey != null;
            hasOpcert = cfg.operationalCertificate != null;
            hasAgent = cfg.shelleyKesAgentSocket != null;
          in
            # (1) No forging: none of the four options set
            (!hasKes && !hasVrf && !hasOpcert && !hasAgent)
            # (2) Direct KES forging: kesKey + vrfKey + operationalCertificate, no agent socket
            || (hasKes && !hasAgent && hasVrf && hasOpcert)
            # (3) KES agent forging: shelleyKesAgentSocket + vrfKey + operationalCertificate, no kesKey
            || (!hasKes && hasAgent && hasVrf && hasOpcert);
          message = ''
            Shelley Era: valid forging configurations are:
              (1) none of [operationalCertificate kesKey vrfKey shelleyKesAgentSocket] (relay/non-producer node),
              (2) all of [operationalCertificate kesKey vrfKey] without shelleyKesAgentSocket (direct KES key forging), or
              (3) [operationalCertificate vrfKey shelleyKesAgentSocket] without kesKey (KES agent forging).
          '';
        }
        {
          assertion = !cfg.systemdSocketActivation;
          message = "Systemd socket activation cannot be used due to a systemd socket re-use issue.";
        }
        {
          assertion = (length lsmPaths) == (length (lists.unique lsmPaths));
          message   = "When configuring multiple LSM enabled nodes on one instance, lsmDatabasePath must be unique.";
        }
        {
          # The node takes either --database-path or both split paths, so half a
          # pair would silently fall back to databasePath.
          assertion = (cfg.immutableDatabasePath i == null) == (cfg.volatileDatabasePath i == null);
          message   = "immutableDatabasePath and volatileDatabasePath must be set together, or neither set.";
        }
        {
          assertion = count (o: o != null) (with cfg; [
            (tracerSocketPathAccept i)
            (tracerSocketPathConnect i)
            (tracerSocketNetworkAccept i)
            (tracerSocketNetworkConnect i)
          ]) <= 1;
          message   = "Only one option of services.cardano-node.tracerSocket(PathAccept|PathConnect|NetworkAccept|NetworkConnect) can be declared.";
        }
      ];
    }
  ]);
}
