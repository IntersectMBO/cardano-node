{pkgs}: let
  inherit (pkgs) lib;
  # Evaluate the service and its diagnostics without starting a VM.
  evaluate = settings:
    (lib.evalModules {
      specialArgs = {inherit pkgs;};
      modules = [
        ../cardano-node-service.nix
        (pkgs.path + "/nixos/modules/misc/assertions.nix")
        {
          _module.check = false;
          services.cardano-node = {
            enable = true;
            configFormat = "enveloped";
            cardanoNodePackages = {inherit (pkgs) cardanoLib;};
          } // settings;
        }
      ];
    }).config;

  lsm = {
    withUtxoHdLsmt = true;
    lsmDatabasePath = i: "/data/${toString i}";
    lsmExportPath = "/export";
  };
  failures = settings:
    map (a: a.message) (builtins.filter (a: !a.assertion) (evaluate settings).assertions);
  warnings = settings: (evaluate ({nodeConfig = {};} // settings)).warnings;
  tests = lib.runTests {
    testFlatLedgerDB = {
      expr = failures (lsm // {extraNodeConfig.LedgerDB.QueryBatchSize = 1234;});
      expected = [];
    };
    testPartialSection = {
      expr = lib.any (lib.hasInfix "withUtxoHdLsmt") (failures (lsm // {
        extraNodeConfig.Configuration.Storage.LedgerDB.QueryBatchSize = 1234;
      }));
      # v2 merges the section into the flat LedgerDB. v3 and later replace it.
      expected = (pkgs.cardanoLib.mkEnvelope {}).Version >= 3;
    };
    testLostBackend = {
      expr = lib.any (lib.hasInfix "instance 1") (failures (lsm // {
        instances = 2;
        extraNodeInstanceConfig = i: lib.optionalAttrs (i == 1) {
          Configuration.Storage.LedgerDB.Backend = "V2InMemory";
        };
      }));
      expected = true;
    };
    testChangedDatabasePath = {
      expr = lib.any (lib.hasInfix "withUtxoHdLsmt") (failures (lsm // {
        extraNodeInstanceConfig = _: {LedgerDB.LSMDatabasePath = "/elsewhere";};
      }));
      expected = true;
    };
    testLostExportPath = {
      expr = lib.any (lib.hasInfix "withUtxoHdLsmt") (failures (lsm // {
        extraNodeInstanceConfig = _: {LedgerDB.LSMExportPath = null;};
      }));
      expected = true;
    };
    testExternalConfig = {
      expr = failures (lsm // {
        nodeConfigFile = "/etc/custom.json";
        extraNodeInstanceConfig = _: throw "external config forced a generated instance";
      });
      expected = [];
    };
    testSectionNames = {
      expr = warnings {
        extraNodeConfig = {
          Consensus.ConsensusMode = "PraosMode";
          HermodTracing.TraceOptions = {};
          Configuration.Network.MaxConcurrencyDeadline = 7;
        };
      };
      expected = [];
    };
    testKeyWarnings = {
      expr = let
        messages = warnings {
          extraNodeConfig = {
            TargetNumberOfActivePeers = 10;
            Configuration.MisspelledKey = true;
            LastKnownBlockVersion-Major = 10;
          };
        };
      in [
        (builtins.length messages)
        (lib.any (lib.hasInfix "TargetNumberOfActivePeers -> DeadlineTargetNumberOfActivePeers") messages)
        (lib.any (lib.hasInfix "MisspelledKey") messages)
        (lib.any (lib.hasInfix "LastKnownBlockVersion-Major") messages)
      ];
      expected = [2 true true false];
    };
    testTxSubmissionWarnings = {
      expr = let
        messages = warnings {
          extraNodeConfig = {
            TxSubmissionLogicVersion = "TxSubmissionLogicV2";
            TxSubmissionMaxUnacknowledgedTxIds = 24;
            TxSubmissionMaxTxIdsToRequest = 12;
          };
        };
      in builtins.length messages == 1 && lib.hasInfix "TxSubmissionLogicVersion -> TxSubmissionLogic" (builtins.head messages);
      expected = true;
    };
    testSectionOverrides = {
      expr = let
        messages = warnings (lsm // {
          instances = 2;
          extraNodeConfig.TraceOptions."".severity = "Info";
          extraNodeInstanceConfig = i: lib.optionalAttrs (i == 1) {
            Configuration.Storage.LedgerDB.QueryBatchSize = 1234;
            HermodTracing.TraceOptions."BlockFetch".severity = "Debug";
          };
        });
      in builtins.length messages == 1 && lib.all (s: lib.hasInfix s (builtins.head messages)) [
        "instance 1"
        "Configuration.Storage.LedgerDB"
        "Configuration.HermodTracing.TraceOptions"
      ];
      expected = true;
    };
    testSkipWarnings = {
      expr = warnings {
        nodeConfigFile = "/etc/custom.json";
        extraNodeInstanceConfig = _: throw "external config forced a generated instance";
      } ++ warnings {configFormat = "legacy"; extraNodeConfig.MisspelledKey = true;};
      expected = [];
    };
  };
in
  pkgs.runCommand "cardano-node-config-test" {} (
    if tests == []
    then "touch $out"
    else ''
      echo ${lib.escapeShellArg (builtins.toJSON tests)}
      exit 1
    ''
  )
