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
  tests = lib.runTests {
    testFlatLedgerDB = {
      expr = failures (lsm // {extraNodeConfig.LedgerDB.QueryBatchSize = 1234;});
      expected = [];
    };
    testPartialSection = {
      expr = lib.any (lib.hasInfix "withUtxoHdLsmt") (failures (lsm // {
        extraNodeConfig.Configuration.Storage.LedgerDB.QueryBatchSize = 1234;
      }));
      # v2 merges the section into the flat LedgerDB. v3 replaces it.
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
