{ pkgs
  # The workbench's curated dependency list (../default.nix).
  # This file names what it needs; the list says where that lives. No package
  # path is ever spelled out here, so the list stays the single place to look.
, workbenchDependencies
, backend
, profile
, nodeSpecs
}:

with pkgs.lib;

let

  # What the `start` script this module emits needs at run time: every external
  # command it calls, picked by name from the workbench's curated list
  # (nix/workbench/default.nix). Exported so a reader knows what this script
  # has to find, without reading the script.
  # The tracer's own shell comes from `pkgs.stdenv.shell` further down, as it
  # always has.
  runtimeDeps =
    { cardano = { inherit (workbenchDependencies.runtime.cardano) cardano-tracer; };
    }
  ;

  # For testing the transition from cardano-tracer-service-workbench to
  # cardano-tracer-service.
  useWorkbenchTracerService = true;

  ## Given an env config, evaluate it and produce the service.
  ##
  ## tracerConfigServiceConfig :: TracerConfig -> NixosServiceConfig
  ##
  tracerConfigServiceConfig =
    let
      tracerConfig =
        {
          enable = true;
          ## In both the local and remote scenarios, it's most frequently
          ## convenient to act as an acceptor.
          acceptAt = "tracer.socket";
          networkMagic = profile.genesis.network_magic;
          configFile     = "config.json";
          metricsHelp    = "../../../cardano-tracer/configuration/metrics_help.json";
        # Where the executable comes from: the list answers both cases, since
        # under `--cabal` it carries the bare name lib-cabal.sh's functions take.
        #########################################
        } // {
          executable     = runtimeDeps.cardano.cardano-tracer.exe;
        #########################################
        } // optionalAttrs (profile.tracer.timeseries or false) {
          timeseries     = {
            epHost = "127.0.0.1";
            epPort = 3400;
          };
        } // optionalAttrs (profile.tracer.withresources or false) {
          resourceFreq = 1000;
        } // optionalAttrs useWorkbenchTracerService {
          dsmPassthrough = {
            # rtsOpts = ["-xc"];
          } // optionalAttrs (profile.tracer.withresources or false) {
            rtsOpts = [ "-scardano-tracer.gcstats" ];
          };
          logRoot    = ".";
        } // optionalAttrs (!useWorkbenchTracerService) {
          logging = [
            {
              logRoot    = ".";
              logMode    = "FileMode";
              logFormat  = "ForMachine";
            }
          ];
          rtsArgs =
            # ["-xc"] ++
            optionals (profile.tracer.withresources or false) ["-scardano-tracer.gcstats"];
          stateDir = null;
        }
      ;
      systemdCompat.options = {
        systemd.services = mkOption {};
        systemd.sockets = mkOption {};
        users = mkOption {};
        assertions = mkOption {};
        warnings = mkOption {};
        environment = mkOption {};
      };
      eval = evalModules {
        prefix = [];

        modules = [
          (import ../../nixos/cardano-node-service.nix)
          (import ../../nixos/cardano-submit-api-service.nix)
          { config._module.args = { inherit pkgs; }; }
          { services.cardano-tracer = tracerConfig; }
          systemdCompat
        ]
          ++ [ backend.service-modules.tracer or {} ]
          ++ optionals useWorkbenchTracerService
            [ (import ../../nixos/cardano-tracer-service-workbench.nix pkgs) ]
          ++ optionals (!useWorkbenchTracerService)
            [ (import ../../nixos/cardano-tracer-service.nix) ]
          ;

        # args = { inherit pkgs; };
      };
    in
      eval.config.services.cardano-tracer;

  ##
  ## generator-service :: (TracerConfig, NixosServiceConfig, Config, StartScript)
  ##
  tracer-service =
    (nodeSpecs:
    let
      nixosServiceConfig    = tracerConfigServiceConfig;
      execConfig            = if useWorkbenchTracerService
                              then nixosServiceConfig.configJSONfn nixosServiceConfig
                              else nixosServiceConfig.tracerConfig;
    in {
      start =
        ''
        #!${pkgs.stdenv.shell}

        ${nixosServiceConfig.script}
        ''
      ;

      config = execConfig;
    })
    nodeSpecs;
in
{
  inherit runtimeDeps;
  inherit tracer-service;
}
