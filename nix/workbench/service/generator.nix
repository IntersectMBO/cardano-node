{ pkgs
  # The workbench's curated dependency list (../default.nix).
  # This file names what it needs; the list says where that lives. No package
  # path is ever spelled out here, so the list stays the single place to look.
, workbenchDependencies
, backend
, profile
## Workbench's long-form ledger era name (`conway`, `babbage`, ...).
, eraName
, nodeSpecs
}:

with pkgs.lib;

let

  # What the `start` script this module emits needs at run time: every external
  # command it calls, picked by name from the workbench's curated list
  # (nix/workbench/default.nix). Exported so a reader knows what this script
  # has to find, without reading the script.
  # The generator's own shell comes from `pkgs.stdenv.shell` further down, as
  # it always has.
  runtimeDeps =
    { cardano = { inherit (workbenchDependencies.runtime.cardano) tx-generator; };
    }
  ;

  # If there is an "explorer" node, the generator will run there!
  # TODO: Repeated code, add the generator's node name to profile.json
  runningNode = if builtins.hasAttr "explorer" nodeSpecs
    then "explorer"
    else "node-0"
  ;

  nodePublicIP =
    { i, name, ... }@nodeSpec:
    "127.0.0.1";

  # The Plutus redeemer value/content.
  plutus-redeemer =
    if profile.generator.plutus == null || (profile.generator.plutus.redeemer or null) == null
    then null
    else profile.generator.plutus.redeemer
  ;

  # The Plutus datum value/content.
  plutus-datum =
    if profile.generator.plutus == null || (profile.generator.plutus.datum or null) == null
    then null
    else profile.generator.plutus.datum
  ;

  ##############################################################################
  ## The parameters: what the workbench decides, then what the profile says.
  ##############################################################################

  ## Every producer is a submission target.
  targetNodes = __mapAttrs
    (name: { name, port, ...}@nodeSpec:
      { inherit name port;
        # "generator target ${name}: ${ip}:${toString port}"
        ip = nodePublicIP nodeSpec; # getPublicIp resources nodes name
      })
    (filterAttrs (_: spec: spec.isProducer) nodeSpecs)
  ;

  ## What the workbench itself decides.
  workbenchConfig =
    { # tx-generator's NixOS service module accepts the long lowercase
      # ledger era name, which is what the workbench's `eraName` is.
      era = eraName;
      inherit targetNodes;

      dsmPassthrough = {
        # rtsOpts = ["-xc"];
      };

      sigKey              = "../genesis/utxo-keys/utxo1/utxo.skey";
      runScriptFile       = "run-script.json";
      ## path to the config and socket of the locally running node.
      nodeConfigFile      = "../${runningNode}/config.json";
      localNodeSocketPath = "../${runningNode}/node.socket";
      ## Relative paths to use for the Plutus redeemer and datum properties.
      ## The workbench backend requested handles the creation of these files.
      plutusRedeemerFile  = if plutus-redeemer != null
                            then "plutus-redeemer.json"
                            else null
      ;
      plutusDatumFile     = if plutus-datum != null
                            then "plutus-datum.json"
                            else null
      ;
      # Where the executable comes from: the list answers both cases, since
      # under `--cabal` it carries the bare name lib-cabal.sh's functions take.
      #########################################
      executable          = runtimeDeps.cardano.tx-generator.exe;
      #########################################
    }
    // optionalAttrs profile.node.tracer {
      tracerSocketPath = "../tracer/tracer.socket";
    }
  ;

  ## The profile's own `generator` section, merged last so it wins.
  profileConfig =
    (x: recursiveUpdate x { tx_count = __ceil x.tx_count; })
      (removeAttrs profile.generator ["epochs"])
  ;

  serviceConfig = workbenchConfig // profileConfig;

  ##############################################################################
  ## The service: the NixOS module evaluated against those parameters.
  ##############################################################################

  systemdCompat.options = {
    systemd.services = mkOption {};
    systemd.sockets = mkOption {};
    users = mkOption {};
    assertions = mkOption {};
    warnings = mkOption {};
    environment = mkOption {};
  };

  service =
    (evalModules {
      prefix = [];
      modules =    import ../../nixos/module-list.nix
                ++ [
                      (import ../../nixos/tx-generator-service.nix pkgs)
                        systemdCompat
                        { services.tx-generator = { enable = true; } // serviceConfig; }
                        { config._module.args = { inherit pkgs; }; }
                   ]
                ;
    }).config.services.tx-generator
  ;

in
{
  inherit runtimeDeps;

  start =
    ''
    #!${pkgs.stdenv.shell}

    ###########################################
    # Extra workloads start ###################
    ###########################################
    ${builtins.concatStringsSep "" (builtins.map (workload:
        let workload_name = workload.name;
            entrypoint = workload.entrypoints.pre_generator;
            node_name = if profile.composition.with_explorer
                        then "explorer"
                        else "node-0"
            ;
        in
            ''
            ###########################################
            ########## workload start: ${workload_name}
            ###########################################
            ${if entrypoint != null
              then
                ''
                ${import ../workload/${workload_name}.nix
                  { inherit pkgs profile nodeSpecs workload;
                    ## The whole list, not this service's slice: a workload
                    ## picks its own out of it.
                    inherit workbenchDependencies;
                  }
                }
                (cd ../workloads/${workload_name} && ${entrypoint} ${node_name})
                ''
              else
                ''
                ''
            }
            ###########################################
            ########## workload end:   ${workload_name}
            ###########################################
            ''
      ) (profile.workloads or []))
    }
    #############################################
    # Extra workloads end #######################
    #############################################

    ${service.script}
    ''
  ;

  config = (service.decideRunScript service);

  # Not present on every profile.
  # Don't create a derivation to a file containing "null" !!!
  # The corresponding file is created/deployed by the workbench.
  inherit plutus-redeemer plutus-datum;
}
