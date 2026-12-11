{ pkgs
# The workbench attrset as it was parametrized.
, workbenchNix
, profileName
}:

let

  # All top-level profile files in one derivation.
  ##############################################################################

  inherit
    (let
      profileDerivedFiles =
        pkgs.runCommand "workbench-profile-files-${profileName}"
          { # A workbench with only the dependencies needed for these commands.
            # No `with`: every reference has to be spelled out.
            nativeBuildInputs = [
              workbenchNix.workbench
              workbenchNix.dependencies.runtime.pkgs.moreutils.package # sponge
              workbenchNix.dependencies.runtime.pkgs.jq.package
              workbenchNix.dependencies.runtime.pkgs.graphviz.package
              workbenchNix.dependencies.build.cardano-profile.package
              workbenchNix.dependencies.build.cardano-topology.package
            ];
          }
          ''
            echo $PATH
            ls
            mkdir "$out"
            wb profile json "${profileName}" > "$out"/profile.json
            wb topology make "$out"/profile.json "$out"
            wb profile node-specs  \
              "$out"/profile.json  \
              "$out/topology.json" \
          > "$out"/node-specs.json
          ''
      ;
     in
      { profileJsonPath   = "${profileDerivedFiles}/profile.json";
        topologyJsonPath  = "${profileDerivedFiles}/topology.json";
        topologyDotPath   = "${profileDerivedFiles}/topology.dot";
        nodeSpecsJsonPath = "${profileDerivedFiles}/node-specs.json";
      }
    )
    profileJsonPath
    topologyJsonPath
    topologyDotPath
    nodeSpecsJsonPath
  ;

  # Helper to use around Nix to build the workbench.
  ##############################################################################

  profileBundle = { backend, eraName }:
    let
      profile = __fromJSON (__readFile profileJsonPath);
      nodeSpecs = __fromJSON (__readFile nodeSpecsJsonPath);
      ## The dependency list. The choice is made only once here and every
      ## service gets the same value.
      workbenchDependencies =
        # Not derived, when using "cabal mode" (`--cabal`) which components are
        # supported by lives only in the bash code logic of "lib-cabal.sh".
        if !backend.useCabalRun
        then workbenchNix.dependencies
        else
          { runtime =
              { pkgs = workbenchNix.dependencies.runtime.pkgs;
                ## Bare names, so lib-cabal.sh's shell functions get the call: an
                ## absolute path would walk straight past them. Hence `dir` empty.
                ## And no `package`: shipping the derivation would make profile data
                ## build the executables `--cabal` avoids. Only `exe` is read here.
                cardano =
                  # Override what we know `lib-cabal.sh` supports.
                  workbenchNix.dependencies.runtime.cardano
                  //
                  { cardano-node   = { dir = ""; exe = "cardano-node"; };
                    cardano-tracer = { dir = ""; exe = "cardano-tracer"; };
                    tx-generator   = { dir = ""; exe = "tx-generator"; };
                    locli          = { dir = ""; exe = "locli"; };
                  }
                ;
              }
            ;
            build = workbenchNix.dependencies.build;
          }
      ;
      node-services =
        import
          ../service/nodes.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit (workbenchNix) workbench;
            inherit backend profile eraName nodeSpecs;
            inherit (backend) profiling;
            inherit profileJsonPath topologyJsonPath;
            ## This ports the (very minimal) config of the deprecated iohk-nix
            ## testnet environment to workbench, removing the dependency on it.
            baseNodeConfig =
              { Protocol              = "Cardano";
                RequiresNetworkMagic  = "RequiresMagic";
                LastKnownBlockVersion-Major = 3;
                LastKnownBlockVersion-Minor = 0;
                LastKnownBlockVersion-Alt   = 0;
              }
              //
              workbenchNix.haskellProject.pkgs.cardanoLib.defaultLogConfig
            ;
          }
      ;
      generator-service =
        import
          ../service/generator.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit backend profile eraName nodeSpecs;
          }
      ;
      workloads-service = builtins.map
        (workload: rec {
          name = workload.name;
          start =
            ''
            ${import ../workload/${name}.nix
              { inherit pkgs;
                inherit workbenchDependencies;
                inherit profile nodeSpecs workload;
              }
            }
            ${workload.entrypoints.producers}
            ''
          ;
        })
        profile.workloads
      ;
      tracer-service =
        import
          ../service/tracer.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit backend profile;
          }
      ;
      healthcheck-service =
        import
          ../service/healthcheck.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit profile;
          }
      ;
    in {
      inherit eraName;
      profile = {
        JSON = profileJsonPath;
        value = profile;
      };
      topology = rec {
        JSON = "${topologyJsonPath}";
        value = (__fromJSON (__readFile JSON));
      };
      node-specs = {
        JSON = nodeSpecsJsonPath;
        value = nodeSpecs;
      };
      inherit
        node-services
        generator-service
        workloads-service
        tracer-service
        healthcheck-service
      ;
    };

  # Profile output to expose to the profile run directory.
  ##############################################################################

  materialise-profile = { profileBundle }:
    # Output (node-services + generator-service) depends on the era.
    pkgs.runCommand "workbench-profile-data-${profileName}-${profileBundle.eraName}"
      { buildInputs = [];
        inherit profileJsonPath;
        inherit topologyJsonPath topologyDotPath;
        inherit nodeSpecsJsonPath;
        nodeServices = __toJSON
          (pkgs.lib.mapAttrs
            (name: node-service:
              { inherit name;
                inherit (node-service) start;
                ## Legacy: the flat document, which the node no longer reads.
                inherit (node-service) config-json;
                ## cardano-config: the enveloped document, and the file it names.
                inherit (node-service) config-yaml hermod-tracing;
                topology = node-service.topology.JSON;
              }
            )
            profileBundle.node-services
          )
        ;
        generatorService = __toJSON
          { name            = "generator";
            inherit (profileBundle.generator-service) start config;
            # Not present on every profile. Can be null.
            inherit (profileBundle.generator-service) plutus-redeemer;
            # Not present on every profile. Can be null.
            inherit (profileBundle.generator-service) plutus-datum;
          }
        ;
        workloadsService = __toJSON (builtins.map (workload:
          { inherit (workload) name start;
          }
        ) profileBundle.workloads-service);
        tracerService = __toJSON
          { name = "tracer";
            inherit (profileBundle.tracer-service) start config;
          }
        ;
        healthcheckService = __toJSON
          { name = "healthcheck";
            inherit (profileBundle.healthcheck-service) start;
          }
        ;
        passAsFile =
          [
            "nodeServices"
            "generatorService"
            "workloadsService"
            "tracerService"
            "healthcheckService"
          ];
      }
      ''
      mkdir $out
      cp    $profileJsonPath              $out/profile.json
      cp    $topologyJsonPath             $out/topology.json
      cp    $topologyDotPath              $out/topology.dot
      cp    $nodeSpecsJsonPath            $out/node-specs.json
      cp    $nodeServicesPath             $out/node-services.json
      cp    $generatorServicePath         $out/generator-service.json
      cp    $workloadsServicePath         $out/workloads-service.json
      cp    $tracerServicePath            $out/tracer-service.json
      cp    $healthcheckServicePath       $out/healthcheck-service.json
      ''
  ;

in {
  name = profileName;
  inherit profileJsonPath nodeSpecsJsonPath;
  inherit profileBundle materialise-profile;
}
