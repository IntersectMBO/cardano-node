## Step 3: the data. What the workbench writes down for one cluster, before
## anything runs.
##
## Given a profile, a backend and an era, this joins the first two into a
## bundle for that era and materialises both halves of it:
##
##   profileDataDir   the nine files below. Their names and their shape are a
##                    contract with the shell half of the workbench, not a
##                    property of any one profile: "backend/supervisor.sh"
##                    reads five of them, "run.sh" and "topology/topology.sh"
##                    read "node-specs.json" and "topology.dot", "trace.sh"
##                    reads "node-services.json". They are the same nine for
##                    every profile and every backend, which is why they are
##                    written here and not by ./profile/profile.nix.
##   backendDataDir   whatever the chosen backend writes, which is a
##                    supervisor configuration or a Nomad job description and
##                    so cannot be written here: the backend owns its own
##                    layout, and `materialise-backend` is where it keeps it.
##
## ./default.nix names this as its step 3; the four callers that want a
## cluster reach it as `workbench.data`.
{ pkgs
## The workbench derivation, the curated dependency list, and the haskell.nix
## project (./default.nix). The first two reach the services; the third is
## read for one thing only, `baseNodeConfig`'s logging defaults.
, workbench
, dependencies
, haskellProject
## What this is the data of.
, profile
, backend
, eraName
}:

let

  ## The four files ./profile/profile.nix derived, which everything below
  ## is built from.
  inherit (profile)
    profileJsonPath topologyJsonPath topologyDotPath nodeSpecsJsonPath
  ;

  ## The profile seen through this backend, for this era: the five services
  ## built from it, beside the four files they were built from. The backend
  ## reaches the services through `useCabalRun` and `profiling` and nothing
  ## else, which is why it takes so little of it.
  profileBundle =
    let
      profileValue = __fromJSON (__readFile profileJsonPath);
      nodeSpecs = __fromJSON (__readFile nodeSpecsJsonPath);
      ## The dependency list. The choice is made only once here and every
      ## service gets the same value.
      workbenchDependencies =
        # Not derived, when using "cabal mode" (`--cabal`) which components are
        # supported by lives only in the bash code logic of "lib-cabal.sh".
        if !backend.useCabalRun
        then dependencies
        else
          { runtime =
              { pkgs = dependencies.runtime.pkgs;
                ## Bare names, so lib-cabal.sh's shell functions get the call: an
                ## absolute path would walk straight past them. Hence `dir` empty.
                ## And no `package`: shipping the derivation would make profile data
                ## build the executables `--cabal` avoids. Only `exe` is read here.
                cardano =
                  # Override what we know `lib-cabal.sh` supports.
                  dependencies.runtime.cardano
                  //
                  { cardano-node   = { dir = ""; exe = "cardano-node"; };
                    cardano-tracer = { dir = ""; exe = "cardano-tracer"; };
                    tx-generator   = { dir = ""; exe = "tx-generator"; };
                    locli          = { dir = ""; exe = "locli"; };
                  }
                ;
              }
            ;
            build = dependencies.build;
          }
      ;
      inherit
        (import
          ./service/nodes.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit workbench;
            inherit backend eraName nodeSpecs; profile = profileValue;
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
              haskellProject.pkgs.cardanoLib.defaultLogConfig
            ;
          }
        )
        node-services
      ;
      inherit
        (import
          ./service/generator.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit backend eraName nodeSpecs; profile = profileValue;
            inherit node-services;
          }
        )
        generator-service
      ;
      workloads-service = builtins.map
        (workload: rec {
          name = workload.name;
          start =
            ''
            ${import ./workload/${name}.nix
              { inherit pkgs;
                inherit workbenchDependencies;
                inherit nodeSpecs workload; profile = profileValue;
              }
            }
            ${workload.entrypoints.producers}
            ''
          ;
        })
        profileValue.workloads
      ;
      inherit
        (import
          ./service/tracer.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit backend nodeSpecs; profile = profileValue;
          }
        )
        tracer-service
      ;
      healthcheck-service =
        (import
          ./service/healthcheck.nix
          { inherit pkgs;
            inherit workbenchDependencies;
            inherit backend nodeSpecs; profile = profileValue;
          }
        )
      ;
    in {
      inherit eraName;
      profile = {
        JSON = profileJsonPath;
        value = profileValue;
      };
      topology = rec {
        JSON = "${topologyJsonPath}";
        DOT  = topologyDotPath;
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
    }
  ;

  ## The profile half of it: the nine files, written here.
  profileDataDir =
    # Output (node-services + generator-service) depends on the era.
    pkgs.runCommand "workbench-profile-data-${profileBundle.profile.value.name}-${profileBundle.eraName}"
      { buildInputs = [];
        profileJsonPath   = profileBundle.profile.JSON;
        topologyJsonPath  = profileBundle.topology.JSON;
        topologyDotPath   = profileBundle.topology.DOT;
        nodeSpecsJsonPath = profileBundle.node-specs.JSON;
        nodeServices = __toJSON
          (pkgs.lib.mapAttrs
            (name: node-service:
              { inherit name;
                inherit (node-service) start config;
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

  ## The backend half: the backend writes it, this only asks for it.
  backendDataDir = backend.materialise-backend { inherit profileBundle; };

in

## Names only. `profileBundle` and the two directories are built in the `let`
## above; `profile` and `backend` came in as parameters and go straight back
## out, so that a caller holding the data holds the two halves it was made
## from as well.
{ inherit profile backend profileBundle;
  inherit profileDataDir backendDataDir;
}
