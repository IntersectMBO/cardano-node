# The workbench entrypoint,
{ pkgs
  # The haskell.nix project (`cardanoNodeProject`). "./dependencies.nix" takes
  # the cardano executables from it (the `cardano` and `build` groups there);
  # every other package comes from `pkgs`. Why not `cardanoNodePackages`: see
  # that same file.
  # A parameter, so the caller chooses how those executables are built:
  # "nix/pkgs.nix" passes the project unchanged, "./export.nix" passes the one
  # "./profiling.nix" selects, which adds the `profiledBuild` and `infoTable`
  # options when they are requested.
, haskellProject
}:

let

  inherit (pkgs) lib;

  # What the workbench IS.
  ##############################################################################

  # The one curated list of every external package the workbench needs.
  # No other file may import it: everything is handed this value instead. This
  # is the main thing `haskellProject` is for: the other two takers, both below,
  # are "./data.nix" and "./backend/runner.nix".
  dependencies = import ./dependencies.nix { inherit pkgs haskellProject; };

  # Workbench derivation to create derivations from `wb` commands.
  ##############################################################################

  # "Minimal" workbench, manually add the dependencies expected in $PATH.
  # Which tools to add differs if full workbench needed or `wb` commands subset.
  workbench =
    pkgs.stdenv.mkDerivation {
      pname = "workbench";

      version = "0.1";

      # Only what will be installed to avoid rebuilds on all workbench changes.
      src = lib.cleanSourceWith {
        src = ./.;
        filter = fullPath: type:
          let relativePath = lib.removePrefix "${toString ./.}/" fullPath;
              directories = {
                analyse  = [".sh" ".json"];
                backend  = [".sh"];
                ede      = [".ede"];
                genesis  = [""]; # All. Key files, jq files, plutus scripts, etc
                profile  = [".sh" ".json"];
                topology = [".sh"];
              };
          in  lib.any lib.id [
            # Include the "wb" file (has no ".sh", workbench's entrypoint).
            (relativePath == "wb")
            # Include all top level "*.sh" files.
            (
                (dirOf fullPath == toString ./.)
              &&
                (lib.hasSuffix ".sh" relativePath)
            )
            # Traverse the above specified directories.
            (   type == "directory"
              &&
                (lib.any
                  (p: lib.hasPrefix p relativePath)
                  (builtins.attrNames directories)
                )
            )
            # Include only the extensions defined above.
            (lib.any lib.id
              (lib.attrValues (lib.mapAttrs
                (dirName: suffixes:
                     (lib.hasPrefix (dirName + "/") relativePath)
                  &&
                     (lib.any
                        (s: lib.hasSuffix s relativePath)
                        suffixes
                     )
                )
                directories
              ))
            )
          ]
        ;
      };

      # Install everything "src" provided.
      installPhase = ''
        runHook preInstall
        mkdir -p     "$out"/bin
        cp    -a ./* "$out"/bin/
        runHook postInstall
      '';

      # Only the "wb" script gets patched.
      dontPatchShebangs = true;
      postFixup = ''
        patchShebangs "$out"/bin/wb
      '';
    }
  ;

  # Extras.
  ##############################################################################

  profile-names = __fromJSON (__readFile profile-names-json);

  profile-names-json = pkgs.runCommand "profile-names.json" {}
    ''
    ${dependencies.build.cardano-profile.exe} "names" > $out
    ''
  ;

# Output
################################################################################

in {

  inherit workbench;
  inherit dependencies;
  inherit profile-names-json profile-names;

  # Return a profile attr: its name, and the four files it derives.
  # profileName -> profile
  profile = profileName:
    import ./profile/profile.nix
      { inherit pkgs workbench dependencies profileName; }
  ;

  # Return a backend attr with a `materialise-backend` function.
  # backendName -> stateDir -> basePort -> useCabalRun -> profiling -> backend
  backend =
    let backendRegistry = {
        nomadcloud      = params:
          import ./backend/nomad/cloud.nix  params;
        nomadexec       = params:
          import ./backend/nomad/exec.nix   params;
        supervisor      = params:
          import ./backend/supervisor.nix   params;
        };
  in { backendName
     , stateDir
     , basePort
     , useCabalRun
     , profiling
     }:
      (backendRegistry."${backendName}")
        { inherit pkgs;
          # The list, not the project it came from: a backend that needs an
          # executable or a package takes it from here, so nothing names one
          # twice and the no-git-rev choice above holds everywhere. A backend
          # is a standalone module with no workbench attrset in scope, so it
          # takes the list under its flattened name.
          workbenchDependencies = dependencies;
          inherit stateDir basePort;
          # The `useCabalRun` and `profiling` flags are set in the backend to
          # allow the backend to override its values. The runner must use the
          # value of these two flags from the backend to prevent having a runner
          # that uses a different value than the ones the backend supports.
          # Note that different flags can be altered, but if Nix dependencies
          # are built with profiling support is given by `haskellProject`.
          inherit useCabalRun profiling;
        }
  ;

  # A conveniently-parametrizable workbench preset.
  # See https://input-output-hk.github.io/haskell.nix/user-guide/development/
  # Five steps, each one taking what the step before it returned:
  # 1. profileName -> profile
  # 2. backendName -> stateDir -> basePort -> useCabalRun -> profiling -> backend
  # 3. profile -> backend -> eraName -> the materialised data
  # 4. data -> batchName -> workbenchStartArgs -> cardano-node-rev -> runner
  # 5. runner -> workbenchDevMode -> the shell parts
  #
  # Everything the workbench settles before anything runs. A run description
  # needs it, but so does anyone who only wants to look at what a profile
  # compiles to, so it stops here and the runner is built on top.
  #
  # The `profile` and the `backend` come in already built: a step takes what
  # it uses and nothing else, so there is no parameter here that only exists
  # to be passed on, and no way to hand this an era the profile was not built
  # for. The two directories, and the nine files in the first one, are
  # ./data.nix.
  data =
    { profile
    , backend
    , eraName
    # Bean node override: implementation selector plus JVM flags and package.
    , nodeImpl        ? "cardano"
    , beanJavaOpts    ? []
    , beanNodePackage ? null
    }:
    import ./data.nix
      { inherit pkgs workbench haskellProject;
        # The list the services get. The backend decides, not the caller: the
        # Nomad backends never run with `--cabal`, whatever they were asked.
        dependencies =
          if !backend.useCabalRun
          then dependencies
          # With `--cabal`: the same list, where the executables "lib-cabal.sh"
          # supports become bare command names. Which ones it supports is not
          # derived. It is written only in that bash file.
          else
            { runtime =
                { pkgs = dependencies.runtime.pkgs;
                  ## Bare names, so lib-cabal.sh's shell functions get the call: an
                  ## absolute path would walk straight past them. Hence `dir` empty.
                  ## And no `package`: shipping the derivation would make profile data
                  ## build the executables `--cabal` avoids. The services read only `exe`.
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
        # TODO: `haskellProject` is read there for one thing that is not a
        # dependency, `baseNodeConfig`'s logging defaults, and goes the moment
        # ./service/tracing.nix owns the whole logging config.
        inherit profile backend eraName;
        inherit nodeImpl beanJavaOpts beanNodePackage;
      }
  ;

  # A run over that data. Everything about the cluster is already settled in
  # `data`; the three parameters beside it are what a run adds: what to call
  # it, and what to spell into its `start-cluster` command line.
  runner =
    { data
    , batchName
    , workbenchStartArgs
    , cardano-node-rev
    }:
    import ./backend/runner.nix
      {
          inherit pkgs;
          inherit workbench;
          inherit dependencies;
          # TODO: the ONE caller that needs `haskellProject`, and not for a
          # dependency: the CHaP input map, the build plan and the node source.
          # Handed straight over, so nothing else can reach for it.
          inherit haskellProject;
          # Whole: what the runner takes out of it is its own business, and
          # the era included, so a run cannot be tagged with a different one.
          inherit data;
          inherit batchName workbenchStartArgs;
          inherit cardano-node-rev;
      }
  ;

  # The shell parts for that run: a `shellHook` and a `nativeBuildInputs`.
  # Not a shell. The caller builds the shell and adds these two to it.
  shell =
    { runner
    , workbenchDevMode
    }:
    import ./shell.nix
      { inherit pkgs workbench dependencies;
        inherit runner workbenchDevMode;
      }
  ;
}
