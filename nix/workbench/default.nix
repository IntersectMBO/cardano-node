# The workbench entrypoint,
{ pkgs
  # The haskell.nix project (`cardanoNodeProject`). "./dependencies.nix" takes
  # the cardano executables from it (the `cardano` and `build` groups there);
  # every other package comes from `pkgs`. Why not `cardanoNodePackages`: see
  # that same file.
  # A parameter, so the caller chooses how those executables are built:
  # "nix/pkgs.nix" passes the project unchanged, "./data.nix" adds the
  # `profiledBuild` and `infoTable` options when they are requested.
, haskellProject
}:

let

  inherit (pkgs) lib;

  # What the workbench IS.
  ##############################################################################

  # The one curated list of every external package the workbench needs.
  # No other file may import it: everything is handed this value instead. This
  # is the main thing `haskellProject` is for: the other two takers, both below,
  # are "./backend/runner.nix" and the `inherit haskellProject` the profile still
  # needs.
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

in lib.fix (self: {

  inherit workbench;
  inherit dependencies;
  # TODO: the last reader is ./profile/profile.nix's `baseNodeConfig`, for
  # `haskellProject.pkgs.cardanoLib.defaultLogConfig` -- not a dependency, and
  # it goes the moment ./service/tracing.nix owns the whole logging config.
  inherit haskellProject;
  inherit profile-names-json profile-names;

  # Return a profile attr with a `materialise-profile` function.
  # profileName -> profile
  profile = profileName:
    (import ./profile/profile.nix
      { inherit pkgs;
        workbenchNix = self;
        inherit profileName;
      }
    )
  ;

  # Return a backend attr with a `materialise-profile` function.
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
  # The general idea is:
  # 1. profileName -> profile
  # 2. backendName -> stateDir -> basePort -> useCabalRun -> profiling -> backend
  # 3. profile -> eraName -> backend -> the materialised data
  #
  # Everything the workbench settles before anything runs. A run description
  # needs it, but so does anyone who only wants to look at what a profile
  # compiles to, so it stops here and the runner is built on top.
  data =
    { profiling
    , profileName
    , eraName
    , backendName
    , stateDir
    , basePort
    , useCabalRun
    }:
    let
        # Only a name needed to create a profile attrset (no era or backend).
        profile = self.profile profileName;
        backend = self.backend
                    { inherit backendName stateDir basePort;
                      # The `useCabalRun` and `profiling` flags final decisions
                      # belong to the backend. We allow the backend to override
                      # its attributes that are not `profiling.profiledBuild`,
                      # this is controlled by the `haskellProject`.
                      # The runner must use the values returned from the backend
                      # to prevent having a runner that uses a different value
                      # than the ones supported by the chosen backend.
                      inherit useCabalRun profiling;
                    }
        ;
        profileBundle = profile.profileBundle { inherit eraName backend; };
    in
      { inherit profile backend profileBundle;
        profileDataDir = profile.materialise-profile { inherit profileBundle; };
        backendDataDir = backend.materialise-profile { inherit profileBundle; };
      }
  ;

  # 4. data -> batchName -> runner
  runner =
    { profiling
    , profileName
    , eraName
    , backendName
    , stateDir
    , basePort
    , useCabalRun
    , batchName
    , workbenchStartArgs
    , cardano-node-rev
    # Built from the arguments above unless a caller already has it, so that
    # asking for the data and then for a runner over it costs one of each.
    , data ? self.data
               { inherit profiling profileName eraName backendName;
                 inherit stateDir basePort useCabalRun;
               }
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
          inherit (data) profile backend profileBundle;
          inherit (data) profileDataDir backendDataDir;
          inherit eraName;
          inherit batchName workbenchStartArgs;
          inherit cardano-node-rev;
      }
  ;
})
