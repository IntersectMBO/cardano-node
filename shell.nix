let defaultCustomConfig = import ./nix/custom-config.nix defaultCustomConfig;
# This file is used by nix-shell.
# It just takes the shell attribute from default.nix.
in
{ # Compile with `--enable-profiling` or not.
  profiledBuild ? defaultCustomConfig.profiledBuild
  # For example "space-info+eventlog+info-table".
, profilingType ? defaultCustomConfig.profilingType
, withHoogle ? defaultCustomConfig.withHoogle
, profileName ? defaultCustomConfig.localCluster.profileName
, eraName ? defaultCustomConfig.localCluster.eraName
, backendName ? defaultCustomConfig.localCluster.backendName
, useCabalRun ? true
, workbenchDevMode ? defaultCustomConfig.localCluster.workbenchDevMode
, workbenchStartArgs ? defaultCustomConfig.localCluster.workbenchStartArgs
, customConfig ? {
    inherit profiledBuild profilingType withHoogle;
    localCluster =  {
      inherit profileName eraName backendName useCabalRun workbenchDevMode workbenchStartArgs;
    };
  }
, pkgs ? import ./nix customConfig
}:
with pkgs;
let
  inherit (pkgs) customConfig;
  inherit (customConfig) withHoogle localCluster;
  inherit (localCluster) profileName eraName workbenchDevMode workbenchStartArgs;
  inherit (pkgs.haskell-nix) haskellLib;

  ## The profiling options this shell was asked for, and the haskell.nix
  ## project they select.
  inherit (import ./nix/workbench/profiling.nix
            { inherit pkgs lib profiledBuild profilingType; })
    profiling project;

  ## The workbench, built on that project. Not `pkgs.workbench`, which is
  ## built on the plain one: a profiled shell wants profiled executables.
  workbench = import ./nix/workbench { inherit pkgs; haskellProject = project; };

  ## This shell's run. The runner materialises the profile and the backend
  ## itself, and the shell reads the two directories off the run it was given
  ## (`WB_SHELL_PROFILE_DATA` and `WB_BACKEND_DATA`, see
  ## nix/workbench/backend/runner.nix). Asking for those two without a shell
  ## is what nix/workbench/export.nix is for.
  wbRunner = workbench.runner
    { data = workbench.data
               { profile = workbench.profile profileName;
                 backend = workbench.backend
                             { inherit profiling;
                               inherit (localCluster)
                                 backendName useCabalRun stateDir basePort;
                             };
                 inherit eraName;
               };
      inherit (localCluster) batchName;
      inherit workbenchStartArgs cardano-node-rev;
    };

  ## The default shell is defined by flake.nix: (cardanoNodeProject = flake.project.${final.system})
  inherit (project) shell;

  ## XXX: remove this once people retrain their muscle memory:
  dev = project.shell;

  # Test cases will assume a UTF-8 locale and provide text in this character encoding.
  # So force the character encoding to UTF-8 and provide locale data.
  setLocale =
    ''
      export LANG="en_US.UTF-8"
    '' + lib.optionalString haveGlibcLocales ''
      export LOCALE_ARCHIVE="${pkgs.glibcLocales}/lib/locale/locale-archive"
    '';

  haveGlibcLocales = pkgs.glibcLocales != null && stdenv.hostPlatform.libc == "glibc";

  workbench-shell =
    with customConfig.localCluster;
      import ./nix/workbench/shell.nix
        { inherit pkgs lib haskellLib project;
          inherit setLocale haveGlibcLocales;
          inherit (workbench) dependencies;
          inherit workbenchDevMode;
          inherit withHoogle;
          workbench-runner = wbRunner;
        };

  devops =
    let profileName = "devops";
        eraName  = "babbage";
        workbench-runner = workbench.runner
          { data = workbench.data
                     { profile = workbench.profile profileName;
                       backend = workbench.backend
                                   { inherit profiling;
                                     backendName = "supervisor";
                                     useCabalRun = false;
                                     inherit (customConfig.localCluster)
                                       stateDir basePort;
                                   };
                       inherit eraName;
                     };
            inherit (customConfig.localCluster) batchName;
            inherit workbenchStartArgs cardano-node-rev;
          };
        devopsShell =
          import ./nix/workbench/shell.nix
            { inherit pkgs lib haskellLib project;
              inherit setLocale haveGlibcLocales;
              inherit (workbench) dependencies;
              inherit workbench-runner workbenchDevMode;
              inherit withHoogle;
            };
    in project.shellFor {
    name = "devops-shell";

    packages = _: [];

    nativeBuildInputs = with cardanoNodePackages; [
      alejandra
      nix
      cardano-cli
      bech32
      cardano-node
      cardano-profile
      cardano-topology
      cardano-tracer
      locli
      tx-generator
      pkgs.graphviz
      python3Packages.supervisor
      python3Packages.ipython
      cardanolib-py
      pstree
      pkgs.time
      pkgs.util-linux
      workbench.workbench
      git
      graphviz
      jq
      moreutils
      procps
      workbench-runner.workbench-interactive-start
      workbench-runner.workbench-interactive-stop
      workbench-runner.workbench-interactive-restart
    ];

    # Disable build tools for all of hsPkgs (would include duplicates for cardano-cli, cardano-node, etc.)
    allToolDeps = false;

    shellHook = ''
      echo "DevOps Tools" \
      | ${figlet}/bin/figlet -f banner -c \
      | ${lolcat}/bin/lolcat

      ${devopsShell.shellHook}

      ${setLocale}

      # Unless using specific network:
      ${lib.optionalString (__hasAttr "network" customConfig) ''
        export CARDANO_NODE_SOCKET_PATH="$PWD/state-node-${customConfig.network}/node.socket"
        ${lib.optionalString (__hasAttr "utxo" pkgs.commonLib.cardanoLib.environments.${customConfig.network}) ''
          # Selfnode and other test clusters have public secret keys that we pull from iohk-nix
          echo "To access funds use UTXO_SKEY and UTXO_VKEY environment variables"
          export UTXO_SKEY="${pkgs.commonLib.cardanoLib.environments.${customConfig.network}.utxo.signing}"
          export UTXO_VKEY="${pkgs.commonLib.cardanoLib.environments.${customConfig.network}.utxo.verification}"
        ''}

      ''}

      echo "NOTE: you may need to use a github access token if you hit rate limits with nix flake update:"
      echo '      edit ~/.config/nix/nix.conf and add line `access-tokens = "github.com=23ac...b289"`'

    '';
  };

in

 shell // { inherit workbench-shell; inherit devops; inherit dev; }
