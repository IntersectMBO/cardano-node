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
# Bean node override (`make ... NODE=bean`):
# node implementation ("cardano" | "bean"), extra JVM flags as one
# space-separated string, and the flake ref the bean node package is read
# from (`bean.packages.<system>.cardano-node`). The package is resolved
# lazily: cardano runs never evaluate the bean flake.
, nodeImpl ? "cardano"
, beanJavaOptsStr ? ""
, beanFlakeRef ? "https://bean.zw3rk.com/flake/bean-0.1.0-cut.cbed267c0def.tar.gz"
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

  ## The profiling options this shell was asked for, and the haskell.nix
  ## project they select.
  inherit (import ./nix/workbench/profiling.nix
            { inherit pkgs lib profiledBuild profilingType; })
    profiling project;

  ## The workbench, built on that project and not on the plain one: a
  ## profiled shell wants profiled executables.
  workbench = import ./nix/workbench { inherit pkgs; haskellProject = project; };

  ## This shell's run. The runner materialises the profile and the backend
  ## itself, and the shell reads the two directories off the run it was given
  ## (`WB_SHELL_PROFILE_DATA` and `WB_BACKEND_DATA`, see
  ## nix/workbench/backend/runner.nix). Asking for those two without a shell
  ## is what nix/workbench/export.nix is for.
  ## Bean node override: resolve the bean node package lazily (only
  ## evaluated when NODE=bean) and split the BEAN_JAVA_OPTS string into flags.
  beanJavaOpts = lib.filter (s: s != "")
    (lib.splitString " " beanJavaOptsStr);
  beanNodePackage =
    if nodeImpl != "bean"
    then null
    else (builtins.getFlake beanFlakeRef).packages.${pkgs.stdenv.hostPlatform.system}.cardano-node or null;

  wbRunner = workbench.runner
    { data = workbench.data
               { profile = workbench.profile profileName;
                 backend = workbench.backend
                             { inherit profiling;
                               inherit (localCluster)
                                 backendName useCabalRun stateDir basePort;
                             };
                 inherit eraName;
                 inherit nodeImpl beanJavaOpts beanNodePackage;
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

  ## The workbench shell: this project's haskell.nix shell, plus the hook and
  ## the packages the workbench has for this run.
  workbench-shell =
    let wbShell = workbench.shell
          { runner = wbRunner; inherit workbenchDevMode; };
    in project.shellFor {
      name = "workbench-shell";

      shellHook = wbShell.shellHook + setLocale;

      inherit withHoogle;

      # The workbench shell uses cabalWrapped, which removes the `source-repository-package` stanzas
      # from `cabal.project`. The idea is to use prebuilt ones provided by haskell.nix. However,
      # haskell.nix is clever enough to not include `source-repository-package`s in the shell
      # package db, because it knows that cabal will rebuild them. So you just end up with nothing!
      # We can work around this by overriding haskell.nix's selection of which packages the shell
      # is prepared for, so that it *doesn't* include the `source-repository-package` ones
      # (the default is *local* packages which includes them, we select *project* pacakges which doesn't)
      packages = ps: builtins.attrValues (pkgs.haskell-nix.haskellLib.selectProjectPackages ps);

      tools = {
      };

      nativeBuildInputs =
        wbShell.nativeBuildInputs
        ++ lib.optional haveGlibcLocales pkgs.glibcLocales
      ;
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
          workbench.shell
            { runner = workbench-runner; inherit workbenchDevMode; };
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
