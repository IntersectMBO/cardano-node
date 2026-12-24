## Step 5: the shell parts. What a development shell needs to work with one
## run: the hook that sets it up, and the packages to put on its PATH.
## This is not a shell. The caller builds the shell, on its own project, and
## adds these two values to it ("../../shell.nix" does, twice).
## "./default.nix" names this as its step 5.
{ pkgs
## The workbench derivation and the curated dependency list ("./default.nix").
## Every cardano executable below is named out of the list.
, workbench
, dependencies
## The run these parts are for ("./backend/runner.nix").
, runner
## Use the workbench sources of the checkout, and not the derivation.
, workbenchDevMode ? false
}:

with pkgs.lib;

{

  shellHook =
    let inherit (runner) profiling useCabalRun;
        # Bean node override: default keeps the display unchanged.
        nodeImpl = runner.nodeImpl or "cardano";
    in
    ''
    while test $# -gt 0
    do shift; done       ## Flush argv[]

    . nix/workbench/lib.sh

    ${runner.workbench-envars}

    progress "profile name"            $WB_SHELL_PROFILE_NAME
    progress "era name"                $WB_SHELL_ERA_NAME
    progress "backend name"            $WB_BACKEND_NAME
    progress "profiling"               'profiledBuild=${if profiling.profiledBuild or false then "yes" else "no"} profilingType=${profiling.profilingType or ""}'
    progress "params"                  'useCabalRun=${toString useCabalRun} workbenchDevMode=${toString workbenchDevMode}'
    progress "node impl"               '${nodeImpl}'
    progress "deployment name"         $WB_DEPLOYMENT_NAME
    progress "WB_SHELL_PROFILE_DATA="  $WB_SHELL_PROFILE_DATA
    progress "WB_BACKEND_DATA="        $WB_BACKEND_DATA
    progress "WB_GENESIS_RIPPER="      $WB_GENESIS_RIPPER

    function parse_git_branch() {
        git branch 2> /dev/null | sed -n -e 's/^\* \(.*\)/(\1)/p'
    }
    export PS1="\n\[\033[1;32m\][nix-shell:\w]\[\033[01;36m\]\$(parse_git_branch)\[\033[0m\]\$ "
    ''
    + optionalString workbenchDevMode
    ''
    export WB_CARDANO_NODE_REPO_ROOT=$(git rev-parse --show-toplevel)
    export WB_EXTRA_FLAGS=

    function wb() {
      $WB_CARDANO_NODE_REPO_ROOT/nix/workbench/wb $WB_EXTRA_FLAGS "$@"
    }
    export -f wb
    ''
    + optionalString useCabalRun
    ''
    . nix/workbench/lib-cabal.sh
    cabal update
    ''
    +
    ''
    function workbench_atexit() {
        if test -n "$(wb backend is-running run/current)"
        then stop-cluster
        fi
    }
    trap workbench_atexit EXIT
    echo "
      Commands:
        * nix flake lock --update-input <iohkNix|haskellNix> - update nix build input
        * cardano-cli - used for key generation and other operations tasks
        * wb - cluster workbench
        * start-cluster - start a local development cluster
        * stop-cluster - stop a local development cluster
        * restart-cluster - restart the last cluster run (in 'run/current')
                            (WARNING: logs & node DB will be wiped clean)
    "
    ''
  ;

  # These programs will be available inside the nix-shell.
  nativeBuildInputs =
     (with pkgs; [
       cairo
       # Backport NixOS/nixpkgs#579992 until both nixpkgs pins include it.
       # DuckDB's test reporter can pad each line to an uninitialised terminal
       # width when stdin is redirected, exceeding Hydra's log limit.
       (duckdb.overrideAttrs (old: optionalAttrs (elem old.version [ "1.5.2" "1.5.5" ]) {
         patches = (old.patches or []) ++ [
           (fetchpatch2 {
             url = "https://github.com/duckdb/duckdb/commit/95e44bf80b7306eac421a16b87507bdec5aa3321.patch?full_index=1";
             hash = "sha256-aDGSpXsvOTz8ywsboSeeDDeKtEUOlt+CPsiJq6jrY70=";
           })
         ];
         # Restore the unit-test output suppressed by nixpkgs on x86_64.
         installCheckPhase = replaceString " >/dev/null" "" old.installCheckPhase;
       }))
       dyff
       git
       graphviz
       hlint
       jq
       moreutils
       nix
       (pkgs.pkg-config or pkgconfig)
       profiteur
       sqlite-interactive
       time
       tmux
       typst
       util-linux
     ])
  ++ (with pkgs.haskellPackages; [
       ghc-prof-flamegraph
       graphmod
       profiterole
       weeder
     ])
  ++
  ## Cabal run flag:
  # Include the packages or the tools to build them (see `lib-cabal.sh`).
  # The versions without the git commit patched in ("./dependencies.nix"), so
  # a new commit does not rebuild the shell.
  (if !runner.useCabalRun
   then
     [ dependencies.runtime.cardano.cardano-node.package
       dependencies.build.cardano-profile.package
       dependencies.build.cardano-topology.package
       dependencies.runtime.cardano.cardano-tracer.package
       dependencies.runtime.cardano.locli.package
       dependencies.runtime.cardano.tx-generator.package
     ]
   else
     (with pkgs; [
       pkgs.cabal-install
       pkgs.ghcid
       pkgs.haskellBuildUtils
       pkgs.cabal-plan
     ])
  )
  ++ [ dependencies.runtime.cardano.cardano-config.package
       dependencies.runtime.cardano.cardano-cli.package
       dependencies.runtime.cardano.db-analyser.package
     ]
  ++ (with runner; [
       workbench-interactive-start
       workbench-interactive-stop
       workbench-interactive-restart
     ])
  # Backend dependent packages take precedence.
  ++ runner.extraShellPkgs
  ## Include useful profiling helper programs.
  ++ [
       # For the legacy prog.hp format.
       # Which has been deprecated in favour of eventlog based profiling.
       pkgs.haskellPackages.hp2pretty
       pkgs.haskellPackages.hp2html
       pkgs.haskellPackages.eventlog2html
     ]
  # Include the workbench as a derivation or use the sources directly ?
  ++ optionals (!workbenchDevMode) [ workbench ]
  ;
}
