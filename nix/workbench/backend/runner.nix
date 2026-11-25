{ pkgs
## The workbench's curated dependency list (../default.nix).
## Every package this runner puts on PATH is named out of it, bar the one
## outsider spelled out at `workbench-deps-hydra` below and explained there.
, dependencies
## NOT in the list, and the only caller that still needs it: this
## shell/checkout's haskell.nix project, for the three things that are not
## dependencies -- the CHaP input map, the build plan and the node source.
, haskellProject
, workbench # The derivation.
## The materialised data the runner describes a run over: the profile, the
## backend, the bundle of the two for an era, and the two directories they
## materialise. ../data.nix settles all of it, because it is worth having on
## its own and not only as a step towards a run.
, data
## This run parameters.
, batchName
, workbenchStartArgs
##
, cardano-node-rev
}:
let

  # Profile specification and directory data and "run" description.
  ##############################################################################

  ## Everything this file reads off the data it was handed. Named once here,
  ## so the rest of the file is written against these and not against `data`.
  inherit (data) profile backend profileBundle profileDataDir backendDataDir;
  ## The era the data was built for, off the bundle that was built with it:
  ## not a parameter of the run, however much it reads like one.
  inherit (data.profileBundle) eraName;

  profileName = profile.name;

  backendName = backend.name;
  inherit (backend) stateDir basePort useCabalRun profiling;

  # Workbench shell setup.
  ##############################################################################

  cacheDir = "${__getEnv "HOME"}/.cache/cardano-workbench";

  # recover CHaP location from cardano's project
  chap = haskellProject.args.inputMap."https://chap.intersectmbo.org/";
  # build plan as computed by nix
  nixPlanJson = haskellProject.plan-nix + "/plan.json";

  # Optimize cache hits setting gitrev using bash once inside the shell.
  workbench-envars =
    ''
    export WB_CHAP_PATH=${chap}
    export WB_NIX_PLAN=${nixPlanJson}
    export WB_SHELL_PROFILE_NAME=${profileName}
    export WB_SHELL_PROFILE_DATA=${profileDataDir}
    export WB_SHELL_ERA_NAME=${eraName}
    export WB_BACKEND_NAME=${backendName}
    export WB_BACKEND_DATA=${backendDataDir}
    export WB_DEPLOYMENT_NAME=''${WB_DEPLOYMENT_NAME:-$(basename $(pwd))}
    export WB_GENESIS_RIPPER=''${WB_GENESIS_RIPPER:-0}
    if test -z "$(git status --porcelain --untracked-files=no)"
    then export WB_GITREV="$(git rev-parse HEAD)"
    else export WB_GITREV="0000000000000000000000000000000000000000"
    fi
    export CARDANO_NODE_SOCKET_PATH=${stateDir}/node-0/node.socket
    ''
    + (pkgs.lib.optionalString (profiling.profiledBuild or false) (
        ''
        export WB_PROFILEDBUILD=yes
        ''
      ))
    + (pkgs.lib.optionalString (profiling.infoTable or false) (
        ''
        export WB_PROFILINGINFOTABLE=yes
        ''
      ))
    + pkgs.lib.optionalString (profileBundle.profile.value.scenario == "chainsync") (
      let cardano-mainnet-mirror =
            # "nix" branch last commit 819488be9eabbba6aaa7c931559bc584d8071e3d
            __getFlake "github:input-output-hk/cardano-mainnet-mirror/nix";
      in
        ''
        export CARDANO_MAINNET_MIRROR=${cardano-mainnet-mirror.outputs.defaultPackage.x86_64-linux.outPath}
        ''
    )
  ;

  workbench-interactive-start = pkgs.writeScriptBin "start-cluster"
    ''
    set -euo pipefail

    wb start \
      --batch-name   ${batchName} \
      --era-name     ${eraName} \
      --profile-data ${profileDataDir} \
      --backend-data ${backendDataDir} \
      --cache-dir    ${cacheDir} \
      --base-port    ${toString basePort} \
      ${pkgs.lib.optionalString useCabalRun ''--cabal''} \
      ${__concatStringsSep " " workbenchStartArgs} \
      "$@"
    ''
  ;

  workbench-interactive-stop = pkgs.writeScriptBin "stop-cluster"
    ''
    set -euo pipefail

    wb finish "$@"
    ''
  ;

  workbench-interactive-restart = pkgs.writeScriptBin "restart-cluster"
    ''
    set -euo pipefail

    wb run restart "$@" && \
      echo "workbench:  alternate command for this action:  wb run restart" >&2
    ''
  ;

  # Automatic cluster/profile run for CI smoke test.
  ##############################################################################

  # A workbench with only the dependencies this CI run needs, picked by name
  # out of the same list everything else here comes from (../default.nix).
  workbench-deps-hydra =
    [ workbench
      dependencies.runtime.pkgs.bashInteractive.package
      dependencies.runtime.pkgs.coreutils.package
      dependencies.runtime.pkgs.moreutils.package        # sponge (genesis)
      dependencies.runtime.pkgs.util-linux.package       # flock  (acquire_lock)
      dependencies.runtime.pkgs.gnused.package
      dependencies.runtime.pkgs.procps.package
      dependencies.runtime.pkgs.git.package              # `workbench-envars` gitrev
      dependencies.runtime.pkgs.jq.package
      dependencies.runtime.cardano.locli.package         # wb analyse
      dependencies.runtime.cardano.cardano-cli.package
      # The one outsider: `nix` is not a workbench dependency (the only
      # `nix eval` left, analyse/analyse.sh:760, sits in
      # `analysis_config_extract_legacy_tracing`, which nothing calls), so it
      # is named here rather than earning a place in the list.
      pkgs.nix
    ]
  ;

  workbench-profile-run =
    let
      profileJson = profileBundle.profile.JSON;
      # Genesis files creation.
      genesisFiles = pkgs.runCommand "workbench-run-genesis-${profileName}"
        { requiredSystemFeatures = [ "benchmark" ];
          nativeBuildInputs = workbench-deps-hydra;
        }
        ''
        mkdir $out

        wb genesis create-cache \
          "${profileJson}"      \
          "$out"
        ''
      ;
      # Run the profile.
      nodeBuildProduct =
        name:
        "report ${name}-log $out ${name}/stdout"
      ;
      run = pkgs.runCommand "workbench-run-${profileName}-${backendName}"
        { requiredSystemFeatures = [ "benchmark" ];
          nativeBuildInputs = with pkgs;
            workbench-deps-hydra
            ++
            [ zstd ]
            ++
            # `wb trace check-namespaces` (pre-run, in `wb start`).
            [ haskellProject.exes.cardano-node ]
            ++
            backend.extraShellPkgs
          ;
        }
        ''
        mkdir -p    $out/{cache,nix-support}
        cd          $out
        export HOME=$out

        ${workbench-envars}

        # cardano-node rejects vrf.skey if any "other" perm bit is set, but Nix
        # forces every store file to 0444. Copy out and chmod go= so the run
        # dir's symlinks resolve to 0600.
        genesis_cache_entry=$out/cache/genesis-cache-entry
        cp -rL ${genesisFiles} "$genesis_cache_entry"
        chmod -R u+rwX,go= "$genesis_cache_entry"

        cmd=(
          wb
          start
          --profile-data        ${profileDataDir}
          --backend-data        ${backendDataDir}
          --genesis-cache-entry "$genesis_cache_entry"
          --batch-name          smoke-test
          --era-name            ${eraName}
          --base-port           ${toString basePort}
          --node-source         ${haskellProject.args.src}
          --node-rev            ${cardano-node-rev}
          --cache-dir           ./cache
         ${__concatStringsSep " " workbenchStartArgs}
        )
        echo "''${cmd[*]}" > $out/wb-start.sh

        ## stdenv runs builders with `set -e -o pipefail`, so a failing `wb
        ## start` would abort the script right here -- before the diagnostics
        ## below ever run, leaving CI with no node logs at all. Disable both
        ## for the pipeline and read the status of `wb start` itself out of
        ## PIPESTATUS rather than `$?`, which only reports `tee`'s status.
        set +e +o pipefail
        time "''${cmd[@]}" 2>&1 |
          tee $out/wb-start.log
        status=''${PIPESTATUS[0]}
        set -e -o pipefail
        if test $status != 0
        then echo "wb start failed"
             cd run/current
             echo "==========  txgen  stdout:"; cat generator/stdout || true
             echo "==========  txgen  stderr:"; cat generator/stderr || true
             for node in ${__concatStringsSep " "
                            (__attrNames profileBundle.node-specs.value)}
             do echo "==========  $node stdout:"; cat "$node"/stdout || true
                echo "==========  $node stderr:"; cat "$node"/stderr || true
             done
             wb call fail "wb start failed"
        fi

        ## Checks of the run's outcome; both run, then any failure fails the
        ## derivation. A failed derivation keeps no outputs, so what they saw
        ## goes to the build log first.
        failed_checks=()

        ## Exit codes of the run's processes, from the exit_code file the
        ## supervisord wrapper writes: none = never started, empty = stopped by
        ## the workbench, a number = exited by itself.
        ## To be replaced by `wb run sanity-check`, still under development.
        n_procs=0 n_stopped=0 n_zero=0 n_bad=0
        for d in run/current/*/
        do test -f "$d"start.sh || continue
           p=$(basename "$d"); n_procs=$((n_procs + 1))
           if ! test -f "$d"exit_code
           then echo "exit code check: $p: never started (start.sh, no exit_code), expected started"
                n_bad=$((n_bad + 1))
           else code=$(tr -d '[:space:]' < "$d"exit_code)
                case "$code" in
                  "" ) n_stopped=$((n_stopped + 1));;
                  0 )  n_zero=$((n_zero + 1));;
                  * )  echo "exit code check: $p: exited with code $code, expected stopped by the workbench or exit code 0"
                       n_bad=$((n_bad + 1));;
                esac
           fi
        done
        echo "exit code check: $n_procs processes, $n_zero exited with code 0, $n_stopped stopped by the workbench, $n_bad other"
        if test $n_procs = 0 || test $n_bad != 0
        then failed_checks+=("exit code check")
        fi

        ## Chain check: a block passing the fullness criteria of the profile's
        ## block filter, and adoption by all nodes of every block without a
        ## fork. Only conditions a healthy run never violates.
        if ! jq -r -s --argjson minFull 1 \
                -f ${../analyse/check-chain.jq} run/current/analysis/chain.json
        then echo "==========  analysis/chain.txt:"
             cat run/current/analysis/chain.txt || true
             failed_checks+=("chain check")
        fi

        if test ''${#failed_checks[@]} != 0
        then wb call fail "failed: ''${failed_checks[*]}"
        fi

        ## Convert structure from $out/run/RUN-ID/* to $out/*:
        rm -rf cache
        rm -f run/{current,-current}
        find $out -type s | xargs rm -f
        run=$(cd run; ls)
        (cd run; tar c $run --zstd) > archive.tar.zst
        mv       run/$run/*  .
        rm -rf   run/$run    run

        cat > $out/nix-support/hydra-build-products <<EOF
        report workbench-log   $out wb-start.log
        report meta            $out meta.json
        report trace-check     $out trace-check.txt
        report chain           $out analysis/chain.txt
        ${pkgs.lib.concatStringsSep "\n"
          (map nodeBuildProduct (__attrNames profileBundle.node-specs.value))}
        report archive-tar-zst $out archive.tar.zst
        EOF

        echo "workbench-test:  completed run $run"
        ''
      ;
    in
      run
  ;

in
{
  # Don't expose the backend. Just what the shell could need. 
  inherit (backend) useCabalRun profiling extraShellPkgs;

  # Bean node override: surfaced so `nix/workbench/shell.nix` can
  # display the active node implementation on shell entry.
  nodeImpl = data.nodeImpl or "cardano";

  inherit workbench-envars;
  inherit workbench-interactive-start;
  inherit workbench-interactive-stop;
  inherit workbench-interactive-restart;

  inherit workbench-profile-run;
}
