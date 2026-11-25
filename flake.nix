{
  description = "Cardano Node";

  nixConfig = {
    extra-substituters = ["https://cache.iog.io"];
    extra-trusted-public-keys = ["cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="];
  };

  inputs = {
    # Custom user config (default: empty), eg:
    # { outputs = {...}: {
    #   # Customize listening port of node scripts:
    #   nixosModules.cardano-node.services.cardano-node.port = 3002;
    # };
    customConfig.url = "github:input-output-hk/empty-flake";

    CHaP = {
      url = "github:intersectmbo/cardano-haskell-packages?ref=index-only";
      flake = false;
    };

    cardano-dev.url = "github:input-output-hk/cardano-dev";

    empty-flake.url = "github:input-output-hk/empty-flake";

    flake-compat = {
      url = "github:input-output-hk/flake-compat/fixes";
      flake = false;
    };

    hackageNix = {
      url = "github:ican-group/hackage.nix";
      flake = false;
    };

    haskellNix = {
      url = "github:ican-group/haskell.nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.hackage.follows = "hackageNix";
    };

    incl.url = "github:divnix/incl";

    # Bean node flake input. Optional bean flake providing
    # `packages.<system>.cardano-node` (JVM bean node). Pinned to a published,
    # versioned bean release on bean.zw3rk.com; repoint (or
    # `--override-input bean <ref>`) to test another bean. Consumed only when the workbench `nodeImpl` knob is `bean`;
    # plain `cardano` runs never touch it. When the bean flake lacks the
    # output, bean mode fails closed with an explicit error.
    bean.url = "https://bean.zw3rk.com/flake/bean-0.1.0-cut.cbed267c0def.tar.gz";

    iohkNix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixpkgs.follows = "haskellNix/nixpkgs-unstable";

    utils.url = "github:numtide/flake-utils";

    # Mithril signer ships as a release artifact so pin an explicit release tag.
    # There is no follows so that mithril builds against its own declared
    # inputs rather than ours at the cost of a duplicate dep subtree in the
    # lock. This does not reproduce the upstream release binary bit for bit as
    # upstream release builds with cargo and musl in CI rather than with nix.
    # Bump the tag and then run: nix flake lock --update-input mithril.
    # Changing the tag alone only relocks mithril itself, leaving its
    # transitive pins on an old release.
    mithril.url = "github:IntersectMBO/mithril?ref=refs/tags/2650.0";
  };

  outputs = {
    cardano-dev,
    CHaP,
    haskellNix,
    incl,
    iohkNix,
    mithril,
    nixpkgs,
    self,
    utils,
    ...
  } @ input: let
    inherit (builtins) elem match;
    inherit (nixpkgs) lib;
    inherit (lib) collect genAttrs filterAttrs hasPrefix head isDerivation mapAttrs optionalAttrs optional optionals recursiveUpdate;
    inherit (utils.lib) eachSystem flattenTree;
    inherit (iohkNix.lib) prefixNamesWith;
    removeRecurse = lib.filterAttrsRecursive (n: _: n != "recurseForDerivations");

    macOS-security = pkgs:
    # Make `/usr/bin/security` available in `PATH`, which is needed for stack
    # on darwin which calls this binary to find certificates
      pkgs.writeScriptBin "security" ''exec /usr/bin/security "$@"'';

    windowsCompilerNixName = "ghc9124";

    supportedSystems = import ./nix/supported-systems.nix;
    defaultSystem = head supportedSystems;
    customConfig =
      recursiveUpdate
      (import ./nix/custom-config.nix customConfig)
      input.customConfig;

    overlays = [
      # Crypto needs to come before haskell.nix.
      # FIXME: _THIS_IS_BAD_
      iohkNix.overlays.crypto
      haskellNix.overlay
      iohkNix.overlays.haskell-nix-extra
      iohkNix.overlays.haskell-nix-crypto
      iohkNix.overlays.cardano-lib
      iohkNix.overlays.utils
      (final: prev: {
        inherit customConfig;
        gitrev = final.customConfig.gitrev or self.rev or "0000000000000000000000000000000000000000";
        commonLib =
          lib
          // iohkNix.lib
          // final.cardanoLib
          // import ./nix/svclib.nix {inherit (final) pkgs;};
      })
      (final: prev: {
        # For musl builds, make sure the static `liburing.a` file is not deleted in `postInstall`
        # ex: https://github.com/NixOS/nixpkgs/blob/f84a9816b2d5f7caade4b2fab16a66486abb7038/pkgs/by-name/li/liburing/package.nix#L43-L45
        liburing = prev.liburing.overrideAttrs (attrs:
          final.lib.optionalAttrs final.stdenv.hostPlatform.isMusl {
            postInstall = builtins.replaceStrings ["rm $out/lib/liburing*.a"] [""] attrs.postInstall;
          });
      })
      (import ./nix/pkgs.nix)
      self.overlay
    ];

    collectExes = project: let
      set-git-rev = import ./nix/set-git-rev.nix {inherit (project) pkgs;};
    in
      # Take all executables from the project local packages
      project.exes
      // (with project.hsPkgs;
        {
          # Add some executables from other relevant packages
          inherit (bech32.components.exes) bech32;
          inherit (dmq-node.components.exes) dmq-node;
          inherit (ouroboros-consensus.components.exes) db-analyser db-synthesizer db-truncater snapshot-converter;
          inherit (kes-agent.components.exes) kes-agent kes-agent-control;
          # Add cardano-node, cardano-cli and tx-generator with their git revision stamp.
          # Keep available an alternative without the git revision, like the other
          # passthru (profiled and asserted in nix/haskell.nix) that
          # have no git revision but for the same compilation alternative.
          cardano-node = let
            node = project.exes.cardano-node;
          in
            recursiveUpdate
            (set-git-rev node)
            {passthru = {noGitRev = node;};};
          cardano-cli = let
            cli = cardano-cli.components.exes.cardano-cli;
          in
            recursiveUpdate
            (set-git-rev cli)
            {passthru = {noGitRev = cli;};};
          cardano-submit-api = let
            submit-api = project.exes.cardano-submit-api;
          in
            recursiveUpdate
            (set-git-rev submit-api)
            {passthru = {noGitRev = submit-api;};};
        }
        // optionalAttrs (project.exes ? tx-generator) {
          tx-generator = let
            tx-gen = project.exes.tx-generator;
          in
            recursiveUpdate
            (set-git-rev tx-gen)
            {passthru = {noGitRev = tx-gen;};};
        });

    mkCardanoNodePackages = project:
      (collectExes project)
      // {
        inherit (project.pkgs) cardanoLib;
      };

    mkFlakeAttrs = pkgs: rec {
      system = pkgs.stdenv.hostPlatform.system;
      inherit (pkgs.haskell-nix) haskellLib;
      inherit (haskellLib) collectChecks' collectComponents';
      inherit (pkgs.commonLib) eachEnv environments mkSupervisordCluster;
      inherit (pkgs.stdenv) hostPlatform;
      project = pkgs.cardanoNodeProject;

      macOS-security =
        utils.writeScriptBin "security" ''exec /usr/bin/security "$@"'';

      # This is used by `nix develop .` to open a devShell
      devShells = let
        shell = import ./shell.nix {inherit pkgs customConfig;};
      in
        {
          inherit (shell) devops workbench-shell;
          default = shell.dev;
          cluster = shell;
          profiled = project.profiled.shell;
          ghc9141 = project.ghc9141.shell;
        }
        # Shell used by the "Haddock documentation" workflow (github-page.yml)
        // optionalAttrs (hostPlatform.system == "x86_64-linux") {
          haddock = project.haddocked.shell;
        };

      # NixOS tests a sandboxed mainnet edge node with submit-api, ensuring
      # startup and port listening functionality using the nixos service. It
      # also tests Linux binary artifact start up with each set of pre-bundled
      # environment configuration files.
      nixosTests = import ./nix/nixos/tests {
        inherit pkgs ciJobs;
      };

      checks =
        flattenTree project.checks
        //
        # Linux only checks:
        (optionalAttrs hostPlatform.isLinux (
          prefixNamesWith "nixosTests/" (mapAttrs (_: v: v.${system} or v) nixosTests)
        ))
        # Checks run on default system only:
        // (optionalAttrs (system == defaultSystem) {
          hlint = pkgs.callPackage pkgs.hlintCheck {
            inherit (project.args) src;
          };
        });

      projectExes = collectExes project;

      # cardano-testnet only resolves cardano-node/cardano-cli via CARDANO_NODE/CARDANO_CLI
      # (never PATH); wrap it so `nix run` is self-contained. --set-default lets an
      # exported CARDANO_NODE/CARDANO_CLI in the caller's shell still win.
      cardano-testnet-wrapped = pkgs.runCommand "cardano-testnet"
        {
          nativeBuildInputs = [pkgs.makeWrapper];
          inherit (projectExes.cardano-testnet) meta;
          passthru = {unwrapped = projectExes.cardano-testnet;};
        }
        ''
          mkdir -p $out/bin
          makeWrapper ${projectExes.cardano-testnet}/bin/cardano-testnet $out/bin/cardano-testnet \
            --set-default CARDANO_NODE ${projectExes.cardano-node}/bin/cardano-node \
            --set-default CARDANO_TRACER ${projectExes.cardano-tracer}/bin/cardano-tracer \
            --set-default CARDANO_CLI ${projectExes.cardano-cli}/bin/cardano-cli
        '';

      exes =
        projectExes
        // {
          cardano-testnet = cardano-testnet-wrapped;
          cardano-testnet-thin = projectExes.cardano-testnet;
        }
        // {
          inherit (pkgs) checkCabalProject;
        }
        // flattenTree (pkgs.scripts
          // {
            # `tests` are the test suites which have been built.
            inherit (project) tests;
            # `benchmarks` (only built, not run).
            inherit (project) benchmarks;
          });

      packages =
        exes
        // {
          inherit (pkgs) check-jsonschema;
        }
        # Linux only packages:
        // optionalAttrs (elem system ["x86_64-linux" "aarch64-linux"])
        (let
          workbenchTest = {
            profileName,
            eraName,
            workbenchStartArgs ? [],
            # Bean node override: defaults keep CI on `cardano`.
            nodeImpl ? "cardano",
            beanJavaOpts ? [],
          }:
            (pkgs.workbench-runner
              {
                inherit profileName eraName workbenchStartArgs;
                inherit nodeImpl beanJavaOpts;
                backendName = "supervisor";
                useCabalRun = false;
                cardano-node-rev = pkgs.gitrev;
                # Optional bean flake output; absent (or bean flake without the
                # output) evaluates to null and bean mode fails closed in
                # nodes.nix. Lazy: never forced unless nodeImpl == "bean".
                beanNodePackage = input.bean.packages.${system}.cardano-node or null;
              })
            .workbench-profile-run;
        in {
          "dockerImage/node" = pkgs.dockerImage;
          "dockerImage/submit-api" = pkgs.submitApiDockerImage;
          "dockerImage/tracer" = pkgs.tracerDockerImage;

          # This is a very light profile, no caching and pinning needed.
          workbench-ci-test = workbenchTest {
            profileName = "ci-test-hydra";
            eraName     = "conway";
            workbenchStartArgs = [];
          };
          workbench-ci-test-trace = workbenchTest {
            profileName = "ci-test-hydra";
            eraName     = "conway";
            workbenchStartArgs = ["--trace"];
          };

          inherit (pkgs) all-profiles-json;

          system-tests = pkgs.writeShellApplication {
            name = "system-tests";
            runtimeInputs = with pkgs; [git gnused];
            text = ''
              NODE_REV="${self.rev or ""}"
              if [[ -z $NODE_REV ]]; then
                echo "Sorry, need clean/pushed git revision to run system tests"
                exit 1;
              fi
              MAKE_TARGET=testpr
              mkdir -p tmp && cd tmp
              rm -rf cardano-node-tests
              git clone https://github.com/intersectmbo/cardano-node-tests.git
              cd cardano-node-tests
              sed -i '1 s/^.*$/#! \/usr\/bin\/env bash/' ./.github/regression.sh
              export NODE_REV
              export MAKE_TARGET
              nix develop --accept-flake-config .#base -c ./.github/regression.sh 2>&1
            '';
          };
        })
        # Add checks to be able to build them individually
        // (prefixNamesWith "checks/" checks);

      apps =
        mapAttrs (n: p: {
          type = "app";
          program =
            p.exePath
            or (
              if (p.executable or false)
              then "${p}"
              else "${p}/bin/${p.name or n}"
            );
        })
        exes;

      ciJobs = let
        releaseBins = [
          "bech32"
          "cardano-cli"
          "cardano-node"
          "cardano-submit-api"
          "cardano-testnet"
          "cardano-tracer"
          "db-analyser"
          "db-synthesizer"
          "db-truncater"
          "dmq-node"
          "kes-agent"
          "kes-agent-control"
          "snapshot-converter"
          "tx-generator"
        ];

        # Binaries only supported on Linux; excluded from Windows and Darwin releases.
        linuxOnlyBins = ["kes-agent" "kes-agent-control"];

        ciJobsVariants =
          mapAttrs (
            _: p:
              (mkFlakeAttrs (pkgs.extend (prev: final: {cardanoNodeProject = p;}))).ciJobs
          )
          project.projectVariants;

        ciJobs =
          {
            cardano-deployment = pkgs.cardanoLib.mkConfigHtml {inherit (pkgs.cardanoLib.environments) mainnet preview preprod;};
          }
          // optionalAttrs (elem system ["x86_64-linux" "aarch64-linux"]) {
            native =
              packages
              // {
                shells = removeAttrs devShells ["ghc9141"];
                internal = {
                  roots.project = project.roots;
                  plan-nix.project = project.plan-nix;
                };
                profiled = genAttrs ["cardano-node" "tx-generator" "locli"] (
                  n:
                    packages.${n}.passthru.profiled
                );
                asserted = genAttrs ["cardano-node"] (
                  n:
                    packages.${n}.passthru.asserted
                );
                variants = mapAttrs (_: v: removeAttrs v.native ["variants"]) ciJobsVariants;
              };
            musl = let
              muslProject =
                if system == "x86_64-linux"
                then project.projectCross.musl64
                else project.projectCross.aarch64-multiplatform-musl;
              projectExes = collectExes muslProject;
            in
              projectExes
              // {
                cardano-node-linux = import ./nix/binary-release.nix {
                  inherit pkgs;
                  inherit (exes.cardano-node.identifier) version;
                  platform = "linux";
                  exes =
                    collect isDerivation (
                      filterAttrs (n: _: elem n releaseBins) projectExes
                    )
                    ++ optional (system == "x86_64-linux") mithril.packages.${system}.mithril-signer;
                };
                internal.roots.project = muslProject.roots;
                variants = mapAttrs (_: v: removeAttrs v.musl ["variants"]) ciJobsVariants;
              };
          }
          # Compiling windows on aarch64-linux requires aarch64 wine64 for TH code.
          # Currently github:NixOS/nixpkgs/nixpkgs-unstable#legacyPackages.aarch64-linux.wine64 does not build.
          # Once building, windowsProject candidate for win-arm64 is project.projectCross.ucrtAarch64.
          // optionalAttrs (elem system ["x86_64-linux"]) {
            windows = let
              windowsProject = (project.appendModule {compiler-nix-name = windowsCompilerNixName;}).projectCross.ucrt64;
              projectExes = collectExes windowsProject;
            in
              projectExes
              // (removeRecurse {
                inherit (windowsProject) checks tests benchmarks;
                cardano-node-win = import ./nix/binary-release.nix {
                  inherit pkgs;
                  inherit (exes.cardano-node.identifier) version;
                  platform = "win";
                  exes = collect isDerivation (
                    filterAttrs (n: _: elem n releaseBins && !(elem n linuxOnlyBins)) projectExes
                  );
                };
                internal.roots.project = windowsProject.roots;
                variants = mapAttrs (_: v: removeAttrs v.windows ["variants"]) ciJobsVariants;
              });
          }
          // optionalAttrs (elem system ["x86_64-darwin" "aarch64-darwin"]) {
            native =
              filterAttrs
              (n: _:
                # Only build docker images once on linux:
                  !(hasPrefix "dockerImage" n))
              packages
              // {
                cardano-node-macos = import ./nix/binary-release.nix {
                  inherit pkgs;
                  inherit (exes.cardano-node.identifier) version;
                  platform = "macos";
                  exes = collect isDerivation (
                    filterAttrs (n: _: elem n releaseBins && !(elem n linuxOnlyBins)) (collectExes project)
                  );
                };
                shells = removeAttrs devShells ["profiled" "ghc9141"];
                internal = {
                  roots.project = project.roots;
                  plan-nix.project = project.plan-nix;
                };
                variants = mapAttrs (_: v: removeAttrs v.native ["variants"]) ciJobsVariants;
              };
          };

        nonRequiredPaths =
          [
            # FIXME: cardano-tracer-test for windows should probably be disabled in haskell.nix config:
            "windows\\.(.*\\.)?checks\\.cardano-tracer\\.cardano-tracer-test"
            # hlint required status is controlled via the github action:
            "native\\.(.*\\.)?checks/hlint"
            # system-tests are build and run separately:
            "native\\.(.*\\.)?system-tests"
          ]
          ++ optionals (system == "x86_64-darwin") [
            # FIXME: make variants nonrequired for macos until CI has more capacity for macos builds
            "native\\.variants\\..*"
            "native\\.checks/cardano-testnet/cardano-testnet-test"
          ];
      in
        pkgs.callPackages iohkNix.utils.ciJobsAggregates
        {
          inherit ciJobs;
          nonRequiredPaths = map (r: p: match r p != null) nonRequiredPaths;
        }
        // ciJobs;
    };

    flake = eachSystem supportedSystems (
      system: let
        inherit (haskellNix) config;
        # Match haskell.nix's fallback for Intel Macs. Nixpkgs 26.11 dropped x86_64-darwin.
        nixpkgsForSystem =
          if system == "x86_64-darwin"
          then haskellNix.inputs.nixpkgs-2605
          else nixpkgs;
        pkgs = import nixpkgsForSystem {
          inherit config system overlays;
        };
        inherit (mkFlakeAttrs pkgs) environments packages checks apps project ciJobs devShells;
      in {
        inherit environments checks project ciJobs devShells;

        legacyPackages =
          pkgs
          // {
            # Allows access to hydraJobs without specifying <arch>:
            hydraJobs = ciJobs;
          };

        packages =
          packages
          // {
            # Built by `nix build .`
            default = packages.cardano-node;
          };

        # Run by `nix run .`
        apps =
          apps
          // {
            default = apps.cardano-node;
          };
      }
    );
  in
    removeAttrs flake ["ciJobs"]
    // {
      hydraJobs =
        flake.ciJobs
        // (let
          pkgs = self.legacyPackages.${defaultSystem};
        in {
          # Ensure hydra notify: changes with every commit, and so does
          # `required` through it.
          gitrev = pkgs.writeText "gitrev" pkgs.gitrev;

          # Hydra's evaluator (nix-eval-jobs) runs its workers with the
          # garbage collector disabled, so a job costs every byte its
          # evaluation allocates. Given the per-system `required` jobs as
          # derivations, this one job had to evaluate every job of every
          # system in a single worker: about 70 GB. Named by job instead
          # (as nixos/release-combined.nix does for `tested`), they are
          # resolved from the jobs the evaluator has already evaluated
          # on their own. Built outside Hydra, this derivation therefore
          # does not depend on its constituents: build
          # `hydraJobs.<system>.required` for that.
          required = pkgs.releaseTools.aggregate {
            name = "required";
            meta.description = "All jobs required to pass CI";
            constituents =
              map (system: "${system}.required") supportedSystems
              ++ ["gitrev"];
          };
        });

      # Allows precise paths (avoid fallbacks) with nix build/eval:
      outputs = self;

      overlay = final: prev: {
        cardanoNodeProject =
          (import ./nix/haskell.nix {
            inherit (final) haskell-nix;
            inherit CHaP incl windowsCompilerNixName;
            macOS-security = macOS-security (final.pkgs);
            # buildPlatform, not hostPlatform: herald is a developer tool that
            # runs on the machine, so cross shells (e.g. windows) must not try
            # to resolve it for a system cardano-dev does not build for.
            # null on systems cardano-dev does not publish herald for.
            herald = cardano-dev.packages.${final.stdenv.buildPlatform.system}.herald or null;
          })
          .appendModule [
            customConfig.haskellNix
          ];
        cardanoNodePackages = mkCardanoNodePackages final.cardanoNodeProject;
        inherit
          (final.cardanoNodePackages)
          bech32
          cardano-cli
          cardano-node
          cardano-submit-api
          cardano-tracer
          db-analyser
          db-synthesizer
          db-truncater
          dmq-node
          locli
          snapshot-converter
          tx-generator
          ;
      };
      nixosModules = {
        cardano-node = {
          pkgs,
          lib,
          ...
        }: {
          imports = [./nix/nixos/cardano-node-service.nix];
          services.cardano-node.cardanoNodePackages = lib.mkDefault (mkCardanoNodePackages flake.project.${pkgs.stdenv.hostPlatform.system});
        };
        cardano-submit-api = {
          pkgs,
          lib,
          ...
        }: {
          imports = [./nix/nixos/cardano-submit-api-service.nix];
          services.cardano-submit-api.cardanoNodePackages = lib.mkDefault (mkCardanoNodePackages flake.project.${pkgs.stdenv.hostPlatform.system});
        };
        cardano-tracer = {
          pkgs,
          lib,
          ...
        }: {
          imports = [./nix/nixos/cardano-tracer-service.nix];
          services.cardano-tracer.cardanoNodePackages = lib.mkDefault (mkCardanoNodePackages flake.project.${pkgs.stdenv.hostPlatform.system});
        };
      };
    };
}
