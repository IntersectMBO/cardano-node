{ pkgs
  # The workbench's curated dependency list (../default.nix).
  # Every installable below is named out of it, except `openssh_hacks`,
  # which comes from another flake. The whole list goes on to ./nomad-job.nix
  # for its `ssh` service.
, workbenchDependencies
, stateDir
, subBackendName
, ...
}:
let

  inherit (pkgs) lib;

  # Backend-specific Nix bits:
  materialise-backend = { profileBundle }:
    # Intermediate / workbench-adhoc container specifications
    let containerSpecs = rec {
      ##########################################################################
      # Where to deploy inside the Task, needed to send commands (`nomad exec`).
      diretories = rec {
        work = "/local";
        state = stateDir;
        run = lib.strings.concatStringsSep "/" [ work state ];
      };
      # How to configure supervisor and how to access it from the deployer.
      supervisord = {
        url = "unix:///tmp/supervisor.sock";
        conf = lib.strings.concatStringsSep "/"
          [ diretories.run "supervisor" "supervisord.conf"]
        ;
      };
      # Binaries. Flake references to the local nix store or remote repos.
      containerPkgs = installables;
      # The Nomad Job description for the requested sub-backend.
      nomadJob = nomad-job {inherit profileBundle installables;};
      ##########################################################################
    };
    in pkgs.runCommand "workbench-backend-data-${profileBundle.profile.value.name}-nomad"
      ({
        containerSpecsJSON = lib.generators.toJSON {} containerSpecs;
        passAsFile = ["containerSpecsJSON"];
      })
      ''
      mkdir $out
      cp $containerSpecsJSONPath $out/container-specs.json
      ''
    ;

  # The installables are all the Nix packages that are needed inside the Nomad
  # Task. These dependencies are defined inside the Nomad Job as strings that
  # can either be a path to the local nix store or a flake reference to fetch
  # from a repo.
  # In the case of cloud deployment the installables must always reference a
  # commit accessible from every Nomad client machine, for local / "exec" the
  # "nix-store-path" property is used for simplicity.
  # The workbench will by default insert in the Nomad Job description the local
  # path of this packages while keeping the extra details as a `jq` friendly
  # reference that are used to change it later appending the desired commit
  # (interchanging commits it's still an untested feature).
  # For "nomadcloud" runs workbench's `$WB_GITREV` is used as commit:
  # installable="${flakeReference}/${commit}#${flakeOutput}"
  installables =
    let
      # One installable, from one entry of the dependency list.
      installable = entry:
        { nix-store-path = entry.package;
          inherit (entry) flake-reference flake-output;
        }
      ;
      inherit (workbenchDependencies) runtime;
    in
    {
      ############################################################################
      # The "default" / basic environment where the node will run. ###############
      # This pkgs rarely change and are almost always cached.      ###############
      ############################################################################
      coreutils       = installable runtime.pkgs.coreutils;
      bashInteractive = installable runtime.pkgs.bashInteractive;
      findutils       = installable runtime.pkgs.findutils;
      iputils         = installable runtime.pkgs.iputils;
      gnutar          = installable runtime.pkgs.gnutar;
      zstd            = installable runtime.pkgs.zstd;
      wget            = installable runtime.pkgs.wget;
      cacert          = installable runtime.pkgs.cacert;
      supervisor      = installable runtime.pkgs."python3Packages.supervisor";
      gnugrep         = installable runtime.pkgs.gnugrep;
      jq              = installable runtime.pkgs.jq;
    }
    //
    ############################################################################
    # Optional container enabled OpenSSH to properly fetch ~1TB cloud logs. ####
    ############################################################################
    lib.attrsets.optionalAttrs (subBackendName == "cloud") {
      # The one installable that is not in the list: it comes from another
      # flake, at a commit pinned here.
      openssh_hacks = rec {
        commit = "74ab7169b3f374e45a1186527da3a225f471bf25"; # OpenSSH version 10.0p2 (Branch "10.0p2");
        # Not used locally. Needed to create the SSH "start.sh" script.
        nix-store-path  = (__getFlake "github:fmaste/openssh-portable-hacks/${commit}").packages.x86_64-linux.openssh_hacks;
        flake-reference = "github:fmaste/openssh-portable-hacks";
        flake-output = "packages.x86_64-linux.openssh_hacks";
        installable = "${flake-reference}/${commit}#${flake-output}";
      };
      rsync = installable runtime.pkgs.rsync; # Not used locally.
    }
    //
    ############################################################################
    # The cardano executables (node / cli / tracer / generator). ###############
    ############################################################################
    {
      # Provided that all the "start.sh" scripts are taking it into account,
      # this packages could be configured to come from a different commit than
      # the one used to enter the shell.
      # The store path is only used if not "cloud". The flake output is where
      # to fetch the binary from during "cloud" runs.
      cardano-node   = installable runtime.cardano.cardano-node;
      cardano-cli    = installable runtime.cardano.cardano-cli;
      cardano-tracer = installable runtime.cardano.cardano-tracer;
      tx-generator   = installable runtime.cardano.tx-generator;
    }
  ;

  # The "exec" or "cloud" Nomad Job description.
  nomad-job = {profileBundle, installables}:
    # TODO: Repeated code, add the generator's node name to profile.json
    let generatorTaskName = if builtins.hasAttr "explorer" profileBundle.node-specs.value
      then "explorer"
      else "node-0"
      ;
    in
      { inherit generatorTaskName; }
      //
      lib.attrsets.optionalAttrs (subBackendName == "exec") {
        exec = {
          # TODO: oneTracerPerGroup
          oneTracerPerCluster = import ./nomad-job.nix
            { inherit pkgs workbenchDependencies stateDir;
              inherit profileBundle;
              inherit generatorTaskName;
              inherit installables;
              oneTracerPerNode = false;
              withSsh = false;
            };
          oneTracerPerNode = import ./nomad-job.nix
            { inherit pkgs workbenchDependencies stateDir;
              inherit profileBundle;
              inherit generatorTaskName;
              inherit installables;
              oneTracerPerNode = true;
              withSsh = false;
            };
        };
      }
      //
      lib.attrsets.optionalAttrs (subBackendName == "cloud") {
        cloud = {
          # Always "oneTracerPerNode"
          # TODO: oneTracerPerCluster and oneTracerPerGroup
          nomadExec = import ./nomad-job.nix
            { inherit pkgs workbenchDependencies stateDir;
              inherit profileBundle;
              inherit generatorTaskName;
              inherit installables;
              oneTracerPerNode = true;
              withSsh = false;
            };
          ssh = import ./nomad-job.nix
            { inherit pkgs workbenchDependencies stateDir;
              inherit profileBundle;
              inherit generatorTaskName;
              inherit installables;
              oneTracerPerNode = true;
              withSsh = true;
            };
          # AWS S3 bucket that will be used to deploy the genesis files.
          s3 = rec {
            bucket = "cardano-perf-deploy";
            region = "eu-central-1";
            host   = "s3.${region}.amazonaws.com";
            uri    = "https://${bucket}.${host}";
          };
        };
      }
    ;

in { inherit materialise-backend; }
