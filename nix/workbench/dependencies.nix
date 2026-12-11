################################################################################
# The workbench's one curated dependency list.
################################################################################
#
# A list with every external package all of the workbench (runtime / services
# it generates / the profile data builders) need. Written out explicitly.
#
# Record top level layout:
# - runtime:  what a `wb` run and the services it generates invoke. The half
#             that SHIPS: it is where every `start.sh` this workbench emits
#             picks the commands it calls -- bar the shebang, which some still
#             take from `pkgs.stdenv.shell`.
# - - pkgs:     from this nixpkgs, whatever the node is built with.
# - - cardano:  from `haskellProject` (see below), and the one group
#               "./profile/profile.nix" overrides under `useCabalRun`.
# - build:    what BUILDS the profile data: `wb profile` and `wb topology`,
#             called inside the derivations in "./profile/profile.nix" and
#             "./service/nodes.nix". Never ships, and must not: a checkout that
#             only replays materialised profile data has neither package.
# Entries layout: All keyed by its nixpkgs attribute PATH.
# - package:  the derivation, for whoever puts it on PATH.
# - dir:      the directory it is called THROUGH, with no trailing "/"
#             ("./profile/profile.nix" empties it for the `cardano` group under
#             `useCabalRun`, and spells `exe` out rather than joining).
# - exe:      the whole invocation, for the groups where the package name IS
#             the command, so the caller concatenates nothing.
# - runNeeds: false on the three a `wb start` / `wb analyse` run never reaches.
#             Absent means true. Carried per entry so a reader can tell an
#             optional tool from a required one.
#
# Imported once, by "./default.nix": every other file is handed the result, so
# this is the only place in the workbench that names a package.

{ pkgs
  # The haskell.nix project `cardanoNodeProject`. The `cardano` and `build`
  # groups take their packages from it. Why not `cardanoNodePackages`: see
  # the `cardano` group below.
, haskellProject
}:

{ runtime =
    { pkgs =
        { bashInteractive = rec
            { package  = pkgs.bashInteractive;
              dir      = "${package}/bin";
            }
          ;
          coreutils = rec
            { package  = pkgs.coreutils;
              dir      = "${package}/bin";
            }
          ;
          diffutils = rec
            { package  = pkgs.diffutils; # analyse, wb
              dir      = "${package}/bin";
            }
          ;
          findutils = rec
            { package  = pkgs.findutils; # run.sh
              dir      = "${package}/bin";
            }
          ;
          gawk = rec
            { package  = pkgs.gawk; # wb analyse
              dir      = "${package}/bin";
            }
          ;
          git = rec
            { package  = pkgs.git; # manifest, gitrev
              dir      = "${package}/bin";
            }
          ;
          gnugrep = rec
            { package  = pkgs.gnugrep;
              dir      = "${package}/bin";
            }
          ;
          gnused = rec
            { package  = pkgs.gnused;
              dir      = "${package}/bin";
            }
          ;
          gnutar = rec
            { package  = pkgs.gnutar; # run pack/unpack
              dir      = "${package}/bin";
            }
          ;
          graphviz = rec
            { package  = pkgs.graphviz; # wb topology
              dir      = "${package}/bin";
              runNeeds = false;
            }
          ;
          iputils = rec
            { package  = pkgs.iputils; # latency workload
              dir      = "${package}/bin";
              runNeeds = false;
            }
          ;
          jq = rec
            { package  = pkgs.jq;
              dir      = "${package}/bin";
            }
          ;
          lsof = rec
            { package  = pkgs.lsof; # supervisor port probe
              dir      = "${package}/bin";
            }
          ;
          moreutils = rec
            { package  = pkgs.moreutils; # genesis, topology (sponge)
              dir      = "${package}/bin";
            }
          ;
          procps = rec
            { package  = pkgs.procps; # supervisor, nomad (pgrep/pkill)
              dir      = "${package}/bin";
            }
          ;
          pstree = rec
            { package  = pkgs.pstree; # supervisor
              dir      = "${package}/bin";
            }
          ;
          rsync = rec
            { package  = pkgs.rsync; # run.sh
              dir      = "${package}/bin";
            }
          ;
          "python3Packages.supervisor" = rec
            { package  = pkgs.python3Packages.supervisor;
              dir      = "${package}/bin";
            }
          ;
          util-linux = rec
            { package  = pkgs.util-linux; # acquire_lock
              dir      = "${package}/bin";
            }
          ;
          zstd = rec
            { package  = pkgs.zstd; # tar --zstd
              dir      = "${package}/bin";
            }
          ;
        }
      ;
      # Why `haskellProject` and not `cardanoNodePackages`: "flake.nix" patches
      # the git commit into the "cardano-node", "cardano-cli" and "tx-generator"
      # binaries (`collectExes`), so their store path changes on every commit,
      # and with it every "start.sh", profile and shell entry built here.
      # `haskellProject` is `cardanoNodeProject` (see "nix/pkgs.nix"), whose
      # `exes` are those same builds before the patching. This file is the only
      # place the workbench names a package, so the only place where someone
      # could start using the patched ones again.
      cardano =
        { cardano-node = rec
            { package  = haskellProject.exes.cardano-node;
              dir      = "${package}/bin";
              exe      = "${dir}/cardano-node";
            }
          ;
          cardano-cli = rec
            { # Under `hsPkgs.<pkg>`, cardano-node brings it from an external repo.
              package  = haskellProject.hsPkgs.cardano-cli.components.exes.cardano-cli;
              dir      = "${package}/bin";
              exe      = "${dir}/cardano-cli";
            }
          ;
          cardano-tracer = rec
            { package  = haskellProject.exes.cardano-tracer;
              dir      = "${package}/bin";
              exe      = "${dir}/cardano-tracer";
            }
          ;
          tx-generator = rec
            { package  = haskellProject.exes.tx-generator;
              dir      = "${package}/bin";
              exe      = "${dir}/tx-generator";
            }
          ;
          locli = rec
            { package  = haskellProject.exes.locli;   # wb analyse
              dir      = "${package}/bin";
              exe      = "${dir}/locli";
            }
          ;
          db-analyser = rec
            { # Under `hsPkgs.<pkg>`, cardano-node brings it from an external repo.
              package  = haskellProject.hsPkgs.ouroboros-consensus.components.exes.db-analyser;
              dir      = "${package}/bin";
              exe      = "${dir}/db-analyser";
              runNeeds = false;
            }
          ;
        }
      ;
    }
  ;
  # What BUILDS the profile data, as opposed to what runs it: `wb profile`
  # and `wb topology` invoke these inside the derivations in
  # ./profile/profile.nix and ./service/nodes.nix. Same no-git-rev reason as
  # `cardano` above. No emitted script reaches these.
  build =
    { cardano-profile = rec
        { package  = haskellProject.exes.cardano-profile;
          dir      = "${package}/bin";
          exe      = "${dir}/cardano-profile";
        }
      ;
      cardano-topology = rec
        { package  = haskellProject.exes.cardano-topology;
          dir      = "${package}/bin";
          exe      = "${dir}/cardano-topology";
        }
      ;
    }
  ;
}
