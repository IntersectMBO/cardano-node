## The workbench's data for one cluster: everything it materialises before a
## run exists.
##
## A run is pinned by six things: which profile, in which era, on which
## backend, built with or without profiling, with which profiling options,
## and whether the executables come from cabal or from the store. Given
## those, the workbench produces two directories:
##
##   profileDataDir   the profile: its JSON, the node specs, the topology, and
##                    the service definitions built from them
##   backendDataDir   the backend's own view of that profile: the supervisor
##                    configuration, or the Nomad job description
##
## Both are plain derivations, so naming them costs an evaluation and nothing
## more; realising them is a separate step, and only needed by whoever wants
## to look inside.
##
## This file stops at the data. A run over it is a separate thing, built by
## `workbench.runner` and ./backend/runner.nix, and a caller that wants one
## asks for it there: ../../shell.nix does, and never comes through here.
##
## Anything that wants the data rather than a shell to work in imports this
## file directly:
##
##   nix-instantiate --eval --strict ./nix/workbench/export.nix \
##     --argstr profileName ci-test-bage --argstr eraName shelley \
##     --argstr backendName supervisor \
##     --arg useCabalRun true --arg profiledBuild false \
##     --argstr profilingType "" \
##     -A profileDataDir
##
## The two directories are all this file exports. The chain that reaches them
## is ./profiling.nix, for the profiling options and the haskell.nix project
## they select, ./default.nix for the workbench built on it, and ./data.nix
## for the two directories themselves.
{ ## Compile with `--enable-profiling` or not.
  profiledBuild
  ## "PROFILING_MODE+MODIFIERS", for example "space-info+eventlog+info-table".
, profilingType
  ## Which cluster, in which era, on which backend.
, profileName
, eraName
, backendName
  ## Cabal builds on demand, or run the Nix-store binary.
, useCabalRun
  ## Where the cluster lives and what ports it claims. Both reach the data:
  ## `basePort` through the per-node topology projections in the profile, and
  ## `stateDir` through the backend's own description of where the Task runs.
  ## Change either and the two directories change with it.
, stateDir           ? pkgs.customConfig.localCluster.stateDir
, basePort           ? pkgs.customConfig.localCluster.basePort
  ## Assembled from the six parameters above, exactly as ../../shell.nix
  ## assembles them, so that importing this file with nothing but those six
  ## yields the same `pkgs`, and therefore the same data, the shell would.
, customConfig ? {
    inherit profiledBuild profilingType;
    localCluster = { inherit profileName eraName backendName useCabalRun; };
  }
, pkgs ? import ../../nix customConfig
, lib  ? pkgs.lib
}:

let

  ## The profiling options the two flags above ask for, and the haskell.nix
  ## project they select.
  inherit
    (import ./profiling.nix { inherit pkgs lib profiledBuild profilingType; })
    profiling project
  ;

  ## The workbench, parametrised by the project the profiling options selected.
  workbench = import ./default.nix { inherit pkgs; haskellProject = project; };

  ## The profile and the backend this cluster is, and what the two of them
  ## materialise.
  data = workbench.data
    { profile = workbench.profile profileName;
      backend = workbench.backend
                  { inherit backendName stateDir basePort useCabalRun profiling; };
      inherit eraName;
    };

in

{ inherit (data) profileDataDir backendDataDir; }
