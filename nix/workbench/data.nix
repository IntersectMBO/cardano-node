## The workbench's data for one cluster: everything it materialises before a
## run exists.
##
## A run is pinned by six things -- which profile, in which era, on which
## backend, built with or without profiling, with which profiling options, and
## whether the executables come from cabal or from the store. Given those, the
## workbench produces two directories:
##
##   profileDataDir   the profile: its JSON, the node specs, the topology, and
##                    the service definitions built from them
##   backendDataDir   the backend's own view of that profile -- the supervisor
##                    configuration, or the Nomad job description
##
## Both are plain derivations, so naming them costs an evaluation and nothing
## more; realising them is a separate step, and only needed by whoever wants to
## look inside.
##
## ./shell.nix is one consumer: it wraps these in a development shell and
## exports the two paths as $WB_SHELL_PROFILE_DATA and $WB_BACKEND_DATA (see
## ./backend/runner.nix). Anything that wants the data rather than a shell to
## work in imports this file directly:
##
##   nix-instantiate --eval --strict ./nix/workbench/data.nix \
##     --argstr profileName ci-test-bage --argstr eraName shelley \
##     --argstr backendName supervisor \
##     --arg useCabalRun true --arg profiledBuild false \
##     --argstr profilingType "" \
##     -A profileDataDir
##
## Every step towards the two directories is exported as well, so a consumer
## that needs one of them does not have to rebuild the chain leading to it:
## `profiling` is the parsed form of `profilingType`, `project` the haskell.nix
## project it selects, `workbench` the workbench built on that project,
## `profile` and `backend` what the two directories are materialised from, and
## `profileBundle` the two of them joined for an era. `runner` is the one thing
## here that is not a step towards them: it is a run described over the data,
## which is what ./shell.nix drives `start-cluster` from.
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
  ## These describe a run rather than a cluster: the runner spells them into
  ## the `start-cluster` command lines and nowhere else, so the two directories
  ## are the same whatever they are.
, batchName          ? pkgs.customConfig.localCluster.batchName
, workbenchStartArgs ? pkgs.customConfig.localCluster.workbenchStartArgs
, cardano-node-rev   ? null
  ## Assembled from the six parameters above, exactly as ./shell.nix assembles
  ## them, so that importing this file with nothing but those six yields the
  ## same `pkgs` -- and therefore the same data -- the shell would.
, customConfig ? {
    inherit profiledBuild profilingType;
    localCluster = { inherit profileName eraName backendName useCabalRun; };
  }
, pkgs ? import ../../nix customConfig
, lib  ? pkgs.lib
}:

let

  inherit (pkgs) cardanoNodeProject;

  # An attrset containing the parsed profiling options.
  profiling =
    let
      # Split nix-shell "profilingType" argument in "PROFILING_MODE+MODIFIERS".
      profilingTypeParts = lib.strings.splitString "+" profilingType;
      # Get and check the first part of the "profilingType" nix-shell argument.
      profilingTypeParam =
        let
          # The available profiling modes and if a profiled runtime is required.
          options =
            {
              # Time and allocation profiling.
              ################################
              ################################

              ### `-p`: produces a standard time profile report.
              "time" = true;
              ### `-P`: produces a more detailed report containing the actual
              ### time and allocation data as well (not used much.).
              "time-detail" = true;

              # RTS options for heap profiling
              ################################
              ################################

              # There are several different kinds of heap profile that can be
              # generated. All the different profile types yield a graph of live
              # heap against time, but they differ in how the live heap is
              # broken down into bands. The following RTS options select which
              # break-down to use:

              ### `-hb` (Requires -prof):
              ### Breaks down the graph by biography.
              "space-bio" = true;
              ### `-hd` (Requires -prof):
              ### Breaks down the graph by closure description. For actual data,
              ### the description is just the constructor name, for other
              ### closures it is a compiler-generated string identifying the
              ### closure.
              "space-closure" = true;
              ### `-hc` (Requires -prof):
              ### Breaks down the graph by the cost-centre stack which produced
              ### the data.
              "space-cost" = true;
              ### `-hT` (This does not require the profiling runtime):
              ### Breaks down the graph by heap closure type.
              "space-heap" = false;
              ### `-hi` (This does not require the profiling runtime):
              ### Break down the graph by the address of the info table of a
              ### closure. For this to produce useful output the program must
              ### have been compiled with -finfo-table-map but it does not
              ### require the profiling runtime.
              "space-info" = false;
              ### `-hm` (Requires -prof).
              ### Break down the live heap by the module containing the code
              ### which produced the data.
              "space-module" = true;
              ### `-hr` (Requires -prof):
              ### Break down the graph by retainer set.
              "space-retainer" = true;
              ### `-hy` (Requires -prof):
              ### Breaks down the graph by type. For closures which have
              ### function type or unknown/polymorphic type, the string will
              ### represent an approximation to the actual type.
              "space-type" = true;
            }
          ;
          requestedPrefix =
            if (builtins.length profilingTypeParts > 0)
            then builtins.elemAt profilingTypeParts 0
            else "none" # For easier handling keep the default as "none".
          ;
        in
          if requestedPrefix == null || requestedPrefix == "" || requestedPrefix == "none"
          then "none" # For easier handling keep the default as "none".
          else
            # Check if the profiling option exists.
            if  !(__hasAttr requestedPrefix options)
            then throw "FATAL:  WB_PROFILING must be one of: none, ${toString (pkgs.lib.strings.intersperse "," (__attrNames options))}"
            else
              # Check is the profiling options needs a profiled runtime.
              let needsProfiledBuild = options."${requestedPrefix}";
              in if needsProfiledBuild && !profiledBuild
                 then throw "FATAL: profiling type \"${requestedPrefix}\" needs a profiled runtime"
                 else requestedPrefix
      ;
      # Get and check the modifiers of the "profilingType" nix-shell argument.
      profilingTypeModifiers =
        let
          # The available modifiers.
          options = [ "eventlog" "info-table" ];
          requestedModifiers =
            if (builtins.length profilingTypeParts >= 2)
            then builtins.tail profilingTypeParts
            else [] # For easier handling keep the default as an empty list.
          ;
        in
          if builtins.all (m: builtins.elem m options) requestedModifiers
          then requestedModifiers
          else throw "FATAL: The WB_PROFILING modifiers (PROFILING_MODE+MODIFIER) must be of: none, ${toString (pkgs.lib.strings.intersperse "," options)}"
      ;
    in
      { inherit profiledBuild profilingType;
        inherit profilingTypeParam;
        eventlog =  builtins.elem "eventlog" profilingTypeModifiers;
        infoTable = builtins.elem "info-table" profilingTypeModifiers;
      }
  ;

  # Based on the profiling mode requested get the needed haskell.nix project.
  project =
    let
      module = {pkgs, lib, ...}:
        if profiling.infoTable
        then
          { modules = [
              { # For all reinstalled packages.
                # Same as `cabal.project`:
                ### package *
                ###   ghc-options: -finfo-table-map -fdistinct-constructor-tables
                ghcOptions = [ "-finfo-table-map" "-fdistinct-constructor-tables" ];
              }
            ];
          }
        else {}
      ;
    in
      # Even when using `useCabalRun` we want to enter a shell were all the
      # dependencies are built with the requested profiling/info-table
      # combination. If not Cabal will re-build all dependencies with profiling
      # or only add "info-table" to the executable/target.
      # Note: `base` won't include "info-table" unless you build GHC with it.
      if profiledBuild
      then cardanoNodeProject.profiled.appendModule( module )
      else cardanoNodeProject.appendModule( module )
  ;

  ## The workbench, parametrised by the project the profiling options selected.
  workbench = import ./default.nix { inherit pkgs; haskellProject = project; };

  ## The profile, the backend, and what the two of them materialise.
  data = workbench.data
    { inherit profiling;
      inherit profileName eraName backendName;
      inherit useCabalRun stateDir basePort;
    };

  ## A run over that data. Handed the data rather than the parameters, so the
  ## profile and the backend are built once however many of these are asked for.
  runner = workbench.runner
    { inherit profiling;
      inherit profileName eraName backendName;
      inherit useCabalRun stateDir basePort;
      inherit batchName workbenchStartArgs cardano-node-rev;
      inherit data;
    };

in
{
  ## How the data was reached, for a consumer that needs a step rather than
  ## the end of it.
  inherit profiling project workbench runner;
  inherit (data) profile backend profileBundle;

  ## The data.
  inherit (data) profileDataDir backendDataDir;
}
