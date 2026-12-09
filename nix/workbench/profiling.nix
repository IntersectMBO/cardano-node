## How the workbench is built: the profiling options a caller asked for, and
## the haskell.nix project those options select.
##
## Two parameters decide both. `profiledBuild` is whether the Haskell code is
## compiled with `--enable-profiling`. `profilingType` is the RTS profiling
## mode and its modifiers, written "PROFILING_MODE+MODIFIERS", for example
## "space-info+eventlog+info-table". This file parses the second, checks the
## two agree (a mode that needs a profiled runtime is refused without one),
## and returns:
##
##   profiling   the parsed options, which the workbench carries all the way
##               down to the backend and the generated scripts
##   project     `cardanoNodeProject` with those options applied: the profiled
##               variant when `profiledBuild`, plus the info-table ghc-options
##               when the "info-table" modifier was asked for
##
## Nothing here knows about profiles, backends or runs. ./export.nix calls
## it for both values and builds the workbench on `project`.
{ pkgs
, lib ? pkgs.lib
  ## Compile with `--enable-profiling` or not.
, profiledBuild
  ## "PROFILING_MODE+MODIFIERS", for example "space-info+eventlog+info-table".
, profilingType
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

in

{ inherit profiling project; }
