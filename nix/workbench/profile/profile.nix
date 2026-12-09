## A profile: the three `wb` commands that derive it from its name, and the
## four files they write. Nothing here knows about backends, eras or
## services -- joining this with a backend for an era is ../data.nix.
{ pkgs
## The workbench derivation, and the curated dependency list (../default.nix).
, workbench
, dependencies
, profileName
}:

let

  # All top-level profile files in one derivation.
  ##############################################################################

  inherit
    (let
      profileDerivedFiles =
        pkgs.runCommand "workbench-profile-files-${profileName}"
          { # A workbench with only the dependencies needed for these commands.
            # No `with`: every reference has to be spelled out.
            nativeBuildInputs = [
              workbench
              dependencies.runtime.pkgs.moreutils.package # sponge
              dependencies.runtime.pkgs.jq.package
              dependencies.runtime.pkgs.graphviz.package
              dependencies.build.cardano-profile.package
              dependencies.build.cardano-topology.package
            ];
          }
          ''
            echo $PATH
            ls
            mkdir "$out"
            wb profile json "${profileName}" > "$out"/profile.json
            wb topology make "$out"/profile.json "$out"
            wb profile node-specs  \
              "$out"/profile.json  \
              "$out/topology.json" \
          > "$out"/node-specs.json
          ''
      ;
     in
      { profileJsonPath   = "${profileDerivedFiles}/profile.json";
        topologyJsonPath  = "${profileDerivedFiles}/topology.json";
        topologyDotPath   = "${profileDerivedFiles}/topology.dot";
        nodeSpecsJsonPath = "${profileDerivedFiles}/node-specs.json";
      }
    )
    profileJsonPath
    topologyJsonPath
    topologyDotPath
    nodeSpecsJsonPath
  ;

in {
  name = profileName;
  inherit profileJsonPath topologyJsonPath topologyDotPath nodeSpecsJsonPath;
}
