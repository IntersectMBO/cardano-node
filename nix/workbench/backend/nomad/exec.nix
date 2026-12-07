{ pkgs
  # The workbench's curated dependency list (../../default.nix).
  # This file names nothing from it; it hands the whole list to ../nomad.nix
  # below, which is where every package the Nomad job names comes from.
, workbenchDependencies
, stateDir
, basePort # ignored, just passed to the runner (unlike `supervisor.nix`).
## `useCabalRun` overridden parameter (unlike `supervisor.nix`).
, profiling # Nomad cloud limits do not apply here to Nomad exec / local.
, ...
}:
let

  # The exec task driver can run in a local environment were it starts a Nomad
  # Server and Nomad Agents instances and used webfs to distribute the genesis
  # folder.
  name = "nomadexec";

  # Unlike the supervisor backend `useCabalRun` is always false here.
  useCabalRun = false;

  extraShellPkgs =
    [
      # SRE's patched Nomad 1.6.3 that enables `nix_installables` as artifacts.
      (
        # Only x86_64-linux is supported.
        if builtins.currentSystem != "x86_64-linux"
        then builtins.abort "Nomad backends only available for x86_64-linux"
        else (import ./patch.nix {})
      )
      # The HTTP server to upload/download the genesis tar file in a local env.
      pkgs.webfs
    ]
  ;

  # Nomad-generic "container-specs.json"
  # Build a Nomad Job specification for this Nomad "sub-backend".
  materialise-profile =
    let params = {
      inherit pkgs;
      inherit workbenchDependencies;
      inherit stateDir;
      subBackendName = "exec";
    };
    in (import ../nomad.nix params).materialise-profile
  ;

  service-modules = {
    node = { config, ... }:
      let selfCfg = config.services.cardano-node;
          i       = toString selfCfg.nodeId;
      in {
          services.cardano-node.stateDir = stateDir + "/node-${i}";
        }
    ;
  };

in
{
  inherit name;

  inherit extraShellPkgs;
  inherit materialise-profile;
  inherit service-modules;
  inherit stateDir;

  # Returns something only to be compatible with what `runner.nix` expects.
  inherit basePort;

  # Ignores the parameters and always returns `false` and `"none"`.
  inherit useCabalRun profiling;
}
