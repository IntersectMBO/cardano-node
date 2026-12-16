{ pkgs
  # The workbench's curated dependency list (../default.nix).
  # This file names what it needs; the list says where that lives. No package
  # path is ever spelled out here, so the list stays the single place to look.
, workbenchDependencies
, profile
, nodeSpecs
, workload
}:

with pkgs.lib;

let

  # What this script needs at run time: every external command it calls, picked
  # by name from the workbench's curated list (nix/workbench/default.nix). This
  # module returns the script itself, so nothing is exported alongside it.
  runtimeDeps =
    { pkgs = { inherit (workbenchDependencies.runtime.pkgs)
                 bashInteractive coreutils iputils jq;
             };
    }
  ;
  # Helpers / shortcuts to use inside the script.
  bashInteractive = runtimeDeps.pkgs.bashInteractive.package;
  coreutils       = runtimeDeps.pkgs.coreutils.package;
  iputils         = runtimeDeps.pkgs.iputils.package;
  jq              = runtimeDeps.pkgs.jq.package;

# Assumptions:
# - Command `date` and node's log use the same timezone!
in
''
#!${bashInteractive}/bin/sh

######################################################################
# Set script globals #################################################
######################################################################

# Strict runtime
################

# e:        Immediately exit if any command has a non-zero exit status
# u:        Reference to non previously defined variables is an error
# pipefail: Any failed command in a pipeline is used as return code
set -euo pipefail

# Fetch all defined node names (Including "explorer" nodes)
###########################################################

node_specs_nodes=$(${jq}/bin/jq --raw-output \
  "keys | join (\" \")"                      \
  ../../node-specs.json                      \
)
node_specs_pools=$(${jq}/bin/jq              \
  'map(select(.kind == "pool")) | length'    \
  ../../node-specs.json                      \
)
${coreutils}/bin/echo "node-specs.json:"
${coreutils}/bin/echo "- Nodes: [''${node_specs_nodes[*]}]"
${coreutils}/bin/echo "- Pools: ''${node_specs_pools}"

# Look for locally deployed nodes and allocate latency
######################################################

nodes=()
started_time=$(${coreutils}/bin/date +%s)
for node in ''${node_specs_nodes[*]}
do
  if test -d "../../''${node}"
  then
    nodes+=("''${node}")
    # Save the starting time
    ${coreutils}/bin/echo "''${started_time}" > "../../workloads/latency/start_time_''${node}"
  fi
done
${coreutils}/bin/echo "Found deployed nodes:"
${coreutils}/bin/echo "- Nodes: [''${nodes[*]}]"

######################################################################
# Main ###############################################################
######################################################################

# The main function, called at the end of the file/script.
function latency() {

  msg "Started!"

  for node in ''${nodes[*]}
  do

    msg "Latency of \"''${node}\"'s Producers using 'ping'"
    local topology_path="../../''${node}/topology.json"
    # Merge non-P2P and P2P in the same {addr:"ADDR",port:0} format.
    local producers
    producers=$(${jq}/bin/jq '.Producers//[] + ((.localRoots[0].accessPoints//[]) | map({addr:.address,port:.port}))' "''${topology_path}")
    local keys
    keys=$(echo "''${producers}" | ${jq}/bin/jq --raw-output 'keys | join (" ")')
    for key in ''${keys[*]}
    do

      local host
      host=$(echo "''${producers}" | ${jq}/bin/jq --raw-output ".[''${key}].addr")
      local port
      port=$(echo "''${producers}" | ${jq}/bin/jq --raw-output ".[''${key}].port")

      # If the ping fails the whole script must fail!

      msg "Executing 'ping' to \"''${host}:''${port}\""
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O       "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O       "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O       "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O       "''${host}"

      msg "Executing 'ping' to \"''${host}:''${port}\" with size 16"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 16 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 16 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 16 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 16 "''${host}"

      msg "Executing 'ping' to \"''${host}:''${port}\" with size 65507"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 65507 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 65507 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 65507 "''${host}"
      ${coreutils}/bin/sleep 60
      ${iputils}/bin/ping -D -c 60 -i 1 -n -O -s 65507 "''${host}"

    done

  done
}

function msg {
  # Outputs to stdout, unbuffered if not the message may be lost!
  ${coreutils}/bin/stdbuf -o0 \
    ${bashInteractive}/bin/sh -c \
      "${coreutils}/bin/echo -e \"$(${coreutils}/bin/date --rfc-3339=seconds): $1\""
}
''
