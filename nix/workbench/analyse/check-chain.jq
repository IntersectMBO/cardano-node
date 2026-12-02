# Sanity check of a workbench run's analysed chain (analysis/chain.json).
#
# Usage: jq -r -s --argjson minFull N --argjson maxForks M -f check-chain.jq chain.json
#
# Exits 5 (via halt_error), listing the failed criteria, unless:
#   - at least $minFull blocks pass the BFullnessGEq criterion of the run's
#     block filter (a minimum fraction of the maximum block body size).
#   - every block is adopted by all other nodes, except at most $maxForks
#     blocks lost in a slot battle (BPEFork).

def accepted($tag):
  [ .beAcceptance[] | select(.[0].contents.tag == $tag) | .[1] ] | first;

def criterion($tag):
  [ .beAcceptance[] | select(.[0].contents.tag == $tag) | .[0].contents.contents ] | first;

( map(.beForge.bfForger) + map(.beObservations[].boObserver) | unique ) as $hosts
| map(select(accepted("BFullnessGEq")))                                  as $full
| (map(criterion("BFullnessGEq")) | map(select(. != null)) | first
   | if . == null then "passing BFullnessGEq" else "at least \(. * 100)% full" end) as $fullDesc
| map(select($hosts - [.beForge.bfForger] - [.beObservations[] | select(.boAdopted != null) | .boObserver] != [])
     | {no: .beBlockNo, fork: any(.beErrors[]; .eDesc.tag == "BPEFork")}) as $unadopted
| ($unadopted | map(select(.fork | not) | .no))                          as $unadoptedLinear
| ($unadopted | map(select(.fork)) | length)                             as $nUnadoptedFork
| [ if length == 0 then "no blocks in chain.json" else empty end
  , if all(.[]; accepted("BFullnessGEq") == null) then "no BFullnessGEq criterion in chain.json" else empty end
  , if ($full | length) < $minFull then "\($full | length) block(s) \($fullDesc), expected at least \($minFull)" else empty end
  , if $unadoptedLinear != [] then "block(s) \($unadoptedLinear | join(", ")) not adopted by all nodes" else empty end
  , if $nUnadoptedFork > $maxForks then "\($nUnadoptedFork) forked block(s) not adopted by all nodes, at most \($maxForks) allowed" else empty end
  ] as $failures
| "chain check: \(length) blocks, \($full | length) \($fullDesc), \($unadopted | length) not adopted by all (\($nUnadoptedFork) forked)"
| if $failures == [] then . + ": OK"
  else . + ": FAILED\n" + ($failures | map("  - " + .) | join("\n")) + "\n" | halt_error(5)
  end
