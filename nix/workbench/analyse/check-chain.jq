# Sanity check of a workbench run's analysed chain (analysis/chain.json).
#
# Usage: jq -r -s --argjson minFull N -f check-chain.jq chain.json
#
# Exits 5 (via halt_error), listing the failed criteria, unless:
#   - at least $minFull blocks pass all fullness criteria (BFullnessGEq, and
#     BFullnessLEq where present) of the run's block filter: fractions of the
#     maximum block body size, so a range excludes setup blocks (e.g. fund
#     splitting) from a workload's block size.
#   - every block without a fork (BPEFork: another block at its height or
#     slot) is adopted by all other nodes. Forked blocks are not checked:
#     slot battles occur in healthy runs, in any number.

def accepted($tag):
  [ .beAcceptance[] | select(.[0].contents.tag == $tag) | .[1] ] | first;

def criterion($tag):
  [ .beAcceptance[] | select(.[0].contents.tag == $tag) | .[0].contents.contents ] | first;

def fullnessPassed:
  [ .beAcceptance[] | select(.[0].contents.tag | startswith("BFullness")) | .[1] ]
  | length > 0 and all;

def pct: . * 100 | tostring + "%";

( map(.beForge.bfForger) + map(.beObservations[].boObserver) | unique ) as $hosts
| map(select(fullnessPassed))                                            as $full
| (map(criterion("BFullnessGEq")) | map(select(. != null)) | first)      as $geq
| (map(criterion("BFullnessLEq")) | map(select(. != null)) | first)      as $leq
| (if $geq == null then "passing the fullness criteria"
   elif $leq == null then "at least \($geq | pct) full"
   else "between \($geq | pct) and \($leq | pct) full" end)              as $fullDesc
| map(select($hosts - [.beForge.bfForger] - [.beObservations[] | select(.boAdopted != null) | .boObserver] != [])
     | {no: .beBlockNo, fork: any(.beErrors[]; .eDesc.tag == "BPEFork")}) as $unadopted
| ($unadopted | map(select(.fork | not) | .no))                          as $unadoptedLinear
| ($unadopted | map(select(.fork)) | length)                             as $nUnadoptedFork
| [ if length == 0 then "no blocks in chain.json" else empty end
  , if all(.[]; accepted("BFullnessGEq") == null) then "no BFullnessGEq criterion in chain.json" else empty end
  , if ($full | length) < $minFull then "\($full | length) block(s) \($fullDesc), expected at least \($minFull)" else empty end
  , if $unadoptedLinear != [] then "block(s) \($unadoptedLinear | join(", ")) not adopted by all nodes" else empty end
  ] as $failures
| "chain check: \(length) blocks, \($full | length) \($fullDesc), \($unadopted | length) not adopted by all (\($nUnadoptedFork) of them forked, not checked)"
| if $failures == [] then . + ": OK"
  else . + ": FAILED\n" + ($failures | map("  - " + .) | join("\n")) + "\n" | halt_error(5)
  end
