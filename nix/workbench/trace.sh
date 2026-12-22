# shellcheck shell=bash

usage_trace() {
    usage "trace" "Trace namespaces of the shell's build" <<EOF
    $(helpcmd "check-namespaces [--profile-data DIR] [--report FILE] [CONFIG]")
     $(blk cns)                     Check the namespaces $(blue locli) interprets against the
                                 shell's $(blue cardano-node), using its trace documentation
                                 for node-0's config:
                                   - each must exist in the build             (fail)
                                     except those of builds before 11.3
                                     (locli list-legacy-namespaces)           (info)
                                   - each must reach stdout in machine format (fail)
                                   - a limiter on one of them                 (warn)
                                 Config: node-0's in the shell profile (default), in
                                 --profile-data DIR (DIR/node-services.json), or the
                                 given CONFIG file.
                                 tx-generator namespaces are not checked.
                                 Prints one line on a pass, the report otherwise.
                                 --report FILE:  always write the report to FILE
                                 Exit status: 0 pass or warn, 1 fail, 2 could not run.
EOF
}

trace() {
local op=${1:-check-namespaces}; test $# -gt 0 && shift

case "$op" in

check-namespaces | cns )
    ## Exit status 0 / 1 is the verdict; anything else that stops the check
    ## (fatal, a failing command under errexit) becomes 2.  The subshell is
    ## not in a conditional context, so errexit applies inside it.
    local tmp st report=''
    tmp=$(mktemp -d)
    # shellcheck disable=SC2064
    trap "rm -rf '$tmp'; trap - RETURN" RETURN
    local -a args=("$@")
    while test $# -gt 0
    do case "$1" in --report ) report=${2:-}; shift;; esac; shift; done

    set +e
    ( set -e; trace_check_namespaces "$tmp" "${args[@]}" ) 2> "$tmp"/stderr
    st=$?
    set -e
    cat "$tmp"/stderr >&2
    if test "$st" != 0 && test "$(cat "$tmp"/verdict 2>/dev/null)" != FAIL
    then st=2
         msg "trace check-namespaces: could not run"
         if test -n "$report"
         then { echo "trace check-namespaces"
                echo "  verdict:  NOT RUN (exit status 2)"
                echo
                sed 's/\x1b\[[0-9;]*m//g' "$tmp"/stderr
              } > "$report" || true
         fi
    fi
    return "$st"
    ;;

* ) usage_trace;; esac
}

## trace_check_namespaces TMPDIR ARGS..: runs in a subshell under errexit;
## writes TMPDIR/verdict before it returns 1 for a fail.  The node config is
## opaque here: it goes to the node as is, only the node's output is read.
trace_check_namespaces() {
    local tmp=$1; shift
    local profile_data='' report=''
    while test $# -gt 0
    do case "$1" in
           --profile-data ) profile_data=${2:?--profile-data needs a DIR}; shift;;
           --report )       report=${2:?--report needs a FILE};             shift;;
           --* )            fatal "trace check-namespaces: unknown flag: $1";;
           * )              break;; esac; shift; done
    test $# -le 1 ||
        fatal "trace check-namespaces: at most one CONFIG"
    test -z "$profile_data" || test $# -eq 0 ||
        fatal "trace check-namespaces: --profile-data and CONFIG exclude each other"

    ## node-0's config: every profile has a node-0, and it is a benchmarking
    ## node, like every node-* whose logs locli reads.
    local cfg cfg_label
    if test $# -gt 0
    then cfg=$1; cfg_label=$1
         test -f "$cfg" || fatal "trace check-namespaces: no such config: $cfg"
    else local data=${profile_data:-${WB_SHELL_PROFILE_DATA:-}}
         test -n "$data" ||
             fatal "trace check-namespaces: WB_SHELL_PROFILE_DATA not set (not in a workbench shell?); pass --profile-data or CONFIG"
         local svcs="$data"/node-services.json
         test -f "$svcs" || fatal "trace check-namespaces: no $svcs"
         cfg="$tmp"/hermod-tracing.json; cfg_label="node-0 of $svcs"
         jq -e '.["node-0"]["hermod-tracing"]' "$svcs" > "$cfg" ||
             fatal "trace check-namespaces: no node-0 tracing config in $svcs"
    fi

    ## The shell's binaries: Nix store, or `cabal run` functions (lib-cabal.sh);
    ## an empty WB_NODE_EXECPREFIX keeps the latter from writing
    ## kernel-resource-summary.json into the current directory.
    local node_version
    node_version=$(WB_NODE_EXECPREFIX='' cardano-node --version | head -n1) ||
        fatal "trace check-namespaces: cardano-node --version failed"
    locli list-interpreted-namespaces > "$tmp"/locli.txt ||
        fatal "trace check-namespaces: locli list-interpreted-namespaces failed"
    locli list-legacy-namespaces | sort -u > "$tmp"/legacy.txt ||
        fatal "trace check-namespaces: locli list-legacy-namespaces failed"
    ## tx-generator namespaces: not documented by the node, no automated consumer.
    grep -v '^Benchmark\.' "$tmp"/locli.txt | sort -u > "$tmp"/locli.node.txt || true

    ## The build's namespaces, and per message namespace its visibility, the
    ## deciding severity, a stdout machine format backend and its limiter (TSV).
    WB_NODE_EXECPREFIX='' cardano-node trace-documentation \
        --config                "$cfg"              \
        --output-file           "$tmp"/doc.md        \
        --output-namespace-list "$tmp"/ns.txt        \
        > "$tmp"/doc.log 2>&1 ||
        { cat "$tmp"/doc.log >&2
          fatal "trace check-namespaces: trace-documentation failed for $cfg_label"; }
    sort -u "$tmp"/ns.txt > "$tmp"/build.txt
    awk '
      function flush() { if (ns != "") print ns "\t" vis "\t" sev "\t" so "\t" lim }
      /^## Trace Messages/ { msgs = 1; next }
      /^## /               { if (msgs) { flush(); ns = "" }; msgs = 0 }
      !msgs                { next }
      /^### /              { flush(); ns = substr($0, 5); vis = sev = lim = "-"; so = "no"; next }
      /`Stdout MachineFormat`/ { so = "yes" }
      /^Filtered /         { vis = $2; gsub("`", "", vis); n = split($0, a, "`"); sev = a[n - 1] }
      /^Limiter `/         { split($0, a, "`"); lim = a[4] }
      END                  { if (msgs) flush() }
    ' "$tmp"/doc.md | sort -u > "$tmp"/doc.tsv

    ## Findings: STATUS CHECK NAMESPACE DETAIL (TSV): fail, warn, info.
    { comm -23 "$tmp"/locli.node.txt "$tmp"/build.txt |
          awk 'FNR == NR { legacy[$1] = 1; next }
               ($1 in legacy) { print "info\tin-build\t" $0 "\tinterpreted by locli for builds before 11.3, not a namespace of this build"; next }
               { print "fail\tin-build\t" $0 "\tinterpreted by locli, not a namespace of this build" }' "$tmp"/legacy.txt -
      awk -F'\t' '
        FNR == NR { want[$1] = 1; next }
        ($1 in want) {
          if ($2 == "-")
            print "fail\tto-stdout\t" $1 "\tno filter line in the trace documentation"
          else if ($2 != "Visible")
            print "fail\tto-stdout\t" $1 "\tfiltered " $2 " by severity " $3
          else if ($4 != "yes")
            print "fail\tto-stdout\t" $1 "\tno Stdout MachineFormat backend"
          if ($5 != "-")
            print "warn\tlimiter\t" $1 "\tlimited to " $5 " per second"
        }' "$tmp"/locli.node.txt "$tmp"/doc.tsv
    } | awk -F'\t' '{ print ($1 == "fail" ? 1 : $1 == "warn" ? 2 : 3) "\t" $0 }' |
        sort -t$'\t' -k1,1n -k4,4 | cut -f2- > "$tmp"/findings.tsv

    ## Report: header, then the findings.
    local nfail nwarn ninfo verdict
    nfail=$(grep -c '^fail' "$tmp"/findings.tsv || true)
    nwarn=$(grep -c '^warn' "$tmp"/findings.tsv || true)
    ninfo=$(grep -c '^info' "$tmp"/findings.tsv || true)
    if   test "$nfail" -gt 0; then verdict=FAIL
    elif test "$nwarn" -gt 0; then verdict=WARN
    else                           verdict=PASS; fi
    { echo "trace check-namespaces"
      echo "  node:     $node_version ($(wc -l < "$tmp"/build.txt) namespaces)"
      echo "  locli:    $(wc -l < "$tmp"/locli.node.txt) interpreted node namespaces ($(grep -c '^Benchmark\.' "$tmp"/locli.txt || true) tx-generator ones not checked)"
      echo "  config:   $cfg_label"
      echo "  verdict:  $verdict ($nfail fail, $nwarn warn, $ninfo info)"
      test -z "$report" || echo "  report:   $report"
      if test -s "$tmp"/findings.tsv
      then echo; column -t -s$'\t' "$tmp"/findings.tsv; fi
    } > "$tmp"/report.txt
    test -z "$report" || cp "$tmp"/report.txt "$report"
    if test "$verdict" = PASS
    then echo "trace check-namespaces: PASS ($(wc -l < "$tmp"/locli.node.txt) interpreted node namespaces, ${node_version%% - *})${report:+, report: $report}"
    else cat "$tmp"/report.txt
    fi

    echo "$verdict" > "$tmp"/verdict
    test "$verdict" != FAIL
}
