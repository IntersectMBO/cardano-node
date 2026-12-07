#!/usr/bin/env bash
# Level-2 smoke test for the alarm HTTP surface. Level 1 (property tests
# in test/Cardano/Tracer/Test/Alarms/) is run separately with
# `cabal test cardano-tracer`.
set -euo pipefail

work=$(mktemp -d)
prod=secret-producer
rdr=secret-reader
# A random port, so that parallel runs on one CI builder do not collide.
port=${ALARMS_SMOKE_PORT:-$((20000 + RANDOM % 20000))}
url=http://127.0.0.1:$port/alarms/v1/events

printf '%s' "$prod" > "$work/p.token"
printf '%s' "$rdr"  > "$work/r.token"

# Optional live check against PagerDuty (docs/alarm-pagerduty-sync.md): set
# PAGERDUTY_ROUTING_KEY_FILE to a file holding a test service's Events API v2
# integration key. Never set in CI.
pd_url=${PAGERDUTY_URL:-https://events.pagerduty.com/v2/enqueue}
pd_consumer=
if [[ -n ${PAGERDUTY_ROUTING_KEY_FILE:-} ]]; then
  pd_consumer=", {type: pagerduty, name: pd, routingKeyFile: \"$PAGERDUTY_ROUTING_KEY_FILE\", url: \"$pd_url\"}"
fi

cat > "$work/tracer.yaml" <<EOF
networkMagic: 42
network: {tag: AcceptAt, contents: "$work/forwarder.sock"}
logging: [{logRoot: "$work/logs", logMode: FileMode, logFormat: ForMachine}]
alarms:
  alEndpoint: {epHost: "127.0.0.1", epPort: $port, epForceSSL: false}
  alAllowInsecure: true
  alAuthentication:
    aacProducers: [{pcName: p, pcTokenFile: "$work/p.token", pcSource: hermod-recon}]
    aacReaders:   [{rcName: r, rcTokenFile: "$work/r.token", rcAllowHistory: true}]
  alConsumers: [{type: log, name: audit-log, enabled: true}$pd_consumer]
  alTraceRules: [{ruleId: error-traces, threshold: error, suppressForSecs: 60}]
EOF

"${CARDANO_TRACER:-cardano-tracer}" --config "$work/tracer.yaml" &>"$work/tracer.log" &
pid=$!
cleanup() {
  local rc=$?
  kill "$pid" 2>/dev/null || true
  if (( rc != 0 )); then
    echo "--- last lines of tracer.log"
    tail -n 40 "$work/tracer.log" || true
  fi
  rm -rf "$work"
}
trap cleanup EXIT

for _ in {1..60}; do
  curl -sSo /dev/null -m1 "$url" 2>/dev/null && break
  kill -0 "$pid" 2>/dev/null || { echo "cardano-tracer exited during startup"; exit 1; }
  sleep 0.25
done

body='{"sourceEventId":"s1","raisedAt":"2026-08-11T12:00:00Z","ruleId":"cg","severity":"warning","summary":"hi"}'
ap="Authorization: Bearer $prod"
ar="Authorization: Bearer $rdr"
ct="Content-Type: application/json"

check() {  # check <expected-code> <curl-args...>
  local got exp=$1; shift
  got=$(curl -sSo "$work/out" -w '%{http_code}' "$@")
  [[ $got == "$exp" ]] || { echo "expected $exp, got $got: $(cat "$work/out")"; exit 1; }
}

check 201 -H "$ap" -H "$ct" -d "$body" "$url"        ; grep -q '"created":true'  "$work/out"
check 200 -H "$ap" -H "$ct" -d "$body" "$url"        ; grep -q '"created":false' "$work/out"
check 200 -H "$ar" "$url"                            ; grep -q '"eventId"'       "$work/out"
check 401 "$url"
check 401 -H "Authorization: Bearer wrong" "$url"
check 401 -H "$ar" -H "$ct" -d "$body" "$url"
check 400 -H "$ap" -H "$ct" -d '{no' "$url"

if [[ -n $pd_consumer ]]; then
  # A second occurrence of rule "cg": a new event, so it is dispatched again,
  # with the same dedup key as the first. PagerDuty must merge the two.
  body2='{"sourceEventId":"s2","raisedAt":"2026-08-11T12:00:01Z","ruleId":"cg","severity":"warning","summary":"hi"}'
  check 201 -H "$ap" -H "$ct" -d "$body2" "$url"
  sleep 5
  if grep -E '^pagerduty \[pd\] (retrying|dropped)' "$work/tracer.log"; then
    echo "PagerDuty delivery failed"; exit 1
  fi
  dedup="hermod-recon/cg//"
  # Resolve the incident again; the key goes to curl on stdin, not argv.
  printf '{"routing_key":"%s","event_action":"resolve","dedup_key":"%s"}' \
    "$(tr -d '[:space:]' < "$PAGERDUTY_ROUTING_KEY_FILE")" "$dedup" \
    | check 202 -H "$ct" -d @- "$pd_url"
  echo "PagerDuty: the incident for dedup key $dedup shows two triggers and a resolve"
fi

echo OK
