# Alarm system: operator HOWTO

* [alarm-system-concept.md](./alarm-system-concept.md) for the architecture and data model

## Contents

- [What you get](#what-you-get)
- [Minimal configuration](#minimal-configuration)
- [Submitting an alarm (producer ingress)](#submitting-an-alarm-producer-ingress)
- [Reading history](#reading-history)
- [Trace severity rules](#trace-severity-rules)
- [Timeseries rules](#timeseries-rules)
- [Local replay with `TIMESERIES_PRELOAD`](#local-replay-with-timeseries_preload)
- [Open questions / TODO](#open-questions--todo)
- [See also](#see-also)

## What you get

Three pipes into one shared alarm store:

1. **Producer ingress**: producers `POST` alarms to an authenticated endpoint.
2. **Trace severity rules**: forwarded trace messages at or above a threshold become alarms.
3. **Timeseries rules**: queries run on a schedule against the in-process store.

Accepted alarms fan out to configured consumers and are readable through the history endpoint.

## Minimal configuration

```yaml
alarms:
  alEndpoint:
    epHost: "127.0.0.1"
    epPort: 3210
    epForceSSL: false
  alAllowInsecure: true
  alAuthentication:
    aacProducers:
      - pcName:      hermod
        pcTokenFile: /etc/cardano-tracer/producer.token
        pcSource:    hermod-recon
    aacReaders:
      - rcName:         grafana
        rcTokenFile:    /etc/cardano-tracer/reader.token
        rcAllowHistory: true
  alConsumers:
    - type: log
      name: audit-log
      enabled: true
  alTraceRules:
    - ruleId: error-traces
      threshold: error
      suppressForSecs: 60
```

- `alAllowInsecure: true` serves plain HTTP. In production, terminate TLS in front of the process.
- `pcSource` is the trusted source stamped on every event. The caller cannot override it.
- `suppressForSecs` is the per-rule idempotency window. A repeat `(source, sourceEventId)` is accepted but not dispatched again.

## Submitting an alarm (producer ingress)

`POST /alarms/v1/events`. Required JSON: `sourceEventId`, `raisedAt`, `ruleId`, `severity`, `summary`. Optional: `scope`, `labels`, `details`.

```
curl -s -X POST http://127.0.0.1:3210/alarms/v1/events \
  -H "Authorization: Bearer $(cat /etc/cardano-tracer/producer.token)" \
  -H "Content-Type: application/json" \
  -d '{"sourceEventId":"my-event-001",
       "raisedAt":"2026-12-07T12:00:00Z",
       "ruleId":"chain-growth-42",
       "severity":"critical",
       "summary":"Chain did not grow within the expected interval"}'
```

- `201` with `{"created": true, ...}`: a new event.
- `200` with `{"created": false, ...}`: a replay. Not dispatched again.
- `401`: missing or wrong token.
- `400`: malformed JSON or missing required field.

## Reading history

```
curl -s http://127.0.0.1:3210/alarms/v1/events \
  -H "Authorization: Bearer $(cat /etc/cardano-tracer/reader.token)"
```

Newest-first JSON array. Query params: `since` (ISO-8601), `ruleId`, `severity`, `source`, `limit`. A reader without `rcAllowHistory: true` is `401`'d.

## Trace severity rules

Each entry in `alTraceRules` matches forwarded trace messages at or above `threshold` (`debug`/`info`/`warning`/`error`/`critical`). Idempotency key is `ruleId` + `node_name`.

## Timeseries rules

```yaml
alarms:
  alTimeseriesRules:
    - ruleId:         kes-low
      summary:        "Remaining KES periods under threshold"
      severity:       warning
      query:          "remainingKESPeriods_int now <= 42"
      evaluateEvery:  30
      for:            120
  alTimeseriesStatePath: /var/lib/cardano-tracer/alarm-ts-state.json
```

- `query`: raw DSL. Use the store's raw metric names (`remainingKESPeriods_int`), not the Prometheus-renamed ones (`cardano_node_metrics_*`). Examples live in `bench/cardano-timeseries-io/examples/`; the Grafana catalogue is in [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md).
- `evaluateEvery` and `for`: seconds. `for` requires the condition to hold across every tick in the window before publishing. Any false tick resets it.
- `alTimeseriesStatePath`: per-series state persisted across restarts. A missing file counts as a cold start.

Surviving series' labels become the event's `labels`. With `node_name` the only varying label, that's typically one alarm per flagged node.

## Local replay with `TIMESERIES_PRELOAD`

Set `TIMESERIES_PRELOAD=/path/to/snapshots.cbor` at startup to load a CBOR dump into the store with timestamps shifted so the latest sample is "now". Queries over `[now - X; now]` then run against the replayed window. Unset is a no-op.

The CBOR dump is **not shipped in this repo**. Produce one from a live recorder; don't commit recorded data.

```
TIMESERIES_PRELOAD=/tmp/node-6h.cbor cardano-tracer --config tracer.yaml
```

## Open questions / TODO

- **Alarm configuration surface.** Fields are named after record constructors. A dedicated operator-facing schema is a follow-up; until then this YAML shape is load-bearing.
- **Timeseries state across restart.** `alTimeseriesStatePath` persists rule state but not the samples themselves, so a range query like `avg_over_time[now - 5m; now]` starts cold on restart. Open question: can a shutdown-time CBOR snapshot of the store be replayed (same path as `TIMESERIES_PRELOAD`, no time shift) to rebuild a consistent trailing window?

## See also

- [alarm-system-concept.md](./alarm-system-concept.md): architecture, data model, state machine.
- [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md): Grafana alerts expressed as timeseries rules.
- [timeseries-alarm-testing.md](./timeseries-alarm-testing.md): test levels and how to drive them.
