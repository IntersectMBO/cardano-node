# Writing test cases for timeseries alarm rules

Status: guide (companion to `alarm-system-concept.md`)

This document describes how to write test cases for alarms driven by
timeseries rules (Phase 2 of the alarm concept), using the pieces that exist
today: the timeseries store with its `insert`/`execute` API, the alarm
registry, and the test patterns already used in `cardano-tracer-test`.

## The data entry point: `insert`

Test data is added through the in-process API of `cardano-timeseries-io`
(`Cardano.Timeseries.Component`):

```haskell
insert  :: TimeseriesHandle -> SeriesIdentifier -> Timestamp -> [(MetricIdentifier, Double)] -> IO ()
execute :: TimeseriesHandle -> Timestamp -> Text -> IO (Either ExecutionError Value)
```

- A series is identified by labels, e.g. `Set.fromList [("node_name", "node-1")]` --
  the same shape production uses when node metrics arrive
  (`Cardano.Tracer.Acceptors.Utils.store`).
- Timestamps are milliseconds and are **supplied by the caller**. This is what
  makes tests deterministic: insert samples at chosen times and evaluate the
  query at a chosen `at`, instead of racing the real clock.

There is deliberately **no HTTP insert endpoint** -- the timeseries server
serves `query`, `prune`, `config`, `nodes` and per-node information
(`node/<slug>/info`, `startup`, `sync-progress`), but nothing that writes. In
production, data enters only as metrics forwarded from nodes, or once at
startup from a recording (see [Replaying recorded
metrics](#replaying-recorded-metrics)). Test strategies have to respect that.

## Level 1 (recommended): in-process tests

Follow the style of `Cardano.Tracer.Test.Alarms.TimeseriesTests`: no server,
no processes, everything driven directly. This is the right level for testing
rule logic (thresholds, `for` durations, edge-triggering, repeat intervals).

```haskell
propHighLatencyRaisesAlarm :: Property
propHighLatencyRaisesAlarm = once $ ioProperty do
  bundle <- mkTraceBundle (SeverityF (Just Warning))
  handle <- Timeseries.create @(Tree Double) (timeseries bundle) (Just testTimeseriesConfig)
  registry <- newAlarmRegistry (assorted bundle) (mkAlarmsConfig highLatencyRule)

  -- 1. Arrange: insert all samples up front (queries only look backward)
  let t0 = 1_700_000_000_000                       -- fixed ms timestamp
      series = Set.fromList [("node_name", "node-1")]
  for_ [0 .. 10] \i ->
    Timeseries.insert handle series (t0 + i * 30_000) [("ping_latency_ms", 640)]

  -- 2. Act: evaluate all configured rules at fixed instants, one round
  --    per simulated 30 s (the state machine needs several rounds to
  --    cross the rule's `for` duration)
  for_ [1 .. 10] \k ->
    evaluateTimeseriesRules registry handle
      (posixSecondsToUTCTime (fromIntegral (t0 `div` 1000 + 30 * k)))

  -- 3. Assert: exactly one alarm in the store
  events <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure (length events === 1)
```

`evaluateTimeseriesRules :: AlarmRegistry -> TimeseriesHandle -> UTCTime -> IO ()`
(and its single-rule sibling `evaluateTimeseriesRule`) in
`Cardano.Tracer.Handlers.Alarms.Registry` **take the evaluation time
explicitly** (like `pruneOnce`; `traceRuleRequest` uses the trace message's
own timestamp); only the production `evaluatorLoop` supplies
`getCurrentTime`. This is what makes the rounds above deterministic.

The same pattern also works for testing query semantics alone: insert known
samples, call `execute handle at query`, and assert on the returned `Value`
(thresholds crossing true/false, missing data, window boundaries).

Determinism pitfalls, learned the hard way (all verified against
`cardano-timeseries-io`):

- **Keep the pruner away from the test data, but keep it running.** The
  pruner compares against the real wall clock, so with a short retention it
  silently deletes fixed historical test timestamps. Use a retention window
  large enough to reach back to them but small enough not to wrap the
  `Word64` arithmetic (`TimeseriesTests` uses 10^12 ms). Do **not** disable
  the pruner with `pruningPeriodMillis = Nothing`: it then waits forever on an
  `MVar`, and once the test's handle is garbage, the RTS deadlock detector
  kills it, and the exception surfaces through `link` in a later test.
  `testTimeseriesConfig` in `TimeseriesTests` does both.
- **Instant lookups have a 300 s staleness bound** — a rule evaluated at `t`
  sees a series only if it has a sample in `(t - 300 s, t]`, so test data
  must keep sampling at least that often across the whole horizon.
- **Keep timestamps large.** The Tree store's staleness-window arithmetic is
  on `Word64` and underflows for query times below 300 000 ms.
- **`rate` has no value on a single-point series** (hard error, traced as an
  evaluation failure). Start evaluation rounds only after the range window
  contains at least two populated grid points.
- **A bare metric is a function of time**: instant threshold rules must
  apply it, `m now > 200`; range forms `m[now - 5m; now]` take the metric
  unapplied.
- **Comparisons on instant vectors are filters**, not boolean vectors: the
  result keeps the surviving series with their original values, and the
  evaluator treats series *presence* as "condition holds" (exactly PromQL's
  alert semantics).
- **A broken query raises no alarm either.** Give the registry a capturing
  tracer and fail the test on any `TracerAlarmTimeseriesEvalFailed`, or every
  "no alarm" case passes for a query that does not even evaluate.
  `TimeseriesTests` does this in `runScenario` and `runNodesScenario`.

## Example test cases

`Cardano.Tracer.Test.Alarms.TimeseriesTests` instantiates this pattern with
six rules, plus tests of the state file and the query timeout. In every case
a rule that fails to evaluate fails the test.

Three rules are ported from the Grafana catalogue
(`grafana-alerts-as-timeseries-rules.md`). Samples arrive every 30 s from
`t0`, one evaluation round per 30 simulated seconds starting at round 1, and
the history is read back through `readHistoryFiltered` for inspection.

| Rule (query construct) | Quiet case — why no alarm | Alarm case — publish round |
| --- | --- | --- |
| `mempool-high` — `cardano_node_metrics_txsInMempool_int now > 200`, for 600 s | mempool hovers at 120–180: expression never true | constant 250: true from round 1, `for` satisfied at round 21; extra rounds prove the edge publishes once |
| `blockheight-unchanged` — `rate (cardano_node_metrics_blockNum_int[now - 5m; now]) == 0`, for 120 s | chain grows by 1 block per sample: rate > 0, series filtered out every round | constant block height: rate exactly 0, publishes at round 5 with severity `critical` |
| `high-ping-latency` — `avg_over_time (…ping_latency…[now - 5m; now]) > 500`, for 3600 s | a 10 min spike at 600 ms, then recovery to 100 ms; and 40 min high, a 5 min dip, 40 min high again, which only stays quiet if the dip resets the pending state | constant 800 ms for 62 min: publishes at round 121 |

The quiet cases cover the distinct ways a rule stays silent: the expression
is never true (mempool), the series is filtered out of the result
(blockheight), and the expression is true for less than the `for` duration
at a time (ping latency). The alarm cases assert exactly one event and
inspect its `ruleId`, `severity`, `source` (`timeseries`), the `node_name`
label carried over from the series key, and the per-series `sourceEventId`
prefix (`ts:<ruleId>:node_name=node-1:`).

Three more rules come from `bench/cardano-timeseries-io/examples/` and run
with QuickCheck-generated values for several nodes, one sample per node and
one evaluation round:

| Rule | What is checked |
| --- | --- |
| `kes-low` — `remainingKESPeriods_int now <= N` | exactly the nodes at or below the threshold alarm, one alarm each; the threshold itself is drawn often |
| `density-quantile` — `100 * quantile_by ("node_name") 0.2 (20 * density_real now) < 42` | no alarm for high densities; one alarm per node for low ones (each `node_name` group is a single series, so the rule acts per node) |
| `block-slot-lag` — blocks behind the fleet maximum by more than 42 and slots by at least 42 | only the lagging node alarms; a node far behind on blocks but not on slots stays quiet; a slot lag of exactly 42 counts |

## Level 2: end-to-end with a launched `cardano-tracer`

The existing end-to-end test is `test/alarms-smoke.hs`, run by the test suite
`cardano-tracer-alarms-smoke`. It starts a real `cardano-tracer` (the binary
named by `CARDANO_TRACER`, or the one on the `PATH`) on a free port and checks
the alarm endpoint with `http-client`: ingress, idempotent replay, history,
and the `401` and `400` cases. (Every status code of the API, paging and the
reader's filter are covered in process, by
`Cardano.Tracer.Test.Alarms.ServerTests`, which runs the same application on
a free port.) The posted alarm is escalated to three `stdout`
consumers that reach every escalation outcome: one fails once and is then
delivered, one fails permanently, and one still waits for a retry when the
test stops the tracer, so it must be traced as cancelled. When a check fails
or the tracer exits early, it prints the end of the tracer's log. A live test against PagerDuty is a
manual step, described in `alarm-pagerduty-sync.md`.

It does not cover timeseries rules yet. A timeseries smoke test would also
cover the evaluator thread and needs data in the store. A configuration for it
(YAML):

```yaml
networkMagic: 42
network:
  tag: AcceptAt
  contents: "tracer.sock"
logging:
  - logRoot: "logs"
    logMode: FileMode
    logFormat: ForMachine
hasTimeseries:
  epHost: "127.0.0.1"
  epPort: 3300
alarms:
  endpoint:                     # plain HTTP: no epForceSSL
    epHost: "127.0.0.1"
    epPort: 3210
  authentication:
    producers: []
    readers:
      - name: test-reader
        tokenFile: "reader.token" # written by the test setup
        allowHistory: true
  timeseriesRules:
    - ruleId: high-latency
      summary: "latency above threshold"
      severity: warning
      query: "avg_over_time (ping_latency_ms[now - 5m; now]) > 500"
      evaluateEverySecs: 1        # keep the test fast
  consumers: []
```

Feeding data -- two workable options:

1. **Reuse the test forwarder** (`Cardano.Tracer.Test.Forwarder`, also
   available as the `demo-forwarder` executable). It forwards EKG metrics over
   `trace-forward` exactly like a node, and the acceptor inserts them into the
   timeseries store with the `node_name` label. Extend it (or configure it) to
   register a gauge with the metric name the rule queries. Caveats: metric
   names pass through `sanitiseMetricName`, only numeric values are inserted,
   and timestamps are "now" -- so the test asserts *eventually* (poll with a
   deadline), not at exact instants.

2. **A script cannot insert directly** -- there is no HTTP insert route, and
   adding one for tests is not recommended (it would create a second,
   test-only ingestion path that production never exercises). If a scriptable
   entry point is ever needed, prefer a small Haskell driver that links the
   forwarder library rather than a raw HTTP endpoint.

Asserting:

```bash
# data arrived?
curl 'http://127.0.0.1:3300/timeseries/query?query=ping_latency_ms'
# alarm raised?
curl -H "Authorization: Bearer $(cat reader.token)" \
     'http://127.0.0.1:3210/alarms/v1/events?minSeverity=warning'
```

In a tasty test, do the same with a few lines of `http-client` and poll until
the history response contains the expected `ruleId` or a timeout expires.

## Replaying recorded metrics

The environment variable `TIMESERIES_PRELOAD` loads recorded metrics into the
timeseries store once, when `cardano-tracer` starts:

```
TIMESERIES_PRELOAD=/tmp/node-6h.cbor cardano-tracer --config tracer.yaml
```

- The file is a CBOR list of snapshots in the format of
  `Cardano.Timeseries.Import.PlainCBOR`: a node name, a timestamp and a map
  from metric names to values. Each snapshot is inserted with the label
  `node_name`, and metric names are used as recorded, without the clean-up
  that `sanitiseMetricName` applies to live metrics.
- All timestamps are shifted by the same amount, so that the newest snapshot
  lands at the current time and the spacing is kept. Queries over
  `[now - X; now]` then see the recorded window. A recording dated after the
  current time is shifted back.
- It needs `hasTimeseries`; without it the variable is ignored. A file that
  cannot be read or decoded stops `cardano-tracer`.
- No recording is shipped in this repository; do not commit recorded data.

Because the shifted timestamps depend on the start time, Level-2 tests that
use a recording still assert *eventually*. A variant without the time shift
would make them fully deterministic; until then, Level 1 covers determinism
and Level 2 covers wiring.

## Summary

| Level | What it tests | Data entry | Determinism |
| --- | --- | --- | --- |
| 1: in-process | query + rule semantics | `Timeseries.insert`, fixed timestamps | full |
| 2: launched tracer | config, threads, HTTP, history | test forwarder (EKG metrics) | poll with deadline |

Level-1 properties for timeseries rules live in
`Cardano.Tracer.Test.Alarms.TimeseriesTests` (they need no work directory).
The group "series state machine" there drives the rule's state machine
directly, without a query: the bound on the state, reminders with
`repeatEverySecs`, and a series that clears and holds again. The group "state
file" restarts a rule with and without its saved state.
A timeseries smoke test can extend `test/alarms-smoke.hs`, or follow
`Test.Logs`' `propRunInLogsStructure` pattern if it drives the test forwarder
in-process.
