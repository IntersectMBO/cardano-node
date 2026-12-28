# Alarm system: quick start

This page turns the alarm service on, step by step. Every key, default, status code and trace is described in the [Alarms section of cardano-tracer.md](./cardano-tracer.md#alarms); the design is in [alarm-system-concept.md](./alarm-system-concept.md).

## Contents

- [1. Configure](#1-configure)
- [2. Start](#2-start)
- [3. Post an alarm](#3-post-an-alarm)
- [4. Read the history](#4-read-the-history)
- [5. Trace rules](#5-trace-rules)
- [6. Timeseries rules](#6-timeseries-rules)
- [7. Webhook and PagerDuty](#7-webhook-and-pagerduty)
- [8. Replay recorded metrics](#8-replay-recorded-metrics)
- [See also](#see-also)

## 1. Configure

Create one token per client and keep the files private:

```
mkdir -p /etc/cardano-tracer
head -c 32 /dev/urandom | base64 > /etc/cardano-tracer/producer.token
head -c 32 /dev/urandom | base64 > /etc/cardano-tracer/reader.token
chmod 600 /etc/cardano-tracer/*.token
```

A complete `tracer.yaml` with the alarm service, one producer, one reader, the log consumer and one trace rule:

```yaml
networkMagic: 764824073
network:
  tag: AcceptAt
  contents: /tmp/cardano-tracer.sock
logging:
  - logRoot: /var/log/cardano-tracer
    logMode: FileMode
    logFormat: ForMachine
alarms:
  endpoint:
    epHost: "127.0.0.1"
    epPort: 3210
    epForceSSL: false
  authentication:
    producers:
      - name:      hermod
        tokenFile: /etc/cardano-tracer/producer.token
        source:    hermod-recon
    readers:
      - name:         grafana
        tokenFile:    /etc/cardano-tracer/reader.token
        allowHistory: true
  consumers:
    - type: log
      name: audit-log
  traceRules:
    - ruleId: error-traces
      threshold: error
      suppressForSecs: 60
```

- `epForceSSL: false` serves plain HTTP, so tokens cross the network in clear text. That is fine on `127.0.0.1`. On any other host, set `epForceSSL: true` and `tlsCertificate` ([Endpoint and TLS](./cardano-tracer.md#endpoint-and-tls)).
- `source` is recorded on every alarm the producer posts; a request cannot choose its own source.
- The history is kept in memory. Without a `retention` object, as here, alarms are kept for 7 days and at most 100000 of them ([Retention and limits](./cardano-tracer.md#retention-and-limits)).
- `cardano-tracer` checks the `alarms` section when it starts. A misspelt key stops it, naming the key, and so do the mistakes listed under [Startup checks](./cardano-tracer.md#startup-checks).

## 2. Start

```
cardano-tracer --config tracer.yaml
```

The trace `Tracer.StartedAlarms` shows that the endpoint is up.

## 3. Post an alarm

```
curl -s http://127.0.0.1:3210/alarms/v1/events \
  -H "Authorization: Bearer $(cat /etc/cardano-tracer/producer.token)" \
  -H "Content-Type: application/json" \
  -d '{"sourceEventId": "chain-growth-42:1765101600",
       "raisedAt": "2025-12-07T10:00:00Z",
       "ruleId": "chain-growth-42",
       "severity": "critical",
       "summary": "Chain did not grow within the expected interval"}'
```

`201` means a new alarm, which is passed to the consumers. Posting the same `sourceEventId` again returns `200` with `"created": false` and is not passed on again, so a producer can retry safely. `400` and `401` are explained under [HTTP API](./cardano-tracer.md#http-api).

## 4. Read the history

```
curl -s 'http://127.0.0.1:3210/alarms/v1/events?minSeverity=warning&limit=100' \
  -H "Authorization: Bearer $(cat /etc/cardano-tracer/reader.token)"
```

The answer is `{"events": [...], "nextCursor": "1765101540123017"}`, oldest alarm first. Pass `nextCursor` as `after` to read the next page; a page holds at most 1000 alarms. The filters are `source`, `ruleId` and `minSeverity`. A reader without `allowHistory: true` gets `403`.

## 5. Trace rules

The rule `error-traces` above raises an alarm for every forwarded trace message at `error` or above. A threshold can be any of the eight severities from `debug` to `emergency`. All matches from one node, namespace and severity within one `suppressForSecs` window (default 300) become a single alarm; a higher severity in the same window raises its own alarm. The windows are aligned to the clock, so two matches on either side of a window's end raise two alarms. See [Trace rules](./cardano-tracer.md#trace-rules).

## 6. Timeseries rules

Timeseries rules run against the tracer's timeseries store, so they need `hasTimeseries`; `cardano-tracer` refuses to start with `timeseriesRules` and no `hasTimeseries`. Add to the configuration from step 1:

```yaml
hasTimeseries:
  epHost: "127.0.0.1"
  epPort: 3211
alarms:
  timeseriesRules:
    - ruleId:        kes-low
      summary:       "Remaining KES periods under threshold"
      severity:      warning
      query:         "remainingKESPeriods_int now <= 42"
      evaluateEverySecs: 30
      forSecs:           120
  timeseriesStatePath: /var/lib/cardano-tracer/alarm-ts-state.json
```

- A query refers to metrics by the names the timeseries store holds. List them, and try a query before putting it in a rule:

  ```
  curl -s -G http://127.0.0.1:3211/timeseries/query --data-urlencode 'query=metrics'
  curl -s -G http://127.0.0.1:3211/timeseries/query \
    --data-urlencode 'query=remainingKESPeriods_int now <= 42'
  ```

  A name the store has not received yet makes the rule fail with `Undefined name`, traced as `Tracer.AlarmTimeseriesEvalFailed`, until a node forwards that metric. A query that does not parse stops `cardano-tracer` at startup.

- Every series the query returns raises an alarm, so the query needs a comparison: `remainingKESPeriods_int now` alone would alarm for every node.

- `evaluateEverySecs` and `forSecs` are seconds. The condition must hold at every evaluation for `forSecs` seconds before the first alarm; a single evaluation where it does not hold starts the wait again.
- One query may run for at most `limits.timeseriesQueryTimeoutSecs` seconds (default 10). A slower query is abandoned and traced as `Tracer.AlarmTimeseriesEvalFailed`.
- `timeseriesStatePath` keeps the rules' state across restarts. A missing file means a cold start. The samples themselves are not kept, so a query over a range, such as `avg_over_time (m[now - 5m; now])`, starts with an empty window after a restart.
- Each series alarms on its own and carries its labels. With `node_name` as the only label, that is one alarm per node.

More example rules are in [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md) and in `bench/cardano-timeseries-io/examples/`. See [Timeseries rules](./cardano-tracer.md#timeseries-rules).

## 7. Webhook and PagerDuty

To deliver alarms elsewhere, add a consumer with a filter, for example PagerDuty for errors and worse:

```yaml
consumers:
  - type: log
    name: audit-log
  - type: pagerduty
    name: oncall
    routingKeyFile: /etc/cardano-tracer/pagerduty.key
    filter: { minSeverity: error }
```

The key file holds the integration key of a PagerDuty service's Events API v2 integration. Every step of a delivery is traced, from `Tracer.AlarmEscalating` to `Tracer.AlarmDelivered` or `Tracer.AlarmPermanentlyFailed`. The `webhook` and `file` types, queues and retries are described under [Consumers](./cardano-tracer.md#consumers); the PagerDuty mapping in [alarm-pagerduty-sync.md](./alarm-pagerduty-sync.md).

## 8. Replay recorded metrics

For local testing, `TIMESERIES_PRELOAD=/path/to/snapshots.cbor` loads a recorded snapshot file into the timeseries store at startup, shifted so that the latest sample lands at "now". It needs `hasTimeseries`. Recorded data is not shipped in this repository. See [Replaying recorded metrics](./timeseries-alarm-testing.md#replaying-recorded-metrics).

## See also

- [cardano-tracer.md, Alarms](./cardano-tracer.md#alarms): the reference for keys, defaults, status codes and traces.
- [alarm-system-concept.md](./alarm-system-concept.md): architecture, data model, state machine.
- [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md): Grafana alerts expressed as timeseries rules.
- [timeseries-alarm-testing.md](./timeseries-alarm-testing.md): test levels and how to drive them.
