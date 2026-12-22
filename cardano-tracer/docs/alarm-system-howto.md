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
- [Open questions](#open-questions)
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
  alEndpoint:
    epHost: "127.0.0.1"
    epPort: 3210
    epForceSSL: false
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
  alTraceRules:
    - ruleId: error-traces
      threshold: error
      suppressForSecs: 60
```

- `epForceSSL: false` serves plain HTTP, so tokens cross the network in clear text. That is fine on `127.0.0.1`. On any other host, set `epForceSSL: true` and `tlsCertificate` ([Endpoint and TLS](./cardano-tracer.md#endpoint-and-tls)).
- `pcSource` is recorded on every alarm the producer posts; a request cannot choose its own source.
- `cardano-tracer` checks every key under `alarms` when it starts. A misspelt key stops it, naming the key.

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
       "raisedAt": "2026-12-07T10:00:00Z",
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

The answer is `{"events": [...], "nextCursor": "17"}`, oldest alarm first. Pass `nextCursor` as `after` to read the next page. The filters are `source`, `ruleId` and `minSeverity`. A reader without `rcAllowHistory: true` gets `403`.

## 5. Trace rules

The rule `error-traces` above raises an alarm for every forwarded trace message at `error` or above. A threshold can be any of the eight severities from `debug` to `emergency`. All matches from one node, namespace and severity within one `suppressForSecs` window (default 300) become a single alarm; a higher severity in the same window raises its own alarm. See [Trace rules](./cardano-tracer.md#trace-rules).

## 6. Timeseries rules

Timeseries rules run against the tracer's timeseries store, so they need `hasTimeseries`; `cardano-tracer` refuses to start with `alTimeseriesRules` and no `hasTimeseries`. Add to the configuration from step 1:

```yaml
hasTimeseries:
  epHost: "127.0.0.1"
  epPort: 3211
alarms:
  alTimeseriesRules:
    - ruleId:        kes-low
      summary:       "Remaining KES periods under threshold"
      severity:      warning
      query:         "remainingKESPeriods_int now <= 42"
      evaluateEverySecs: 30
      forSecs:           120
  alTimeseriesStatePath: /var/lib/cardano-tracer/alarm-ts-state.json
```

- A query refers to metrics by the names the timeseries store holds. List them, and try a query before putting it in a rule:

  ```
  curl -s -G http://127.0.0.1:3211/timeseries/query --data-urlencode 'query=metrics'
  curl -s -G http://127.0.0.1:3211/timeseries/query \
    --data-urlencode 'query=remainingKESPeriods_int now <= 42'
  ```

  A name the store has not received yet makes the rule fail with `Undefined name`, traced as `Tracer.AlarmTimeseriesEvalFailed`, until a node forwards that metric.

- `evaluateEverySecs` and `forSecs` are seconds. The condition must hold at every evaluation for `forSecs` seconds before the first alarm; a single evaluation where it does not hold starts the wait again.
- One query may run for at most `alLimits.alcTimeseriesQueryTimeoutSecs` seconds (default 10). A slower query is abandoned and traced as `Tracer.AlarmTimeseriesEvalFailed`.
- `alTimeseriesStatePath` keeps the rules' state across restarts. A missing file means a cold start.
- Each series alarms on its own and carries its labels. With `node_name` as the only label, that is one alarm per node.

More example rules are in [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md) and in `bench/cardano-timeseries-io/examples/`. See [Timeseries rules](./cardano-tracer.md#timeseries-rules).

## 7. Webhook and PagerDuty

To deliver alarms elsewhere, add a consumer with a filter, for example PagerDuty for errors and worse:

```yaml
alConsumers:
  - type: log
    name: audit-log
  - type: pagerduty
    name: oncall
    routingKeyFile: /etc/cardano-tracer/pagerduty.key
    filter: { minSeverity: error }
```

The key file holds the integration key of a PagerDuty service's Events API v2 integration. The `webhook` type, queues and retries are described under [Consumers](./cardano-tracer.md#consumers); the PagerDuty mapping in [alarm-pagerduty-sync.md](./alarm-pagerduty-sync.md).

## 8. Replay recorded metrics

For local testing, `TIMESERIES_PRELOAD=/path/to/snapshots.cbor` loads a recorded snapshot file into the timeseries store at startup, shifted so that the latest sample lands at "now". It needs `hasTimeseries`. Recorded data is not shipped in this repository. See [Replaying recorded metrics](./timeseries-alarm-testing.md#replaying-recorded-metrics).

## Open questions

- **Key names.** Objects that are decoded field by field use prefixed record-field names (`alEndpoint`, `pcTokenFile`); filters, consumers and rules use plain keys (`type`, `url`, `ruleId`). A dedicated operator-facing schema is a follow-up; until then this shape is what operators write.
- **Timeseries state across restarts.** `alTimeseriesStatePath` keeps the rules' state but not the samples, so a range query such as `avg_over_time (m[now - 5m; now])` starts cold after a restart. Could a snapshot written at shutdown be replayed (the `TIMESERIES_PRELOAD` path, without the time shift) to rebuild the window?

## See also

- [cardano-tracer.md, Alarms](./cardano-tracer.md#alarms): the reference for keys, defaults, status codes and traces.
- [alarm-system-concept.md](./alarm-system-concept.md): architecture, data model, state machine.
- [grafana-alerts-as-timeseries-rules.md](./grafana-alerts-as-timeseries-rules.md): Grafana alerts expressed as timeseries rules.
- [timeseries-alarm-testing.md](./timeseries-alarm-testing.md): test levels and how to drive them.
