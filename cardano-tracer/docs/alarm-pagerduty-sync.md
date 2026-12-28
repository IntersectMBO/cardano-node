# PagerDuty sync for `cardano-tracer` alarms

Status: implemented (see [Implementation](#implementation))

Builds on: [alarm-system-concept.md](alarm-system-concept.md)

## Summary

A new consumer type, `pagerduty`, sends every alarm that passes its filter to
PagerDuty as an Events API v2 `trigger` event. Each alarm condition gets a
stable `dedup_key`, so a repeated alarm is merged into the open PagerDuty alert
instead of paging again. Acknowledgement and resolution happen in PagerDuty.

The alarm model does not change. Alarms stay one-shot events, and the new
consumer is one more delivery target behind the existing dispatcher. For
paging, this answers the first open decision of the alarm concept ("which push
consumers are required first").

## Goals

- Page the on-call staff for selected alarms through PagerDuty.
- Open one PagerDuty alert per alarm condition, not one per occurrence.
- Keep the PagerDuty credential out of the configuration file and out of traces.
- Keep the implementation small: reuse the webhook worker and add no library
  dependency.

## Non-goals

- Resolving or acknowledging PagerDuty alerts from `cardano-tracer`. Alarms
  have no resolved state (see the alarm concept's non-goals).
- Two-way sync: PagerDuty acknowledgements and resolutions do not flow back
  into `cardano-tracer`.
- PagerDuty change events (`/v2/change/enqueue`). They never create an alert or
  notify anyone.
- The PagerDuty REST API. Services, escalation policies and schedules are
  configured in PagerDuty.

## Why not the `webhook` consumer

Pointing the `webhook` consumer at PagerDuty did not work:

- `classify` in `Cardano.Tracer.Handlers.Alarms.Consumers` treated only 200 and
  201 as delivered. PagerDuty answers `202 Accepted`, which `classify` reported
  as a transient failure, so the worker would have resent the event forever.
  `classify` now accepts any 2xx (see [Delivery](#delivery)).
- The webhook posts the raw `AlarmEvent` and authenticates with an
  `Authorization: Bearer` header. PagerDuty expects its own event shape and
  authenticates by the `routing_key` inside the body. This is why `pagerduty`
  is a consumer type of its own.

## PagerDuty interface

The consumer uses one call of the Events API v2 (PagerDuty developer
documentation: *Events API v2 Overview*, *Send an Alert Event*, and the API
reference for *Send an Event*):

```text
POST https://events.pagerduty.com/v2/enqueue
Content-Type: application/json
```

- There is no authentication header. The body's `routing_key` authenticates:
  the 32-character integration key of a service's "Events API V2" integration.
- `event_action` is `trigger`, `acknowledge` or `resolve`. This design only
  sends `trigger`.
- `dedup_key` (at most 255 characters) identifies the alert:
  - a `trigger` whose key matches an open alert (triggered or acknowledged) is
    merged into that alert;
  - once the alert is resolved, a `trigger` with the same key opens a new alert;
  - events only reach an open alert if they use the same `routing_key` as the
    trigger that opened it.
- Required `payload` fields:
  - `summary`, at most 1024 characters;
  - `source`;
  - `severity`, one of `critical`, `error`, `warning`, `info`.
- Optional `payload` fields: `timestamp` (ISO 8601), `component`, `group`,
  `class`, `custom_details`. Optional top-level field: `client`.
- An event may be at most 512 KB.
- The rate limit is roughly 120 events per minute per integration key.

| Response | Meaning | PagerDuty's advice |
| --- | --- | --- |
| `202` | accepted; body like `{"status": "success", "message": "Event processed", "dedup_key": "…"}` | done |
| `400` | invalid event | do not retry |
| `429` | rate limited | retry later, preferably after a few minutes |
| `5xx`, network error | PagerDuty unavailable | retry later |

## Configuration

A `pagerduty` entry in `consumers` uses the same keys as the existing
consumers, plus its own:

```yaml
consumers:
  - type: pagerduty
    name: oncall
    filter:
      minSeverity: error
    routingKeyFile: /run/secrets/pagerduty-routing-key
```

| Key | Default | Meaning |
| --- | --- | --- |
| `type` | — | `pagerduty` |
| `name` | — | unique consumer name |
| `enabled` | `true` | as for the other consumers |
| `filter` | match all | as for the other consumers |
| `routingKeyFile` | — (required) | file holding the integration key |
| `url` | `https://events.pagerduty.com/v2/enqueue` | Events API endpoint |
| `queueCapacity` | `1000` | unfinished alarms held at most, as for `webhook` |
| `retry` | 12 attempts, waits from 1 s to 300 s | as for `webhook`; the long waits follow PagerDuty's advice for `429` |

- **Routing key.** It is read once at startup and stripped of whitespace, the
  same way producer and reader tokens and the webhook's bearer token are read
  (`readTokenFile` in `Cardano.Tracer.Handlers.Alarms.Auth`). A missing or
  empty file stops startup, even for a consumer with `enabled: false`.
- **No key in the config.** The key is never part of the configuration value.
  This matters because `cardano-tracer` traces its complete configuration at
  startup (`TracerConfigIs`), so the `ToJSON` instance shows only
  `routingKeyFile`.
  - The webhook follows the same rule: its token comes from
    `bearerTokenFile`, and an inline `bearerToken` is rejected.
- **`url`.** Only needed for accounts outside the default service region (copy
  the endpoint from the integration's page in PagerDuty) and for test
  receivers. Use `https`; plain `http` is meant only for local test receivers.

## Event mapping

| PagerDuty field | Value |
| --- | --- |
| `routing_key` | content of `routingKeyFile` |
| `event_action` | `trigger` |
| `dedup_key` | see [Dedup key](#dedup-key) |
| `payload.summary` | `summary`, cut to 1024 characters |
| `payload.source` | `scope.nodeId` if present, otherwise the alarm `source` |
| `payload.severity` | see the table below |
| `payload.timestamp` | `raisedAt` |
| `payload.component` | the alarm `source` (`timeseries`, `trace`, `hermod-recon`, …) |
| `payload.class` | `ruleId` |
| `payload.group` | `scope.network` if present |
| `payload.custom_details` | `eventId`, `sourceEventId`, `receivedAt`, `scope`, `labels` |
| `client` | `cardano-tracer` |

| Alarm severity | PagerDuty severity |
| --- | --- |
| `debug`, `info`, `notice` | `info` |
| `warning` | `warning` |
| `error` | `error` |
| `critical`, `alert`, `emergency` | `critical` |

`details` is not sent. It can hold Hermod relevance evidence and complete
trace messages, which should not go to a third-party service by default.
`custom_details.eventId` lets the person who is paged fetch the full event
from the history API.

Example for a timeseries alarm:

```json
{
  "routing_key": "<from routingKeyFile>",
  "event_action": "trigger",
  "dedup_key": "timeseries/high-ping-latency//node_name=relay-1,team=node-operations",
  "client": "cardano-tracer",
  "payload": {
    "summary": "Average node ping latency is above 500 ms",
    "source": "timeseries",
    "severity": "warning",
    "timestamp": "2026-11-30T12:34:56Z",
    "component": "timeseries",
    "class": "high-ping-latency",
    "custom_details": {
      "eventId": "1796038200000-17",
      "sourceEventId": "ts:high-ping-latency:node_name=relay-1:1796042096000",
      "receivedAt": "2026-11-30T12:34:56Z",
      "scope": {},
      "labels": { "node_name": "relay-1", "team": "node-operations" }
    }
  }
}
```

## Dedup key

Neither existing identifier works as a `dedup_key`:

- `eventId` is unique per event and changes when `cardano-tracer` restarts.
- `sourceEventId` contains a time window for every producer: timeseries rules
  append a window index, trace rules a suppression window, and the Hermod
  bridge a timestamp.

The key is therefore built from the fields that identify the condition:

```text
<source>/<ruleId>/<scope as sorted k=v, comma-separated>/<labels as sorted k=v, comma-separated>
```

This works for every producer without producer-specific code:

| Producer | What goes into the key | Result |
| --- | --- | --- |
| Timeseries rule | sample labels are merged into `labels`; `scope` is empty | one alert per rule and series |
| Trace rule | `scope.nodeId` and `labels.namespace` | one alert per rule, node and namespace |
| Hermod bridge | whatever `scope` and `labels` the bridge sends; empty in the example below | one alert per formula and per distinct `scope` and `labels` |

Examples:

```text
timeseries/high-ping-latency//node_name=relay-1,team=node-operations
trace/error-traces/nodeId=relay-1/namespace=Net.Mux.Remote,team=node-operations
hermod-recon/chain-growth-42//
```

- **Longer than 255 characters:** keep the first 238 characters, then append
  `#` and the 16-digit hex FNV-1a-64 hash of the full key. That is a few lines
  of code; `cardano-tracer` has no hash library.
- **Separators are not escaped.** Two different conditions could only share a
  key if label values contained `/`, `,` or `=` in exactly matching places.
- **Requirement on producers:** `scope` and `labels` must hold stable identity
  dimensions. A per-occurrence value such as a timestamp in a label would make
  every alarm a new PagerDuty alert.

What PagerDuty does with these keys:

| Situation | PagerDuty result |
| --- | --- |
| First occurrence | new alert and incident; the on-call person is notified |
| Repeat while the alert is triggered or acknowledged (`repeatEverySecs` reminder, next trace window, Hermod repeat, a timeseries rule that cleared and fired again) | merged into the open alert; no new incident |
| Repeat after the alert was resolved in PagerDuty | new alert and incident |
| `cardano-tracer` restarts | same keys, so open alerts are reused |
| A delivery is retried after a lost `202` | the duplicate `trigger` is merged; harmless |

## Delivery

- **Reuse the webhook's delivery.** One attempt is one POST, parameterised by
  URL, headers and a function that renders the request body:
  - `webhook` renders the `AlarmEvent`, with an optional Bearer header;
  - `pagerduty` renders the PagerDuty event and sends no authentication
    header.

  Retries are not the consumer's: the escalation manager
  (`Cardano.Tracer.Handlers.Alarms.Escalation`) retries a failure that may
  pass later, up to the consumer's `retry` policy, and traces every state.
- **`classify` accepts any 2xx as delivered.** That covers PagerDuty's `202`
  and fixes the same problem for webhook receivers that answer `202` or `204`.
- **Outcomes,** following PagerDuty's advice:
  - `202`: delivered;
  - `400`: permanent, traced as `Tracer.AlarmPermanentlyFailed`;
  - `429`, `5xx`, network error: retried with backoff, at most 12 attempts
    in about 18 minutes by default.
- **Volume.** Timeseries rules are edge-triggered and trace rules are
  suppressed per window, so normal volume stays far below the rate limit of
  about 120 events per minute. A burst beyond the limit is slowed down by the
  `429` backoff.

A PagerDuty outage longer than the retry policy loses the alarms of that
time on this path; each one is traced as `Tracer.AlarmPermanentlyFailed`, and
the alarm history keeps them.

## Security

- The routing key lets anyone open incidents on its service. It is read from a
  file, never written into the configuration, and never traced.
- PagerDuty receives `summary`, rule, source, severity, `scope`, `labels` and
  event IDs, but not `details`. The consumer `filter` decides which alarms
  leave the system, for example `minSeverity: error`.
- The default endpoint uses TLS.

## Testing

This follows the PagerDuty documentation: build a valid event, send it to the
Events API endpoint, expect `202`.

### Unit tests

Property tests in `test/Cardano/Tracer/Test/Alarms/Tests.hs`, using the
existing generators `genEvent` and `genSeverity`:

- the severity mapping covers every severity;
- `payload.summary` has at most 1024 characters, `dedup_key` at most 255;
- `dedup_key` does not change when only `eventId`, `sourceEventId` or
  `raisedAt` change;
- `dedup_key` differs when `ruleId` or a label value differs;
- `classify` maps `202` to delivered, `400` to permanent, and `429` and `503`
  to transient;
- a minimal `pagerduty` consumer entry parses with its defaults,
  `routingKeyFile` is required, and a full entry round-trips through `ToJSON`;
- an empty routing-key file stops the consumer from starting (the key file is
  written with `withTokenFile`);
- two consumers of different types with the same name are rejected.

### Fake Events API

A test starts a local receiver with warp's `testWithApplication`. The receiver
answers the documented `202` body, and the test points a `pagerduty` consumer
at it through `url`. It checks:

- the request method, path and `Content-Type`;
- that there is no `Authorization` header;
- the body fields from the mapping above.

A second case answers `429` first and `202` on the retry. The test suite needs
`wai`, `warp` and `http-types` as additional build dependencies; the library
already depends on all three.

### Live check against PagerDuty

This one is manual. It never runs in CI.

1. In PagerDuty, create a service (or use a test service) and add an
   "Events API V2" integration. Write its integration key to a file and
   export the file name as `PAGERDUTY_ROUTING_KEY_FILE`.
2. Check the key with the request from PagerDuty's documentation:

   ```sh
   curl -X POST https://events.pagerduty.com/v2/enqueue \
     -H 'Content-Type: application/json' \
     -d '{"routing_key": "'"$(cat "$PAGERDUTY_ROUTING_KEY_FILE")"'",
          "event_action": "trigger", "dedup_key": "cardano-tracer-key-check",
          "payload": {"summary": "cardano-tracer key check",
                      "source": "localhost", "severity": "info"}}'
   ```

   Expect `202` and an incident. Close it again by sending
   `"event_action": "resolve"` with the same `dedup_key`.
3. Start `cardano-tracer` with the configuration from step 1 of
   [alarm-system-howto.md](alarm-system-howto.md), with this consumer added
   to `consumers`:

   ```yaml
   - type: pagerduty
     name: pd
     routingKeyFile: /path/to/the/key/file
   ```

   Post the same alarm twice through ingress, as in step 3 of the quick
   start, with two different `sourceEventId` values. Both alarms share the
   `dedup_key` `hermod-recon/chain-growth-42//`. The tracer's own traces must
   show `Tracer.AlarmDelivered` for consumer `pd` twice, and neither
   `Tracer.AlarmRetrying` nor `Tracer.AlarmPermanentlyFailed`.
4. In PagerDuty, expect:
   - one incident;
   - two triggers in its alert log;
   - one notification.
5. Resolve the incident, so that none stays open:

   ```sh
   curl -X POST https://events.pagerduty.com/v2/enqueue \
     -H 'Content-Type: application/json' \
     -d '{"routing_key": "'"$(cat "$PAGERDUTY_ROUTING_KEY_FILE")"'",
          "event_action": "resolve",
          "dedup_key": "hermod-recon/chain-growth-42//"}'
   ```

## Implementation

| Module | Change |
| --- | --- |
| `Cardano.Tracer.Configuration` | constructor `AlarmsConsumerPagerDuty` (`name`, `enabled`, `filter`, `routingKeyFile`, `url`, `queueCapacity`, `retry`), parsed by the generic consumer parser under `type: pagerduty`; the key itself is never part of the configuration, only its file; the name in `wellFormed`'s duplicate-name check |
| `Cardano.Tracer.Handlers.Alarms.PagerDuty` (new, pure) | `pagerDutyEvent :: Text -> AlarmEvent -> Aeson.Value`, `dedupKey :: AlarmEvent -> Text`, `pagerDutySeverity :: SeverityS -> Text`, `defaultPagerDutyUrl` |
| `Cardano.Tracer.Handlers.Alarms.Consumers` | `webhook` and `pagerduty` share one delivery path, parameterised by an `HttpTarget` (URL, headers, body renderer); one call makes one POST and reports a `DeliveryResult`; `classify` accepts any 2xx; `classify` and `retryPolicy` are exported for tests |
| `Cardano.Tracer.Handlers.Alarms.Escalation` | retries, their limit and the trace of every state, for all delivery paths |
| `Cardano.Tracer.Handlers.Alarms.Auth` | export `readTokenFile` |
| `test/Cardano/Tracer/Test/Alarms/Tests.hs` | group `pagerduty`: the unit tests above |
| `test/Cardano/Tracer/Test/Alarms/PagerDutyTests.hs` (new) | the fake Events API tests |

The shell smoke test first carried an optional PagerDuty step. It was dropped
when the smoke test was rewritten in Haskell (`test/alarms-smoke.hs`); the live
check above is manual instead.

Size: the existing library modules grow by about 75 lines, most of it the shared
HTTP worker in `Consumers`; the new module has 100 lines; the tests add about
350 lines. No new library dependency; the test
suite gained `http-types`, `wai` and `warp`, which the library already uses.

## Possible future work

- **Auto-resolve for timeseries rules.** The evaluator knows when a firing
  series clears: the transition from `Active` to `Inactive` in
  `Cardano.Tracer.Handlers.Alarms.TimeseriesRules`. Sending `resolve` would
  need a resolution channel from the evaluator to the consumers. Trace-rule
  and Hermod alarms have no clear signal.
- **Two-way sync** through PagerDuty webhooks: acknowledgements and resolutions
  could be recorded next to the alarm history.
- **Metrics for delivery,** shared with the webhook, as asked for in the alarm
  concept's observability section. Every state of a delivery is traced already.

## Open questions

1. Should an `includeDetails` option allow sending `details` to PagerDuty, for
   teams that accept sending the evidence?
2. Timeseries alarms have an empty `scope`, so `payload.source` falls back to
   `timeseries`. Should a configured label, such as `node_name`, be used instead?
