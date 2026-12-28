# ChangeLog

## NEXT

* Alarm service, off unless the configuration has an `alarms` section.
  Reference in `docs/cardano-tracer.md` (section Alarms), quick start in
  `docs/alarm-system-howto.md`.
  * Producers post alarms over HTTP with bearer tokens read from files;
    submissions are idempotent, and readers page through a history API. The
    history is kept in memory, for 7 days and 100000 alarms unless `retention`
    says otherwise.
  * Trace rules raise alarms for trace messages at or above a severity.
    Timeseries rules evaluate queries on the timeseries store (needs
    `hasTimeseries`), with `forSecs`, `repeatEverySecs`, persisted state and a
    per-query timeout (`limits.timeseriesQueryTimeoutSecs`, default 10 s).
  * Consumers: `log`, `webhook`, `pagerduty` (Events API v2), `file` and
    `stdout` (for tests: it can be made to fail on purpose). Every one but
    `log` is a delivery path, retried by an escalation manager up to a
    per-consumer `retry` policy, with a trace for every state (escalating,
    retrying, delivered, permanently failed, cancelled at shutdown). A delivery
    does not follow redirects.
  * The keys under `alarms` are plain camelCase names. Unknown keys stop the
    tracer at startup, and so does a configuration that could not work: TLS
    without a certificate, a query that does not parse, a URL that is not
    http(s), a reader's filter that no request could satisfy.
  * For local testing, `TIMESERIES_PRELOAD` loads a recorded snapshot file into
    the timeseries store at startup, shifted so the latest sample lands at
    "now".

## 0.5.1 (December 2026)

* Updated to `ouroboros-network-3.0` and `cardano-diffusion-2.0`.
* Standard handles now always use UTF-8 (on Windows also the console code page),
  independent of the system code page or locale.

## 0.5.0 (June 2026)
* Timeseries query endpoint: `POST /timeseries/query` now expects an
  `application/x-www-form-urlencoded` body (Prometheus wire format).
* Timeseries query endpoint: `GET /timeseries/query` added alongside `POST`,
  accepting the same parameters as URL query string.
* Timeseries query endpoint: optional `time=<unix_s>` parameter sets the
  evaluation instant; defaults to server time when omitted.
* New timeseries endpoints:
  - `GET /timeseries/nodes` — list connected node IDs.
  - `GET /timeseries/node/{id}/info` — node info (name, protocol, version,
    commit, start time, system start time) plus `uptimeSeconds`.
  - `GET /timeseries/node/{id}/startup` — node startup info.
  - `GET /timeseries/node/{id}/state` — sync progress.
* Metric names stored in the timeseries are sanitised: `.`, `-`, and spaces
  are replaced with `_`; all other non-alphanumeric, non-underscore characters
  are stripped. This aligns stored names with Prometheus label conventions.
* JSON wire format of query responses aligned with Prometheus conventions
  (see `cardano-timeseries-io` 1.1.0 changelog for details).
* Sanitize `nodeName` string when used as a target directory for log output.
* Remove RTView: the experimental opt-in browser dashboard (`flag rtview`) has been
  removed entirely. The `hasRTView` field is removed from `TracerConfig`. Dependencies that were RTView-only
  are no longer required.

## 0.4.0 (April 2026)
* RTView: Remove monitoring based on the `NodePeers` datapoint, which has been removed
  since Node 10.6.2; fixes the RTView-enabled build.
* Introduce secure communication via HTTPS for EKG and Prometheus metric servers, enabled
  by a new boolean `epForceSSL` in the tracer configuration, per-endpoint.
  The specified port will either speak HTTP or HTTPS depending on the flag.
    "hasEKG":        {"epHost": "127.0.0.1", "epPort": 3100, "epForceSSL": true}
    "hasPrometheus": {"epHost": "127.0.0.1", "epPort": 3200, "epForceSSL": true}
  `warp-tls` run conditionally based on this value.
* Certificates (TLS certs, keys, and (optional) chains field) specified by optional field
  in the tracer configuration.
     "tlsCertificate":
       { "certificateFile": "/path/to/certificate.pem"
       , "certificateKeyFile": "/path/to/key.pem"
       , "certificateChain": ["/path/to/intermediate1.pem", "/path/to/intermediate2.pem"]
       }
* Integrate a timeseries store as a REST API:
   - Tweak ekg-forward to relay node-emanated metrics to the timeseries store
   - The store can be queried, pruned and configured dynamically via the API
   - The store can be pruned periodically by an automatic process (configurable)

## 0.3.6 (November 2025)
* Implement Prometheus HTTP service discovery (SD) under the URL `/targets`
* Add optional config field `"prometheusLabels": { "<labelname>": "<labelvalue>", ... }` for custom labels to be attached with Prometheus SD
* Use `TracerTrace.forMachine` directly instead of going via derived `TracerTrace.toJSON`; remove unused `TracerTrace` JSON instances
* Use proper 'camelCase' for machine-readable `TracerTrace`
* Proper tracing (vs. dumping to stdout) for `showProblemIfAny` and for forwarding connection interruptions
* Remove redundant `runInLoop` in favour of `trace-dispatcher`'s implementation
* Split up journal handler implementation into internal modules `Systemd` and `NoSystemd` (maintenance)

## 0.3.5 (October, 2025)
* Updated to `ekg-forward-1.0`, `ouroboros-network-0.22.3`, `ouroboros-network-api-0.16` and `ouroboros-network-0.22.3`.
* Updated metric names

## 0.3.4 (July, 2025)
* Forwarding protocol supports connections over TCP socket, in addition to Unix domain sockets.

## 0.3.3 (April, 2025)
* Redesigned `Cardano.Tracer.Handlers.Notifications.Timer` interface with IO-actions instead of TVars.
* Removed `cardano-node' as a dependency from `cardano-tracer'. This necessitated moving `NodeInfo`
  (from `cardano-tracer:Cardano.Node.Startup` to `trace-dispatcher:Cardano.Logging.Types.NodeInfo`), `NodePeers`
  (from `cardano-node:Cardano.Node.Tracing.Peers` to `trace-dispatcher:Cardano.Logging.Types.NodePeers`), and
  `NodeStartupInfo` (from `cardano-tracer:Cardano.Node.Startup` to `cardano-node:Cardano.Node.Tracing.NodeStartupInfo.hs`).

## 0.3.2 (March 2025)

* When requesting forwarded metrics, ask for delta to previous request only. New config option `ekgRequestFull` defaults to `false`; set to `true` to revert this behavior.
* Add up-to-date symlink for each log rotation, pointing to the most recent file (`node.json` or `node.log`, depending on the log format).
* Fix: CLI option `--min-log-severity` is now observed correctly.
* Add `metricsNoSuffix` to configuration, which when set removes suffixes like `_int` from metrics names, making them more similar to those in the old system (optional boolean; default: `false`).
* Remove `metricsComp` metric name remapping from configuration.
* Updated to use `ekg-forward-0.9`.

## 0.3.1 (January 22, 2025)

* Fix race condition when querying `NodeInfo` data point, occasionally resulting in fallback `NodeName`s instead of proper ones.
* Updated to `typed-protocols-0.3`.

## 0.3 (September 26, 2024)

* Fix the creation of empty logs.
* Abandon `snap` webserver in favour of `wai`/`warp` for Prometheus and EKG Monitoring.
* Add dynamic routing to EKG stores of all connected nodes.
* Derive URL compliant routes from connected node names (instead of plain node names).
* Remove the requirement of two distinct ports for the EKG backend (changing `hasEKG` config type).
* Improved OpenMetrics compliance of Prometheus exposition; also addresses [issue#5140][i5140].
* Prometheus help annotations can be provided via the new optional config value `metricsHelp`.
* For optional RTView component only: Disable SSL/https connections. Force `snap-server`
  dependency to build with `-flag -openssl`.
* Add JSON responses when listing connected nodes for both Prometheus and EKG Monitoring.
* Fix: actually send `forHuman` rendering output to journald when specified.
* Add consistency check for redundant port values in the config.

## 0.2.4 (August 13, 2024)

* `systemd` is enabled by default. To disable it use the cabal
  flag: `-f -systemd`.
* Put RTView behind a feature flag that is disabled by default. To enable RTView,
  use the cabal flag `-f +rtview`. No change to the service configuration.
* EKG monitoring moved from `threepenny-gui` to direct HTML rendering.
* Drop dependency on package `threepenny-gui` (unless RTView is enabled).
* Restructured modules `Cardano.Tracer.Handlers.RTView.Notifications.*`
  to `Cardano.Tracer.Handlers.Notifications.*`.
* All modules related to notification, SSL, and others moved from the RTView
  namespace.

## 0.2.3 (April 19, 2024)

* The field `rpMaxAgeHours` of `RotationParams` is changed to
  `rpMaxAgeMinutes`. `rpMaxAgeHours` can still be used as a virtual
  field.
* Add `HandleRegistry` to `TracerEnv`, to track handles that have been opened.

## 0.2.2

* Add resource tracing for `cardano-tracer`.
* Add config option: `resourceFreq`.
* Fix benchmark suite.

## 0.2.1

* Updated to `ouroboros-network-0.10`

## 0.2.0

* Updated to `ouroboros-network-0.9.1`

## 0.1.0

Initial version.



[i5140]: https://github.com/IntersectMBO/cardano-node/issues/5140
