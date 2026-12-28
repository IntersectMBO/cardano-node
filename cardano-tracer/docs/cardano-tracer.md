# Cardano Tracer

`cardano-tracer` is a service for logging and monitoring over Cardano nodes. After it is connected to the node, it periodically asks the node for different information, receives it, and handles it.

# Contents

- [Cardano Tracer](#cardano-tracer)
- [Contents](#contents)
- [Introduction](#introduction)
  - [Motivation](#motivation)
  - [Overview](#overview)
- [Build and run](#build-and-run)
- [Configuration](#configuration)
  - [Distributed Scenario](#distributed-scenario)
  - [Local Scenario](#local-scenario)
  - [Forwarding over TCP](#forwarding-over-tcp)
  - [Network Magic](#network-magic)
  - [Requests](#requests)
  - [Logging](#logging)
  - [Logs Rotation](#logs-rotation)
  - [Prometheus](#prometheus)
    - [Prometheus HTTP service discovery](#prometheus-http-service-discovery)
  - [EKG Monitoring](#ekg-monitoring)
  - [Alarms](#alarms)
  - [Verbosity](#verbosity)

# Introduction

## Motivation

Previously, the node handled all the logging by itself. Moreover, it provided monitoring tools as well: two web-servers, for Prometheus and for EKG monitoring page. `cardano-tracer` is a result of _moving_ all logging and monitoring related functionality from the node to a separate service. As a result, the node becomes smaller, more efficient, and simpler.

## Overview

You can think of Cardano node as a **producer** of logging/monitoring information, and `cardano-tracer` as a **consumer** of this information. After the network connection between them is established, `cardano-tracer` periodically asks for such an information, and the node replies with it.

There are 3 kinds of such an information:

> Attention: systemd is enabled by default on Linux. It can be
> disabled manually with a cabal flag: `-f -systemd` when building on
> systems without it.

1. Trace object, which contains different logging data. `cardano-tracer` constantly asks for new trace objects each `N` seconds, receives them and stores them in the log files and/or in Linux `systemd`'s journal.
2. EKG metric, which contains some system metric. Please [read EKG documentation](https://hackage.haskell.org/package/ekg-core) for more info. `cardano-tracer` constantly asks for new EKG metrics each `N` seconds, receives them and displays them using monitoring tools.
3. Data points, which contains arbitrary information about the node. Please note that `cardano-tracer` asks for new data points only by _explicit_ request when it needs it, there is no constant asking.

Please note that `cardano-tracer` can work as an aggregator as well: _one_ `cardano-tracer` process can receive the information from _multiple_ nodes.

# Build and run

Please make sure you have [Nix installed](https://nixos.org/download.html#download-nix).

First of all, go to Nix shell using the following command (from the root of `cardano-node` repository):

```
nix develop
```

Now build and install `cardano-tracer` using the following command:

```
cabal build cardano-tracer && cabal install cardano-tracer --installdir=PATH_TO_DIR --overwrite-policy=always
```

where `PATH_TO_DIR` is a path to a directory where `cardano-tracer` will be copied after building.

Then you can go to `PATH_TO_DIR` and run `cardano-tracer` using the following command:

```
./cardano-tracer --config PATH_TO_CONFIG
```

where `PATH_TO_CONFIG` is a path to your configuration file, please see below an explanation about it. You can find an example of the configuration file in `configuration` subdirectory.

# Configuration

The way how to configure `cardano-tracer` depends on your requirements. There are two basic scenarios:

1. **Distributed** scenario, when `cardano-tracer` is working on one machine, and your nodes are working on another machine(s).
2. **Local** scenario, when `cardano-tracer` and your nodes are working on the same machine.

Distributed scenario is for real-life case: for example, you have `N` nodes working on `N` different AWS-instances, and you want to collect all the logging/monitoring information from these nodes using one `cardano-tracer` process working on your machine.

Local scenario is for testing case: for example, you want to try your new infrastructure from scratch, so you run `N` nodes and one `cardano-tracer` process on your machine.

## Distributed Scenario

This is an example with 3 nodes and one `cardano-tracer`:

```
machine A            machine B            machine C
+-----------------+  +-----------------+  +-----------------+
| node 1          |  | node 2          |  | node 3          |
+-----------------+  +-----------------+  +-----------------+
                ^             ^             ^
                 \            |            /
                  \           |           /
                   v          v          v
                   +---------------------+
                   | cardano-tracer      |
                   +---------------------+
                   machine D
```

The minimalistic configuration file for `cardano-tracer` would be:

```
{
  "networkMagic": 764824073,
  "network": {
    "tag": "AcceptAt",
    "contents": "/tmp/forwarder.sock"
  },
  "logging": [
    {
      "logRoot": "/tmp/cardano-tracer-logs",
      "logMode": "FileMode",
      "logFormat": "ForMachine"
    }
  ]
}
```

The `network` field specifies the way how `cardano-tracer` will be connected to your nodes. Here you see `AcceptAt` tag, which means that `cardano-tracer` works as a server: it _accepts_ network connections by listening the local socket `/tmp/forwarder.sock`. Your nodes work as clients: they _initiate_ network connections using their local sockets. It can be shown like this:

```
machine A                 machine B                 machine C
+----------------------+  +----------------------+  +----------------------+
| node 1               |  | node 2               |  | node 3               |
|      \               |  |      \               |  |      \               |
|       v              |  |       v              |  |       v              |
|  /tmp/forwarder.sock |  |  /tmp/forwarder.sock |  |  /tmp/forwarder.sock |
+----------------------+  +----------------------+  +----------------------+





                          +---------------------+
                          | /tmp/forwarder.sock |
                          |      ^              |
                          |       \             |
                          |      cardano-tracer |
                          +---------------------+
                          machine D
```

To establish the real network connections between your machines, you need SSH forwarding:

```
machine A                 machine B                 machine C
+----------------------+  +----------------------+  +----------------------+
| node 1               |  | node 2               |  | node 3               |
|      \               |  |      \               |  |      \               |
|       v              |  |       v              |  |       v              |
|  /tmp/forwarder.sock |  |  /tmp/forwarder.sock |  |  /tmp/forwarder.sock |
+----------------------+  +----------------------+  +----------------------+
                       ^             ^              ^
                        \            |             /
                        SSH         SSH           SSH
                          \          |           /
                           v         v          v
                          +---------------------+
                          | /tmp/forwarder.sock |
                          |      ^              |
                          |       \             |
                          |      cardano-tracer |
                          +---------------------+
                          machine D
```

The idea of SSH forwarding is simple: we do connect not the processes directly, but their network endpoints instead. You can think of it as a network channel from the local socket on one machine to the local socket on another machine:

```
machine A                                            machine D
+----------------------------------+                 +------------------------------------------+
| node 1 --> /tmp/forwarder.sock <-|---SSH channel---|-> /tmp/forwarder.sock <-- cardano-tracer |
+----------------------------------+                 +------------------------------------------+
```

So neither your nodes nor `cardano-tracer` know anything about SSH, they only know about their local sockets. But because of SSH forwarding mechanism they work together from different machines. And since you already have your SSH credentials, the connection between your nodes and `cardano-tracer` will be secure.

Please note that the path `/tmp/forwarder.sock` is just an example. You can use any other name in any other directory where you have read/write permissions.

So, to connect `cardano-node` working on machine `A` with `cardano-tracer` working on machine `D`, run this command on machine `A`:

```
ssh -nNT -L /tmp/forwarder.sock:/tmp/forwarder.sock -o "ExitOnForwardFailure yes" john@109.75.33.121
```

where:

- `/tmp/forwarder.sock` is a path to the local socket on machine `A` _and_ a path to the local socket on machine `D`,
- `john` is a user name you use to login on machine `D`,
- `109.75.33.121` is an IP-address of machine `D`.

Now run the same command on machines `B` and `C` to connect corresponding nodes with the same `cardano-tracer` working on machine `D`.

Please note that your nodes working on machines `A`, `B` and `C` should specify paths `/tmp/forwarder.sock` using node's CLI-parameter `--tracer-socket-path-connect` or `--tracer-socket-path-accept` (see explanation below). There is another CLI-parameter `--socket-path` as well, but it's **not** related to `cardano-tracer`.

### Important

Please make sure you run `ssh`-command **before** you start your node. Since `ssh` creates the channel and `cardano-node` uses that channel, you should _create_ it before _using_ it.

## Local Scenario

As was mentioned above, local scenario is for testing, when your nodes and `cardano-tracer` are working on the same machine. In this case all these processes can see the same local sockets directly, so we don't need `ssh`. The configuration file for 3 local nodes would look like this:

```
{
  "networkMagic": 764824073,
  "network": {
    "tag": "AcceptAt",
    "contents": "/tmp/forwarder.sock"
  },
  "logging": [
    {
      "logRoot": "/tmp/cardano-tracer-logs",
      "logMode": "FileMode",
      "logFormat": "ForMachine"
    }
  ]
}
```

As you see, it is the same configuration file: the `cardano-tracer` works as a server: it _accepts_ network connections by listening the local socket `/tmp/forwarder.sock`. Your local nodes work as clients: they _initiate_ network connections using the _same_ local socket `/tmp/forwarder.sock`.

There is another way to connect `cardano-tracer` to your nodes: the `cardano-tracer` can work as _initiator_, this is an example of configuration file:

```
{
  "networkMagic": 764824073,
  "network": {
    "tag": "ConnectTo",
    "contents": [
      "/tmp/cardano-node-1.sock"
      "/tmp/cardano-node-2.sock"
      "/tmp/cardano-node-3.sock"
    ]
  },
  "logging": [
    {
      "logRoot": "/tmp/cardano-tracer-logs",
      "logMode": "FileMode",
      "logFormat": "ForMachine"
    }
  ]
}
```

As you see, the tag in `network` field is `ConnectTo` now, which means that `cardano-tracer` works as a client: it _establishes_ network connections with your local nodes via the local sockets `/tmp/cardano-node-*.sock`. In this case each socket is used by a particular node.

`AcceptAt` and `ConnectTo` are mirrored by the reciprocal CLI option on the node `--tracer-socket-path-connect` / `--tracer-socket-path-accept`. If you choose one on the node, you choose the opposite on the tracer. This only makes a difference to which entity initiates the handshake; after the handshake the configuration is identical

Please use `ConnectTo`-based scenario only if you really need it. Otherwise, it is **highly recommended** to use `AcceptAt`-based scenario. The reason is easier maintenance. Suppose you have 3 working nodes, and they are connected to the same `cardano-tracer`. And then you want to connect 4-th node to it. If `cardano-tracer` is configured using `AcceptAt`, you shouldn't change its configuration - you just connect your 4-th node to it. But if `cardano-tracer` is configured using `ConnectTo`, you should add path to 4-th socket in its configuration file and then restart `cardano-tracer` process.

## Forwarding over TCP

In addition to forwarding over sockets, forwarding over TCP/IP is supported. In both cases, the 'forwarding protocol' is identical. For TCP forwarding, adjust the following (only showing the `AcceptAt` scenario here):

Change node CLI option:
```bash
--tracer-socket-network-connect 10.0.0.2:34567
```

Adjust value for `network` in `cardano-tracer`'s configuration:
```yaml
network:
  tag: AcceptAt
  contents: "0.0.0.0:34567"
```

In this example, `cardano-tracer` listens on port 34567. Nodes can connect via IPv4 for forwarding, with `10.0.0.2` being `cardano-tracer`'s IP in that example.

### Important

On same-host setups sockets are always preferable due to **less overhead and better performance**. On multi-host setups, socket connection via SSH tunnels is always preferable due to **increased security**.

Use TCP forwarding **if and only if** you control each and every aspect of the environment, such as port mapping or firewalls, or virtual network setup - the 'forwarding protocol' does not implement encrypting traffic nor authentication methods.



## Network Magic

The field `networkMagic` specifies the value of network magic. It is an integer constant from the genesis file, the node uses this value for the network handshake with peers. Since `cardano-tracer` should be connected to the node, it needs that network magic.

The value from the example above, `764824073`, is taken from the Shelley genesis file for [Mainnet](https://book.world.dev.cardano.org/environments.html). Please take this value from the genesis file your nodes are launched with.

## Requests

The optional field `loRequestNum` specifies the number of log items that will be requested from the node. For example, if `loRequestNum` is `10`, `cardano-tracer` will constantly ask 10 log items in one request. This value is useful for reducing the network traffic: it is possible to ask 50 log items in one request or ask them in 50 requests one at a time. Please note that if `loRequestNum` is bigger than the real number of log items in the node, all these items will be returned immediately. For example, if `cardano-tracer` asks 50 log items but the node has only 40 log items _in this moment of time_, these 40 items will be returned, there is no waiting for additional 10 items.

The optional field `ekgRequestFreq` specifies the period of how often EKG metrics will be requested, in seconds. For example, if `ekgRequestFreq` is `1`, `cardano-tracer` will ask for new EKG metrics every second. Please note that there is no limit as `loRequestNum`, so every request returns _all_ the metrics the node has _in this moment of time_.

There are default values for `loRequestNum` and `ekgRequestFreq`, so if you are not sure - please remove these fields from your configuration file to use default values.

## Logging

Logging is one of the most important features of `cardano-tracer`. The field `logging` describes logging parameters:

```
"logging": [
  {
    "logRoot": "/tmp/cardano-tracer-logs",
    "logMode": "FileMode",
    "logFormat": "ForMachine"
  }
]
```

The field `logRoot` specifies the path to the root directory. This directory will contain all the subdirectories with the log files inside. Please remember that each subdirectory corresponds to the particular node. If the root directory does not exist, it will be created.

This is an example of log structure:

```
/rootDir
   /subdirForNode0
      node-2021-11-25T10-06-52.json
      node.json -> /rootDir/subdirForNode0/node-2021-11-25T10-06-52.json
```

In this example, `subdirForNode0` is a subdirectory containing log files with items received from the node `0`. And `node-2021-11-25T10-06-52.json` is the _current_ log: it means that currently `cardano-tracer` is writing items in this log file, via symbolic link `node.json`.

The field `logMode` specifies logging mode. There are two possible modes: `FileMode` and `JournalMode`. `FileMode` is for storing logs to the files, `JournalMode` is for storing them in `systemd`'s journal. Please note that if you choose `JournalMode`, the field `logRoot` will be ignored.

The field `logFormat` specifies the format of logs. There are two possible modes: `ForMachine` and `ForHuman`. `ForMachine` is for JSON format, `ForHuman` is for human-friendly text format. The latter also implies the file endings change to `.log`, and the symbolic link is named `node.log`.  

Please note that `logging` field accepts the list, so you can specify more than one logging section. For example, for both log formats:

```
"logging": [
  {
    "logRoot": "/tmp/cardano-tracer-logs-json",
    "logMode": "FileMode",
    "logFormat": "ForMachine"
  },
  {
    "logRoot": "/tmp/cardano-tracer-logs-text",
    "logMode": "FileMode",
    "logFormat": "ForHuman"
  }
]
```

In this case log items will be written in JSON format (in `.json`-files) as well as in text format (in `.log`-files).

## Logs Rotation

An optional field `rotation` describes parameters for log rotation. Please note that if you skip this field, all the log items will be stored in one single file, and usually it's not what you want. These are rotation parameters:

```
"rotation": {
  "rpFrequencySecs": 30,
  "rpKeepFilesNum": 3,
  "rpLogLimitBytes": 50000,
  "rpMaxAgeHours": 1
}
```

The field `rpFrequencySecs` specifies rotation period, in seconds. In this example, `rpFrequencySecs` is `30`, which means that rotation check will be performed every 30 seconds.

The field `rpLogLimitBytes` specifies the maximum size of the log file, in bytes. In this example, `rpLogLimitBytes` is `50000`, which means that once the size of the current log file is 50 KB, the new log file will be created.

The field `rpKeepFilesNum` specifies the number of the log files that will be kept. In this example, `rpKeepFilesNum` is `3`, which means that 3 _last_ log files will always be kept.

The fields `rpMaxAgeMinutes`, `rpMaxAgeHours` specify the lifetime of the log file, in minutes, or hours. In this example, `rpMaxAgeHours` is `1`, which means that each log file will be kept for 1 hour only. After that, the log file is treated as outdated and will be deleted. Please note that N _last_ log files (specified by `rpKeepFilesNum`) will be kept even if they are outdated. If both fields are specified, `rpMaxAgeMinutes` takes precedence.

## Prometheus

At top-level route `/` Prometheus gives a list of connected nodes.

The responses are either human-readable names (HTML) with clickable
links, or JSON mapping from connected node names to relative URLs,
depending on desired content type (`Accept:` header of the request).

The routes dynamically depend on the connected nodes, the node names
are [sluggified](https://hackage.haskell.org/package/slugify).

The optional field `hasPrometheus` specifies the host and port of the
web page with Prometheus metrics. For example:

```
"hasPrometheus": {
  "epHost": "127.0.0.1",
  "epPort": 3200
}
```

With this example, the list of clickable identifiers of connected
nodes will be available at `http://127.0.0.1:3200`, such as:

```
* 127.0.0.1:30004
* 127.0.0.1:30001
* 127.0.0.1:30005
* 127.0.0.1:30000
* 127.0.0.1:30003
* 127.0.0.1:30002
* TxGenerator
```

Clicking an identifier will take you to its monitoring page. For
example clicking on `127.0.0.1:30004` displays the monitoring metrics
at `http://localhost:3200/12700130004`.

Sending a HTTP GET request with a JSON Accept header gives the metrics
of the top-level route, or identifier as JSON. `jq '.'` pretty-prints
the JSON object.

```
$ curl --silent -H "Accept: application/json" '127.0.0.1:3200' | jq '.'
{
  "127.0.0.1:30000": "/12700130000",
  "127.0.0.1:30001": "/12700130001",
  "127.0.0.1:30002": "/12700130002",
  "127.0.0.1:30003": "/12700130003",
  "127.0.0.1:30004": "/12700130004",
  "127.0.0.1:30005": "/12700130005",
  "TxGenerator": "/txgenerator"
}
```

Prometheus uses the text-based exposition format, complete with `# TYPE` and `# HELP` annotations. The latter ones have to be provided by the `metricsHelp` config value (see below).  

The output should be [OpenMetrics](https://github.com/OpenObservability/OpenMetrics/blob/main/specification/OpenMetrics.md#text-format) compliant. Example snippet:

```
$ curl '127.0.0.1:3200/12700130004'
# TYPE Mem_resident_int gauge
# HELP Mem_resident_int Kernel-reported RSS (resident set size)
Mem_resident_int 103792640
# TYPE rts_gc_max_bytes_used gauge
rts_gc_max_bytes_used 5811512
# TYPE rts_gc_gc_cpu_ms counter
rts_gc_gc_cpu_ms 50
# TYPE RTS_gcMajorNum_int gauge
# HELP RTS_gcMajorNum_int Major GCs
RTS_gcMajorNum_int 4
# TYPE rts_gc_par_avg_bytes_copied gauge
rts_gc_par_avg_bytes_copied 0
# TYPE rts_gc_num_bytes_usage_samples counter
rts_gc_num_bytes_usage_samples 4
# TYPE remainingKESPeriods_int gauge
remainingKESPeriods_int 62
# TYPE rts_gc_bytes_copied counter
rts_gc_bytes_copied 17114384
# TYPE nodeCannotForge_int gauge
# HELP nodeCannotForge_int How many times was this node unable to forge [a block]?
# EOF
```

Passing metric help annotations to the service can be done in the config file, either as a key-value map from metric name to help text, or as a separate JSON file containing such a map.
The system's internal metric names have to be used as keys (cf. [metrics documentation](https://github.com/input-output-hk/cardano-node-wiki/blob/main/docs/new-tracing/tracers_doc_generated.md#metrics)).
```
"metricsHelp": "path/to/key-value-map.json"
```
or
```
"metricsHelp": {
  "Mem.resident": "Kernel-reported RSS (resident set size)",
  "RTS.gcMajorNum": "Major GCs",
  "nodeCannotForge": "How many times was this node unable to forge [a block]?"
}
```

### Prometheus HTTP service discovery

The `/targets` path can be used for Prometheus HTTP service discovery. This lets
Prometheus dynamically discover all connected nodes, and scrape their metrics.
Below is a minimal example of a corresponding job definition that goes into the
`prometheus.yml` configuration:

```yaml
  - job_name: "cardano-tracer"
    http_sd_configs:
      - url: 'http://127.0.0.1:3200/targets'    # <-- Your cardano-tracer's real hostname:prometheus port
```

Each target will have a label `node_name` which corresponds to the `TraceOptionNodeName` setting in the respective node config.

In `cardano-tracer`'s config, you can optionally provide additional labels to be attached to *all* targets
(default is no additional labels):
```json
  "prometheusLabels": {
      "<labelname>": "<labelvalue>", ...
    }
```

## EKG Monitoring

At top-level route `/` EKG gives a list of connected nodes.

The responses are either human-readable names (HTML) with clickable
links, or JSON mapping from connected node names to relative URLs,
depending on desired content type (`Accept:` header of the request).

The routes dynamically depend on the connected nodes, the node names
are [sluggified](https://hackage.haskell.org/package/slugify).

The optional field `hasEKG` specifies the host and port of the web
page with EKG metrics. For example:

```
"hasEKG": {
  "epHost": "127.0.0.1",
  "epPort": 3100
}
```

With this example, the list of clickable identifiers of connected
nodes will be available at `http://127.0.0.1:3100`, such as:

```
* 127.0.0.1:30004
* 127.0.0.1:30001
* 127.0.0.1:30005
* 127.0.0.1:30000
* 127.0.0.1:30003
* 127.0.0.1:30002
* TxGenerator
```

Clicking an identifier will take you to its monitoring page. For
example clicking on `127.0.0.1:30004` displays the monitoring metrics
at `http://localhost:3100/12700130004`.

Sending a HTTP GET request with a JSON Accept header gives the metrics
of an identifier as JSON. `jq '.'` pretty-prints the JSON object.

```
$ curl --silent -H 'Accept: application/json' '127.0.0.1:3100/12700130004' | jq '.'
{
  "ChainSync": {
    "HeadersServed_counter": {
      "type": "c",
      "val": 24
    }
  },
  "Mem": {
    "resident_int": {
      "type": "g",
      "val": 91877376
    }
  },
  "RTS": {
    "alloc_int": {
      "type": "g",
      "val": 1014189896
    },
```

## Alarms

The optional field `alarms` turns on the alarm service. An alarm is a one-shot event: a rule, a severity and a summary, with no acknowledged or resolved state. Alarms come from three sources:

1. **Producers**, such as a Hermod ReCon bridge, post alarms to an HTTP endpoint.
2. **Trace rules** raise an alarm for trace messages at or above a severity.
3. **Timeseries rules** evaluate a query against the timeseries store.

`cardano-tracer` stores every alarm in a history that readers can query, and passes it on to the configured consumers: the log, a file, a webhook, or PagerDuty. Operators who just want to turn it on will find a walkthrough in [alarm-system-howto.md](./alarm-system-howto.md); the design behind it is in [alarm-system-concept.md](./alarm-system-concept.md).

The keys inside `alarms` are plain camelCase names. Only the endpoint keeps the keys it has everywhere else in this configuration (`epHost`, `epPort`, `epForceSSL`).

`cardano-tracer` checks every key in `alarms` when it starts. An unknown key stops it with the location of the key, for example:

```
Invalid tracer's configuration: AesonException "Error in $.alarms.consumers[0].filter: parsing Cardano.Tracer.Configuration.AlarmFilterConfig(AlarmFilterConfig) failed, unknown fields: [\"minSeverty\"]"
```

### Example

```
"alarms": {
  "endpoint": {
    "epHost": "0.0.0.0",
    "epPort": 3210,
    "epForceSSL": true
  },
  "retention": {
    "maxAgeSecs": 604800,
    "maxEvents": 100000
  },
  "authentication": {
    "producers": [
      {
        "name": "hermod-mainnet",
        "tokenFile": "/run/secrets/hermod-alarm-token",
        "source": "hermod-recon"
      }
    ],
    "readers": [
      {
        "name": "dashboard",
        "tokenFile": "/run/secrets/dashboard-alarm-token",
        "allowHistory": true,
        "filter": { "minSeverity": "warning" }
      }
    ]
  },
  "consumers": [
    { "type": "log", "name": "audit-log" },
    {
      "type": "pagerduty",
      "name": "oncall",
      "filter": { "minSeverity": "error" },
      "routingKeyFile": "/run/secrets/pagerduty-routing-key"
    }
  ],
  "traceRules": [
    { "ruleId": "error-traces", "threshold": "error" }
  ]
}
```

`epForceSSL` needs the top-level field `tlsCertificate`:

```
"tlsCertificate": {
  "certificateFile": "/etc/cardano-tracer/cert.pem",
  "certificateKeyFile": "/etc/cardano-tracer/key.pem"
}
```

The file [`configuration/alarms-example.json`](../configuration/alarms-example.json) is a smaller, local demo configuration with an open producer. Its reader's token file, `/tmp/cardano-tracer-alarms-demo/reader.token`, must exist and hold a token before `cardano-tracer` starts.

### Endpoint and TLS

The required field `endpoint` gives the host and port of the alarm HTTP endpoint. Its port must differ from the ports of the other services.

| `epForceSSL` | `tlsCertificate` | `allowHttp` | Result |
| --- | --- | --- | --- |
| absent or `false` | any | any | plain HTTP |
| `true` | set | any | HTTPS |
| `true` | not set | absent or `false` | `cardano-tracer` does not start |
| `true` | not set | `true` | plain HTTP, with a `Tracer.MissingCertificate` warning |

With plain HTTP, bearer tokens cross the network in clear text. Use it only on `127.0.0.1` or behind a reverse proxy that terminates TLS.

### Credentials

The required field `authentication` has two required lists: producers (`producers`) and readers (`readers`). Either list may be empty, but not both.

A producer has:

- `name`: a name for the operator; it appears in the traced configuration only;
- `tokenFile`: a file holding its bearer token;
- `source`: the source recorded on every alarm it posts. A request cannot choose its own source. `trace` and `timeseries` are not allowed: they are the sources of the built-in rules.

A reader has:

- `name`: a name for the logs; `Tracer.AlarmHistoryRead` carries it;
- `tokenFile`: a file holding its bearer token;
- `allowHistory`: whether it may read the history (default `false`);
- `filter`: an optional [filter](#filters) that limits what it may read. It may hold `source`, `ruleId` and `minSeverity`, but not `scope` or `labels`: a history request cannot select those.

Token files are read once at startup and stripped of surrounding whitespace. A missing or empty file stops `cardano-tracer`, and so does a token that two producers, or two readers, share. Clients send the token as `Authorization: Bearer <token>`.

**Open producer.** A producer without `tokenFile` (absent or `null`) is the open producer: requests with no `Authorization` header are accepted as coming from it. Only one producer may be open, and only with `"allowOpenProducer": true`. A request that carries a wrong token is still rejected.

### Retention and limits

The history is kept in memory.

- `retention` limits it by age (`maxAgeSecs`, counted from when `cardano-tracer` received the alarm) and by count (`maxEvents`). Without `retention`, alarms are kept for 7 days (`maxAgeSecs` 604800) and at most 100000 of them (`maxEvents`). A `retention` object needs at least one of the two, and neither may be 0; a limit that is left out does not apply. Pruning runs every 60 seconds, so the count can briefly exceed `maxEvents`. The limits count alarms, not bytes.
- Retention is also how long a `sourceEventId` is remembered: once an alarm is pruned, posting the same `sourceEventId` again creates a new alarm.
- `limits.maxEventBytes` limits the size of a posted alarm (default 262144 bytes). A larger request gets `400`.
- `limits.timeseriesQueryTimeoutSecs` limits how long one [timeseries rule](#timeseries-rules)'s query may run, from 1 to 86400 seconds (default 10). A query that runs longer is abandoned and traced as `Tracer.AlarmTimeseriesEvalFailed`; the rule tries again at its next evaluation.

### Filters

A consumer's `filter` and a reader's `filter` have the same fields. Every field is optional, and an alarm must match all the fields that are given:

- `source`: the alarm's source;
- `ruleId`: the alarm's rule;
- `minSeverity`: the lowest severity that matches;
- `scope`, `labels`: maps that the alarm's `scope` or `labels` must contain (consumers only).

A filter with no fields matches every alarm. Severities are `debug`, `info`, `notice`, `warning`, `error`, `critical`, `alert` and `emergency`, in lowercase.

### Consumers

The required field `consumers` lists the consumers; the list may be empty. Every consumer has a `type`, a unique `name`, an optional `filter`, and `enabled` (default `true`).

| `type` | Fields | What it does |
| --- | --- | --- |
| `log` | — | traces each matching alarm as `Tracer.AlarmDispatched` |
| `webhook` | `url` (required), `bearerTokenFile`, `queueCapacity` (default 1000), `retry` | POSTs the alarm's JSON to `url`, with `Authorization: Bearer` and the token from `bearerTokenFile` if given |
| `pagerduty` | `routingKeyFile` (required), `url` (default `https://events.pagerduty.com/v2/enqueue`), `queueCapacity` (default 1000), `retry` | sends a PagerDuty Events API v2 `trigger`, as described in [alarm-pagerduty-sync.md](alarm-pagerduty-sync.md) |
| `file` | `path` (required), `queueCapacity` (default 1000), `retry` | appends the alarm's JSON to `path`, one line per alarm; the file is opened for each alarm, so it can be rotated |
| `stdout` | `queueCapacity` (default 1000), `retry`, `failTransient`, `failPermanent` | for tests and trials: prints the alarm's JSON on standard output, one line per alarm. With `failPermanent: true` every attempt fails and is not retried; with `failTransient: n` the consumer's first `n` attempts, counted over all alarms, fail and may be retried |

Every type but `log` is a delivery path. An alarm is escalated to each path whose filter it matches, and each path handles it on its own:

- The path makes one attempt. For `webhook` and `pagerduty`, any `2xx` response counts as delivered; `429`, `5xx` and network errors may pass later, other `4xx` responses will not. A redirect (`3xx`) is not followed and will not pass either: `url` has to be the endpoint itself. For `file`, a failed write may pass later.
- An attempt that has no result after 60 seconds counts as a failure that may pass later.
- A failure that may pass later is retried after a wait: the first wait is `initialBackoffSecs`, each further one twice as long, up to `maxBackoffSecs`, and there are at most `maxAttempts` attempts in all. An `initialBackoffSecs` above the type's default `maxBackoffSecs` raises the longest wait to it, unless `maxBackoffSecs` is given as well.
- Any other failure, or the failure of the last attempt, is permanent for that path.
- A path holds at most `queueCapacity` alarms that are not finished yet; one more fails at once, with the reason `queue full`.
- When `cardano-tracer` stops, the alarms that are not finished are cancelled.

A path makes one attempt at a time, and an alarm that waits for a retry does not hold up newer ones. The optional object `retry` has the fields `maxAttempts` (1 to 100), `initialBackoffSecs` (at least 1) and `maxBackoffSecs` (at least `initialBackoffSecs`); each one left out has the default of the type:

| `type` | `maxAttempts` | `initialBackoffSecs` | `maxBackoffSecs` |
| --- | --- | --- | --- |
| `webhook` | 8 | 1 | 60 |
| `pagerduty` | 12 | 1 | 300 |
| `file` | 3 | 1 | 10 |
| `stdout` | 3 | 1 | 10 |

Every change of an alarm's state on a path is traced: `Tracer.AlarmEscalating` when the path takes it, `Tracer.AlarmRetrying` after each failed attempt that is retried, then one of `Tracer.AlarmDelivered`, `Tracer.AlarmPermanentlyFailed` and `Tracer.AlarmCancelled`. A finished state is kept for `escalation.keepFinishedSecs` seconds (default 3600), and a path keeps at most `queueCapacity` of them.

A webhook's token goes into the file named by `bearerTokenFile`; a `bearerToken` field stops `cardano-tracer`, because the configuration is traced at startup. For the same reason a `url` should not carry a secret in its path or query. Token and routing-key files are read at startup, even for a consumer with `"enabled": false`.

### Trace rules

The optional field `traceRules` lists rules over the trace messages that nodes forward:

- `ruleId` (required);
- `threshold` (required): the lowest severity that raises an alarm;
- `summary`: the alarm's summary;
- `suppressForSecs`: the length of the suppression window, at least 1 (default 300);
- `labels`: added to every alarm of the rule.

The alarm has source `trace` and the message's own severity. Its `scope.nodeId` is the node's name, and `labels.namespace` the message's namespace. All matches from one node, namespace and severity within one window become a single alarm; a higher severity in the same window raises its own alarm.

The windows are fixed and aligned to the clock, not started by an alarm: with `suppressForSecs: 300` they begin at every full five minutes of the message's own timestamp. Two matches a few seconds apart, one before such a boundary and one after it, therefore raise two alarms.

### Timeseries rules

The optional field `timeseriesRules` lists rules over the timeseries store. **They need `hasTimeseries`**: without it `cardano-tracer` does not start.

- `ruleId` (required);
- `severity` (required);
- `query` (required): a `cardano-timeseries-io` query that returns booleans, or a comparison such as `m now > 200` that returns the series for which it holds. A query that does not parse stops `cardano-tracer`;
- `evaluateEverySecs` (required): seconds between evaluations, from 1 to 86400;
- `forSecs`: seconds the condition must hold before the first alarm (default 0);
- `repeatEverySecs`: seconds between reminder alarms while the condition still holds (default: no reminders);
- `summary`, `labels`.

Each series alarms on its own, and its labels are added to the alarm's `labels`. The alarm has source `timeseries`. When the condition stops holding and later holds again, a new alarm is raised. All durations are whole seconds. [grafana-alerts-as-timeseries-rules.md](grafana-alerts-as-timeseries-rules.md) has example rules.

As in a Prometheus alert expression, every series that the query returns counts as "condition holds". A query without a comparison, such as `m now`, therefore alarms for every series of `m`.

A series without a recent sample counts as "condition does not hold". A metric name that the store has never received, however, makes the query fail with `Undefined name`, at every evaluation until a node forwards that metric; the query `metrics` lists the names the store holds.

The optional field `timeseriesStatePath` names a JSON file in which the rules keep their state, so that a restart does not raise the same alarms again. A file that cannot be read is treated as no state. Errors while evaluating a rule or writing this file, and queries that run longer than `timeseriesQueryTimeoutSecs`, are traced as `Tracer.AlarmTimeseriesEvalFailed`.

For local testing, the environment variable `TIMESERIES_PRELOAD` loads a recorded snapshot file into the timeseries store at startup; see [timeseries-alarm-testing.md](timeseries-alarm-testing.md#replaying-recorded-metrics).

### HTTP API

A producer posts an alarm:

```
$ curl -H "Authorization: Bearer $(cat producer.token)" \
       -H 'Content-Type: application/json' \
       -d '{"sourceEventId": "chain-growth-42:1765101600",
            "raisedAt": "2025-12-07T10:00:00Z",
            "ruleId": "chain-growth-42",
            "severity": "critical",
            "summary": "Chain did not grow within the expected interval",
            "labels": {"team": "node-operations"}}' \
       https://127.0.0.1:3210/alarms/v1/events
{"created":true,"eventId":"1765101540123-17","receivedAt":"2025-12-07T10:00:00.412Z"}
```

`sourceEventId`, `raisedAt`, `ruleId`, `severity` and `summary` are required; `scope` and `labels` (string maps) and `details` (any JSON) are optional. Together with the producer's source, `sourceEventId` identifies the alarm, so a producer can safely retry.

| Response | Meaning |
| --- | --- |
| `201` | a new alarm; it is passed to the consumers |
| `200` | this `sourceEventId` was already accepted; it is not passed on again (`"created": false`) |
| `400` | invalid JSON, a missing field, an unknown severity, or a request larger than `maxEventBytes` |
| `401` | no token, or a token that is not a producer's |

A reader reads the history:

```
$ curl -H "Authorization: Bearer $(cat reader.token)" \
       'https://127.0.0.1:3210/alarms/v1/events?minSeverity=warning&limit=100'
{"events":[...],"nextCursor":"1765101540123017"}
```

The query parameters are `after` (a cursor), `limit` (default 100, at most 1000; a larger value is cut to 1000), `source`, `ruleId` and `minSeverity`. To read the next page, pass `nextCursor` as `after`; it is `null` when the page is empty. Cursors grow across restarts of `cardano-tracer`: a reader that kept a cursor from before a restart gets every alarm stored since. Each event has `schemaVersion`, `eventId`, `sourceEventId`, `raisedAt`, `receivedAt`, `source`, `ruleId`, `severity`, `summary`, `scope`, `labels` and `details`.

The request must be at least as narrow as the reader's `filter`: it has to repeat the filter's `source` and `ruleId`, and ask for a `minSeverity` at least as high.

| Response | Meaning |
| --- | --- |
| `200` | a page of the history |
| `400` | an unknown query parameter, or a `minSeverity`, `after` or `limit` that cannot be read |
| `401` | no token, or a token that is not a reader's |
| `403` | the reader has no `allowHistory`, or the request is wider than the reader's `filter` |

Other paths get `404`.

### Startup checks

`cardano-tracer` does not start when the `alarms` configuration has:

- an unknown key;
- no producer and no reader;
- more than one open producer, or an open producer without `"allowOpenProducer": true`;
- a producer with the source `trace` or `timeseries`;
- two producers, or two readers, with the same token;
- a reader whose `filter` has `scope` or `labels`;
- two consumers with the same name;
- an `epHost` that is empty, or a port used by another service;
- `epForceSSL` without a `tlsCertificate`, unless `allowHttp` is `true`;
- a `retention` with neither `maxAgeSecs` nor `maxEvents`, or with one of them 0;
- a `tokenFile`, `bearerTokenFile` or `routingKeyFile` that is missing or empty;
- a webhook with a `bearerToken` field;
- a `webhook` or `pagerduty` `url` that is not an http(s) URL;
- a `file` consumer's `path` that cannot be opened for appending;
- a `timeseriesQueryTimeoutSecs` outside 1 to 86400;
- a consumer's `retry` with `maxAttempts` outside 1 to 100, an `initialBackoffSecs` of 0, or a `maxBackoffSecs` below `initialBackoffSecs`;
- a `queueCapacity` below 1, or a negative `failTransient`;
- two trace rules, or two timeseries rules, with the same `ruleId`;
- a trace rule with a `suppressForSecs` of 0;
- timeseries rules without `hasTimeseries`, with an `evaluateEverySecs` outside 1 to 86400, or with a `query` that does not parse.

### Traces

| Namespace | Severity | Meaning |
| --- | --- | --- |
| `Tracer.StartedAlarms` | Info | the alarm endpoint started |
| `Tracer.AlarmAccepted` | Info | a new alarm was stored |
| `Tracer.AlarmDuplicate` | Debug | an alarm was posted again |
| `Tracer.AlarmRejected` | Warning | a request was too large or invalid |
| `Tracer.AlarmDispatched` | Info | the `log` consumer traced an alarm |
| `Tracer.AlarmEscalating` | Info | a delivery path took an alarm |
| `Tracer.AlarmRetrying` | Warning | an attempt failed and will be retried; with the attempt, `maxAttempts`, the wait and the reason |
| `Tracer.AlarmDelivered` | Info | a path delivered an alarm; with the number of attempts |
| `Tracer.AlarmPermanentlyFailed` | Error | a path gave up on an alarm; with the number of attempts (0 for `queue full`) and the reason |
| `Tracer.AlarmCancelled` | Warning | `cardano-tracer` stopped before a path finished an alarm |
| `Tracer.AlarmHistoryRead` | Info | a reader read the history |
| `Tracer.AlarmTimeseriesEvalFailed` | Warning | a timeseries rule could not be evaluated or timed out, or its state could not be saved |

Requests rejected with `401` are not traced.

### Current limitations

- The history is in memory: a restart loses it.
- A history request cannot select by `scope` or `labels`.
- There are no request rate limits.
- An alarm is never resolved: PagerDuty incidents, for one, are closed in PagerDuty.

## Verbosity

The optional field `verbosity` specifies the verbosity level for the `cardano-tracer` itself. There are 3 levels:

1. `Minimum` - `cardano-tracer` will work as silently as possible.
2. `ErrorsOnly` - messages about problems will be shown in standard output.
3. `Maximum` - all the messages will be shown in standard output. **Caution**: the number of messages can be huge.

Please note that if you skip this field, `ErrorsOnly` verbosity will be used by default.
