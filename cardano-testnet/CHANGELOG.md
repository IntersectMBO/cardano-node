# Changelog for cardano-testnet

## 11.6.0 -- 2026-12-23

- Bumped `cardano-api` to 11.15, `cardano-cli` to 11.10 and `ouroboros-consensus` to 6.1.
  (breaking)
  [PR 6820](https://github.com/IntersectMBO/cardano-node/pull/6820)

## 11.5.0 -- 2026-12-20

- Bumped `cardano-api` to 11.14, `cardano-cli` to 11.9, `cardano-config` to 4.0, `ouroboros-network` to 3.0 and `cardano-diffusion` to 2.0.
  (compatible)
  [PR 6805](https://github.com/IntersectMBO/cardano-node/pull/6805)

- `cardano-testnet status` also shows the era, the epoch and the slot in the epoch, what is in the mempool of each node, how many blocks each node is behind, the log files of each node that does not answer, and a warning about nodes on a fork; the whole check can now take up to twice the `--timeout` value; its JSON output has new fields and schema version 2, so check it against the version 2 schema, and set the new fields when building `StatusReport` or `NodeProbeResult` values.
  (feature, breaking)
  [PR 6770](https://github.com/IntersectMBO/cardano-node/pull/6770)

- The cardano-testnet library exposes two new functions from Testnet.Signal: pauseProcess suspends a running process with SIGSTOP and returns once it has stopped, and resumeProcess continues it with SIGCONT. On Windows both throw an IOError. The cardano-testnet test suite also gains end-to-end tests for the UTxO RPC mempool methods against a running testnet: ReadMempool returns the pending transactions, WatchMempool streams mempool changes as they happen, and WaitForTx waits until a submitted transaction is confirmed, including the error returned for an invalid transaction reference. No existing function changes.
  (compatible)
  [PR 6683](https://github.com/IntersectMBO/cardano-node/pull/6683)

## 11.4.0 -- 2026-12-08

- Bumped `ouroboros-network` to 2.1, `ouroboros-consensus` to 5.5 and `cardano-diffusion` to 1.4.
  (compatible)
  [PR 6797](https://github.com/IntersectMBO/cardano-node/pull/6797)

- New `runtimeEnableReadinessChecks` option, on by default; turn it off to get the testnet back as soon as its nodes start, without waiting for blocks, querying the nodes or writing the manifest.
  (breaking)
  [PR 6778](https://github.com/IntersectMBO/cardano-node/pull/6778)

- The `runtimeEnableNewEpochStateLogging` and `runtimeEnableChainStallWatchdog` options take `NewEpochStateLogging` and `ChainStallWatchdog` instead of `Bool`; use `NewEpochStateLoggingEnabled`/`NewEpochStateLoggingDisabled` and `ChainStallWatchdogEnabled`/`ChainStallWatchdogDisabled` instead of `True`/`False`.
  (breaking)
  [PR 6778](https://github.com/IntersectMBO/cardano-node/pull/6778)

- The chain-stall watchdog counts from genesis start when that lies in the future, so it no longer fires before the first block is due on a testnet with a short forecast horizon.
  (bugfix)
  [PR 6778](https://github.com/IntersectMBO/cardano-node/pull/6778)

## 11.3.1 -- 2026-11-18

- Bumped `cardano-protocol` to 0.2.0.2.
  (compatible)
  [PR 6777](https://github.com/IntersectMBO/cardano-node/pull/6777)

## 11.3.0 -- 2026-11-16

- Bumped `ouroboros-consensus` to 5.4.0.1.
  (compatible)
  [PR 6774](https://github.com/IntersectMBO/cardano-node/pull/6774)

- The `cardano` and `create-env` commands no longer accept `--params-file`; use `--params-blockfrost-file` instead.
  (breaking)
  [PR 6769](https://github.com/IntersectMBO/cardano-node/pull/6769)

- `cardano-testnet` now starts testnets in the Dijkstra era by default: `defaultEra` and the default `creationEra` are Dijkstra instead of Conway.
  The default node configuration enables `ExperimentalHardForksEnabled`, which the node needs to produce blocks in Dijkstra.
  `registerSingleSpo` takes an `Era` from `Cardano.Api.Experimental` instead of an `AnyShelleyBasedEra`. It generates a BLS key and uses it in the stake pool registration certificate when the era is Dijkstra.
  (breaking)
  [PR 6716](https://github.com/IntersectMBO/cardano-node/pull/6716)

- Cleaned up the naming of the `*Conf*` constructors in `Testnet.Start.Types`:
  - Removed `mkConf`. Its only difference with `mkConfig` was noting the path in the test log, which was redundant. Test code now uses the pure `mkConfig` directly, now exported in place of `mkConf`.
  - Renamed `mkConfigAbs` to `mkConfigAbsolute`, and documented that, besides making the path absolute, it also creates the directory if it doesn't exist yet.
  (breaking)
  [PR 6637](https://github.com/IntersectMBO/cardano-node/pull/6637)

## 11.2.1 -- 2026-11-06

- Bumped `cardano-api` to 11.12 and `cardano-cli` to 11.7.
  (compatible)
  [PR 6767](https://github.com/IntersectMBO/cardano-node/pull/6767)

- The `--output-dir` help now gives the real default (`./testnet`) and says the directory must not already contain a testnet.
  (bugfix)
  [PR 6752](https://github.com/IntersectMBO/cardano-node/pull/6752)

- Starting a testnet can no longer hang forever while waiting for a node, as `startNode` polls the node process with `getProcessExitCode` and no longer cancels a thread blocked in `waitForProcess`.
  (bugfix)
  [PR 6750](https://github.com/IntersectMBO/cardano-node/pull/6750)

- Added `status` command that checks the status of a testnet created with `cardano-testnet`. The output can be either in human readable format or JSON (if the `--json` flag is specified). The library also exports the `Testnet.Status.Types`, `Testnet.Status.Run` and `Testnet.Status.Parsers` modules, `isProcessAlive` from `Testnet.Signal`, `testnetEpochSlots` from `Testnet.Types` and `defaultTestnetDir` from `Testnet.Start.Types`.
  (feature)
  [PR 6741](https://github.com/IntersectMBO/cardano-node/pull/6741)

## 11.2.0 -- 2026-10-27

- Support --prometheus-listen-address and --prometheus-listen-port
  (feature)
  [PR 6723](https://github.com/IntersectMBO/cardano-node/pull/6723)

- Added a new `--enable-tracer` option, which when set starts up `cardano-tracer` and causes all testnet nodes to send tracing data to it
  (feature)
  [PR 6710](https://github.com/IntersectMBO/cardano-node/pull/6710)

- When the network is ready, `cardano-testnet cardano` now writes a machine-readable `manifest.json` into the output directory. The file lists every socket, port, key path, genesis file and wallet address the cluster was started with, so scripts and test harnesses can discover the network without parsing the directory layout. The file is written atomically (it appears only after all readiness checks pass) and is never modified after being written. A strict JSON Schema (`cardano-testnet/schemas/manifest.schema.json`) accompanies the file.
  (feature)
  [PR 6693](https://github.com/IntersectMBO/cardano-node/pull/6693)

- The `cardano-testnet cardano` command gained `--enable-grpc-http` to enable the node gRPC endpoint over HTTP without TLS (h2c), with each node listening by default on 127.0.0.1 on a random free port; the listen address can be customised with `--grpc-listen-address`, and fixed ports can be assigned with `--grpc-listen-port-base` (testnet node *i* then listens on the base port plus *i*-1); the existing `--enable-grpc` option continues to serve gRPC over a unix socket; when gRPC is enabled, each node's gRPC endpoint is printed in the startup summary.
  (feature)
  [PR 6685](https://github.com/IntersectMBO/cardano-node/pull/6685)

- Testnet node configurations are written in the cardano-config format and through cardano-config, with their genesis hashes refreshed whenever the testnet starts and the node's default tracing options written out; removed createConfigJson, createConfigJsonNoHash, getByronGenesisHash, getShelleyGenesisHash, GenesisHashesPolicy and the configPath field of SubmitApiConf, and getStartTime no longer takes a path.
  (breaking)
  [PR 6677](https://github.com/IntersectMBO/cardano-node/pull/6677)

## 11.1.1 -- 2026-08-31

- - `testnetNodes` in `TestnetRuntime` is now `NonEmpty` (a testnet always has at least one node), so consumers no longer need node-count checks before taking the first node.
  - Add a chain-stall watchdog, on by default (`--disable-chain-stall-watchdog` or `runtimeEnableChainStallWatchdog` to opt out): when the chain stops producing blocks forever, every test now fails fast with a message explaining the mechanism, instead of hanging in whatever it was waiting on.
  - Make the timeout for testnet startup depend on the testnet config.
  (compatible, bugfix)
  [PR 6616](https://github.com/IntersectMBO/cardano-node/pull/6616)

- Migrated ping support to `cardano-diffusion:ping`: `Testnet.Ping.pingNode` now returns `Either PingClientException ()`, and the local `PingClientError` type is gone in favour of a re-export of `Cardano.Network.Ping.PingClientException`.
  (breaking)
  [PR 6604](https://github.com/IntersectMBO/cardano-node/pull/6604)

- Migrated RPC transaction and query tests from the old `Cardano.Api` transaction-building API to `Cardano.Api.Experimental`, using `Exp.ConwayEra` as the single era definition point, experimental tx body construction with direct ledger types, and `makeUnsignedTx`/`signTx` for transaction creation.
  (compatible)
  [PR 6577](https://github.com/IntersectMBO/cardano-node/pull/6577)

- - Refactored `NodeOption` from a sum type into a record with a `TestnetNodeOptions` container that enforces at the type level that SPO nodes come first and at least one is present.
  - `readNodeOptionsFromEnv` now validates that node directories are consecutively numbered and that SPOs come before relays.
  (compatible)
  [PR 6563](https://github.com/IntersectMBO/cardano-node/pull/6563)

- - Added `--nodes` flag to specify node roles (SPO/relay) and custom `cardano-node` binaries per node. Example: `--nodes spo,spo:node-bin=/path/to/bin,relay,relay`.
  - Renamed `NodeOptions` to `NodeWithOptions` and `TestnetNodeOptions` to `TestnetNodesWithOptions` (exported from `Testnet.Start.Types` and `Cardano.Testnet`). The new types include a `nodeBin` field for specifying a per-node `cardano-node` binary.
  (feature, compatible)
  [PR 6559](https://github.com/IntersectMBO/cardano-node/pull/6559)

- - Removed `CardanoTestnetOptions` type and `CreateEnvOptions` wrapper (replaced by purpose-specific types).
  - Removed dead fields `cardanoNodeLoggingFormat` and `cardanoOutputDir`.
  - `readNodeOptionsFromEnv`: scans an existing testnet environment directory to classify nodes as SPO or relay.
  - Split `CardanoTestnetOptions` into `TestnetCreationOptions` and `TestnetRuntimeOptions` so each function receives only the fields it uses.
  - `CardanoTestnetCliOptions` is now a sum type (`NoUserProvidedEnv | StartFromEnv`), making `--node-env` and `--num-pool-nodes` structurally mutually exclusive in the CLI parser.
  - Simplified `CardanoTestnetCreateEnvOptions` and `createTestnetEnv` signatures (fewer arguments, genesis options and on-chain params folded into `TestnetCreationOptions`).
  (breaking, feature, compatible)
  [PR 6552](https://github.com/IntersectMBO/cardano-node/pull/6552)

- Replaced `caseShelleyToBabbageOrConwayEraOnwards` and `conwayEraOnwardsConstraints` patterns with `obtainCommonConstraints` and a new `unsafeEraFromSbe` helper that converts `ShelleyBasedEra` to the experimental `Era` witness, simplifying era-dependent code in governance tests and epoch state processing.
  (compatible)
  [PR 6551](https://github.com/IntersectMBO/cardano-node/pull/6551)

- Fixed flaky RPC transaction test that used a stale block height from a prior RPC connection to determine when to query UTxOs after submitting a transaction. Replaced the brittle block-counting wait with `retryUntilM`, which polls the RPC endpoint until the expected UTxOs appear at the destination address.
  (bugfix)
  [PR 6550](https://github.com/IntersectMBO/cardano-node/pull/6550)

- - Added "Supported versions" section to README declaring the single-release policy for cli/node compatibility.
  - `cardano-testnet version` now reports the cardano-api and cardano-cli versions it was built against.
  (feature)
  [PR 6549](https://github.com/IntersectMBO/cardano-node/pull/6549)

- Disable `ExperimentalHardForksEnabled` in the default testnet config. After the experimental-gated `cardanoProtocolVersion` was bumped to 12, Conway-era testnets forged blocks with protocol version 12, which the Conway BBody rule rejects (max protocol version = 11). Dropping the flag makes the node use protocol version 11, which Conway accepts.
  (bugfix)
  [PR 6541](https://github.com/IntersectMBO/cardano-node/pull/6541)

- - Refactored `getEpochStateDetails` to fail immediately when the `foldEpochState` background thread encounters an error, instead of waiting for the full timeout. Previously, if the background thread failed, consumers would wait the entire 15-second timeout before reporting a generic failure. Now the error is captured into the shared `IORef` and surfaced with a meaningful message as soon as a consumer reads it.
  - Increased the epoch state initialisation timeout from 15 to 25 seconds.
  - Simplified `getEpochStateDetails` interface by removing the continuation parameter -- callers now use `fmap` to extract the fields they need.
  (compatible)
  [PR 6525](https://github.com/IntersectMBO/cardano-node/pull/6525)

- Added `--params-file` and `--params-mainnet` flags to `cardano-testnet cardano` subcommand.
  (feature)
  [PR 6467](https://github.com/IntersectMBO/cardano-node/pull/6467)

- - Added `--preserve-timestamps` flag. When set, genesis file timestamps are kept as-is.
  - Timestamps in genesis files are now updated to the current date by default.
  - The `--update-time` flag is now internal (hidden, kept for backward compatibility).
  (feature, compatible)
  [PR 6466](https://github.com/IntersectMBO/cardano-node/pull/6466)

- - Support for running with KES agent via `--use-kes-agent` flag, allowing testing block production with kes-agent.
  - Adapted to `NetworkTopology` type changes: `createTestnetEnv` now creates a concrete topology and allocates random ports to nodes, instead of relying on an abstract topology.
  - Adapted to changes in `TxSubmitResult`.
  - Adapted to latest ledger changes (blockfrost response types to match alonzo genesis ones).
  - Bumped dependencies: `ouroboros-network`, `ouroboros-consensus`, `cardano-api-10.25.*`, `cardano-crypto-class-2.3.*`.
  (feature, compatible)
  [PR 6402](https://github.com/IntersectMBO/cardano-node/pull/6402)

- - Added `--enable-grpc` flag to `cardano-testnet` to enable the gRPC interface (via `cardano-rpc`) when starting a testnet.
  - Added `cardanoEnableRpc` field to `CardanoTestnetOptions` (default `RpcDisabled`).
  - Added `nodeRpcSocketPath` helper to `Testnet.Types` for deriving the gRPC socket path from a node's socket path.
  - Renamed `cardano-testnet` CLI flag `--nodeLoggingFormat` to `--node-logging-format`.
  - Added integration tests for the gRPC interface: `hprop_rpc_query_pparams` verifies protocol parameters and UTxO queries over gRPC, and `hprop_rpc_transaction` verifies transaction submission over gRPC and confirms the transaction lands on-chain.
  (feature, test)
  [PR 6273](https://github.com/IntersectMBO/cardano-node/pull/6273)

## 10.1.0

* [Fix discrepancy in security parameter between Byron and Shelley genesis files](https://github.com/IntersectMBO/cardano-node/pull/6188)
* [Add an option to dump/load configuration sandbox](https://github.com/IntersectMBO/cardano-node/pull/6239)
* [Add flag to support P2P topology](https://github.com/IntersectMBO/cardano-node/pull/6263)
* [Add flag to update time stamps in custom environment](https://github.com/IntersectMBO/cardano-node/pull/6275)
* [Add option to create configuration sandbox with parameters from mainnet](https://github.com/IntersectMBO/cardano-node/pull/6289)

## 10.0.0

* Bump for node 10
* Update `cardano-ping` dependency
* Add `--num-dreps` parameter

## 8.7.0

* Using `cardano-node-8.7.0`, `cardano-api-8.33` and `cardano-cli-8.15`
* Update `ouroboros-network` dependency.

## 8.5.0

* Using `cardano-node-8.5.0`, `cardano-api-8.25` and `cardano-cli-8.11`

## 8.4.0

* Using `cardano-node-8.4.0`, `cardano-api-8.20` and `cardano-cli-8.8`

## 8.1.0

- [Parameterize default node configuration on era](https://github.com/intersectmbo/cardano-node/pull/5211)
