# Changelog for cardano-submit-api

## 12.0.0 -- 2026-12-23

- Bumped `cardano-api` to 11.15 and `cardano-cli` to 11.10.
  (breaking)
  [PR 6820](https://github.com/IntersectMBO/cardano-node/pull/6820)

## 11.3.0 -- 2026-12-20

- Bumped `cardano-api` to 11.14, `cardano-cli` to 11.9 and `cardano-crypto-class` to 2.7.
  (compatible)
  [PR 6805](https://github.com/IntersectMBO/cardano-node/pull/6805)

## 11.2.4 -- 2026-12-08

- Bumped `ouroboros-network` to 2.1 and `ouroboros-consensus` to 5.5.
  (compatible)
  [PR 6797](https://github.com/IntersectMBO/cardano-node/pull/6797)

## 11.2.3 -- 2026-11-18

- Bumped `cardano-protocol` to 0.2.0.2.
  (compatible)
  [PR 6777](https://github.com/IntersectMBO/cardano-node/pull/6777)

## 11.2.2 -- 2026-11-16

- Bumped `ouroboros-consensus` to 5.4.0.1.
  (compatible)
  [PR 6774](https://github.com/IntersectMBO/cardano-node/pull/6774)

## 11.2.1 -- 2026-11-06

- Bumped `cardano-api` to 11.12 and `cardano-cli` to 11.7.
  (compatible)
  [PR 6767](https://github.com/IntersectMBO/cardano-node/pull/6767)

## 11.2.0 -- 2026-10-27

- Fixed `cardano-submit-api` rejecting Dijkstra era transactions with a `TxCmdTxReadError` decoding error.
  Transactions from every Shelley-based era, including Dijkstra, are now decoded and submitted to the node.
  (bugfix)
  [PR 6725](https://github.com/IntersectMBO/cardano-node/pull/6725)

## 11.1.1 -- 2026-08-31

- `TxSubmitWebApiError` is now a newtype over its only remaining constructor, `TxSubmitFail`. `TxSubmitDecodeHex`, `TxSubmitEmpty`, `TxSubmitDecodeFail` and `TxSubmitBadTx` are gone, along with their `ToJSON` output: every submission failure is already reported through `TxCmdError`.
  (breaking)
  [PR 6604](https://github.com/IntersectMBO/cardano-node/pull/6604)

## 10.2 -- Jan 2026

* Replace the older tracing & metric system — `iohk-monitoring` with `trace-dispatcher`
  * Change prometheus metric type from `gauge` to `counter`
  * Use slightly different prometheus suffix for counters: `counter` instead of `count`

## 10.0 -- Oct 2024

* Bump for Node 10.0

## 3.2.0 -- Nov 2023

** Using `cardano-api-8.33` and `cardano-cli-8.15`

## 8.5.0 -- Oct 2023

* Using `cardano-api-8.25` and `cardano-cli-8.11`
* Add Conway Tx support

## 8.4.0 -- Sep 2023

* Updated dependencies to `cardano-api-8.20`, `ouroboros-network-0.9.1`.

## 8.0.0 -- May 2023

- [Add tx_submit_fail_count metric](https://github.com/intersectmbo/cardano-node/pull/4566)
- [Configurable metrics port in submit-api](https://github.com/intersectmbo/cardano-node/pull/4281)

## 1.35.3 -- July 2022

None

## 1.35.2 -- July 2022 (not released)

None

## 1.35.1 -- July 2022 (not released)

None

## 1.35.0 -- June 2022
- Babbage transactions for submit-api (#3979)
