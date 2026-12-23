# Release Notes

Node version `12.0.0` is a pre-release version of `cardano-node` that is not yet recommended for mainnet. It is the **first feature-complete node that can hard fork into the Dijkstra era (protocol version 12)**, and the version to use for the hard fork of the preview testnet. Dijkstra brings nested transactions and Leios: blocks announce endorser blocks, a committee of stake pools votes on them with BLS keys, and later blocks certify them. Neither needs an experimental flag anymore. The release also makes the Dijkstra genesis part of every configuration (`cardano-config` format 5), tags block headers with a [CIP-203](https://cips.cardano.org/cip/CIP-0203) software tag, changes the internal ledger snapshot format again, and holds several performance improvements over `11.3.0`.

Highlights:

- **Ready for the hard fork to Dijkstra.** Advertises protocol version 12 independent of `ExperimentalHardForksEnabled`.
- **Dijkstra genesis in every configuration.** The bundled mainnet, preprod and preview configurations use `cardano-config` format 5, name a Dijkstra genesis and require node 12.0.0 or later. Version 4 configurations that name a Dijkstra genesis still load with a warning, and `cardano-node config migrate` updates them.
- **Network protocols released.** `NodeToNodeV_16` and `NodeToClientV_24` are negotiated without `ExperimentalProtocolsEnabled`:
  - node-to-node connections on `NodeToNodeV_16` run the LeiosNotify and LeiosFetch mini-protocols and the V2 tx-submission outbound side;
  - `cardano-cli query pool-state`, `query leios-committee` and `stake-pool bls-registration-certificate online` work on every network.
- **Software tag.** The minor protocol version in block headers is the [CIP-203](https://cips.cardano.org/cip/CIP-0203) software tag: It contains the full version and replaces the release counter in the block header (reached `7` with 11.3.0). `cardano-node --version` prints it, `software tag 0x000c0010 - 786448` for 12.0.0.
- **No compaction limit on multi-assets in Dijkstra.** From protocol version 12, only `maxValueSize` bounds the multi-assets of a value. Before, a transaction holding more assets than the old compact form could store failed to deserialise with `MultiAsset is too big to compact`.
- **Smaller, faster multi-asset values.** The ledger stores multi-asset values in a new, smaller compact form and builds transaction outputs faster. <!-- TODO(ledger team): add cardano-ledger#6394 (datums decoded once) if it lands. -->
- **Leios committee members identified.** `cardano-cli query leios-committee` reports the pool ID of each seat.
- **New ledger snapshot format.** The first start after upgrading replays the chain from genesis.

## Known issues

<!-- TODO(test/perf engineers): add known issues -->
None

## Breaking changes

These apply when upgrading from node 11.3.x.

- **Ledger snapshots.** The on-disk format changed. 12.0.0 discards snapshots written by earlier versions and replays the chain from genesis. 11.3 cannot read the snapshots written by 12.0.0 either, so a rollback replays from genesis too.
- **Configuration files.**
  - The published network configurations are in `cardano-config` format 5 (`MinNodeVersion: "12.0.0"`), which node 11.3 cannot read. To roll back to 11.3, restore the configuration shipped with that release.
  - Every configuration must name a Dijkstra genesis. One without it fails with `key "DijkstraGenesisFile" not found`. `cardano-node config migrate` moves `DijkstraGenesisFile` and `DijkstraGenesisHash` from `Testing` to `Protocol`, but cannot add a genesis to a configuration that names none.
- **Test hard-fork triggers.** `TestDijkstraHardForkAtEpoch` and `TestDijkstraHardForkAtVersion` take effect without `ExperimentalHardForksEnabled`, so a testnet configuration that sets them without the flag now hard forks to Dijkstra.
- **Block headers.** Tools that read the minor protocol version as a release counter see the software tag instead, `786448` for 12.0.0. See [CIP-203](https://cips.cardano.org/cip/CIP-0203) for how to decode it.
- **Leios on networks that entered Dijkstra under 11.3 (Musashi Dojo).** 12.0.0 seats only pools with delegators on the Leios committee, while 11.3 also seated pools without any. On a network that hard forked to Dijkstra with 11.3 and `ExperimentalHardForksEnabled`, 12.0.0 can reject a certificate the 11.3 committee signed, with `LeiosCertFailure LeiosCertMalformedSigners`, and stop following the chain. Such networks eventually will be respin (not now). Mainnet, preprod and preview have not entered Dijkstra and are unaffected.
- **Haskell libraries.** See the cardano-api, cardano-config, Consensus and Ledger sections for API changes.

## Release Benchmarks

<!-- TODO(perf engineers): link the report once published, presumably https://updates.cardano.intersectmbo.org/reports/2027-01-performance-12.0.0 -->
In progress

## System Testing

<!-- TODO(test engineers): link the tag testing page once published, presumably https://tests.cardano.intersectmbo.org/test_results/node/tag_12_0_0.html -->
In progress

## Technical Specification

<!-- TODO(SN): Review CPU, add network, and update platforms (OS?), also file systems? -->

<details open>
  <summary>Minimum System Requirements</summary>

- CPU (x86_64 or AArch64) with two or more cores, at 2GHz or faster
- 8GB of RAM when running with the `OnDisk` LedgerDB backend, 24GB with `InMemory`
- 50GB of fast storage for volatile chain and ledger data (SSD, NVMe recommended)
- 300GB of bulk storage for immutable chain data, depending on network

</details>

<details>
  <summary>Platforms</summary>

- Linux 64-bit (Ubuntu 20.04 LTS, 22.04 LTS, 24.04 LTS, 26.04 LTS; Mint 20, 21, 21.1, 21.2, 21.3, 22, 22.1, 22.2; Debian 11, 12, 13)
- Windows 64-bit (10, 11)
- MacOS 10.15, 11 (Big Sur), 12 (Monterey), 13 (Ventura), 14 (Sonoma), 15 (Sequoia), 26 (Tahoe)

</details>

<details open>
  <summary>GHC/Cabal supported versions</summary>

- GHC 9.6 (Windows binaries are built with GHC 9.12)
- Cabal 3.8/3.12

The node requires a version of GHC that has been patched to avoid overwhelming the timer manager. See [this GHC issue](https://gitlab.haskell.org/ghc/ghc/-/issues/9809), the [merge request](https://gitlab.haskell.org/ghc/ghc/-/merge_requests/16863) and the [haskell.nix PR](https://github.com/ican-group/haskell.nix/pull/2609). The GHC versions used by the nix build are patched [here](https://github.com/ican-group/haskell.nix/blob/dce9fb235b635754403e624fe1cbadc57200f3b2/overlays/bootstrap.nix#L444-L458).

</details>

<details>
  <summary>Supported roles</summary>

Platform | Block Production | Relay           | Client (Desktop)
-------- | :--------------: | :-------------: | :--------------:
Linux    | :green_circle:   | :green_circle:  | :green_circle:
Windows  | :red_square:     | :red_square:    | :green_circle:
MacOS    | :red_square:     | :red_square:    | :green_circle:

</details>

<details open>
  <summary>Downloads</summary>

- [Pre-release configuration files](https://book.play.dev.cardano.org/advanced.html)
- Docker Images: <!-- TODO(SRE): link the 12.0.0 cardano-node, cardano-tracer and cardano-submit-api images. -->

</details>

## Documentation

- [Cardano Node documentation](https://docs.cardano.org/about-cardano/learn/cardano-node)
  - The [operators handbook](https://developers.cardano.org/docs/operators/) may also be helpful for general queries.
  - Networking options and related changes are listed on the [topology section](https://developers.cardano.org/docs/operators/node/topology/)
- [Cardano CLI](https://github.com/IntersectMBO/cardano-cli/tree/cardano-cli-TODO) <!-- TODO(api team): cli release tag. -->
- Internal API docs for [ledger](https://cardano-ledger.cardano.intersectmbo.org/), [consensus](https://ouroboros-consensus.cardano.intersectmbo.org/haddocks/) and [network](https://ouroboros-network.cardano.intersectmbo.org/)
- [Compatibility matrix](https://docs.cardano.org/developer-resources/release-notes/comp-matrix)

## Sign-off

<!-- Signatures of people responsible for the release -->
Role                                     | Approval
---------------------------------------- | :------------:
Technical Steering Committee (Intersect) | :hourglass_flowing_sand:
Product Committee (Intersect)            | :hourglass_flowing_sand:
Test Engineer                            | :hourglass_flowing_sand:
Performance Engineer                     | :hourglass_flowing_sand:
Site Reliability Engineer                | :hourglass_flowing_sand:
Release Engineer                         | :hourglass_flowing_sand:

<details>
  <summary>Legend</summary>

  * :green_circle: - signed / agreed / supported
  * :hourglass_flowing_sand: - pending
  * :red_square: - not agreed / unsupported

</details>

## Changelogs

<details>
  <summary>cardano-node</summary>

<!-- TODO(node team): review. Summarised from cardano-node 11.3.0 → 12.0.0. -->
- The node advertises protocol version 12 whether or not `ExperimentalHardForksEnabled` is set, so it follows the hard fork to Dijkstra instead of stopping with `ObsoleteNode`. ([#6822](https://github.com/IntersectMBO/cardano-node/pull/6822))
- `TestDijkstraHardForkAtEpoch` and `TestDijkstraHardForkAtVersion` take effect without `ExperimentalHardForksEnabled`, which the node no longer uses. ([#6822](https://github.com/IntersectMBO/cardano-node/pull/6822))
- The node requires a Dijkstra genesis in every configuration and reads it whether or not `ExperimentalHardForksEnabled` is set. With `cardano-config` 5, `DijkstraGenesisFile` and `DijkstraGenesisHash` move from `Testing` to `Protocol`. ([#6821](https://github.com/IntersectMBO/cardano-node/pull/6821))
- The bundled mainnet configuration is in format 5 and names a Dijkstra genesis, which release archives include. ([#6819](https://github.com/IntersectMBO/cardano-node/pull/6819))
- Block headers carry the CIP-203 software tag as the minor protocol version, instead of a release counter. `cip-0203-payload-definition.json` defines how the node version is laid out in it. ([#6817](https://github.com/IntersectMBO/cardano-node/pull/6817))
- `cardano-node --version` prints the software tag in hex and decimal on a new third line. ([#6817](https://github.com/IntersectMBO/cardano-node/pull/6817))
- Updated `cardano-api` to TODO, `cardano-cli` to TODO, `cardano-config` to 5.0 and `ouroboros-consensus` to 6.1. ([#6820](https://github.com/IntersectMBO/cardano-node/pull/6820))

</details>

<details>
  <summary>cardano-tracer</summary>

<!-- TODO(tracing team): review; bump if released. -->
Unchanged at 0.5.1.

</details>

<details>
  <summary>cardano-submit-api</summary>

<!-- TODO(node team): review. Summarised from cardano-submit-api 11.3.0 → 12.0.0. -->
Version 12.0.0.

- Updated to `cardano-api` TODO and `cardano-cli` TODO. ([#6820](https://github.com/IntersectMBO/cardano-node/pull/6820))

</details>

<details>
  <summary>cardano-testnet</summary>

<!-- TODO(node team): review. Summarised from cardano-testnet 11.5.0 → TODO. -->
- Updated to `cardano-api` TODO, `cardano-cli` TODO and `cardano-config` 5.0. ([#6820](https://github.com/IntersectMBO/cardano-node/pull/6820))

</details>

<details>
  <summary>cardano-cli</summary>

<!-- TODO(api team): review. Summarised from cardano-cli 11.9.0.0 → TODO. -->
Updated to `cardano-cli` TODO:

- `debug check-node-configuration` requires a Dijkstra genesis in every node configuration and checks it whether or not `ExperimentalHardForksEnabled` is set. ([cardano-cli#1532](https://github.com/IntersectMBO/cardano-cli/pull/1532))
- `query pool-state`, `query leios-committee` and `stake-pool bls-registration-certificate online` work with any 12.0 node, as `NodeToClientV_24` is no longer experimental.

</details>

<details>
  <summary>cardano-api</summary>

<!-- TODO(api team): review. Summarised from cardano-api 11.14.0.0 → TODO. -->
Updated to `cardano-api` TODO:

- **Breaking:** builds against `cardano-config` 5. A node configuration without `DijkstraGenesisFile` is rejected, and `readCardanoGenesisConfig` uses the Dijkstra genesis it names whether or not `ExperimentalHardForksEnabled` is set, instead of an example one. ([cardano-api#1451](https://github.com/IntersectMBO/cardano-api/pull/1451))
- `ncHardForkTriggers`, and so `foldBlocks` and `foldEpochState`, honour `TestDijkstraHardForkAtEpoch` whether or not `ExperimentalHardForksEnabled` is set. ([cardano-api#1452](https://github.com/IntersectMBO/cardano-api/pull/1452))
- Builds against `ouroboros-consensus` 6.1. ([cardano-api#1450](https://github.com/IntersectMBO/cardano-api/pull/1450))

</details>

<details>
  <summary>cardano-rpc</summary>

Updated to `cardano-rpc` 11.7.0.0, which only builds against `cardano-api` 11.15. No user-facing changes since 11.6.0.1.

</details>

<details>
  <summary>cardano-config</summary>

<!-- TODO(node team): review. Summarised from cardano-config 4.0.0.1 → 5.0.0.0. -->
Updated to `cardano-config` 5.0.0.0. The [migration guide](https://github.com/IntersectMBO/cardano-config/blob/cardano-config-5.0.0.0/MIGRATION.md) lists every key that moves.

- **Breaking:** the format moves from version 4 to version 5. `DijkstraGenesisFile` and `DijkstraGenesisHash` move from `Testing` to `Protocol` and are mandatory, like the other era geneses.
- The Dijkstra genesis is read and hash-checked whether or not `ExperimentalHardForksEnabled` is set. A configuration without it is rejected at parse time, naming the missing key.
- A version 4 document that names a Dijkstra genesis is migrated in memory, with an `OutdatedFormatVersion` warning. `migrate` moves the two keys, but cannot add a genesis to a configuration that names none.
- **Library API.** `ProtocolConfiguration` gains `dijkstraGenesis`, `TestingConfiguration` loses `experimentalGenesis`, and `NodeConfiguration` has `dijkstraGenesisConfig` instead of `experimentalGenesisConfig`.

</details>

<details>
  <summary>Network</summary>

<!-- TODO(network team): confirm unchanged. -->
Unchanged: `ouroboros-network` 3.0.0.0, `network-mux` 2.0.0.0 and `cardano-diffusion` 2.0.0.0.

</details>

<details>
  <summary>Consensus</summary>

<!-- TODO(consensus team): review. Summarised from ouroboros-consensus 6.0.0.0 → 6.1.0.0. -->
Updated from `ouroboros-consensus` 6.0.0.0 to 6.1.0.0 ([#2626](https://github.com/IntersectMBO/ouroboros-consensus/pull/2626)):

- **Protocol versions.** `NodeToNodeV_16` and `NodeToClientV_24` are the latest released versions, so a node offers them without experimental protocols. The experimental `NodeToNodeV_16` of `ouroboros-consensus` 4.x and 5.x is incompatible, as it carried the Peras flag that moved to `NodeToNodeV_17`. ([#2612](https://github.com/IntersectMBO/ouroboros-consensus/pull/2612))
- **Ledger snapshots.** The snapshot encoding version is bumped, so the ledger replays from genesis on upgrade. ([#2619](https://github.com/IntersectMBO/ouroboros-consensus/pull/2619))
- **LSM backend.** With an export path, each snapshot is exported into a directory of its own, so taking a snapshot no longer crashes the node with `SnapshotExportDirExistsError`. A new `LSMManyExportedSnapshots` warning fires once the export directory holds twice as many snapshots as the node keeps; the node never deletes exported snapshots. ([#2621](https://github.com/IntersectMBO/ouroboros-consensus/pull/2621))
- **Mempool.** A Dijkstra transaction that exceeds `mempoolTimeoutSoft` is rejected, as a Conway one is. ([#2622](https://github.com/IntersectMBO/ouroboros-consensus/pull/2622))
- **Tools.** `db-analyser` and `db-synthesizer` validate and forge up to protocol version 12 whether or not `ExperimentalHardForksEnabled` is set. ([#2624](https://github.com/IntersectMBO/ouroboros-consensus/pull/2624))
- **Block fetch.** The size estimate of a Dijkstra block counts the 4 bytes of header framing it left out, so BlockFetch no longer underestimates Dijkstra blocks. ([#2623](https://github.com/IntersectMBO/ouroboros-consensus/pull/2623))
- **Library API.** Builds against `cardano-ledger-core` 1.25, `cardano-config` 5 and `mempack` 0.2.2.1. `ProtocolCardano` includes the Dijkstra era ([#2623](https://github.com/IntersectMBO/ouroboros-consensus/pull/2623)). `unpackEither` is gone and `indexedUnpackEither` is now `indexedUnpack`, `Backend.mkResources` takes `NumOfDiskSnapshots`, and each backend's `MetaTrace` instance decides the severity of LedgerDB V2 backend traces. See the [full changelog](https://github.com/IntersectMBO/ouroboros-consensus/blob/release-ouroboros-consensus-6.1.0.0/CHANGELOG.md). ([#2616](https://github.com/IntersectMBO/ouroboros-consensus/pull/2616), [#2618](https://github.com/IntersectMBO/ouroboros-consensus/pull/2618))

</details>

<details>
  <summary>Ledger</summary>

<!-- TODO(ledger team): review. Summarised from cardano-ledger master b39e535718; the cabal versions of cardano-ledger-shelley, cardano-ledger-dijkstra and cardano-protocol still need their bumps. -->
Updated to `cardano-ledger-core` 1.25.0.0, `cardano-ledger-api` 1.17.0.0 and `cardano-ledger-mary` 1.13.0.0, with minor or patch releases of `cardano-ledger-alonzo`, `cardano-ledger-babbage`, `cardano-ledger-conway`, `cardano-ledger-dijkstra`, `cardano-ledger-shelley`, `cardano-ledger-binary`, `cardano-data` and `cardano-protocol`:

- **Multi-asset limit.** From protocol version 12, decoding no longer rejects a multi-asset value too big for the old compact form with `MultiAsset is too big to compact`; `maxValueSize` alone bounds it. ([#6391](https://github.com/IntersectMBO/cardano-ledger/pull/6391))
- **Compact multi-assets.** `MaryValue` and `MultiAsset` are compacted with MemPack in a new, smaller form, which changes the ledger snapshot format. Transaction outputs are built faster. ([#6391](https://github.com/IntersectMBO/cardano-ledger/pull/6391))
- **Leios committee.** The committee is selected from the stake distribution, which leaves out pools without delegators, and `queryLeiosCommittee` reports the pool ID of each seat. ([#6381](https://github.com/IntersectMBO/cardano-ledger/pull/6381))
- **Library API.** In `cardano-ledger-core`, `individualPoolStakeBls` is a `BlsKeyState` and `leiosCandidates` takes a `PoolDistr`. In `cardano-ledger-api`, `qripsBls` is a `QueryResultBlsKeyState` and the committees are `Vector`s. In `cardano-ledger-mary`, `pruneZeroMultiAsset` and `showValue` are gone. ([#6381](https://github.com/IntersectMBO/cardano-ledger/pull/6381), [#6391](https://github.com/IntersectMBO/cardano-ledger/pull/6391))
<!-- TODO(ledger team): cardano-ledger#6394 (memoised PlutusData conversion) if it lands. -->

</details>

<details>
  <summary>Crypto</summary>

<!-- TODO(crypto team): confirm unchanged. -->
Unchanged: `cardano-crypto-class` 2.7, `cardano-crypto-leios` 0.4 and `cardano-keys` 11.1.

</details>

<details>
  <summary>Plutus</summary>

<!-- TODO(plutus team): confirm unchanged. -->
Unchanged at `plutus-core` and `plutus-ledger-api` 1.73.

</details>

<details>
  <summary>Tracing</summary>

<!-- TODO(tracing team): review; trace-dispatcher unchanged at 2.13.4? -->
- New LSM backend warning `LSMManyExportedSnapshots`, under the `...BackendTrace.LSM.LSMManyExportedSnapshots` namespace. ([ouroboros-consensus#2621](https://github.com/IntersectMBO/ouroboros-consensus/pull/2621))
- The severity of the LedgerDB V2 backend traces is decided by each backend rather than fixed to `Debug`. ([ouroboros-consensus#2621](https://github.com/IntersectMBO/ouroboros-consensus/pull/2621))

</details>


### All package versions and changelogs
<details>

<!-- TODO(release engineer): regenerate the table for the 12.0.0 tag. -->

</details>
