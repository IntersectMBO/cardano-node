{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE OverloadedStrings #-}

{- HLINT ignore "Use :" -}

-- cloud: (52 + 1) nodes, FixedLoaded "value" and "plutus" workloads.
--------------------------------------------------------------------------------

module Cardano.Benchmarking.Profile.Builtin.Cloud (
  base
, composeFiftytwo
, valueDuration, plutusDuration
, profilesCloud
, nomadPerf -- Cluster needed to define the "latency-*" profile.
) where

--------------------------------------------------------------------------------

import           Prelude
import           Data.Function ((&))
-- Package: aeson.
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
-- Package: self.
import qualified Cardano.Benchmarking.Profile.Builtin.Empty as E
import qualified Cardano.Benchmarking.Profile.Builtin.Scenario.Base as B
import qualified Cardano.Benchmarking.Profile.Playground as Pl (calibrateLoopBlockMemx15, calibrateLoopBlockMemx2)
import qualified Cardano.Benchmarking.Profile.Primitives as P
import qualified Cardano.Benchmarking.Profile.Types as Types
import qualified Cardano.Benchmarking.Profile.Vocabulary as V
import qualified Cardano.Benchmarking.Profile.Workload.CGroupMemory as C
import qualified Cardano.Benchmarking.Profile.Workload.Voting as W
import qualified Cardano.Benchmarking.Profile.Workload.Latency as L

--------------------------------------------------------------------------------

baseInternal :: Types.Profile -> Types.Profile
baseInternal =
    P.fixedLoaded
  . composeFiftytwo
  . P.maxBlockSize 88000
  -- All cloud profiles use trace forwarding.
  . P.traceForwardingOn
  . P.initCooldown 45
  . P.analysisStandard

-- Use `base` / `baseVoltaire` and pick a duration.

base :: Types.Profile -> Types.Profile
base =
    baseInternal
  . V.genesisVariantPreVoltaire

baseVoltaire :: Types.Profile -> Types.Profile
baseVoltaire =
    baseInternal
  . V.genesisVariantVoltaire

-- Dijkstra with the Leios genesis: the latest mainnet parameters with the v12
-- preview, its committee and endorser-block capacity included. Runs with
-- ERA=dijkstra.
baseV12 :: Types.Profile -> Types.Profile
baseV12 =
    baseInternal
  . V.genesisVariantLeios

-- Dijkstra without endorser blocks: the latest mainnet parameters with the v12
-- preview, its committee and endorser-block capacity at 0. Runs with
-- ERA=dijkstra.
baseV12NoEB :: Types.Profile -> Types.Profile
baseV12NoEB =
    baseInternal
  . V.genesisVariantLeiosNoEB

baseVoting :: Types.Profile -> Types.Profile
baseVoting =
    baseVoltaire
  . P.voting

-- "fast-nomadperf" and "ci-test-nomadperf": the genesis of the local
-- `FixedLoaded` profiles (module "Empty"), defined here on its own.
genesis :: Types.Profile -> Types.Profile
genesis = V.genesisVariantVanRossem64k

--------------------------------------------------------------------------------

composeFiftytwo :: Types.Profile -> Types.Profile
composeFiftytwo = P.torusDense . V.hosts 52 . P.withExplorerNode

--------------------------------------------------------------------------------

-- Value / full blocks, 7 epochs.
valueDurationBase :: Types.Profile -> Types.Profile
valueDurationBase =
    V.timescaleModel
    -- Eight epochs.
  . P.shutdownOnSlot 64000 . P.generatorEpochs 8
  . P.analysisSizeFull

valueDuration :: Types.Profile -> Types.Profile
valueDuration =
  valueDurationBase . P.analysisEpoch3Plus

valueDurationVoting :: Types.Profile -> Types.Profile
valueDurationVoting =
  -- The extra splitting needs two more epochs before the benchmarking phase.
  valueDurationBase . P.analysisEpoch5Plus

-- Plutus / small blocks, 9 epochs.
plutusDuration :: Types.Profile -> Types.Profile
plutusDuration =
    V.timescaleModel
    -- Nine epochs.
  . P.shutdownOnSlot 72000 . P.generatorEpochs 9
  . P.analysisEpoch3Plus

--------------------------------------------------------------------------------

-- Context: 
-- * 0.85 TPS should suffice to provide 4txns per 88k block to the cluster
-- * 2 TPS should suffice to provide 8txns per 88k block to the cluster
-- Hence, this value depends on how the Plutus script workload has been calibrated.

-- Replaces "nomad_perf_plutus_base".
plutusLoopBase :: Types.Profile -> Types.Profile
plutusLoopBase =
    P.tps 0.85

plutusExpModBase :: Types.Profile -> Types.Profile
plutusExpModBase =
    P.tps 0.85

-- Replaces "nomad_perf_plutussecp_base".
plutusSecpBase :: Types.Profile -> Types.Profile
plutusSecpBase =
    P.tps 2

-- Replaces "nomad_perf_plutusv3blst_base".
plutusBlstBase :: Types.Profile -> Types.Profile
plutusBlstBase =
    P.tps 2

-- Replaces "nomad_perf_plutusv3blst_base".
plutusRipemdBase :: Types.Profile -> Types.Profile
plutusRipemdBase =
    P.tps 2

--------------------------------------------------------------------------------

profilesCloud :: [Types.Profile]
profilesCloud =
  ----------------------
  -- Release benchmarks.
  ----------------------
  let valueDesc  = P.desc "AWS c5-2xlarge cluster dataset, 7 ep, value workload"
      plutusDesc = P.desc "AWS c5-2xlarge cluster dataset, 9 ep, Plutus workload"

      value      = P.empty & base         . V.valueCloud . V.datasetOct2021 . V.fundsDouble . valueDuration  . nomadPerf
                 . valueDesc
      plutus     = P.empty & base         . V.plutusBase . V.datasetOct2021 . V.fundsDouble . plutusDuration . nomadPerf
                 . plutusDesc
      valueVolt  = P.empty & baseVoltaire . V.valueCloud . V.datasetOct2021 . V.fundsDouble . valueDuration  . nomadPerf
                 . valueDesc
      valueVoltV12 = P.empty & baseV12 . V.valueCloud . V.datasetOct2021 . V.fundsDouble . valueDuration  . nomadPerf
                 . P.descAdd "+ Dijkstra, Leios genesis" . valueDesc
      -- valueVoltV12's work per block, with transactions carrying 4
      -- sub-transactions of 2 inputs and 2 outputs each: a transaction with
      -- its 4 sub-transactions is 5 signed bodies of 2 inputs and 2 outputs,
      -- so 47 of them come to about valueVoltV12's 236 (of about 377 bytes
      -- each). Padded to about 1,890 bytes, 47 and not 48 fit in the 89,088
      -- bytes a block holds for transactions, and at 2.4 tps (12 / 5) it needs
      -- valueVoltV12's 1,536,000 UTxOs, so the same splitting phase.
      valueNested base' = P.empty & base' . V.valueBase . P.tps 2.4 . P.subTxs 4 2 2 . P.addTxSize 559
                 . V.datasetOct2021 . V.fundsDouble . valueDuration . nomadPerf
      valueVoltV12Nested     = valueNested baseV12
                             & P.descAdd "+ Dijkstra, Leios genesis, 4 sub-txs, padded" . valueDesc
      valueVoltV12NoEBNested = valueNested baseV12NoEB
                             & P.descAdd "+ Dijkstra, no endorser blocks, 4 sub-txs, padded" . valueDesc
      plutusVolt = P.empty & baseVoltaire . V.plutusBase . V.datasetOct2021 . V.fundsDouble . plutusDuration . nomadPerf
                 . plutusDesc
      plutusVoltV12 = P.empty & baseV12 . V.plutusBase . V.datasetOct2021 . V.fundsDouble . plutusDuration . nomadPerf
                 . P.descAdd "+ Dijkstra, Leios genesis" . plutusDesc
      -- memory-constrained
      loop       = plutus     & plutusLoopBase   . V.plutusTypeLoop     . P.analysisSizeSmall
      loop2024   = plutus     & plutusLoopBase   . V.plutusTypeLoop2024 . P.analysisSizeSmall
      loopVolt   = plutusVolt & plutusLoopBase   . V.plutusTypeLoop     . P.analysisSizeSmall
      loopVoltV12 = plutusVoltV12 & plutusLoopBase . V.plutusTypeLoop   . P.analysisSizeSmall
      loopV3Volt = plutusVolt & plutusLoopBase   . V.plutusTypeLoopV3   . P.analysisSizeSmall
      -- A matched pair: LoopV3 as 200 variants of 15 KB, each input locked at
      -- one, its script in the witnesses or by reference, and nothing else
      -- different. Both publish the variants, both pay the fee of the dearer
      -- witness discharge. Their blocks differ in size by the scripts, so no
      -- size filter.
      loopV3Script15k src =
                   plutusVolt & P.plutusVariants src 200 (Just 15000) . P.txFeeOverwrite 2000000
                              . plutusLoopBase . V.plutusTypeLoopV3
      -- plutuscall-volt-refscript-1mib-dense on this cluster: blocks at the
      -- limit of 1 MiB of reference scripts. Every transaction spends one
      -- input, locked at a variant of LoopV3 of its own, of about 16 KB,
      -- within the first tier of the reference script fee. The loop runs no
      -- iterations, so execution costs next to nothing, and 65 such
      -- transactions fill a block's 1 MiB. 128 variants keep the transactions
      -- of a block from sharing one, which the ledger would decode once. The
      -- variants are padded with a spine of applications over error terms,
      -- two terms to decode per byte. 4 tps keeps the blocks full, about 66
      -- transactions every 20 seconds.
      -- The block size filter is missing, here and in
      -- refScript1MiBDenseLoopV3: the existing size-small can't be used, as
      -- these blocks have a different expected degree of saturation, about a
      -- third of the maximum block body size (the reference scripts count
      -- against their own limit, not the block body), against 3% to 10%.
      refScript1MiBDense =
                   plutusVolt & P.plutusVariantPadding Types.PaddingErrorSpine
                              . P.plutusVariants Types.ScriptByReference 128 (Just 15900)
                              . P.plutusType "FixedLoop" . P.plutusScript "LoopV3" . P.redeemerInt 1000000
                              . P.txFee 600000 . P.tps 4
                              . P.descAdd "+ blocks full of reference scripts, error-spine padding"
      -- refScript1MiBDense with the loop running 393 iterations, so that the
      -- 65 transactions also fill the block's memory budget: each takes
      -- about 952,000 units of memory, within (62M / 66, 62M / 65], and a
      -- 66th transaction would exceed both limits. Calibrated for the
      -- PlutusV3 cost model of epoch 537 with
      --   calibrate-script run LoopV3 txperblock_65 --param <pparams>
      -- and only valid for it: FixedLoop checks the budget per transaction,
      -- not per block.
      refScript1MiBDenseLoopV3 =
                   refScript1MiBDense & P.redeemerInt 1000393
                              . P.descAdd ", 393 loop iterations"
      -- steps-constrained
      ecdsa    = plutus     & plutusSecpBase   . V.plutusTypeECDSA    . P.analysisSizeModerate
      schnorr  = plutus     & plutusSecpBase   . V.plutusTypeSchnorr  . P.analysisSizeModerate
      blst     = plutusVolt & plutusBlstBase   . V.plutusTypeBLST     . P.analysisSizeModerate2
      ripemd   = plutusVolt & plutusRipemdBase . V.plutusTypeRIPEMD   . P.analysisSizeSmall
      expmod   = plutusVolt & plutusExpModBase . V.plutusTypeExpMod   . P.analysisSizeSmall

      -- PParams overlays and calibration for 4 tx per block memory full.
      blockMem15x = P.budgetBlockMemoryOneAndAHalf . P.overlay Pl.calibrateLoopBlockMemx15
      blockMem2x  = P.budgetBlockMemoryDouble      . P.overlay Pl.calibrateLoopBlockMemx2
      -- LSMT helper. Node config add the "hostvolume"s as a cluster constraint.
      ephemeral =
                -- The name of the defined volume in the Nomad Client config and
                -- where to mount it inside the isolated chroot.
                -- If the volume is not present the deployment will fail!
                  P.appendNomadHostVolume (Types.ByNodeType {
                    Types.producer = [Types.HostVolume "/ephemeral" False "ephemeral"]
                  , Types.explorer = Nothing
                  })
                . P.ssdDirectory "/ephemeral"
      -- Helper adding workload that takes periodic snapshots of cgroup's `memory.stat`.
      cgmem = -- Require the cgroup fs mounted by default.
               P.appendNomadHostVolume (Types.ByNodeType {
                 Types.producer = [Types.HostVolume "/sys/fs/cgroup" True "cgroup"]
               , Types.explorer = Nothing
               })
             . P.workloadAppend C.cgroupMemoryWorkload

      -- The "vNNstub" profiles: Shelley genesis protocolParams set to only the
      -- given major protocol version.
      stubPV majorVer = P.shelley (KeyMap.insert "protocolParams"
                            (Aeson.Object $ KeyMap.singleton "protocolVersion"
                              (Aeson.Object $ KeyMap.singleton "major" (Aeson.Number majorVer))
                            )
                          )
  in [
  -- Value (pre-Voltaire profiles)
    value     & P.name "value-nomadperf"                                   . P.dreps      0
  , value     & P.name "value-drep1k-nomadperf"                            . P.dreps   1000
  , value     & P.name "value-drep10k-nomadperf"                           . P.dreps  10000
  , value     & P.name "value-drep100k-nomadperf"                          . P.dreps 100000
  -- Value (post-Voltaire profiles)
  , valueVolt & P.name "value-volt-nomadperf"                              . P.dreps  10000
  , valueVolt & P.name "value-v11stub-nomadperf"                           . P.dreps  10000
              . stubPV 11
  , valueVolt & P.name "value-nopf-v11stub-nomadperf"                      . P.dreps  10000
              . stubPV 11 . P.preparedForgingOff
  , valueVolt & P.name "value-v12stub-nomadperf"                           . P.dreps  10000
              . stubPV 12
  , valueVolt & P.name "value-volt-lsmt-nomadperf"                         . P.dreps  10000 . ephemeral . P.lsmt
  , valueVolt & P.name "value-volt-cgmem-nomadperf"                        . P.dreps  10000                      . cgmem
  -- Value (Dijkstra profiles, v12 preview)
  , valueVoltV12           & P.name "value-voltv12-nomadperf"              . P.dreps  10000
  , valueVoltV12Nested     & P.name "value-voltv12-nested-nomadperf"       . P.dreps  10000
  , valueVoltV12NoEBNested & P.name "value-voltv12-noeb-nested-nomadperf"  . P.dreps  10000
  -- Plutus (pre-Voltaire profiles)
  , loop      & P.name "plutus-nomadperf"                                  . P.dreps      0
  , loop      & P.name "plutus-drep1k-nomadperf"                           . P.dreps   1000
  , loop      & P.name "plutus-drep10k-nomadperf"                          . P.dreps  10000
  , loop      & P.name "plutus-drep100k-nomadperf"                         . P.dreps 100000
  , loop2024  & P.name "plutus24-nomadperf"                                . P.dreps      0
  , ecdsa     & P.name "plutus-secp-ecdsa-nomadperf"                       . P.dreps      0
  , schnorr   & P.name "plutus-secp-schnorr-nomadperf"                     . P.dreps      0
  -- Plutus (post-Voltaire profiles)
  , loopVolt    & P.name "plutus-volt-nomadperf"                           . P.dreps  10000
  , loopVolt    & P.name "plutus-v11stub-nomadperf"                        . P.dreps  10000
                . stubPV 11
  , loopVolt    & P.name "plutus-nopf-v11stub-nomadperf"                   . P.dreps  10000
                . stubPV 11 . P.preparedForgingOff
  , loopVolt    & P.name "plutus-v12stub-nomadperf"                        . P.dreps  10000
                . stubPV 12
  , loopVoltV12 & P.name "plutus-voltv12-nomadperf"                        . P.dreps  10000
  , loopV3Volt  & P.name "plutusv3-volt-nomadperf"                         . P.dreps  10000
  , loopV3Volt  & P.name "plutusv3-voltv11-nomadperf"                      . P.dreps  10000 . P.v11Preview
  , loopV3Script15k Types.ScriptInWitness   & P.name "plutusv3-volt-script15k-nomadperf"    . P.dreps 10000
  , loopV3Script15k Types.ScriptByReference & P.name "plutusv3-volt-refscript15k-nomadperf" . P.dreps 10000
  , refScript1MiBDense & P.name "refscript-1mib-dense-volt-nomadperf"      . P.dreps  10000
  , refScript1MiBDenseLoopV3 & P.name "refscript-1mib-dense-loopv3-volt-nomadperf" . P.dreps 10000
  , loopVolt    & P.name "plutus-volt-memx15-nomadperf"                    . P.dreps  10000 . blockMem15x
  , loopVolt    & P.name "plutus-volt-memx2-nomadperf"                     . P.dreps  10000 . blockMem2x
  , loopVolt    & P.name "plutus-volt-lsmt-nomadperf"                      . P.dreps  10000 . ephemeral . P.lsmt
  -- TODO: scaling the BLST workload only works well for 4 txns/block instead of 8. However, comparing it to other steps-constrained workloads, requires 8txns/block (like all of those).
  , blst      & P.name "plutusv3-blst-nomadperf"                           . P.dreps  10000
  , blst      & P.name "plutusv3-blst-stepx15-nomadperf"                   . P.dreps  10000 . P.budgetBlockStepsOneAndAHalf
  , blst      & P.name "plutusv3-blst-stepx2-nomadperf"                    . P.dreps  10000 . P.budgetBlockStepsDouble
  , ripemd    & P.name "plutusv3-ripemd-nomadperf"                         . P.dreps  10000
  , ripemd    & P.name "plutusv3-ripemd-stepx15-nomadperf"                 . P.dreps  10000 . P.budgetBlockStepsOneAndAHalf
  , ripemd    & P.name "plutusv3-ripemd-stepx2-nomadperf"                  . P.dreps  10000 . P.budgetBlockStepsDouble
  , expmod    & P.name "plutusv3-expmod-nomadperf"                         . P.dreps  10000 . P.v11Preview
  ]
  ----------
  -- Voting.
  ----------
  ++
  let valueVoting  = P.empty & baseVoting . V.valueCloud . V.datasetOct2021 . V.fundsVoting . valueDurationVoting . nomadPerf
             . P.descAdd "+ voting" . valueDesc
      plutusVoting = P.empty & baseVoting . V.plutusBase . V.datasetOct2021 . V.fundsVoting . plutusDuration      . nomadPerf
             . P.descAdd "+ voting" . plutusDesc
      loopVoting   = plutusVoting & plutusLoopBase . V.plutusTypeLoop . P.analysisSizeSmall
  in [
  -- Voting
    valueVoting & P.name "value-voting-utxo-volt-nomadperf"              . P.dreps  10000 . P.workloadAppend W.votingWorkloadUtxo
  , valueVoting & P.name "value-voting-volt-nomadperf"                   . P.dreps  10000 . P.workloadAppend W.votingWorkloadx1
  , valueVoting & P.name "value-voting-double-volt-nomadperf"            . P.dreps  10000 . P.workloadAppend W.votingWorkloadx2
  , loopVoting  & P.name "plutus-voting-utxo-volt-nomadperf"             . P.dreps  10000 . P.workloadAppend W.votingWorkloadUtxo
  , loopVoting  & P.name "plutus-voting-volt-nomadperf"                  . P.dreps  10000 . P.workloadAppend W.votingWorkloadx1
  , loopVoting  & P.name "plutus-voting-double-volt-nomadperf"           . P.dreps  10000 . P.workloadAppend W.votingWorkloadx2
  ]
  -----------
  -- Latency.
  -----------
  ++
  let latency =
          P.empty & B.base
        . P.fixedLoaded
        . composeFiftytwo
        -- TODO: Use the same genesis variant as the others and move to "Scenario.Base".
        . V.genesisVariantPreVoltaire
        . V.timescaleCompressed
         -- TODO: "tracer-only" and "idle" have `P.delegators 6`.
         --       Remove and use `V.datasetEmpty` in module "Scenario.Base".
        . P.delegators 0
        . P.workloadAppend L.latencyWorkload
        . P.analysisStandard
  in (
    latency & P.name "latency-nomadperf"
            . P.desc "AWS perf class cluster, stop when all latency services stop"
            . P.traceForwardingOn . nomadPerf
  )
  ----------------------
  -- Testing benchmarks.
  ----------------------
  :
  -- TODO: Inconsistency: "fast*" and "ci-test*" use `V.valueLocal` and "default*" use `V.valueCloud`.
  let valueCI  = P.empty & E.base . V.valueLocal . P.traceForwardingOn . nomadPerf
      fastNP = valueCI
        & E.fastDuration
        -- TODO: Inconsistency: "fast-nomadperf*" uses 52+Explorer nodes   and "ci-test-nomadperf" 2+Explorer nodes.
        . composeFiftytwo
        . genesis
      ciNP = valueCI
        & E.ciTestDuration
        -- TODO: Inconsistency: "ci-test-nomadperf" uses 2+Explorer nodes and "fast-nomadperf*" 52+Explorer nodes.
        . P.torus . V.hosts 2 . P.withExplorerNode
        . genesis
  in [
    fastNP & P.name "fast-nomadperf"
  , ciNP   & P.name "ci-test-nomadperf"
  ]
  ++
  -- TODO: Inconsistency: "fast*" and "ci-test*" use `V.valueLocal` and "default*" use `V.valueCloud`.
  let defNP = P.empty & E.baseNoDataset . V.valueCloud . P.traceForwardingOn . nomadPerf
        . E.defaultDuration
        -- TODO: Inconsistency: "fast-nomadperf*" uses 52+Explorer nodes   and "ci-test-nomadperf" 2+Explorer nodes.
        . P.torus . V.hosts 6 . P.withExplorerNode
        -- TODO: Inconsistency: "ci-test-nomadperf" uses epoch 300        and "fast-nomadperf*" the last know epoch.
        . V.genesisVariantVoltaire64k
        -- TODO: The only ones without 0 delegators.
        --       Fix and remove `E.baseNoDataset` (Same `E.base` for all).
        . P.delegators 6
        . P.analysisUnitary
  in [
    defNP & P.name "default-nomadperf"
  ]
  ++
  let ciBench =
          P.empty
        & P.fixedLoaded
        . V.hosts 2 . P.torus . nomadPerf . P.withExplorerNode
        . V.timescaleCompressed
        . V.genesisVariantVoltaire64k
        . V.datasetMiniature . V.fundsDefault
        . P.shutdownOnBlock 15
        -- TODO: dummy "generator.epochs" ignored in favor of "--shutdown-on".
        . P.generatorEpochs 3 . P.initCooldown 5
        . P.analysisStandard
        . P.desc "Miniature dataset, CI-friendly duration, bench scale"
  -- 2 nodes, Nomad perf
  in [
    ciBench & P.name "ci-bench-nomadperf"            . V.valueLocal . P.dreps 0 . P.traceForwardingOn
  ]


--------------------------------------------------------------------------------

nomadPerfBase :: Types.Profile -> Types.Profile
nomadPerfBase =
  -- Exact regions with availability zone (AZ) to match.
  P.regions
    [
      Types.AWS Types.EU_CENTRAL_1
    , Types.AWS Types.US_EAST_1
    , Types.AWS Types.AP_SOUTHEAST_2
    ]
  .
  -- Logical cluster separation. To avoid conflicts with same-server machines.
  P.nomadNamespace "perf" . P.nomadClass "perf"
  .
  -- Instance types will be used as Group "constraints".
  P.awsInstanceTypes (Types.ByNodeType {
    Types.producer = "c5d.2xlarge"
  , Types.explorer = Just "m5.4xlarge"
  })
  .
  -- Force all network related stuff to "attr.unique.platform.aws.public-ipv4".
  P.usePublicRouting
  .
  -- Nomad cloud backend Jobs won't start below these levels.
  P.clusterMinimunStorage (Just $ Types.ByNodeType {
    Types.producer = 12582912
  , Types.explorer = Just 14155776
  })
  .
  -- Flag to use SSH instead of `nomad exec` to fetch the logs.
  P.nomadSSHLogsOn
  .
  -- Don't stop the Nomad Job when finished.
  P.clusterKeepRunningOn

nomadPerf :: Types.Profile -> Types.Profile
nomadPerf =
  nomadPerfBase . nomadPerfResourcesAll

nomadPerfResourcesAll :: Types.Profile -> Types.Profile
nomadPerfResourcesAll =
  -- This will be used as constraints at the Task level.
  P.nomadResources (Types.ByNodeType {
    Types.producer = Types.Resources {
      Types.cores = 8
    , Types.memory = 15400
    , Types.memory_max = 16000
    }
  -- Explorer is unchanged between cloud profiles.
  , Types.explorer = Just resourcesExplorer
  })

resourcesExplorer :: Types.Resources
resourcesExplorer =
  Types.Resources {
    Types.cores = 16
  , Types.memory = 32000
  , Types.memory_max = 64000
  }
