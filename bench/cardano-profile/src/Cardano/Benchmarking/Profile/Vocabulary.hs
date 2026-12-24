{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE OverloadedStrings #-}

--------------------------------------------------------------------------------

module Cardano.Benchmarking.Profile.Vocabulary (
  datasetEmpty
, datasetSmall, datasetMiniature, datasetCurrent, datasetOct2021

, timescaleCompressed, timescaleSmall, timescaleModel
, timescaleMainnet, timescaleDevops

, genesisVariantLeios, genesisVariantLeiosNoEB
, genesisVariantLatest
, genesisVariantPreVoltaire, genesisVariantVoltaire, genesisVariantVoltaire64k
, genesisVariantVanRossem, genesisVariantVanRossem64k

, fundsDefault, fundsDouble, fundsVoting, fundsQuadruple

, hosts

, beanCompat

, valueBase, valueLocal, valueCloud
, plutusBase, plutusLoop, plutusLoopV3
, plutusSaturation, plutusDoubleSaturation, plutusDoublePlusSaturation

, plutusTypeLoop, plutusTypeLoopV3, plutusTypeLoopV4, plutusTypeLoop2024, plutusTypeECDSA, plutusTypeSchnorr
, plutusTypeBLST, plutusTypeRIPEMD, plutusTypeRIPEMD_4tx, plutusTypeMultScalarMultG1
, plutusTypeSchnorrV3
, plutusTypeExpMod
) where

--------------------------------------------------------------------------------

import           Prelude
import           GHC.Stack (HasCallStack)
-- Package: aeson.
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
-- Package: vector.
import qualified Data.Vector as Vector
-- Package: self.
import qualified Cardano.Benchmarking.Profile.Primitives as P
import qualified Cardano.Benchmarking.Profile.Types as Types

--------------------------------------------------------------------------------

-- Definition vocabulary: dataset size.
---------------------------------------

-- If zero delegators, numbers of pools is used (same as nodes for non-dense).
datasetEmpty :: Types.Profile -> Types.Profile
datasetEmpty =     P.utxo        0 . P.delegators       0 . P.dreps 0

datasetSmall :: Types.Profile -> Types.Profile
datasetSmall =     P.utxo  1000000 . P.delegators  200000 . P.dreps 0

-- Used only by "ci-bench*" and "10-*", including one profile with DReps.
datasetMiniature :: Types.Profile -> Types.Profile
datasetMiniature = P.utxo   500000 . P.delegators  100000

datasetCurrent :: Types.Profile -> Types.Profile
datasetCurrent =   P.utxo 10000000 . P.delegators 1300000 . P.dreps 0

-- Dataset used with variable DRep count.
datasetOct2021 :: Types.Profile -> Types.Profile
datasetOct2021 =   P.utxo  4000000 . P.delegators 1000000

-- Definition vocabulary: timescale.
------------------------------------

timescaleCompressed :: Types.Profile -> Types.Profile
timescaleCompressed =
    P.slotDuration 1 . P.epochLength 600
  . P.activeSlotsCoeff 0.05 . P.parameterK 3

timescaleSmall :: Types.Profile -> Types.Profile
timescaleSmall =
    P.epochLength 1200 . P.parameterK 6
  . P.slotDuration 1 . P.activeSlotsCoeff 0.05

-- Used by "model", "value", and "plutus".
timescaleModel :: Types.Profile -> Types.Profile
timescaleModel =
    P.slotDuration 1 . P.epochLength 8000
  . P.activeSlotsCoeff 0.05 . P.parameterK 40

timescaleMainnet :: Types.Profile -> Types.Profile
timescaleMainnet =
    P.slotDuration 1 . P.epochLength 432000
  . P.activeSlotsCoeff 0.05 . P.parameterK 2160

-- Only used in "devops".
timescaleDevops :: Types.Profile -> Types.Profile
timescaleDevops =
    P.slotDuration 0.2 . P.epochLength 1000
  . P.activeSlotsCoeff 0.1 . P.parameterK 10

-- Definition vocabulary: genesis variants.
-------------------------------------------

-- Last epoch in data/genesis/epoch-timeline.json and v12Preview.
genesisVariantLeios :: Types.Profile -> Types.Profile
genesisVariantLeios = genesisVariantLatest . P.v12Preview

-- genesisVariantLeios without endorser blocks: no committee and no
-- endorser-block capacity.
genesisVariantLeiosNoEB :: Types.Profile -> Types.Profile
genesisVariantLeiosNoEB = genesisVariantLatest . P.noEB . P.v12Preview

-- See: data/genesis/epoch-timeline.json
-- should always reference the latest entry in data/genesis/epoch-timeline.json
genesisVariantLatest :: Types.Profile -> Types.Profile
genesisVariantLatest = P.pparamsEpoch 638

-- references the latest Babbage epoch in data/genesis/epoch-timeline.json
genesisVariantBabbageLatest :: Types.Profile -> Types.Profile
genesisVariantBabbageLatest = P.pparamsEpoch 492

-- Latest Babbage epoch in data/genesis/epoch-timeline.json, including the "v8-preview" overlay.
genesisVariantPreVoltaire :: Types.Profile -> Types.Profile
genesisVariantPreVoltaire = genesisVariantBabbageLatest . P.v8Preview

-- First Conway epoch in data/genesis/epoch-timeline.json; implicitly includes v8Preview and v9Prievew already
genesisVariantVoltaire :: Types.Profile -> Types.Profile
genesisVariantVoltaire = P.pparamsEpoch 537

-- `genesisVariantVoltaire` with a reduced 64k block size (the "blocksize64k" overlay).
genesisVariantVoltaire64k :: Types.Profile -> Types.Profile
genesisVariantVoltaire64k = genesisVariantVoltaire . P.blocksize64k

-- First protocol version 11 epoch (Van Rossem) in data/genesis/epoch-timeline.json.
genesisVariantVanRossem :: Types.Profile -> Types.Profile
genesisVariantVanRossem = P.pparamsEpoch 638

-- `genesisVariantVanRossem` with a reduced 64k block size (the "blocksize64k" overlay).
genesisVariantVanRossem64k :: Types.Profile -> Types.Profile
genesisVariantVanRossem64k = genesisVariantVanRossem . P.blocksize64k

-- Definition vocabulary: funds.
--------------------------------

-- Defined in the "genesis" property and it's for the tx-generator.
fundsDefault :: Types.Profile -> Types.Profile
fundsDefault = P.poolBalance 1000000000000000 . P.funds 10000000000000 . P.utxoKeys 1

-- Some profiles have a higher `funds_balance` in `Genesis`. Needed? Fix it?
fundsDouble :: Types.Profile -> Types.Profile
fundsDouble =  P.poolBalance 1000000000000000 . P.funds 20000000000000 . P.utxoKeys 1

fundsVoting :: Types.Profile -> Types.Profile
fundsVoting =  P.poolBalance 1000000000000000 . P.funds 40000000000000 . P.utxoKeys 2

-- For chain creation with very large blocks (~800k submitted value txs).
fundsQuadruple :: Types.Profile -> Types.Profile
fundsQuadruple = P.poolBalance 1000000000000000 . P.funds 40000000000000 . P.utxoKeys 1


-- Definition vocabulary: composition.
--------------------------------------

-- Helper: Sets the numbers of hosts and its analysis filter at the same time.
hosts :: Integer -> Types.Profile -> Types.Profile
hosts i =
    P.hosts i
  . P.cBlockMinimumAdoptions (i -1)

-- Definition vocabulary: node compatibility.
---------------------------------------------

-- | A profile turned into its bean-compatible counterpart, named
-- "<name>-beancompat": the node as close to the bean node as its config gets,
-- with trace forwarding, ledger snapshots and the EKG backend off, as bean has
-- none of them, and the busiest traces bean doesn't emit down to warnings.
-- Everything else is the profile's own, so NODE=bean runs bean producers on the
-- same profile. Applies to a named profile.
beanCompat :: HasCallStack => Types.Profile -> Types.Profile
beanCompat p
  | null (Types.name p) = error "beanCompat: the profile has no name yet."
  | otherwise =
      ( P.traceForwardingOff
      . P.ledgerSnapshotsOff
      . P.ekgBackendOff
      . beanCompatTraces
      ) p {Types.name = Types.name p ++ "-beancompat"}

-- The node's busiest traces that bean doesn't emit, kept to warnings and above
-- so the two write about the same number of trace lines. locli reads none.
beanCompatTraces :: HasCallStack => Types.Profile -> Types.Profile
beanCompatTraces p =
  -- Its "TraceEmitDeltaQ" ignores a severity threshold, as the remote one does
  -- (see "tracing.nix").
    P.traceSeverity "Net.Mux.Local.Bearer" "Silence"
  $ foldr (`P.traceSeverity` "Warning") p
  [ -- Every local (node-to-client) connection, as the generator opens one
    -- per transaction it submits that way.
    "Net.ConnectionManager.Local"
  , "Net.Handshake.Local"
  , "Net.InboundGovernor.Local"
    -- "tracing.nix" configures this one apart from its parent.
  , "Net.InboundGovernor.Local.RemoteState"
  , "Net.Mux.Local"
  , "Net.Server.Local"
    -- Transaction intake besides "Collected" and "Processed".
  , "TxSubmission.TxInbound.AddedToMempool"
  , "TxSubmission.TxInbound.CanRequestMoreTxs"
  , "TxSubmission.TxInbound.CannotRequestMoreTxs"
    -- Every slot.
  , "Forge.StateInfo"
  ]

-- Definition vocabulary: workload (value / full blocks).
---------------------------------------------------------

valueBase :: Types.Profile -> Types.Profile
valueBase = P.txIn 2 . P.txOut 2 . P.txFee 1000000

-- current_tps_saturation_value
-- Helper base for the common value workload case.
valueLocal :: Types.Profile -> Types.Profile
valueLocal = valueBase . P.tps 15

-- nomad_perf_tps_saturation_value
-- Helper base for the common value workload case.
-- Also used by non-cloud profile "default".
valueCloud :: Types.Profile -> Types.Profile
valueCloud = valueBase . P.tps 12

-- Definition vocabulary: workload (plutus / small blocks).
-----------------------------------------------------------

{- TODO: Add filters, was part of "plutus_base"
    , analysis:
      { filters:                        ["size-small"]
      }
-}
plutusBase :: Types.Profile -> Types.Profile
plutusBase = P.txIn 1 . P.txOut 1

-- Helper base for the common plutus loop workload case.
plutusLoop :: Types.Profile -> Types.Profile
plutusLoop =
    plutusSaturation
  . plutusTypeLoop

-- Higher submission pressure than `plutusSaturation`: with the LoopV3 script
-- each tx already maxes out the per-tx execution-unit budget, so a block
-- caps out at a handful of txs regardless of tps; a low tps just means the
-- mempool takes many blocks to refill to that cap after each empty start.
plutusLoopV3 :: Types.Profile -> Types.Profile
plutusLoopV3 =
    plutusBase . P.tps 0.30
  . plutusTypeLoopV3

plutusSaturation :: Types.Profile -> Types.Profile
plutusSaturation =
    plutusBase . P.tps 0.20

-- Used by "plutuscall*" and "model*" saturation.
plutusDoubleSaturation :: Types.Profile -> Types.Profile
plutusDoubleSaturation =
    plutusBase . P.tps 0.40

-- Used by "ci-bench*" and "plutuscall-volt*" for "secp" and "blst"
plutusDoublePlusSaturation :: Types.Profile -> Types.Profile
plutusDoublePlusSaturation =
    plutusBase . P.tps 0.48

-- Plutus types ("type", "script" and "redeemer").
--------------------------------------------------

plutusTypeLoop :: Types.Profile -> Types.Profile
plutusTypeLoop =
    P.plutusType "LimitSaturationLoop" . P.plutusScript "Loop"
  . P.redeemerInt 1000000
  . P.txFee 1415000

plutusTypeLoopV3 :: Types.Profile -> Types.Profile
plutusTypeLoopV3 =
    P.plutusType "LimitSaturationLoop" . P.plutusScript "LoopV3"
  . P.redeemerInt 1000000
  . P.txFee 1452000

-- | LoopV3 as a Plutus V4 script; it needs the v12 preview (Dijkstra).
plutusTypeLoopV4 :: Types.Profile -> Types.Profile
plutusTypeLoopV4 =
    P.plutusType "LimitSaturationLoop" . P.plutusScript "LoopV4"
  . P.redeemerInt 1000000
  . P.txFee 1452000

plutusTypeLoop2024 :: Types.Profile -> Types.Profile
plutusTypeLoop2024 =
    P.plutusType "LimitSaturationLoop" . P.plutusScript "Loop2024"
  . P.redeemerInt 1000000
  . P.txFee 1415000

plutusTypeECDSA :: Types.Profile -> Types.Profile
plutusTypeECDSA =
    P.plutusType "LimitTxPerBlock_8" . P.plutusScript "EcdsaSecp256k1Loop"
  . P.redeemerFields [
      KeyMap.fromList [("int",   Aeson.Number 1000000.0)]
    , KeyMap.fromList [("bytes", Aeson.String "0392d7b94bc6a11c335a043ee1ff326b6eacee6230d3685861cd62bce350a172e0")]
    , KeyMap.fromList [("bytes", Aeson.String "16e0bf1f85594a11e75030981c0b670370b3ad83a43f49ae58a2fd6f6513cde9")]
    , KeyMap.fromList [("bytes", Aeson.String "5fb12954b28be6456feb080cfb8467b6f5677f62eb9ad231de7a575f4b6857512754fb5ef7e0e60e270832e7bb0e2f0dc271012fa9c46c02504aa0e798be6295")]
    ]
  . P.txFee 1008000

plutusTypeSchnorr :: Types.Profile -> Types.Profile
plutusTypeSchnorr =
    P.plutusType "LimitTxPerBlock_8"   . P.plutusScript "SchnorrSecp256k1Loop"
  . P.redeemerFields [
      KeyMap.fromList [("int",   Aeson.Number 1000000.0)]
    , KeyMap.fromList [("bytes", Aeson.String "599de3e582e2a3779208a210dfeae8f330b9af00a47a7fb22e9bb8ef596f301b")]
    , KeyMap.fromList [("bytes", Aeson.String "30303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030")]
    , KeyMap.fromList [("bytes", Aeson.String "5a56da88e6fd8419181dec4d3dd6997bab953d2fc71ab65e23cfc9e7e3d1a310613454a60f6703819a39fdac2a410a094442afd1fc083354443e8d8bb4461a9b")]
    ]
  . P.txFee 1004000

plutusTypeBLST :: Types.Profile -> Types.Profile
plutusTypeBLST =
    P.plutusType "LimitTxPerBlock_8"   . P.plutusScript "HashOntoG2AndAdd"
  . P.redeemerFields [
        KeyMap.fromList [("int",  Aeson.Number 1000000.0)]
      , KeyMap.fromList [("list", Aeson.Array $ Vector.fromList [
          Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "714805c6")]
        , Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "c413111e")]
        , Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "2d7eb870")]
        , Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "4ecbd6a1")]
        ])
      ]
    ]
  . P.txFee 940000

-- the bytes content is arbitrary, but should be of the same size as RIPEMD-160 output, i.e. 160 bits
plutusTypeRIPEMD :: Types.Profile -> Types.Profile
plutusTypeRIPEMD =
    P.plutusType "LimitTxPerBlock_8"   . P.plutusScript "Ripemd160"
  . P.redeemerFields [
      KeyMap.fromList [("int",   Aeson.Number 1000000.0)]
    , KeyMap.fromList [("bytes", Aeson.String "5a56da88e6fd8419181dec4d3dd6997bab953d2f")]
    ]
  . P.txFee 940000

  -- the bytes content is arbitrary, but should be of the same size as RIPEMD-160 output, i.e. 160 bits
plutusTypeRIPEMD_4tx :: Types.Profile -> Types.Profile
plutusTypeRIPEMD_4tx =
    P.plutusType "LimitTxPerBlock_4"   . P.plutusScript "Ripemd160"
  . P.redeemerFields [
      KeyMap.fromList [("int",   Aeson.Number 1000000.0)]
    , KeyMap.fromList [("bytes", Aeson.String "5a56da88e6fd8419181dec4d3dd6997bab953d2f")]
    ]
  . P.txFee 915500

-- there must always be 1 scalar value less than there are points.
-- for the rationale about the redeemer structure, see note in
-- the script's source: bench/plutus-scripts-bench/src/Cardano/Benchmarking/PlutusScripts/MultiScalarMulG1.hs
plutusTypeMultScalarMultG1 :: Types.Profile -> Types.Profile
plutusTypeMultScalarMultG1 =
    P.plutusType "LimitTxPerBlock_4"   . P.plutusScript "MultiScalarMulG1"
  . P.redeemerFields [
        KeyMap.fromList [("int",  Aeson.Number 1000000.0)]
      , KeyMap.fromList [("list", Aeson.Array $ Vector.fromList [
          Aeson.Object $ KeyMap.fromList [("int", Aeson.Number 871345174532.0)]
        , Aeson.Object $ KeyMap.fromList [("int", Aeson.Number 987654321.0)]
        ])
      ]
      , KeyMap.fromList [("list", Aeson.Array $ Vector.fromList [
          Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "ab5d1d67b495361c3297c721cf3c9dc510fc5055bdf92fefc1e67d91a00a765520150428eb4c2fb01902d41d5ca62d85")]
        , Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "88c7e388ee58f1db9a24d7098b01d13634298bebf2d159254975bd450cb0d287fcc622eb71edde8b469a8513551baf1f")]
        , Aeson.Object $ KeyMap.fromList [("bytes", Aeson.String "95e4262f370607b2765312297461a04a3fb1fbb83e998a8e7d0f237017df86c5fb01f85101177c3dd41586df05b038cb")]
        ])
      ]
    ]
  . P.txFee 572000

plutusTypeSchnorrV3 :: Types.Profile -> Types.Profile
plutusTypeSchnorrV3 =
    P.plutusType "LimitTxPerBlock_4"   . P.plutusScript "SchnorrSecp256k1LoopV3"
  . P.redeemerFields [
      KeyMap.fromList [("int",   Aeson.Number 1000000.0)]
    , KeyMap.fromList [("bytes", Aeson.String "599de3e582e2a3779208a210dfeae8f330b9af00a47a7fb22e9bb8ef596f301b")]
    , KeyMap.fromList [("bytes", Aeson.String "30303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030303030")]
    , KeyMap.fromList [("bytes", Aeson.String "5a56da88e6fd8419181dec4d3dd6997bab953d2fc71ab65e23cfc9e7e3d1a310613454a60f6703819a39fdac2a410a094442afd1fc083354443e8d8bb4461a9b")]
    ]
  . P.txFee 586000

-- redeemer is a flat `(n, a, m)`: `n` (the loop counter) must stay the first
-- numeric value in the encoding, cf. bench/plutus-scripts-bench/src/Cardano/Benchmarking/PlutusScripts/ExpModInteger.hs
-- `n`'s placeholder here must NOT be 1000000: the mandatory `scriptDataModifyNumber
-- (const 1_000_000)` reset step (Cardano.TxGenerator.PlutusContext) detects "already
-- found a number to change" by comparing before/after values, so if this placeholder
-- already equals 1000000 the reset is a false-negative no-op and falls through to
-- corrupt `a` instead. Keep it at 0.
-- txFee is rounded up from the unscaled "txperblock_4" baseline fee (1262499)
-- reported by `calibrate-script run ExpModInteger txperblock_4`,
-- cf. bench/tx-generator/summaries_ExpModInteger.json
plutusTypeExpMod :: Types.Profile -> Types.Profile
plutusTypeExpMod =
    P.plutusType "LimitTxPerBlock_4"   . P.plutusScript "ExpModInteger"
  . P.redeemerFields [
      KeyMap.fromList [("int", Aeson.Number 0.0)]
    , KeyMap.fromList [("int", Aeson.Number 3.0)]
    , KeyMap.fromList [("int", Aeson.Number 2305843009213693951.0)]
    ]
  . P.txFee 1275000

