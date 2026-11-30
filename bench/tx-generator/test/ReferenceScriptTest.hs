{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-all-missed-specialisations -Wno-missed-specialisations #-}
module ReferenceScriptTest
  ( referenceScriptTests
  ) where

import           Prelude

import           Cardano.Api (ConwayEra, DijkstraEra, LedgerProtocolParameters (..), shelleyBasedEra)
import           Cardano.Benchmarking.Script.Aeson (readProtocolParametersFile)
import           Cardano.Ledger.BaseTypes (unboundRational)
import           Cardano.Ledger.BaseTypes.NonZero (unNonZero)
import           Cardano.Ledger.Conway.PParams (ppMinFeeRefScriptCostPerByteL)
import           Cardano.Ledger.Dijkstra.PParams (ppRefScriptCostMultiplierL, ppRefScriptCostStrideL)
import           Cardano.TxGenerator.ProtocolParameters (ProtocolParameters (..),
                   convertToLedgerProtocolParameters, fromLedgerPParams)

import           Lens.Micro ((^.))
import           System.FilePath ((</>))
import           Test.Tasty
import           Test.Tasty.HUnit


referenceScriptTests :: TestTree
referenceScriptTests = testGroup "reference scripts"
  [ testCase "reference script fees survive the conversion to and from ledger parameters" $ do
      conway <- readProtocolParametersFile ("data" </> "protocol-parameters-v10.json")
      dijkstra <- readProtocolParametersFile ("data" </> "protocol-parameters-v11.json")
      conwayLedger <- either (assertFailure . show) (pure . unLedgerProtocolParameters) $
        convertToLedgerProtocolParameters (shelleyBasedEra @ConwayEra) (withRefScriptFee conway)
      dijkstraLedger <- either (assertFailure . show) (pure . unLedgerProtocolParameters) $
        convertToLedgerProtocolParameters (shelleyBasedEra @DijkstraEra) (withRefScriptTiers $ withRefScriptFee dijkstra)
      unboundRational (conwayLedger ^. ppMinFeeRefScriptCostPerByteL) @?= 15
      unboundRational (dijkstraLedger ^. ppMinFeeRefScriptCostPerByteL) @?= 15
      unNonZero (dijkstraLedger ^. ppRefScriptCostStrideL) @?= 25_600
      unboundRational (dijkstraLedger ^. ppRefScriptCostMultiplierL) @?= 6 / 5
      fromLedgerPParams (shelleyBasedEra @ConwayEra) conwayLedger
        @?= withRefScriptFee (fromLedgerPParams (shelleyBasedEra @ConwayEra) conwayLedger)
      let fromDijkstra = fromLedgerPParams (shelleyBasedEra @DijkstraEra) dijkstraLedger
      (protocolParamMinFeeRefScriptCostPerByte fromDijkstra, protocolParamRefScriptCostStride fromDijkstra,
       protocolParamRefScriptCostMultiplier fromDijkstra) @?= (Just 15, Just 25_600, Just (6 / 5))
  ]

-- | The reference script fee of mainnet; the generator's parameter files do
-- not set it.
withRefScriptFee :: ProtocolParameters -> ProtocolParameters
withRefScriptFee pparams = pparams { protocolParamMinFeeRefScriptCostPerByte = Just 15 }

-- | The reference script fee tiers, which are protocol parameters since Dijkstra,
-- as Conway fixes them.
withRefScriptTiers :: ProtocolParameters -> ProtocolParameters
withRefScriptTiers pparams = pparams
  { protocolParamRefScriptCostStride = Just 25_600
  , protocolParamRefScriptCostMultiplier = Just (6 / 5)
  }
