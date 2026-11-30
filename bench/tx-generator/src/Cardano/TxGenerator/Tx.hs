{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module  Cardano.TxGenerator.Tx
        (module Cardano.TxGenerator.Tx)
        where

import           Cardano.Api hiding (txId)
import           Cardano.Api.Compatible (CompatibleTxBodyContent (..), CompatibleTxError,
                   createCompatibleTx, defaultCompatibleTxBodyContent)
import qualified Cardano.Api.Compatible as Compatible (addWitnesses)
import qualified Cardano.Api.Experimental as Exp
import qualified Cardano.Api.Experimental.Tx as Exp

import qualified Cardano.Ledger.Coin as L
import qualified Cardano.Ledger.Core as L (PParams, addrTxWitsL, bodyTxL, witsTxL)
import           Cardano.Ledger.Tools (estimateMinFeeTx)
import           Cardano.TxGenerator.Fund
import           Cardano.TxGenerator.Types
import           Cardano.TxGenerator.Utils (txIdFromSignedTx)

import           Data.Bifunctor (first)
import qualified Data.ByteString as BS (length)
import           Data.Function ((&))
import           Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import           Lens.Micro ((.~), (^.))


-- | 'genTx' builds and signs a transaction with
-- 'Cardano.Api.Compatible.createCompatibleTx', in any Shelley-based era.
-- Partially applied to its first 4 arguments, it is a 'TxGenerator': a
-- function from the funds to spend and the outputs to create.
genTx :: forall era. IsShelleyBasedEra era
  => L.PParams (ShelleyLedgerEra era)
  -> ([TxIn], [Fund])
  -- ^ Collateral inputs, and the funds they spend (for their signing keys)
  -> L.Coin
  -> TxMetadataInEra era
  -> TxGenerator era
genTx ledgerParameters (collateralIns, collFunds) fee metadata inFunds outputs =
  shelleyBasedEraConstraints sbe $ do
    let bodyContent = (defaultCompatibleTxBodyContent sbe)
          { compatibleTxIns = map (\f -> (getFundTxIn f, getFundWitness @era f)) inFunds
          , compatibleTxOuts = outputs
          , compatibleTxFee = fee
          , compatibleTxInsCollateral = collateralIns
          , compatibleTxProtocolParams = Just ledgerParameters
          , compatibleTxMetadata = metadata
          }
    unsignedTx@(ShelleyTx _ unsignedLedgerTx) <-
      first (\err -> TxGenError $ "genTx: " ++ show (err :: CompatibleTxError)) $
        createCompatibleTx sbe bodyContent
    let ledgerBody = unsignedLedgerTx ^. L.bodyTxL
        witVKeys = [ makeShelleyKeyWitness' sbe ledgerBody (WitnessPaymentKey key)
                   | key <- mapMaybe getFundKey $ inFunds ++ collFunds ]
        ShelleyTx _ signedLedgerTx = Compatible.addWitnesses witVKeys unsignedTx
        tx = Exp.SignedTx signedLedgerTx
    Right (tx, txIdFromSignedTx tx)
 where
  sbe = shelleyBasedEra @era

-- | 'estimateTxFee' estimates the minimum fee of a transaction, counting
-- @keyWitnesses@ key witnesses instead of the ones it already carries, so that
-- a signed transaction preview is estimated like its unsigned counterpart.
estimateTxFee :: forall era. IsShelleyBasedEra era
  => L.PParams (ShelleyLedgerEra era)
  -> Exp.SignedTx era
  -> Word
  -> L.Coin
estimateTxFee ledgerParameters (Exp.SignedTx ledgerTx) keyWitnesses =
  shelleyBasedEraConstraints (shelleyBasedEra @era) $
    estimateMinFeeTx ledgerParameters (ledgerTx & L.witsTxL . L.addrTxWitsL .~ mempty)
      (fromIntegral keyWitnesses) 0 0

-- | The number of key witnesses a signed transaction carries: one for each
-- key among the funds it spends and its collateral, a key used twice once.
txKeyWitnesses :: forall era. IsShelleyBasedEra era => Exp.SignedTx era -> Word
txKeyWitnesses (Exp.SignedTx ledgerTx) = shelleyBasedEraConstraints (shelleyBasedEra @era) $
  fromIntegral $ Set.size $ ledgerTx ^. L.witsTxL . L.addrTxWitsL

txSizeInBytes :: forall era. IsShelleyBasedEra era =>
     Exp.SignedTx era
  -> Int
txSizeInBytes tx@(Exp.SignedTx _)
  = BS.length $ serialiseToRawBytes tx
