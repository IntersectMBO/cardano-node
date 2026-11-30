{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-|
Module      : Cardano.Benchmarking.Wallet
Description : Basic functions to manipulate wallets.

Besides the basic wallet functions, this module has the 'Destination's that
transactions pay their outputs to. A transaction's outputs are planned with
'payTo' before it is built, and once its id is known, 'storeOutputs' puts the
funds they become into their destinations' wallets.
-}
module Cardano.Benchmarking.Wallet where
import           Cardano.Api hiding (txId)

import qualified Cardano.Api.Experimental as Exp
import qualified Cardano.Api.Experimental.Tx as Exp
import qualified Cardano.Ledger.Coin as L
import           Cardano.TxGenerator.FundQueue as FundQueue
import           Cardano.TxGenerator.Types
import           Cardano.TxGenerator.UTxO

import           Prelude

import           Control.Concurrent.MVar

import           Streaming

-- | All the actual functionality of Wallet / WalletRef has been removed
-- and WalletRef has been stripped down to MVar FundQueue.
-- The implementation of Wallet has become trivial.
-- Todo: Remove trivial wrapper functions.
type WalletRef = MVar FundQueue

-- | The transactions a generator produces. A `Control.Monad.Error.MonadError`
-- might also fit here, but that's a deprecated interface relative to
-- `Control.Monad.Trans.Except.ExceptT`:
-- @
-- type TxStream m era = Stream (Of (Tx era)) m (Maybe TxGenError)
-- @
type TxStream m era = Stream (Of (Either TxGenError (Exp.SignedTx era))) m ()

-- | This creates a new `MVar` with an `emptyFundQueue` vs. truly
-- initializing a preexisting `WalletRef`.
initWallet :: IO WalletRef
initWallet = newMVar emptyFundQueue

-- | This reads an `MVar` and applies a function to the copied content.
askWalletRef :: WalletRef -> (FundQueue -> a) -> IO a
askWalletRef r f = do
  w <- readMVar r
  return $ f w

-- | This does an insertion into the `MVar` contents.
walletRefInsertFund :: WalletRef -> Fund -> IO ()
walletRefInsertFund ref fund = modifyMVar_  ref $ \w -> return $ FundQueue.insertFund w fund

-- | 'walletSource' takes @munch@ funds from the front of a wallet, for a
-- transaction to spend.
walletSource :: WalletRef -> Int -> FundSource IO
walletSource ref munch = modifyMVar ref $ \fifo -> return $ case removeFunds munch fifo of
  Nothing -> (fifo, Left $ TxGenError "WalletSource: out of funds")
  Just (newFifo, funds) -> (newFifo, Right funds)

-- | Just a preview of the wallet's funds; wallet remains unmodified.
walletPreview :: WalletRef -> Int -> IO [Fund]
walletPreview ref munch = do
  fifo <- readMVar ref
  return $ maybe (toList fifo) snd (removeFunds munch fifo)

-- | Where a pay mode pays outputs to: the wallet that keeps the funds they
-- become, and the output paying a value.
data Destination era = Destination
  { destinationWallet :: !WalletRef
  , destinationOutput :: L.Coin -> Output era
  }

-- | A destination that pays every output with @output@.
newDestination :: WalletRef -> (L.Coin -> Output era) -> Destination era
newDestination = Destination

-- | An output of a transaction being built, paid to a destination, which
-- keeps the fund it becomes.
data TxOutput era
  = Paid !(Destination era) !(Output era)

txOutputTxOut :: TxOutput era -> Exp.TxOut (ShelleyLedgerEra era)
txOutputTxOut (Paid _ output) = outputTxOut output

-- | The outputs paying @values@ to a destination.
payTo :: Destination era -> [L.Coin] -> [TxOutput era]
payTo d values = [ Paid d (destinationOutput d value) | value <- values ]

-- | 'storeOutputs' stores the funds that the outputs of transaction @txId@
-- become in their destinations' wallets, in output order. @outputs@ are given
-- in the order the transaction creates them.
storeOutputs :: IsShelleyBasedEra era => TxId -> [TxOutput era] -> IO ()
storeOutputs txId outputs = sequence_
  [ walletRefInsertFund (destinationWallet d) (outputFund txId txIx output)
  | (txIx, Paid d output) <- zip [TxIx 0 ..] outputs ]

-- | 'buildAndStore' builds the transaction spending @inFunds@ into @outputs@
-- with @txGenerator@, and stores the funds its outputs become.
buildAndStore :: IsShelleyBasedEra era
  => TxGenerator era
  -> [Fund]
  -> [TxOutput era]
  -> ExceptT TxGenError IO (Exp.SignedTx era)
buildAndStore txGenerator inFunds outputs = do
  (tx, txId) <- hoistEither $ txGenerator inFunds (map txOutputTxOut outputs)
  liftIO $ storeOutputs txId outputs
  return tx
