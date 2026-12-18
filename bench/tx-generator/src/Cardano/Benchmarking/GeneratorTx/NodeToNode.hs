{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_GHC -fno-warn-orphans -Wno-unticked-promoted-constructors -Wno-all-missed-specialisations #-}

module Cardano.Benchmarking.GeneratorTx.NodeToNode
  ( ConnectClient
  , benchmarkConnectTxSubmit
  ) where

import           Cardano.Benchmarking.LogTypes (EnvConsts (..), SendRecvConnect,
                   SendRecvTxSubmission2)
import           Cardano.Network.Diffusion.Configuration (defaultNodeTxSubmissionConfig)
import           Cardano.Network.NodeToClient (chainSyncPeerNull)
import           Cardano.Network.NodeToNode (NetworkConnectTracers (..))
import qualified Cardano.Network.NodeToNode as NtN
import           Cardano.Prelude (forever, liftIO, throwIO)
import           Cardano.TxGenerator.Setup.NixService (defaultKeepaliveTimeout, getKeepaliveTimeout)
import           Ouroboros.Consensus.Block.Abstract
import           Ouroboros.Consensus.Byron.Ledger.Mempool (GenTx)
import qualified Ouroboros.Consensus.Cardano as Consensus (CardanoBlock)
import           Ouroboros.Consensus.Ledger.SupportsMempool (GenTxId)
import           Ouroboros.Consensus.Network.NodeToNode (Codecs (..), defaultCodecs)
import           Ouroboros.Consensus.Node.NetworkProtocolVersion
import           Ouroboros.Consensus.Node.Run (RunNode)
import           Ouroboros.Consensus.Shelley.Eras (StandardCrypto)
import           Ouroboros.Network.Channel (Channel (..))
import           Ouroboros.Network.Context
import           Ouroboros.Network.ControlMessage (continueForever)
import           Ouroboros.Network.DeltaQ (defaultGSV)
import           Ouroboros.Network.Driver (runPeer, runPeerWithLimits)
import           Ouroboros.Network.KeepAlive
import           Ouroboros.Network.Magic
import           Ouroboros.Network.Mux (MiniProtocolCb (..), OuroborosApplication (..),
                   OuroborosBundle, RunMiniProtocol (..))
import           Ouroboros.Network.PerasSupport (PerasSupport (..))
import           Ouroboros.Network.PeerSelection.PeerSharing (PeerSharing (..))
import           Ouroboros.Network.PeerSelection.PeerSharing.Codec (decodeRemoteAddress,
                   encodeRemoteAddress)
import           Ouroboros.Network.Protocol.BlockFetch.Client (BlockFetchClient (..),
                   blockFetchClientPeer)
import           Ouroboros.Network.Protocol.Handshake.Version (foldMapVersions,
                   simpleSingletonVersions)
import           Ouroboros.Network.Protocol.KeepAlive.Client hiding (SendMsgDone)
import           Ouroboros.Network.Protocol.KeepAlive.Codec
import           Ouroboros.Network.Protocol.PeerSharing.Client (PeerSharingClient (..),
                   peerSharingClientPeer)
import           Ouroboros.Network.Protocol.TxSubmission2.Client (TxSubmissionClient,
                   txSubmissionClientPeer)
import           Ouroboros.Network.Snocket (socketSnocket)
import           Ouroboros.Network.TxSubmission.Inbound.V2 (TxSubmissionLogicVersion (..))

import           Prelude

import           Codec.Serialise (DeserialiseFailure)
import           Control.Concurrent.Class.MonadSTM.Strict (newTVarIO)
import           Control.Monad.Class.MonadTimer (MonadTimer, threadDelay)
import           "contra-tracer" Control.Tracer (Tracer (..))
import           Data.ByteString.Lazy (ByteString)
import           Data.Foldable (fold)
import qualified Data.Map.Strict as Map
import           Data.Proxy (Proxy (..))
import           Data.Void (Void, absurd)
import qualified Network.Mux as Mux
import           Network.Socket (AddrInfo (..))
import           System.Random (newStdGen)

type CardanoBlock    = Consensus.CardanoBlock  StandardCrypto
type ConnectClient = AddrInfo -> TxSubmissionClient (GenTxId CardanoBlock) (GenTx CardanoBlock) IO () -> IO ()

benchmarkConnectTxSubmit
  :: forall blk. (blk ~ CardanoBlock, RunNode blk )
  => EnvConsts
  -> Tracer IO SendRecvConnect
  -> Tracer IO SendRecvTxSubmission2
  -> CodecConfig CardanoBlock
  -> NetworkMagic
  -> AddrInfo
  -- ^ remote address information
  -> TxSubmissionClient (GenTxId blk) (GenTx blk) IO ()
  -- ^ the particular txSubmission peer
  -> IO ()

benchmarkConnectTxSubmit EnvConsts { .. } handshakeTracer submissionTracer codecConfig networkMagic remoteAddr myTxSubClient = do
  done <- NtN.connectTo
    (socketSnocket envIOManager)
    NetworkConnectTracers {
        nctMuxTracers      = Mux.nullTracers,
        nctHandshakeTracer = handshakeTracer
      }
    peerMultiplex
    (addrAddress <$> Nothing)
    (addrAddress remoteAddr)
  case done of
    Left err -> throwIO err
    Right choice -> case choice of
      Left () -> return ()
      Right void -> absurd void
 where
  ownPeerSharing = PeerSharingDisabled
  mkApp :: OuroborosBundle      mode initiatorCtx responderCtx bs m a b
        -> OuroborosApplication mode initiatorCtx responderCtx bs m a b
  mkApp bundle =
    OuroborosApplication $ fold bundle

  supportedVers :: Map.Map NodeToNodeVersion (BlockNodeToNodeVersion blk)
  supportedVers = supportedNodeToNodeVersions (Proxy @blk)
  -- Offer NodeToNodeV_14 to NodeToNodeV_16, the experimental NodeToNodeV_16
  -- included: the handshake settles on the highest version both sides offer,
  -- so a node without experimental protocols enabled settles on
  -- NodeToNodeV_15. Versions added later are not offered until listed here.
  offeredVers :: [NodeToNodeVersion]
  offeredVers = filter (`Map.member` supportedVers) [NodeToNodeV_14 .. NodeToNodeV_16]
  myCodecs :: NodeToNodeVersion
           -> Codecs blk NtN.RemoteAddress DeserialiseFailure IO
                ByteString ByteString ByteString ByteString ByteString ByteString
                ByteString ByteString ByteString ByteString ByteString
  myCodecs n2nVer = defaultCodecs codecConfig (supportedVers Map.! n2nVer) encodeRemoteAddress decodeRemoteAddress n2nVer
  peerMultiplex :: NtN.Versions NodeToNodeVersion
                                NtN.NodeToNodeVersionData
                                (OuroborosApplication
                                  'Mux.InitiatorMode
                                  (MinimalInitiatorContext NtN.RemoteAddress)
                                  (ResponderContext NtN.RemoteAddress)
                                  ByteString IO () Void)
  peerMultiplex = foldMapVersions versionApp offeredVers
  versionApp :: NodeToNodeVersion
             -> NtN.Versions NodeToNodeVersion
                             NtN.NodeToNodeVersionData
                             (OuroborosApplication
                               'Mux.InitiatorMode
                               (MinimalInitiatorContext NtN.RemoteAddress)
                               (ResponderContext NtN.RemoteAddress)
                               ByteString IO () Void)
  versionApp n2nVer =
    simpleSingletonVersions
      n2nVer
      (NtN.NodeToNodeVersionData
       { NtN.networkMagic = networkMagic
       , NtN.diffusionMode = NtN.InitiatorOnlyDiffusionMode
       , NtN.peerSharing = ownPeerSharing
       , NtN.query = False
       , NtN.perasSupport = PerasUnsupported
       }) $
      \n2nData ->
        mkApp $
        NtN.nodeToNodeProtocols mempty
          (NtN.mkDefaultMiniProtocolParameters TxSubmissionLogicV1 defaultNodeTxSubmissionConfig)
          NtN.NodeToNodeProtocols
            { NtN.chainSyncProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx channel ->
                                        runPeer
                                          mempty
                                          (cChainSyncCodec (myCodecs n2nVer))
                                          channel
                                          chainSyncPeerNull
            , NtN.blockFetchProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx channel ->
                                         runPeer
                                           mempty
                                           (cBlockFetchCodec (myCodecs n2nVer))
                                           channel
                                           (blockFetchClientPeer blockFetchClientNull)
            , NtN.keepAliveProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \ctx channel ->
                                          kaClient n2nVer (remoteAddress $ micConnectionId ctx) channel
            , NtN.txSubmissionProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx channel ->
                                          runPeer
                                             submissionTracer
                                             (cTxSubmission2Codec (myCodecs n2nVer))
                                             channel
                                             (txSubmissionClientPeer myTxSubClient)
            , NtN.perasCertDiffusionProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx _channel ->
                                          pure ((), Nothing)
            , NtN.perasVoteDiffusionProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx _channel ->
                                          pure ((), Nothing)
            , NtN.peerSharingProtocol = InitiatorProtocolOnly $ MiniProtocolCb $ \_ctx channel ->
                                          runPeer
                                             mempty
                                             (cPeerSharingCodec (myCodecs n2nVer))
                                             channel
                                             (peerSharingClientPeer peerSharingClientNull)
            }
          n2nVer
          n2nData

  -- Stolen from: Ouroboros/Consensus/Network/NodeToNode.hs
  kaClient
    :: Ord remotePeer
    => NodeToNodeVersion
    -> remotePeer
    -> Channel IO ByteString
    -> IO ((), Maybe ByteString)
  kaClient version them channel = do
    keepAliveRng <- newStdGen
    peerGSVMap <- liftIO . newTVarIO $ Map.singleton them defaultGSV
    runPeerWithLimits
      mempty
      (cKeepAliveCodec (myCodecs version))
      (byteLimitsKeepAlive (const 0)) -- TODO: Real Bytelimits, see #1727
      timeLimitsKeepAlive
      channel
      $ keepAliveClientPeer
      $ keepAliveClient
          mempty
          keepAliveRng
          (continueForever (Proxy :: Proxy IO)) them peerGSVMap
          (KeepAliveInterval $ maybe defaultKeepaliveTimeout getKeepaliveTimeout envNixSvcOpts)

-- the null block fetch client
blockFetchClientNull
  :: forall block point m a.  MonadTimer m
  => BlockFetchClient block point m a
blockFetchClientNull
  = BlockFetchClient $ forever $ threadDelay (24 * 60 * 60) {- one day in seconds -}

-- the null peer sharing client
peerSharingClientNull
  :: forall addr m a. MonadTimer m
  => PeerSharingClient addr m a
peerSharingClientNull = SendMsgDone $ forever $ threadDelay (24 * 60 * 60) {- one day in seconds -}
