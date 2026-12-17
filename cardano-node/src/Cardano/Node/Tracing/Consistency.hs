{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Cardano.Node.Tracing.Consistency
  ( getAllNamespaces
  , checkNodeTraceConfiguration
  , checkNodeTraceConfiguration'
  , checkNodeTraceConfigurationWith
  , DocTracer
  ) where


import           Cardano.Logging
import           Cardano.Logging.DocuGenerator (DocTracer, dtWarnings)
import           Cardano.Logging.Resources
import           Cardano.Logging.Resources.Types ()
import           Cardano.Network.NodeToNode (RemoteAddress)
import qualified Cardano.Network.NodeToNode as NtN
import qualified Cardano.Network.PeerSelection.ExtraRootPeers as Cardano.PublicRootPeers
import qualified Cardano.Network.PeerSelection.Governor.PeerSelectionState as Cardano
import qualified Cardano.Network.PeerSelection.Governor.Types as Cardano
import           Cardano.Network.PeerSelection.PeerTrustable (PeerTrustable)
import           Cardano.Network.Tracing.PeerSelection ()
import           Cardano.Network.Tracing.PeerSelectionCounters ()
import           Cardano.Node.Configuration.CardanoConfigResolve (tracingConfigSource)
import           Cardano.Node.Handlers.Shutdown (ShutdownTrace)
import           Cardano.Node.Startup
import           Cardano.Node.Tracing.DefaultTraceConfig (defaultCardanoConfig)
import           Cardano.Node.Tracing.Documentation (docTracersFirstPhase)
import qualified Cardano.Node.Tracing.StateRep as SR
import           Cardano.Node.Tracing.Tracers.LedgerMetrics (LedgerMetrics)
import           Cardano.Node.Tracing.Tracers.NodeToClient ()
import           Cardano.Node.Tracing.Tracers.NodeToNode ()
import           Cardano.Node.Tracing.Tracers.NodeVersion (NodeVersionTrace)
import           Cardano.Node.Tracing.Tracers.Rpc ()
import           Cardano.Node.Tracing.Tracers.Shutdown ()
import           Cardano.Node.Tracing.Tracers.Startup ()
import           Cardano.Rpc.Server (TraceRpc)
import           Ouroboros.Consensus.Block.SupportsSanityCheck (SanityCheckIssue)
import           Ouroboros.Consensus.BlockchainTime.WallClock.Types (RelativeTime)
import           Ouroboros.Consensus.BlockchainTime.WallClock.Util (TraceBlockchainTimeEvent (..))
import           Ouroboros.Consensus.Cardano.Block
import           Ouroboros.Consensus.Genesis.Governor (TraceGDDEvent (..))
import           Ouroboros.Consensus.Ledger.Query (Query)
import           Ouroboros.Consensus.Ledger.SupportsMempool (ApplyTxErr, GenTxId)
import           Ouroboros.Consensus.Leios.Types (EndorserBlock, LeiosPoint, LeiosTx, LeiosVote)
import           Ouroboros.Consensus.Leios.AdaptiveEndorsements (TraceLeiosAdaptiveEb)
import           Ouroboros.Consensus.Leios.VoteState (TraceLeiosVoteState)
import           Ouroboros.Consensus.Leios.Voting (TraceLeiosVoting)
import           Ouroboros.Consensus.Mempool (TraceEventMempool (..))
import           Ouroboros.Consensus.MiniProtocol.BlockFetch.Server
                   (TraceBlockFetchServerEvent (..))
import           Ouroboros.Consensus.MiniProtocol.ChainSync.Client (TraceChainSyncClientEvent)
import           Ouroboros.Consensus.MiniProtocol.ChainSync.Client.Jumping as Jumping
import           Ouroboros.Consensus.MiniProtocol.ChainSync.Server (TraceChainSyncServerEvent)
import           Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (TraceLeiosFetchClientEvent,
                   TraceLeiosFetchDetailEvent, TraceLeiosFetchServerEvent)
import           Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (LeiosFetch)
import           Ouroboros.Consensus.MiniProtocol.LeiosNotify.Type (LeiosNotify)
import           Ouroboros.Consensus.MiniProtocol.LocalTxSubmission.Server
                   (TraceLocalTxSubmissionServerEvent (..))
import           Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.PerasCert (PerasCertDiffusion,
                   TracePerasCertDiffusionInbound, TracePerasCertDiffusionOutbound)
import           Ouroboros.Consensus.MiniProtocol.ObjectDiffusion.PerasVote (PerasVoteDiffusion,
                   TracePerasVoteDiffusionInbound, TracePerasVoteDiffusionOutbound)
import           Ouroboros.Consensus.Peras.Cert.Inclusion.Trace (TracePerasCertInclusionEvent)
import           Ouroboros.Consensus.Peras.Voting.Trace (TracePerasVoteForgingEvent)
import           Ouroboros.Consensus.Node.GSM
import           Ouroboros.Consensus.Node.Tracers (TraceForgeEvent)
import qualified Ouroboros.Consensus.Protocol.Ledger.HotKey as HotKey
import           Ouroboros.Consensus.Protocol.Praos.AgentClient (KESAgentClientTrace)
import qualified Ouroboros.Consensus.Storage.ChainDB as ChainDB
import           Ouroboros.Consensus.Storage.LeiosDB.Trace (TraceLeiosDb)
import           Ouroboros.Consensus.Tracing (ClientMetrics, ConsensusStartupException,
                   ReplayBlockStats)
import           Ouroboros.Network.Block (Point (..), Serialised, SlotNo, Tip)
import qualified Ouroboros.Network.BlockFetch.ClientState as BlockFetch
import           Ouroboros.Network.BlockFetch.Decision.Trace (TraceDecisionEvent)
import           Ouroboros.Network.ConnectionHandler (ConnectionHandlerTrace (..))
import           Ouroboros.Network.ConnectionId (ConnectionId)
import qualified Ouroboros.Network.ConnectionManager.Core as ConnectionManager
import qualified Ouroboros.Network.ConnectionManager.Types as ConnectionManager
import           Ouroboros.Network.Diffusion (DiffusionTracer)
import           Ouroboros.Network.Diffusion.EgressStanding (TraceEgressStanding)
import           Ouroboros.Network.Diffusion.PoolRelays (TracePoolRelays)
import           Ouroboros.Network.Driver.Simple (TraceSendRecv)
import qualified Ouroboros.Network.Driver.Stateful as Stateful (TraceSendRecv)
import qualified Ouroboros.Network.InboundGovernor as InboundGovernor
import           Ouroboros.Network.KeepAlive (TraceKeepAliveClient (..))
import           Ouroboros.Network.PeerSelection.Governor (DebugPeerSelection (..),
                   PeerSelectionCounters)
import           Ouroboros.Network.PeerSelection.Governor.Types (TracePeerSelection)
import           Ouroboros.Network.PeerSelection.LedgerPeers (TraceLedgerPeers)
import           Ouroboros.Network.PeerSelection.PeerStateActions (PeerSelectionActionsTrace (..))
import           Ouroboros.Network.PeerSelection.RootPeersDNS.DNSActions (DNSTrace (..))
import           Ouroboros.Network.PeerSelection.RootPeersDNS.LocalRootPeers
                   (TraceLocalRootPeers (..))
import           Ouroboros.Network.PeerSelection.RootPeersDNS.PublicRootPeers
                   (TracePublicRootPeers (..))
import           Ouroboros.Network.Protocol.BlockFetch.Type (BlockFetch)
import           Ouroboros.Network.Protocol.ChainSync.Type (ChainSync)
import           Ouroboros.Network.Protocol.Handshake.Unversioned (UnversionedProtocol (..),
                   UnversionedProtocolData (..))
import           Ouroboros.Network.Protocol.KeepAlive.Type (KeepAlive)
import           Ouroboros.Network.Protocol.LocalStateQuery.Type (LocalStateQuery)
import qualified Ouroboros.Network.Protocol.LocalStateQuery.Type as LocalStateQuery
import qualified Ouroboros.Network.Protocol.LocalTxMonitor.Type as LTM
import qualified Ouroboros.Network.Protocol.LocalTxSubmission.Type as LTS
import           Ouroboros.Network.Protocol.PeerSharing.Type (PeerSharing)
import           Ouroboros.Network.Protocol.TxSubmission2.Type (TxSubmission2)
import qualified Ouroboros.Network.Server as Server (Trace (..))
import           Ouroboros.Network.Snocket (LocalAddress (..))
import           Ouroboros.Network.TxSubmission.Inbound.V2 (TraceTxSubmissionInbound)
import           Ouroboros.Network.TxSubmission.Inbound.V2.Types (TraceTxLogic,
                   TxSubmissionCounters)
import           Ouroboros.Network.TxSubmission.Outbound (TraceTxSubmissionOutbound)

import qualified Codec.CBOR.Term as CBOR
import qualified Data.Text as T
import qualified Network.Mux as Mux
import           Network.Mux.Tracing ()
import qualified Network.Socket as Socket


-- | Check the configuration in the given file.
-- If there is no configuration in the file check the standard configuration
-- An empty return list means, everything is well
checkNodeTraceConfiguration ::
     FilePath
  -> IO NSWarnings
checkNodeTraceConfiguration configFileName = do
  (dt,_) <- docTracersFirstPhase Nothing
  checkNodeTraceConfigurationWith dt configFileName

-- | Check the configuration in the given file against an already computed
-- 'DocTracer' (from 'docTracersFirstPhase'), so that callers checking
-- several configurations can share a single documentation pass.
checkNodeTraceConfigurationWith ::
     DocTracer
  -> FilePath
  -> IO NSWarnings
checkNodeTraceConfigurationWith dt configFileName = do
  src <- tracingConfigSource configFileName
  w1 <- checkTraceConfiguration
          src
          defaultCardanoConfig
          getAllNamespaces
  pure $ w1 <> dtWarnings dt

-- | Check the configuration in the given file.
-- If there is no configuration in the file check the standard configuration
-- An empty return list means, everything is well
checkNodeTraceConfiguration' ::
     TraceConfig
  -> NSWarnings
checkNodeTraceConfiguration' trConfig =
  checkTraceConfiguration'
    trConfig
    getAllNamespaces

-- | Returns a list of all namespaces from all tracers
getAllNamespaces :: [([T.Text],[T.Text])]
getAllNamespaces =
    -- NodeInfo tracer
    let stateNS = map (nsGetTuple . nsReplacePrefix ["NodeState"])
                      (allNamespaces :: [Namespace SR.NodeState])
        resourcesNS = map nsGetTuple
                          (allNamespaces :: [Namespace ResourceStats])
        ledgerMetricsNS = map nsGetTuple
                          (allNamespaces :: [Namespace LedgerMetrics])
        startupNS = map (nsGetTuple . nsReplacePrefix ["Startup"])
                        (allNamespaces :: [Namespace (StartupTrace blk)])
        shutdownNS = map (nsGetTuple . nsReplacePrefix ["Shutdown"])
                        (allNamespaces :: [Namespace ShutdownTrace])
        nodeVersionNS = map (nsGetTuple . nsReplacePrefix ["Version"])
                        (allNamespaces :: [Namespace NodeVersionTrace])

        chainDBNS = map (nsGetTuple . nsReplacePrefix ["ChainDB"])
                        (allNamespaces :: [Namespace (ChainDB.TraceEvent blk)])
        replayBlockNS = map (nsGetTuple . nsReplacePrefix ["ChainDB", "ReplayBlock"])
                        (allNamespaces :: [Namespace ReplayBlockStats])
-- Consensus tracers

        chainSyncClientNS = map
                              (nsGetTuple . nsReplacePrefix  ["ChainSync", "Client"])
                              (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                                                           (ConnectionId RemoteAddress)
                                                           (TraceChainSyncClientEvent blk))])
        chainSyncServerHeaderNS = map (nsGetTuple . nsReplacePrefix ["ChainSync", "ServerHeader"])
                        (allNamespaces :: [Namespace (TraceChainSyncServerEvent blk)])
        chainSyncServerBlockNS = map (nsGetTuple . nsReplacePrefix ["ChainSync", "ServerBlock"])
                        (allNamespaces :: [Namespace (TraceChainSyncServerEvent blk)])
        blockFetchDecisionNS = map (nsGetTuple . nsReplacePrefix ["BlockFetch", "Decision"])
                        (allNamespaces :: [Namespace (TraceDecisionEvent
                                                      remotePeer
                                                      (Header blk))])
        blockFetchClientNS = map (nsGetTuple . nsReplacePrefix ["BlockFetch", "Client"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                                                      remotePeer
                                                      (BlockFetch.TraceFetchClientState (Header blk)))])
        blockFetchClientMetricsNS = map (nsGetTuple . nsReplacePrefix ["BlockFetch", "Client"])
                        (allNamespaces :: [Namespace ClientMetrics])
        blockFetchServerNS = map (nsGetTuple . nsReplacePrefix ["BlockFetch", "Server"])
                    (allNamespaces :: [Namespace (TraceBlockFetchServerEvent blk)])

        forgeKESInfoNS = map (nsGetTuple . nsReplacePrefix ["Forge"])
                    (allNamespaces :: [Namespace HotKey.KESInfo])

        txInboundNS = map (nsGetTuple . nsReplacePrefix ["TxSubmission", "TxInbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                            remotePeer
                            (TraceTxSubmissionInbound (GenTxId blk) (GenTx blk)))])
        txOutboundNS = map (nsGetTuple . nsReplacePrefix ["TxSubmission", "TxOutbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                  remotePeer
                  (TraceTxSubmissionOutbound (GenTxId blk) (GenTx blk)))])
        consensusSanityCheckNS = map (nsGetTuple . nsReplacePrefix ["Consensus", "SanityCheck"])
                        (allNamespaces :: [Namespace SanityCheckIssue])
        kesAgentNS = map (nsGetTuple . nsReplacePrefix ["Consensus", "KESAgent"])
                        (allNamespaces :: [Namespace KESAgentClientTrace])
        txLogicNS = map (nsGetTuple . nsReplacePrefix ["txLogic", "Remote"])
                        (allNamespaces :: [Namespace
                          (TraceTxLogic remotePeer (GenTxId blk) (GenTx blk))])
        txCountersNS = map (nsGetTuple . nsReplacePrefix ["txCounters", "Remote"])
                        (allNamespaces :: [Namespace TxSubmissionCounters])
        perasCertInboundNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Cert", "Inbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                          remotePeer (TracePerasCertDiffusionInbound blk))])
        perasCertOutboundNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Cert", "Outbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                          remotePeer (TracePerasCertDiffusionOutbound blk))])
        perasVoteInboundNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Vote", "Inbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                          remotePeer (TracePerasVoteDiffusionInbound blk))])
        perasVoteOutboundNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Vote", "Outbound"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                          remotePeer (TracePerasVoteDiffusionOutbound blk))])
        perasCertDiffusionNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Cert", "Remote"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer peer
                          (TraceSendRecv (PerasCertDiffusion blk)))])
        perasVoteDiffusionNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Vote", "Remote"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer peer
                          (TraceSendRecv (PerasVoteDiffusion blk)))])
        leiosNotifyNS = map (nsGetTuple . nsReplacePrefix ["LeiosNotify", "Remote"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer peer
                          (TraceSendRecv (LeiosNotify LeiosPoint (Header blk) LeiosVote)))])
        leiosFetchNS = map (nsGetTuple . nsReplacePrefix ["LeiosFetch", "Remote"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer peer
                          (TraceSendRecv (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx)))])
        leiosFetchClientNS = map (nsGetTuple . nsReplacePrefix ["LeiosFetch", "Client"])
                        (allNamespaces :: [Namespace (TraceLeiosFetchClientEvent remotePeer)])
        leiosFetchDetailNS = map (nsGetTuple . nsReplacePrefix ["LeiosFetch", "Detail"])
                        (allNamespaces :: [Namespace (TraceLeiosFetchDetailEvent remotePeer)])
        leiosFetchServerNS = map (nsGetTuple . nsReplacePrefix ["LeiosFetch", "Server"])
                        (allNamespaces :: [Namespace (BlockFetch.TraceLabelPeer
                          remotePeer TraceLeiosFetchServerEvent)])
        leiosDbNS = map (nsGetTuple . nsReplacePrefix ["LeiosDB"])
                        (allNamespaces :: [Namespace TraceLeiosDb])
        perasCertInclusionNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Cert", "Inclusion"])
                        (allNamespaces :: [Namespace (TracePerasCertInclusionEvent blk)])
        perasVoteForgingNS = map (nsGetTuple . nsReplacePrefix ["Peras", "Vote", "Forging"])
                        (allNamespaces :: [Namespace (TracePerasVoteForgingEvent blk)])
        leiosVotingNS = map (nsGetTuple . nsReplacePrefix ["Leios", "Voting"])
                        (allNamespaces :: [Namespace TraceLeiosVoting])
        leiosVoteStateNS = map (nsGetTuple . nsReplacePrefix ["Leios", "VoteState"])
                        (allNamespaces :: [Namespace TraceLeiosVoteState])
        leiosAdaptiveEbNS = map (nsGetTuple . nsReplacePrefix ["Leios", "AdaptiveEndorsements"])
                        (allNamespaces :: [Namespace TraceLeiosAdaptiveEb])
        localTxSubmissionServerNS = map (nsGetTuple . nsReplacePrefix
                                            ["TxSubmission", "LocalServer"])
                        (allNamespaces :: [Namespace
                          (TraceLocalTxSubmissionServerEvent blk)])
        mempoolNS = map (nsGetTuple . nsReplacePrefix ["Mempool"])
                        (allNamespaces :: [Namespace (TraceEventMempool blk)])
        forgeNS = map (nsGetTuple . nsReplacePrefix ["Forge", "Loop"])
                         (allNamespaces :: [Namespace (TraceForgeEvent blk)])

        blockchainTimeNS = map (nsGetTuple . nsReplacePrefix  ["BlockchainTime"])
                        (allNamespaces :: [Namespace (TraceBlockchainTimeEvent RelativeTime)])
        gddNS = map (nsGetTuple . nsReplacePrefix  ["Consensus", "GDD"])
                        (allNamespaces :: [Namespace (TraceGDDEvent peer blk)])
        consensusStartupErrorNS = map (nsGetTuple . nsReplacePrefix  ["Consensus", "Startup"])
                        (allNamespaces :: [Namespace ConsensusStartupException])
        gsmNS = map (nsGetTuple . nsReplacePrefix  ["Consensus", "GSM"])
                        (allNamespaces :: [Namespace (TraceGsmEvent (Tip blk))])
        csjNS = map (nsGetTuple . nsReplacePrefix  ["Consensus", "CSJ"])
                        (allNamespaces :: [Namespace (Jumping.TraceEventCsj peer blk)])
        dbfNS = map (nsGetTuple . nsReplacePrefix  ["Consensus", "DevotedBlockFetch"])
                        (allNamespaces :: [Namespace (Jumping.TraceEventDbf peer)])

-- Node to client
        keepAliveClientNS = map (nsGetTuple . nsReplacePrefix ["Net"])
                                (allNamespaces :: [Namespace  (TraceKeepAliveClient peer)])
        chainSyncNS = map (nsGetTuple . nsReplacePrefix ["ChainSync", "Local"])
                          (allNamespaces :: [Namespace
                            (BlockFetch.TraceLabelPeer peer (TraceSendRecv
                              (ChainSync (Header blk) (Point blk) (Tip blk))))])
        txMonitorNS = map (nsGetTuple . nsReplacePrefix  ["TxSubmission", "MonitorClient"])
                          (allNamespaces :: [Namespace
                                (BlockFetch.TraceLabelPeer
                                    peer
                                    (TraceSendRecv
                                        (LTM.LocalTxMonitor
                                          (GenTxId blk) (GenTx blk) SlotNo)))])
        txSubmissionNS = map (nsGetTuple . nsReplacePrefix ["TxSubmission", "Local"])
                             (allNamespaces :: [Namespace
                                (BlockFetch.TraceLabelPeer
                                  peer
                                  (TraceSendRecv
                                    (LTS.LocalTxSubmission
                                        (GenTx blk) (ApplyTxErr blk))))])
        stateQueryNS = map (nsGetTuple . nsReplacePrefix ["StateQueryServer"])
                           (allNamespaces :: [Namespace
                                (BlockFetch.TraceLabelPeer peer
                                  (Stateful.TraceSendRecv
                                    (LocalStateQuery blk (Point blk) (Query blk))
                                    LocalStateQuery.State))])

-- Node to Node
        chainSyncNodeNS = map (nsGetTuple . nsReplacePrefix ["ChainSync", "Remote"])
                              (allNamespaces :: [Namespace
                                (BlockFetch.TraceLabelPeer peer (TraceSendRecv
                                  (ChainSync (Header blk) (Point blk) (Tip blk))))])
        chainSyncSerialisedNS = map (nsGetTuple . nsReplacePrefix
                                        ["ChainSync", "Remote", "Serialised"])
                             (allNamespaces :: [Namespace
                                (BlockFetch.TraceLabelPeer peer (TraceSendRecv
                                  (ChainSync (Header blk) (Point blk) (Tip blk))))])
        blockFetchNS = map (nsGetTuple . nsReplacePrefix ["BlockFetch", "Remote"])
                             (allNamespaces :: [Namespace
                                 (BlockFetch.TraceLabelPeer peer
                                    (TraceSendRecv
                                      (BlockFetch blk (Point blk))))])
        blockFetchSerialisedNS = map (nsGetTuple . nsReplacePrefix
                                        ["BlockFetch", "Remote", "Serialised"])
                             (allNamespaces :: [Namespace
                                 (BlockFetch.TraceLabelPeer peer
                                    (TraceSendRecv
                                      (BlockFetch blk (Point blk))))])
        txSubmission2NS = map (nsGetTuple . nsReplacePrefix
                                        ["TxSubmission", "Remote"])
                             (allNamespaces :: [Namespace
                                 (BlockFetch.TraceLabelPeer peer
                                    (TraceSendRecv
                                      (TxSubmission2 (GenTxId blk) (GenTx blk))))])
        keepAliveRemoteNS = map (nsGetTuple . nsReplacePrefix ["KeepAlive", "Remote"])
                             (allNamespaces :: [Namespace
                                 (BlockFetch.TraceLabelPeer peer
                                    (TraceSendRecv KeepAlive))])
        peerSharingRemoteNS = map (nsGetTuple . nsReplacePrefix ["PeerSharing", "Remote"])
                             (allNamespaces :: [Namespace
                                 (BlockFetch.TraceLabelPeer peer
                                    (TraceSendRecv (PeerSharing RemoteAddress)))])

-- Diffusion

        dtMuxNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Remote"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId RemoteAddress) Mux.Trace)])
        dtMuxBearerNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Remote", "Bearer"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId RemoteAddress) Mux.BearerTrace)])
        dtMuxChannelNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Remote", "Channel"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId RemoteAddress) Mux.ChannelTrace)])
        dtMuxCountersNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Counters"])
                             (allNamespaces :: [Namespace Mux.CountersTrace])
        dtLocalMuxNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Local"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId LocalAddress) Mux.Trace)])
        dtLocalMuxBearerNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Local", "Bearer"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId RemoteAddress) Mux.BearerTrace)])
        dtLocalMuxChannelNS = map (nsGetTuple . nsReplacePrefix ["Net", "Mux", "Local", "Channel"])
                             (allNamespaces :: [Namespace
                                 (Mux.WithBearer (ConnectionId RemoteAddress) Mux.ChannelTrace)])
        dtPoolRelaysNS = map (nsGetTuple . nsReplacePrefix ["Net", "Peers", "PoolRelays"])
                             (allNamespaces :: [Namespace TracePoolRelays])
        dtEgressStandingNS = map (nsGetTuple . nsReplacePrefix ["Net", "Egress", "Standing"])
                             (allNamespaces :: [Namespace (TraceEgressStanding RemoteAddress)])
        dtHandshakeNS = map (nsGetTuple . nsReplacePrefix
                                ["Net", "Handshake", "Remote"])
                            (allNamespaces :: [Namespace
                              (Mux.WithBearer (ConnectionId ntnAddr) (TraceSendRecv (NtN.Handshake ntnVersion CBOR.Term)))])

        dtLocalHandshakeNS = map (nsGetTuple . nsReplacePrefix
                                   ["Net", "Handshake", "Local"])
                                 (allNamespaces :: [Namespace
                                   (Mux.WithBearer (ConnectionId ntcAddr) (TraceSendRecv (NtN.Handshake ntcVersion CBOR.Term)))])
        dtDiffusionInitializationNS = map (nsGetTuple . nsReplacePrefix
                                            ["Startup", "DiffusionInit"])
                                          (allNamespaces :: [Namespace
                                            (DiffusionTracer Socket.SockAddr
                                                LocalAddress)])
        dtLedgerPeersNS = map (nsGetTuple . nsReplacePrefix
                               ["Net", "Peers", "Ledger"])
                               (allNamespaces :: [Namespace TraceLedgerPeers])

-- DiffusionTracersExtra P2P

        localRootPeersNS = map (nsGetTuple . nsReplacePrefix
                               ["Net", "Peers", "LocalRoot"])
                               (allNamespaces :: [Namespace
                                 (TraceLocalRootPeers PeerTrustable RemoteAddress)])
        publicRootPeersNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "Peers", "PublicRoot"])
                               (allNamespaces :: [Namespace TracePublicRootPeers])
        peerSelectionNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "PeerSelection", "Selection"])
                               (allNamespaces :: [Namespace
                                          (TracePeerSelection Cardano.DebugPeerSelectionState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr)])
        debugPeerSelectionNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "PeerSelection", "Initiator"])
                               (allNamespaces :: [Namespace
                                          (DebugPeerSelection Cardano.ExtraState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr)])
        debugPeerSelectionResponderNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "PeerSelection", "Responder"])
                               (allNamespaces :: [Namespace
                                          (DebugPeerSelection Cardano.ExtraState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr)])
        peerSelectionCountersNS = map (nsGetTuple . nsReplacePrefix
                                        ["Net", "PeerSelection", "Counters"])
                                      (allNamespaces :: [Namespace
                                        (PeerSelectionCounters (Cardano.ViewExtraPeers (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr)))])
        peerSelectionActionsNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "PeerSelection", "Actions"])
                               (allNamespaces :: [Namespace
                                 (PeerSelectionActionsTrace Socket.SockAddr LocalAddress)])
        connectionManagerNS = map (nsGetTuple . nsReplacePrefix
                                    ["Net", "ConnectionManager", "Remote"])
                                  (allNamespaces :: [Namespace
                                    (ConnectionManager.Trace
                                    Socket.SockAddr
                                      (ConnectionHandlerTrace
                                        UnversionedProtocol
                                        UnversionedProtocolData))])
        connectionManagerTransitionsNS = map (nsGetTuple . nsReplacePrefix
                                                ["Net", "ConnectionManager", "Transition"])
                                            (allNamespaces :: [Namespace
                                                (ConnectionManager.AbstractTransitionTrace
                                                Socket.SockAddr)])
        serverNS = map (nsGetTuple . nsReplacePrefix
                         ["Net", "Server", "Remote"])
                       (allNamespaces :: [Namespace (Server.Trace Socket.SockAddr)])
        inboundGovernorNS = map (nsGetTuple . nsReplacePrefix
                                  ["Net", "InboundGovernor", "Remote"])
                                (allNamespaces :: [Namespace
                                  (InboundGovernor.Trace Socket.SockAddr)])
        inboundGovernorTransitionsNS = map (nsGetTuple . nsReplacePrefix
                                      ["Net", "InboundGovernor", "Transition"])
                                           (allNamespaces :: [Namespace
                                      (InboundGovernor.RemoteTransitionTrace Socket.SockAddr)])
        localConnectionManagerNS = map (nsGetTuple . nsReplacePrefix
                                         ["Net", "ConnectionManager", "Local"])
                                       (allNamespaces :: [Namespace
                                       (ConnectionManager.Trace
                                          Socket.SockAddr
                                          (ConnectionHandlerTrace
                                            UnversionedProtocol
                                            UnversionedProtocolData))])
        localServerNS = map (nsGetTuple . nsReplacePrefix
                              ["Net", "Server", "Local"])
                            (allNamespaces :: [Namespace
                              (Server.Trace LocalAddress)])
        localInboundGovernorNS = map (nsGetTuple . nsReplacePrefix
                                        ["Net", "InboundGovernor", "Local"])
                                     (allNamespaces :: [Namespace
                                        (InboundGovernor.Trace LocalAddress)])


        dtDnsResolverNS = map (nsGetTuple . nsReplacePrefix
                                ["Net", "DNSResolver"])
                              (allNamespaces :: [Namespace DNSTrace])
        dtAcceptPolicyNS = map (nsGetTuple . nsReplacePrefix
                                 ["Net", "AcceptPolicy"])
                               (allNamespaces :: [Namespace
                                  NtN.AcceptConnectionsPolicyTrace])

-- RPC
        rpcNS = map (nsGetTuple . nsReplacePrefix ["RPC"])
                    (allNamespaces :: [Namespace TraceRpc])

        allNamespaces' :: [([T.Text],[T.Text])] =
            stateNS
            <> resourcesNS
            <> ledgerMetricsNS
            <> startupNS
            <> shutdownNS
            <> nodeVersionNS
            <> chainDBNS
            <> replayBlockNS
-- Consensus
            <> chainSyncClientNS
            <> chainSyncServerHeaderNS
            <> chainSyncServerBlockNS
            <> blockFetchDecisionNS
            <> consensusSanityCheckNS
            <> blockFetchClientNS
            <> blockFetchClientMetricsNS
            <> blockFetchServerNS
            <> forgeKESInfoNS
            <> txInboundNS
            <> txOutboundNS
            <> localTxSubmissionServerNS
            <> mempoolNS
            <> forgeNS
            <> blockchainTimeNS
            <> gddNS
            <> consensusStartupErrorNS
            <> gsmNS
            <> csjNS
            <> dbfNS
            <> kesAgentNS
            <> txLogicNS
            <> txCountersNS
-- Peras
            <> perasCertInboundNS
            <> perasCertOutboundNS
            <> perasVoteInboundNS
            <> perasVoteOutboundNS
            <> perasCertDiffusionNS
            <> perasVoteDiffusionNS
            <> perasCertInclusionNS
            <> perasVoteForgingNS
-- Leios
            <> leiosVotingNS
            <> leiosVoteStateNS
            <> leiosAdaptiveEbNS
            <> leiosNotifyNS
            <> leiosFetchNS
            <> leiosFetchClientNS
            <> leiosFetchDetailNS
            <> leiosFetchServerNS
            <> leiosDbNS
-- NodeToClient
            <> keepAliveClientNS
            <> chainSyncNS
            <> txMonitorNS
            <> txSubmissionNS
            <> stateQueryNS
-- Node to Node
            <> chainSyncNodeNS
            <> chainSyncSerialisedNS
            <> blockFetchNS
            <> blockFetchSerialisedNS
            <> txSubmission2NS
            <> keepAliveRemoteNS
            <> peerSharingRemoteNS
-- Diffusion
            <> dtMuxNS
            <> dtMuxBearerNS
            <> dtMuxChannelNS
            <> dtMuxCountersNS
            <> dtLocalMuxNS
            <> dtLocalMuxBearerNS
            <> dtLocalMuxChannelNS
            <> dtPoolRelaysNS
            <> dtEgressStandingNS
            <> dtHandshakeNS
            <> dtLocalHandshakeNS
            <> dtDiffusionInitializationNS
            <> dtLedgerPeersNS

-- DiffusionTracersExtra P2P
            <> localRootPeersNS
            <> publicRootPeersNS
            <> peerSelectionNS
            <> debugPeerSelectionNS
            <> debugPeerSelectionResponderNS
            <> peerSelectionCountersNS
            <> peerSelectionActionsNS
            <> connectionManagerNS
            <> connectionManagerTransitionsNS
            <> serverNS
            <> inboundGovernorNS
            <> inboundGovernorTransitionsNS
            <> localConnectionManagerNS
            <> localServerNS
            <> localInboundGovernorNS
            <> dtDnsResolverNS
            <> dtAcceptPolicyNS
-- RPC
            <> rpcNS
    in allNamespaces'
