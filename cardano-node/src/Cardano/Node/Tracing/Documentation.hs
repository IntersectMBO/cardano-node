{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Node.Tracing.Documentation
  ( TraceDocumentationCmd (..)
  , parseTraceDocumentationCmd
  , runTraceDocumentationCmd
  , docTracers
  , docTracersFirstPhase
  ) where

import           Cardano.Git.Rev (gitRev)
import           Cardano.Logging as Logging
import           Cardano.Logging.DocuGenerator (DocTracer (..), docTracer, docTracerDatapoint,
                   docuResultsToMetricsHelptext, docuResultsToNamespaces, docuResultsToText,
                   documentTracer)
import           Cardano.Logging.Resources
import           Cardano.Logging.Resources.Types ()
import           Cardano.Network.NodeToNode (RemoteAddress)
import qualified Cardano.Network.NodeToNode as NtN
import qualified Cardano.Network.PeerSelection.ExtraRootPeers as Cardano.PublicRootPeers
import qualified Cardano.Network.PeerSelection.Governor.PeerSelectionState as Cardano
import qualified Cardano.Network.PeerSelection.Governor.Types as Cardano
import           Cardano.Network.PeerSelection.PeerTrustable (PeerTrustable (..))
import           Cardano.Network.Tracing.PeerSelection ()
import           Cardano.Network.Tracing.PeerSelectionCounters ()
import           Cardano.Node.Configuration.CardanoConfigResolve (tracingConfigSource)
import           Cardano.Node.Configuration.TopologyP2P ()
import           Cardano.Node.Handlers.Shutdown (ShutdownTrace)
import           Cardano.Node.Startup
import           Cardano.Node.Tracing.DefaultTraceConfig (defaultCardanoConfig)
import           Cardano.Node.Tracing.NodeInfo ()
import           Cardano.Node.Tracing.NodeStartupInfo ()
import qualified Cardano.Node.Tracing.StateRep as SR
import           Cardano.Node.Tracing.Tracers.ForgingStats (ForgingStats)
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
import           Ouroboros.Consensus.Node.GSM (TraceGsmEvent)
import qualified Ouroboros.Consensus.Node.Tracers as Consensus
import qualified Ouroboros.Consensus.Protocol.Ledger.HotKey as HotKey
import           Ouroboros.Consensus.Protocol.Praos.AgentClient (KESAgentClientTrace)
import qualified Ouroboros.Consensus.Storage.ChainDB as ChainDB
import           Ouroboros.Consensus.Storage.LeiosDB.Trace (TraceLeiosDb)
import           Ouroboros.Consensus.Tracing
import           Ouroboros.Network.Block (Point (..), Serialised, SlotNo, Tip)
import qualified Ouroboros.Network.BlockFetch.ClientState as BlockFetch
import           Ouroboros.Network.BlockFetch.Decision.Trace (TraceDecisionEvent)
import           Ouroboros.Network.ConnectionHandler (ConnectionHandlerTrace (..))
import           Ouroboros.Network.ConnectionId (ConnectionId)
import qualified Ouroboros.Network.ConnectionManager.Core as ConnectionManager
import qualified Ouroboros.Network.ConnectionManager.Types as ConnectionManager
import           Ouroboros.Network.Diffusion.EgressStanding (TraceEgressStanding)
import           Ouroboros.Network.Diffusion.PoolRelays (TracePoolRelays)
import           Ouroboros.Network.Diffusion.Types (DiffusionTracer)
import           Ouroboros.Network.Driver.Simple (TraceSendRecv)
import qualified Ouroboros.Network.Driver.Stateful as Stateful (TraceSendRecv)
import qualified Ouroboros.Network.InboundGovernor as InboundGovernor
import           Ouroboros.Network.KeepAlive (TraceKeepAliveClient (..))
import           Ouroboros.Network.PeerSelection.Governor (DebugPeerSelection (..),
                   PeerSelectionCounters, TracePeerSelection)
import           Ouroboros.Network.PeerSelection.LedgerPeers (TraceLedgerPeers)
import           Ouroboros.Network.PeerSelection.PeerStateActions (PeerSelectionActionsTrace (..))
import           Ouroboros.Network.PeerSelection.PublicRootPeers ()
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
import           Ouroboros.Network.Tracing ()
import           Ouroboros.Network.TxSubmission.Inbound.V2 (TraceTxSubmissionInbound)
import           Ouroboros.Network.TxSubmission.Inbound.V2.Types (TraceTxLogic,
                   TxSubmissionCounters)
import           Ouroboros.Network.TxSubmission.Outbound (TraceTxSubmissionOutbound)

import           Control.Monad (forM_)
import           Data.Aeson (ToJSON (..))
import           Data.Proxy (Proxy (..))
import           Data.Text (pack)
import qualified Data.Text.IO as T
import           Data.Time (getZonedTime)
import           Data.Version (showVersion)
import qualified Network.Mux as Mux
import           Network.Mux.Tracing ()
import qualified Network.Socket as Socket
import qualified Options.Applicative as Opt
import           System.IO

import           Paths_cardano_node (version)


data TraceDocumentationCmd
  = TraceDocumentationCmd
    { tdcConfigFile   :: FilePath
    , tdcOutput       :: FilePath
    , tdMetricsHelp   :: Maybe FilePath
    , tdNamespaceList :: Maybe FilePath
    }

parseTraceDocumentationCmd :: Opt.Parser TraceDocumentationCmd
parseTraceDocumentationCmd =
  Opt.subparser
    (mconcat
     [ Opt.commandGroup "Miscellaneous commands"
     , Opt.metavar "trace-documentation"
     , Opt.hidden
     , Opt.command "trace-documentation" $
       Opt.info
         (TraceDocumentationCmd
           <$> Opt.strOption
               ( Opt.long "config"
                 <> Opt.metavar "FILE"
                 <> Opt.help "Configuration file for the cardano-node"
               )
           <*> Opt.strOption
               ( Opt.long "output-file"
                 <> Opt.metavar "FILE"
                 <> Opt.help "Generated documentation output file (Markdown)"
               )
           <*> Opt.optional (Opt.strOption
                ( Opt.long "output-metric-help"
                  <> Opt.metavar "FILE"
                  <> Opt.help "Metrics helptext file for cardano-tracer (JSON)"
                )
              )
           <*> Opt.optional (Opt.strOption
                ( Opt.long "output-namespace-list"
                  <> Opt.metavar "FILE"
                  <> Opt.help "Namespace list file (text)"
                )
              )
           Opt.<**> Opt.helper)
       $ mconcat [ Opt.progDesc "Generate the trace documentation" ]
     ]
    )

instance ToJSON UnversionedProtocol
instance ToJSON UnversionedProtocolData


runTraceDocumentationCmd
  :: TraceDocumentationCmd
  -> IO ()
runTraceDocumentationCmd TraceDocumentationCmd{..} = do
  docTracers tdcConfigFile tdcOutput tdMetricsHelp tdNamespaceList

-- | Read the tracing configuration from a node configuration file. This command
-- has no node, so there is no resolved configuration to use as there is at
-- startup; 'tracingConfigSource' says how to present the file.
resolveTracingConfig :: FilePath -> IO TraceConfig
resolveTracingConfig fp = do
    src <- tracingConfigSource fp
    readConfigurationWithDefault src defaultCardanoConfig

-- Have to repeat the construction of the tracers here,
-- as the tracers are behind old tracer interface after construction in mkDispatchTracers.
-- Can be changed, when old tracers have gone
docTracers ::
  FilePath
  -> FilePath
  -> Maybe FilePath
  -> Maybe FilePath
  -> IO ()
docTracers configFileName outputFileName mbMetricsHelpFilename mbNamespaceList = do
    (bl, trConfig) <- docTracersFirstPhase (Just configFileName)
    docTracersSecondPhase outputFileName mbMetricsHelpFilename mbNamespaceList trConfig bl


-- Have to repeat the construction of the tracers here,
-- as the tracers are behind old tracer interface after construction in mkDispatchTracers.
-- Can be changed, when old tracers have gone
docTracersFirstPhase :: forall blk peer remotePeer.
  ( Proxy blk ~ Proxy (CardanoBlock StandardCrypto)
  , Proxy peer ~ Proxy (NtN.ConnectionId LocalAddress)
  , Proxy remotePeer ~ Proxy (NtN.ConnectionId NtN.RemoteAddress)
  )
  => Maybe FilePath
  -> IO (DocTracer, TraceConfig)
docTracersFirstPhase condConfigFileName = do
    trConfig      <- case condConfigFileName of
                        Just fn -> resolveTracingConfig fn
                        Nothing -> pure defaultCardanoConfig
    let trBase    :: Logging.Trace IO FormattedMessage = docTracer (Stdout MachineFormat)
        trForward :: Logging.Trace IO FormattedMessage = docTracer Forwarder
        trDataPoint = docTracerDatapoint DatapointBackend
        mbTrEKG   :: Maybe (Logging.Trace IO FormattedMessage) = Just (docTracer EKGBackend)

    configReflection <- emptyConfigReflection

    -- NodeInfo tracer
    nodeInfoDp <- mkDataPointTracer
                    trDataPoint
    configureTracers configReflection trConfig  [nodeInfoDp]
    nodeInfoDpDoc <- documentTracer (nodeInfoDp :: Logging.Trace IO NodeInfo)

    nodeStartupInfoDp <- mkDataPointTracer
                trDataPoint
    configureTracers configReflection trConfig [nodeStartupInfoDp]
    nodeStartupInfoDpDoc <- documentTracer
                      (nodeStartupInfoDp :: Logging.Trace IO NodeStartupInfo)

    nodeVersionTr <- mkCardanoTracer
                      trBase trForward mbTrEKG
                      ["Version"]
    configureTracers configReflection trConfig  [nodeVersionTr]
    nodeVersionDoc <- documentTracer (nodeVersionTr :: Logging.Trace IO NodeVersionTrace)

    -- State tracer
    stateTr   <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["NodeState"]
    configureTracers configReflection trConfig [stateTr]
    stateTrDoc <- documentTracer (stateTr :: Logging.Trace IO SR.NodeState)

    -- Resource tracer
    resourcesTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                []
    configureTracers configReflection trConfig [resourcesTr]
    resourcesTrDoc <- documentTracer (resourcesTr :: Logging.Trace IO ResourceStats)

    ledgerMetricsTr <- mkCardanoTracer trBase trForward mbTrEKG []
    configureTracers configReflection trConfig [ledgerMetricsTr]
    ledgerMetricsTrDoc <- documentTracer (ledgerMetricsTr :: Trace IO LedgerMetrics)

    -- Startup tracer
    startupTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Startup"]
    configureTracers configReflection trConfig [startupTr]
    startupTrDoc <- documentTracer (startupTr :: Logging.Trace IO (StartupTrace blk))

    shutdownTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Shutdown"]
    configureTracers configReflection trConfig  [shutdownTr]
    shutdownTrDoc <- documentTracer (shutdownTr :: Logging.Trace IO ShutdownTrace)

    chainDBTr <- mkCardanoTracer'
                trBase trForward mbTrEKG
                ["ChainDB"]
                withAddedToCurrentChainEmptyLimited
    configureTracers configReflection trConfig [chainDBTr]
    chainDBTrDoc <- documentTracer (chainDBTr ::
                      Logging.Trace IO (ChainDB.TraceEvent blk))

    replayBlockTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["ChainDB", "ReplayBlock"]
    configureTracers configReflection trConfig [replayBlockTr]
    replayBlockTrDoc <- documentTracer (replayBlockTr :: Logging.Trace IO ReplayBlockStats)

-- Consensus tracers

    chainSyncClientTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["ChainSync", "Client"]
    configureTracers configReflection trConfig [chainSyncClientTr]
    chainSyncClientTrDoc <- documentTracer (chainSyncClientTr ::
      (Logging.Trace IO (BlockFetch.TraceLabelPeer
                  (ConnectionId RemoteAddress)
                  (TraceChainSyncClientEvent blk))))

    chainSyncServerHeaderTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["ChainSync", "ServerHeader"]
    configureTracers configReflection trConfig [chainSyncServerHeaderTr]
    chainSyncServerHeaderTrDoc <- documentTracer (chainSyncServerHeaderTr ::
      (Logging.Trace IO (TraceChainSyncServerEvent blk)))

    chainSyncServerBlockTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["ChainSync", "ServerBlock"]
    configureTracers configReflection trConfig [chainSyncServerBlockTr]
    chainSyncServerBlockTrDoc <- documentTracer (chainSyncServerBlockTr ::
      (Logging.Trace IO (TraceChainSyncServerEvent blk)))

    blockFetchDecisionTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Decision"]
    configureTracers configReflection trConfig [blockFetchDecisionTr]
    blockFetchDecisionTrDoc <- documentTracer (blockFetchDecisionTr ::
       Logging.Trace IO (TraceDecisionEvent remotePeer (Header blk)))

    blockFetchClientTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Client"]
    configureTracers configReflection trConfig [blockFetchClientTr]
    blockFetchClientTrDoc <- documentTracer (blockFetchClientTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer
                  remotePeer
                  (BlockFetch.TraceFetchClientState (Header blk))))

    blockFetchClientMetricsTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Client"]

    configureTracers configReflection trConfig [blockFetchClientMetricsTr]
    blockFetchClientMetricsDoc <- documentTracer (blockFetchClientMetricsTr ::
        Logging.Trace IO ClientMetrics)

    blockFetchServerTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Server"]
    configureTracers configReflection trConfig [blockFetchServerTr]
    blockFetchServerTrDoc <- documentTracer (blockFetchServerTr ::
      Logging.Trace IO (TraceBlockFetchServerEvent blk))

    forgeKESInfoTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Forge"]
    configureTracers configReflection trConfig [forgeKESInfoTr]
    forgeKESInfoTrDoc <- documentTracer (forgeKESInfoTr ::
      Logging.Trace IO (Consensus.TraceLabelCreds HotKey.KESInfo))

    txInboundTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["TxSubmission", "TxInbound"]
    configureTracers configReflection trConfig [txInboundTr]
    txInboundTrDoc <- documentTracer (txInboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer
                  remotePeer
                  (TraceTxSubmissionInbound (GenTxId blk) (GenTx blk))))

    txOutboundTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["TxSubmission", "TxOutbound"]
    configureTracers configReflection trConfig [txOutboundTr]
    txOutboundTrDoc <- documentTracer (txOutboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer
                  remotePeer
                  (TraceTxSubmissionOutbound (GenTxId blk) (GenTx blk))))

    localTxSubmissionServerTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["TxSubmission", "LocalServer"]
    configureTracers configReflection trConfig [localTxSubmissionServerTr]
    localTxSubmissionServerTrDoc <- documentTracer (localTxSubmissionServerTr ::
      Logging.Trace IO (TraceLocalTxSubmissionServerEvent blk))

    mempoolTr   <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Mempool"]
    configureTracers configReflection trConfig [mempoolTr]
    mempoolTrDoc <- documentTracer (mempoolTr ::
      Logging.Trace IO (TraceEventMempool blk))

    forgeTr <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Forge", "Loop"]
    configureTracers configReflection trConfig [forgeTr]
    forgeTrDoc <- documentTracer (forgeTr ::
      Logging.Trace IO (Consensus.TraceForgeEvent blk))

    forgeTr' <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Forge", "ThreadStats"]
    configureTracers configReflection trConfig [forgeTr']
    forgeStatsTrDoc <- documentTracer (forgeTr' ::
      Logging.Trace IO ForgingStats)

    blockchainTimeTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockchainTime"]
    configureTracers configReflection trConfig [blockchainTimeTr]
    blockchainTimeTrDoc <- documentTracer (blockchainTimeTr ::
      Logging.Trace IO (TraceBlockchainTimeEvent RelativeTime))


    consensusSanityCheckTr <- mkCardanoTracer
                 trBase trForward mbTrEKG
                 ["Consensus", "SanityCheck"]
    configureTracers configReflection trConfig [consensusSanityCheckTr]
    consensusSanityCheckTrDoc <- documentTracer (consensusSanityCheckTr ::
      Logging.Trace IO SanityCheckIssue)

    consensusStartupErrorTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Consensus", "Startup"]
    configureTracers configReflection trConfig [consensusStartupErrorTr]
    consensusStartupErrorTrDoc <- documentTracer (consensusStartupErrorTr ::
      Logging.Trace IO ConsensusStartupException)

    consensusGddTr <- mkCardanoTracer
                 trBase trForward mbTrEKG
                 ["Consensus", "GDD"]
    configureTracers configReflection trConfig [consensusGddTr]
    consensusGddTrDoc <- documentTracer (consensusGddTr ::
      Logging.Trace IO (TraceGDDEvent peer blk))

    consensusGsmTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Consensus", "GSM"]
    configureTracers configReflection trConfig [consensusGsmTr]
    consensusGsmTrDoc <- documentTracer (consensusGsmTr ::
      Logging.Trace IO (TraceGsmEvent (Tip blk)))

    consensusCsjTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Consensus", "CSJ"]
    configureTracers configReflection trConfig [consensusCsjTr]
    consensusCsjTrDoc <- documentTracer (consensusCsjTr ::
      Logging.Trace IO (Jumping.TraceEventCsj peer blk))

    consensusDbfTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Consensus", "DevotedBlockFetch"]
    configureTracers configReflection trConfig [consensusDbfTr]
    consensusDbfTrDoc <- documentTracer (consensusDbfTr ::
      Logging.Trace IO (Jumping.TraceEventDbf peer))

    consensusKesAgentTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Consensus", "KESAgent"]
    configureTracers configReflection trConfig [consensusKesAgentTr]
    consensusKesAgentTrDoc <- documentTracer (consensusKesAgentTr ::
      Logging.Trace IO KESAgentClientTrace)

    txLogicTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["txLogic", "Remote"]
    configureTracers configReflection trConfig [txLogicTr]
    txLogicTrDoc <- documentTracer (txLogicTr ::
      Logging.Trace IO (TraceTxLogic remotePeer (GenTxId blk) (GenTx blk)))

    txCountersTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["txCounters", "Remote"]
    configureTracers configReflection trConfig [txCountersTr]
    txCountersTrDoc <- documentTracer (txCountersTr ::
      Logging.Trace IO TxSubmissionCounters)

    perasCertInboundTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Cert", "Inbound"]
    configureTracers configReflection trConfig [perasCertInboundTr]
    perasCertInboundTrDoc <- documentTracer (perasCertInboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer remotePeer
        (TracePerasCertDiffusionInbound blk)))

    perasCertOutboundTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Cert", "Outbound"]
    configureTracers configReflection trConfig [perasCertOutboundTr]
    perasCertOutboundTrDoc <- documentTracer (perasCertOutboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer remotePeer
        (TracePerasCertDiffusionOutbound blk)))

    perasVoteInboundTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Vote", "Inbound"]
    configureTracers configReflection trConfig [perasVoteInboundTr]
    perasVoteInboundTrDoc <- documentTracer (perasVoteInboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer remotePeer
        (TracePerasVoteDiffusionInbound blk)))

    perasVoteOutboundTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Vote", "Outbound"]
    configureTracers configReflection trConfig [perasVoteOutboundTr]
    perasVoteOutboundTrDoc <- documentTracer (perasVoteOutboundTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer remotePeer
        (TracePerasVoteDiffusionOutbound blk)))

    perasCertDiffusionTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Cert", "Remote"]
    configureTracers configReflection trConfig [perasCertDiffusionTr]
    perasCertDiffusionTrDoc <- documentTracer (perasCertDiffusionTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer
        (TraceSendRecv (PerasCertDiffusion blk))))

    perasVoteDiffusionTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Vote", "Remote"]
    configureTracers configReflection trConfig [perasVoteDiffusionTr]
    perasVoteDiffusionTrDoc <- documentTracer (perasVoteDiffusionTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer
        (TraceSendRecv (PerasVoteDiffusion blk))))

    leiosNotifyTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosNotify", "Remote"]
    configureTracers configReflection trConfig [leiosNotifyTr]
    leiosNotifyTrDoc <- documentTracer (leiosNotifyTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer
        (TraceSendRecv (LeiosNotify LeiosPoint (Header blk) LeiosVote))))

    leiosFetchTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosFetch", "Remote"]
    configureTracers configReflection trConfig [leiosFetchTr]
    leiosFetchTrDoc <- documentTracer (leiosFetchTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer
        (TraceSendRecv (LeiosFetch LeiosPoint (Serialised EndorserBlock) LeiosTx))))

    leiosFetchClientTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosFetch", "Client"]
    configureTracers configReflection trConfig [leiosFetchClientTr]
    leiosFetchClientTrDoc <- documentTracer (leiosFetchClientTr ::
      Logging.Trace IO (TraceLeiosFetchClientEvent remotePeer))

    leiosFetchDetailTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosFetch", "Detail"]
    configureTracers configReflection trConfig [leiosFetchDetailTr]
    leiosFetchDetailTrDoc <- documentTracer (leiosFetchDetailTr ::
      Logging.Trace IO (TraceLeiosFetchDetailEvent remotePeer))

    leiosFetchServerTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosFetch", "Server"]
    configureTracers configReflection trConfig [leiosFetchServerTr]
    leiosFetchServerTrDoc <- documentTracer (leiosFetchServerTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer remotePeer TraceLeiosFetchServerEvent))

    leiosDbTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["LeiosDB"]
    configureTracers configReflection trConfig [leiosDbTr]
    leiosDbTrDoc <- documentTracer (leiosDbTr ::
      Logging.Trace IO TraceLeiosDb)

    perasCertInclusionTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Cert", "Inclusion"]
    configureTracers configReflection trConfig [perasCertInclusionTr]
    perasCertInclusionTrDoc <- documentTracer (perasCertInclusionTr ::
      Logging.Trace IO (TracePerasCertInclusionEvent blk))

    perasVoteForgingTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Peras", "Vote", "Forging"]
    configureTracers configReflection trConfig [perasVoteForgingTr]
    perasVoteForgingTrDoc <- documentTracer (perasVoteForgingTr ::
      Logging.Trace IO (TracePerasVoteForgingEvent blk))

    leiosVotingTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Leios", "Voting"]
    configureTracers configReflection trConfig [leiosVotingTr]
    leiosVotingTrDoc <- documentTracer (leiosVotingTr ::
      Logging.Trace IO TraceLeiosVoting)

    leiosVoteStateTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Leios", "VoteState"]
    configureTracers configReflection trConfig [leiosVoteStateTr]
    leiosVoteStateTrDoc <- documentTracer (leiosVoteStateTr ::
      Logging.Trace IO TraceLeiosVoteState)

    leiosAdaptiveEbTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Leios", "AdaptiveEndorsements"]
    configureTracers configReflection trConfig [leiosAdaptiveEbTr]
    leiosAdaptiveEbTrDoc <- documentTracer (leiosAdaptiveEbTr ::
      Logging.Trace IO TraceLeiosAdaptiveEb)

-- Node to client

    keepAliveClientTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net"]
    configureTracers configReflection trConfig [keepAliveClientTr]
    keepAliveClientTrDoc <- documentTracer (keepAliveClientTr ::
      Logging.Trace IO (TraceKeepAliveClient peer))

    chainSyncTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                 ["ChainSync", "Local"]
    configureTracers configReflection trConfig [chainSyncTr]
    chainSyncTrDoc <- documentTracer (chainSyncTr ::
      Logging.Trace IO
        (BlockFetch.TraceLabelPeer peer (TraceSendRecv
          (ChainSync (Header blk) (Point blk) (Tip blk)))))

    txMonitorTr <-
      mkCardanoTracer
        trBase trForward mbTrEKG
        ["TxSubmission", "MonitorClient"]
    configureTracers configReflection trConfig [txMonitorTr]
    txMonitorTrDoc <- documentTracer (txMonitorTr ::
      Logging.Trace IO
        (BlockFetch.TraceLabelPeer
           peer
           (TraceSendRecv
              (LTM.LocalTxMonitor
                 (GenTxId blk) (GenTx blk) SlotNo))))

    txSubmissionTr  <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["TxSubmission", "Local"]
    configureTracers configReflection trConfig [txSubmissionTr]
    txSubmissionTrDoc <- documentTracer (txSubmissionTr ::
      Logging.Trace IO
         (BlockFetch.TraceLabelPeer
            peer
            (TraceSendRecv
               (LTS.LocalTxSubmission
                  (GenTx blk) (ApplyTxErr blk)))))

    stateQueryTr  <-  mkCardanoTracer
                        trBase trForward mbTrEKG
                       ["StateQueryServer"]
    configureTracers configReflection trConfig [stateQueryTr]
    stateQueryTrDoc <- documentTracer (stateQueryTr ::
      Logging.Trace IO
            (BlockFetch.TraceLabelPeer peer
             (Stateful.TraceSendRecv
               (LocalStateQuery blk (Point blk) (Query blk))
               LocalStateQuery.State
               )))

-- Node to Node

    chainSyncNodeTr <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["ChainSync", "Remote"]
    configureTracers configReflection trConfig [chainSyncNodeTr]
    chainSyncNodeTrDoc <- documentTracer (chainSyncNodeTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer (TraceSendRecv
               (ChainSync (Header blk) (Point blk) (Tip blk)))))

    chainSyncSerialisedTr <-  mkCardanoTracer
                trBase trForward mbTrEKG
                 ["ChainSync", "Remote", "Serialised"]
    configureTracers configReflection trConfig [chainSyncSerialisedTr]
    chainSyncSerialisedTrDoc <- documentTracer (chainSyncSerialisedTr ::
      Logging.Trace IO (BlockFetch.TraceLabelPeer peer (TraceSendRecv
            (ChainSync (Header blk) (Point blk) (Tip blk)))))

    blockFetchTr  <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Remote"]
    configureTracers configReflection trConfig [blockFetchTr]
    blockFetchTrDoc <- documentTracer (blockFetchTr ::
      Logging.Trace IO
            (BlockFetch.TraceLabelPeer peer
             (TraceSendRecv
               (BlockFetch blk (Point blk)))))

    blockFetchSerialisedTr <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["BlockFetch", "Remote", "Serialised"]
    configureTracers configReflection trConfig [blockFetchSerialisedTr]
    blockFetchSerialisedTrDoc <- documentTracer (blockFetchSerialisedTr ::
      Logging.Trace IO
            (BlockFetch.TraceLabelPeer peer
             (TraceSendRecv
               (BlockFetch (Serialised blk) (Point blk)))))

    txSubmission2Tr  <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["TxSubmission", "Remote"]
    configureTracers configReflection trConfig [txSubmission2Tr]
    txSubmission2TrDoc <- documentTracer (txSubmission2Tr ::
      Logging.Trace IO
        (BlockFetch.TraceLabelPeer peer
          (TraceSendRecv
            (TxSubmission2 (GenTxId blk) (GenTx blk)))))

    keepAliveRemoteTr  <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["KeepAlive", "Remote"]
    configureTracers configReflection trConfig [keepAliveRemoteTr]
    keepAliveRemoteTrDoc <- documentTracer (keepAliveRemoteTr ::
      Logging.Trace IO
        (BlockFetch.TraceLabelPeer peer (TraceSendRecv KeepAlive)))

    peerSharingRemoteTr  <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["PeerSharing", "Remote"]
    configureTracers configReflection trConfig [peerSharingRemoteTr]
    peerSharingRemoteTrDoc <- documentTracer (peerSharingRemoteTr ::
      Logging.Trace IO
        (BlockFetch.TraceLabelPeer peer (TraceSendRecv (PeerSharing RemoteAddress))))

-- Diffusion
    dtMuxTr   <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Mux", "Remote"]
    configureTracers configReflection trConfig [dtMuxTr]
    dtMuxTrDoc <- documentTracer (dtMuxTr ::
      Logging.Trace IO (Mux.WithBearer (ConnectionId RemoteAddress) Mux.Trace))

    dtMuxCountersTr <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Mux", "Counters"]
    configureTracers configReflection trConfig [dtMuxCountersTr]
    dtMuxCountersTrDoc <- documentTracer (dtMuxCountersTr ::
      Logging.Trace IO Mux.CountersTrace)

    dtLocalMuxTr   <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Mux", "Local"]
    configureTracers configReflection trConfig [dtLocalMuxTr]
    dtLocalMuxTrDoc <- documentTracer (dtLocalMuxTr ::
      Logging.Trace IO (Mux.WithBearer (ConnectionId LocalAddress) Mux.Trace))

    dtPoolRelaysTr   <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Peers", "PoolRelays"]
    configureTracers configReflection trConfig [dtPoolRelaysTr]
    dtPoolRelaysTrDoc <- documentTracer (dtPoolRelaysTr ::
      Logging.Trace IO TracePoolRelays)

    dtEgressStandingTr   <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Egress", "Standing"]
    configureTracers configReflection trConfig [dtEgressStandingTr]
    dtEgressStandingTrDoc <- documentTracer (dtEgressStandingTr ::
      Logging.Trace IO (TraceEgressStanding RemoteAddress))

    dtDiffusionInitializationTr   <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Startup", "DiffusionInit"]
    configureTracers configReflection trConfig [dtDiffusionInitializationTr]
    dtDiffusionInitializationTrDoc <- documentTracer (dtDiffusionInitializationTr ::
      Logging.Trace IO (DiffusionTracer Socket.SockAddr LocalAddress))

    dtLedgerPeersTr  <- mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "Peers", "Ledger"]
    configureTracers configReflection trConfig [dtLedgerPeersTr]
    dtLedgerPeersTrDoc <- documentTracer (dtLedgerPeersTr ::
      Logging.Trace IO TraceLedgerPeers)

-- DiffusionTracersExtra P2P
    localRootPeersTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "Peers", "LocalRoot"]
    configureTracers configReflection trConfig [localRootPeersTr]
    localRootPeersTrDoc <- documentTracer (localRootPeersTr ::
      Logging.Trace IO (TraceLocalRootPeers PeerTrustable RemoteAddress))

    publicRootPeersTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "Peers", "PublicRoot"]
    configureTracers configReflection trConfig [publicRootPeersTr]
    publicRootPeersTrDoc <- documentTracer (publicRootPeersTr ::
      Logging.Trace IO TracePublicRootPeers)

    peerSelectionTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "PeerSelection", "Selection"]
    configureTracers configReflection trConfig [peerSelectionTr]
    peerSelectionTrDoc <- documentTracer (peerSelectionTr ::
      Logging.Trace IO (TracePeerSelection Cardano.DebugPeerSelectionState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr))

    debugPeerSelectionTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "PeerSelection", "Initiator"]
    configureTracers configReflection trConfig [debugPeerSelectionTr]
    debugPeerSelectionTrDoc <- documentTracer (debugPeerSelectionTr ::
      Logging.Trace IO (DebugPeerSelection Cardano.ExtraState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr))

    debugPeerSelectionResponderTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "PeerSelection", "Responder"]
    configureTracers configReflection trConfig [debugPeerSelectionResponderTr]
    debugPeerSelectionResponderTrDoc <- documentTracer (debugPeerSelectionResponderTr ::
      Logging.Trace IO (DebugPeerSelection Cardano.ExtraState PeerTrustable (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr) Socket.SockAddr))

    peerSelectionCountersTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "PeerSelection", "Counters"]
    configureTracers configReflection trConfig [peerSelectionCountersTr]
    peerSelectionCountersTrDoc <- documentTracer (peerSelectionCountersTr ::
      Logging.Trace IO (PeerSelectionCounters (Cardano.ViewExtraPeers (Cardano.PublicRootPeers.ExtraPeers Socket.SockAddr))))

    peerSelectionActionsTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "PeerSelection", "Actions"]
    configureTracers configReflection trConfig [peerSelectionActionsTr]
    peerSelectionActionsTrDoc <- documentTracer (peerSelectionActionsTr ::
      Logging.Trace IO (PeerSelectionActionsTrace Socket.SockAddr LocalAddress))

    connectionManagerTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "ConnectionManager", "Remote"]
    configureTracers configReflection trConfig [connectionManagerTr]
    connectionManagerTrDoc <- documentTracer (connectionManagerTr ::
      Logging.Trace IO
        (ConnectionManager.Trace
          Socket.SockAddr
          (ConnectionHandlerTrace UnversionedProtocol UnversionedProtocolData)))

    connectionManagerTransitionsTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "ConnectionManager", "Transition"]
    configureTracers configReflection trConfig [connectionManagerTransitionsTr]
    connectionManagerTransitionsTrDoc <- documentTracer (connectionManagerTransitionsTr ::
      Logging.Trace IO (ConnectionManager.AbstractTransitionTrace Socket.SockAddr))

    serverTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "Server", "Remote"]
    configureTracers configReflection trConfig [serverTr]
    serverTrDoc <- documentTracer (serverTr ::
      Logging.Trace IO (Server.Trace Socket.SockAddr))

    inboundGovernorTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
       ["Net", "InboundGovernor", "Remote"]
    configureTracers configReflection trConfig [inboundGovernorTr]
    inboundGovernorTrDoc <- documentTracer (inboundGovernorTr ::
      Logging.Trace IO (InboundGovernor.Trace Socket.SockAddr))

    inboundGovernorTransitionsTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "InboundGovernor", "Transition"]
    configureTracers configReflection trConfig [inboundGovernorTransitionsTr]
    inboundGovernorTransitionsTrDoc <- documentTracer (inboundGovernorTransitionsTr ::
       Logging.Trace IO (InboundGovernor.RemoteTransitionTrace Socket.SockAddr))

    localConnectionManagerTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
       ["Net", "ConnectionManager", "Local"]
    configureTracers configReflection trConfig [localConnectionManagerTr]
    localConnectionManagerTrDoc <- documentTracer (localConnectionManagerTr ::
      Logging.Trace IO
        (ConnectionManager.Trace
          Socket.SockAddr
          (ConnectionHandlerTrace
            UnversionedProtocol
            UnversionedProtocolData)))

    localServerTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
      ["Net", "Server", "Local"]
    configureTracers configReflection trConfig [localServerTr]
    localServerTrDoc <- documentTracer (localServerTr ::
      Logging.Trace IO (Server.Trace LocalAddress))

    localInboundGovernorTr  <-  mkCardanoTracer
      trBase trForward mbTrEKG
       ["Net", "InboundGovernor", "Local"]
    configureTracers configReflection trConfig [localInboundGovernorTr]
    localInboundGovernorTrDoc <- documentTracer (localInboundGovernorTr ::
      Logging.Trace IO (InboundGovernor.Trace LocalAddress))

    dtAcceptPolicyTr    <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Net", "AcceptPolicy"]
    configureTracers configReflection trConfig [dtAcceptPolicyTr]
    dtAcceptPolicyTrDoc <- documentTracer (dtAcceptPolicyTr ::
      Logging.Trace IO NtN.AcceptConnectionsPolicyTrace)

    internalTr <-  mkCardanoTracer
                trBase trForward mbTrEKG
                ["Reflection"]
    configureTracers configReflection trConfig [internalTr]
    internalTrDoc <- documentTracer (internalTr ::
      Logging.Trace IO TraceDispatcherMessage)

    rpcTr <- mkCardanoTracer trBase trForward mbTrEKG ["RPC"]
    configureTracers configReflection trConfig [rpcTr]
    rpcTrDoc <- documentTracer (rpcTr :: Logging.Trace IO TraceRpc)

    let bl =   nodeInfoDpDoc
            <> nodeStartupInfoDpDoc
            <> stateTrDoc
            <> resourcesTrDoc
            <> ledgerMetricsTrDoc
            <> startupTrDoc
            <> shutdownTrDoc
            <> nodeVersionDoc
            <> chainDBTrDoc
            <> replayBlockTrDoc
-- Consensus
            <> chainSyncClientTrDoc
            <> chainSyncServerHeaderTrDoc
            <> chainSyncServerBlockTrDoc
            <> blockFetchDecisionTrDoc
            <> blockFetchClientTrDoc
            <> blockFetchClientMetricsDoc
            <> blockFetchServerTrDoc
            <> forgeKESInfoTrDoc
            <> txInboundTrDoc
            <> txOutboundTrDoc
            <> localTxSubmissionServerTrDoc
            <> mempoolTrDoc
            <> forgeTrDoc
            <> forgeStatsTrDoc
            <> blockchainTimeTrDoc
            <> consensusSanityCheckTrDoc
            <> consensusStartupErrorTrDoc
            <> consensusGddTrDoc
            <> consensusGsmTrDoc
            <> consensusCsjTrDoc
            <> consensusDbfTrDoc
            <> consensusKesAgentTrDoc
            <> txLogicTrDoc
            <> txCountersTrDoc
-- Peras
            <> perasCertInboundTrDoc
            <> perasCertOutboundTrDoc
            <> perasVoteInboundTrDoc
            <> perasVoteOutboundTrDoc
            <> perasCertDiffusionTrDoc
            <> perasVoteDiffusionTrDoc
            <> perasCertInclusionTrDoc
            <> perasVoteForgingTrDoc
-- Leios
            <> leiosVotingTrDoc
            <> leiosVoteStateTrDoc
            <> leiosAdaptiveEbTrDoc
            <> leiosNotifyTrDoc
            <> leiosFetchTrDoc
            <> leiosFetchClientTrDoc
            <> leiosFetchDetailTrDoc
            <> leiosFetchServerTrDoc
            <> leiosDbTrDoc
-- NodeToClient
            <> keepAliveClientTrDoc
            <> chainSyncTrDoc
            <> txMonitorTrDoc
            <> txSubmissionTrDoc
            <> stateQueryTrDoc
-- Node to Node
            <> chainSyncNodeTrDoc
            <> chainSyncSerialisedTrDoc
            <> blockFetchTrDoc
            <> blockFetchSerialisedTrDoc
            <> txSubmission2TrDoc
            <> keepAliveRemoteTrDoc
            <> peerSharingRemoteTrDoc
-- Diffusion
            <> dtMuxTrDoc
            <> dtMuxCountersTrDoc
            <> dtLocalMuxTrDoc
            <> dtPoolRelaysTrDoc
            <> dtEgressStandingTrDoc
            <> dtDiffusionInitializationTrDoc
            <> dtLedgerPeersTrDoc
-- DiffusionTracersExtra P2P
            <> localRootPeersTrDoc
            <> publicRootPeersTrDoc
            <> peerSelectionTrDoc
            <> debugPeerSelectionTrDoc
            <> debugPeerSelectionResponderTrDoc
            <> peerSelectionCountersTrDoc
            <> peerSelectionActionsTrDoc
            <> connectionManagerTrDoc
            <> connectionManagerTransitionsTrDoc
            <> serverTrDoc
            <> inboundGovernorTrDoc
            <> inboundGovernorTransitionsTrDoc
            <> localConnectionManagerTrDoc
            <> localServerTrDoc
            <> localInboundGovernorTrDoc
            <> dtAcceptPolicyTrDoc
-- gRPC
            <> rpcTrDoc
-- Internal tracer
            <> internalTrDoc

    pure (bl,trConfig)

docTracersSecondPhase ::
     FilePath
  -> Maybe FilePath
  -> Maybe FilePath
  -> TraceConfig
  -> DocTracer
  -> IO ()
docTracersSecondPhase outputFileName mbMetricsHelpFilename mbNamespaceList trConfig bl = do
    let text = docuResultsToText bl trConfig
    time <- getZonedTime
    let stamp = "Generated at "
             <> pack (show time)
             <> ", git commit hash "
             <> $(gitRev)
             <> ", node version "
             <> pack (showVersion version) <> "\n"
    doWrite outputFileName (text <> stamp)
    forM_ mbMetricsHelpFilename $ \f ->
       doWrite f (docuResultsToMetricsHelptext bl)
    forM_ mbNamespaceList $ \f ->
       doWrite f (docuResultsToNamespaces bl)
  where
    doWrite outfile text =
      withFile outfile WriteMode $ \handle ->
        hSetEncoding handle utf8 >> T.hPutStr handle text
