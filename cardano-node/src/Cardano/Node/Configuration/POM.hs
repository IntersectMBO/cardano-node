{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wno-noncanonical-monoid-instances #-}

{- HLINT ignore "Functor law" -}

module Cardano.Node.Configuration.POM
  ( NodeConfiguration (..)
  , ResponderCoreAffinityPolicy (..)
  , PartialNodeConfiguration(..)
  , TimeoutOverride (..)
  , defaultPartialNodeConfiguration
  , lastOption
  , makeNodeConfiguration
  , parseNodeConfigurationFP
  , pncProtocol
  , ncProtocol
  , ncTxSubmissionLogic
  , getForkPolicy
  )
where

import qualified Cardano.Configuration as Cfg
import           Cardano.Crypto (RequiresNetworkMagic (..))
import           Cardano.Ledger.BaseTypes.NonZero (nonZero)
import           Cardano.Logging.Types
import           Cardano.Network.ConsensusMode (ConsensusMode (..), defaultConsensusMode)
import qualified Cardano.Network.Diffusion.Configuration as Cardano
import           Cardano.Network.PeerSelection (NumberOfBigLedgerPeers (..))
import           Cardano.Node.Configuration.LedgerDB
import           Cardano.Node.Configuration.NodeAddress (NodeHostIPAddress (..))
import           Cardano.Node.Configuration.Socket (SocketConfig (..))
import           Cardano.Node.Handlers.Shutdown
import           Cardano.Node.Protocol.Types (Protocol (..))
import           Cardano.Node.Types
import           Cardano.Rpc.Server.Config (PartialRpcConfig, RpcConfig, RpcConfigF (..),
                   RpcEndpoint (..), RpcTlsFiles (..), defaultRpcListenAddress, makeRpcConfig)
import           Ouroboros.Consensus.Ledger.SupportsMempool
import           Ouroboros.Consensus.Leios.AdaptiveEndorsements (LeiosAdaptiveEbConfig (..),
                   defaultLeiosAdaptiveEbConfig)
import           Ouroboros.Consensus.Mempool (MempoolCapacityBytesOverride (..))
import           Ouroboros.Consensus.MiniProtocol.LeiosNotify.Client.Announcements.Validation
                   (LeiosAnnouncementAgeLimits, mkLeiosAnnouncementAgeLimits)
import           Ouroboros.Consensus.Node (NodeDatabasePaths (..))
import           Ouroboros.Consensus.Node.Genesis (GenesisConfig, GenesisConfigFlags,
                   defaultGenesisConfigFlags, mkGenesisConfig)
import           Ouroboros.Consensus.Storage.LedgerDB.Args (QueryBatchSize (..))
import           Ouroboros.Consensus.Storage.LedgerDB.Snapshots (NumOfDiskSnapshots (..),
                   SnapshotDelayRange (..), SnapshotFrequency (..), SnapshotFrequencyArgs (..),
                   SnapshotInterval (..), SnapshotPolicyArgs (..), defaultSnapshotPolicyArgs,
                   mithrilSnapshotPolicyArgs)
import           Ouroboros.Network.Diffusion.Configuration as Configuration
import qualified Ouroboros.Network.Diffusion.Configuration as Ouroboros
import           Ouroboros.Network.Hashable (mkSaltIO)
import qualified Ouroboros.Network.Mux as Mux
import           Ouroboros.Network.OrphanInstances ()
import qualified Ouroboros.Network.PeerSelection.Governor as PeerSelection
import           Ouroboros.Network.Protocol.TxSubmission2.Type (NumTxIdsToAck (..),
                   NumTxIdsToReq (..))
import           Ouroboros.Network.TxSubmission.Inbound.V2.Types (TxSubmissionInitDelay (..),
                   TxSubmissionLogicVersion (..), defaultTxSubmissionInitDelay)

import           Control.Concurrent (getNumCapabilities)
import           Control.Monad (filterM, join, unless, void, when)
import           Data.Aeson
import qualified Data.Aeson.Types as Aeson
import           Data.Hashable (Hashable)
import           Data.Maybe
import           Data.Monoid (Last (..))
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (DiffTime, secondsToDiffTime)
import           Data.Word (Word16)
import           Data.Yaml (decodeFileThrow)
import           GHC.Generics (Generic)
import           Options.Applicative
import           System.FilePath (takeDirectory, (</>))

import           Generic.Data (gmappend)
import           Generic.Data.Orphans ()

-- | Isomorphic to a `Maybe DiffTime`, but expresses what `Nothing` means, in
-- this case that we want to /NOT/ override the default timeout.
data TimeoutOverride = NoTimeoutOverride | TimeoutOverride DiffTime
  deriving (Eq, Show)

data NodeConfiguration
  = NodeConfiguration
      {  ncSocketConfig    :: !SocketConfig
           -- | Filepath of the configuration yaml file. This file determines
          -- all the configuration settings required for the cardano node
          -- (logging, tracing, protocol, slot length etc)
       , ncConfigFile      :: !ConfigYamlFilePath
       , ncTopologyFile    :: !TopologyFile
       , ncDatabaseFile    :: !NodeDatabasePaths
       , ncProtocolFiles   :: !ProtocolFilepaths
       , ncValidateDB      :: !Bool
       , ncShutdownConfig  :: !ShutdownConfig

       , ncStartAsNonProducingNode :: !Bool

        -- Protocol-specific parameters:
       , ncProtocolConfig :: !NodeProtocolConfiguration

         -- Modes
       , ncDiffusionMode :: !DiffusionMode

         -- | During the development and integration of new network protocols
         -- (node-to-node and node-to-client) we wish to be able to test them
         -- but not have everybody use them by default on the mainnet. Avoiding
         -- enabling them by default makes it practical to include such
         -- not-yet-ready protocol versions into released versions of the node
         -- without the danger that node operators on the mainnet will start
         -- using them prematurely, before the testing is complete.
         --
         -- The flag defaults to 'False'
         --
         -- This flag should be set to 'True' when testing the new protocol
         -- versions.
       , ncExperimentalProtocolsEnabled :: !Bool

         -- | Enable the Peras experimental feature flag.
         --
         -- This flag defaults to 'False' and should only be set to 'True' when
         -- testing Peras-enabled node-to-node features.
       , ncPerasEnabled :: !Bool

         -- BlockFetch configuration
       , ncMaxConcurrencyBulkSync :: !(Maybe MaxConcurrencyBulkSync)
       , ncMaxConcurrencyDeadline :: !(Maybe MaxConcurrencyDeadline)

       , ncTraceForwardSocket :: !(Maybe (HowToConnect, ForwarderMode))

       , ncMaybeMempoolCapacityOverride :: !(Maybe MempoolCapacityBytesOverride)

         -- LedgerDB configuration
       , ncLedgerDbConfig     :: !LedgerDbConfiguration

         -- | Protocol idleness timeout, see
         -- 'Ouroboros.Network.Diffusion.daProtocolIdleTimeout'.
         --
       , ncProtocolIdleTimeout   :: DiffTime
         -- | Wait time timeout, see
         -- 'Ouroboros.Network.Diffusion.daTimeWaitTimeout'.
         --
       , ncTimeWaitTimeout       :: DiffTime

       , ncEgressPollInterval    :: DiffTime

         -- | The budget scheduled egress divides among the node's peers, in
         -- Mb/s; 0 turns scheduled egress off.
       , ncEgressBudgetMbps      :: Double

         -- | Timeout override for ChainSync, see
         -- 'Ouroboros.Network.Protocol.ChainSync.Codec.ChainSyncTimeout'
       , ncChainSyncIdleTimeout :: TimeoutOverride

         -- Mempool timeout configurations:
         -- These configuration control a lightweight "defensive programming"
         -- feature in the Mempool.
         -- See documentation in @Ouroboros.Consensus.Mempool.API@ for more info

         -- | If the mempool takes longer than this to validate a tx, then it
         -- discards the tx instead of adding it.
       , ncMempoolTimeoutSoft :: DiffTime

         -- | If the mempool takes longer than this to validate a tx, then it
         -- disconnects from the peer.
         --
         -- WARNING: if this is less than 'mempoolTimeoutSoft', then
         -- 'mempoolTimeoutSoft' is irrelevant. If it's equal or just barely larger,
         -- then the soft/hard distinction will likely be unreliable.
       , ncMempoolTimeoutHard :: DiffTime

          -- | If the mempool takes longer than this cumulatively to
          -- validate when each entered the mempool, then the mempool is at
          -- capacity, ie it's full, ie no tx can be added.
       , ncMempoolTimeoutCapacity :: DiffTime

         -- | Whether a block producer prepares its block in the slot before
         -- the one it leads.
       , ncPreparedForging :: !Bool

         -- | How the endorser blocks the node forges follow missed quorums;
         -- 'Nothing' forges them at the capacity the protocol allows.
       , ncLeiosAdaptiveEndorsements :: !(Maybe LeiosAdaptiveEbConfig)

         -- | How old a Leios announcement the node relays and accepts;
         -- 'Nothing' keeps the consensus defaults.
       , ncLeiosAnnouncementAgeLimits :: !(Maybe LeiosAnnouncementAgeLimits)

         -- | Node AcceptedConnectionsLimit
       , ncAcceptedConnectionsLimit :: !AcceptedConnectionsLimit

         -- P2P governor targets
       , ncDeadlineTargetOfRootPeers        :: !Int
       , ncDeadlineTargetOfKnownPeers       :: !Int
       , ncDeadlineTargetOfEstablishedPeers :: !Int
       , ncDeadlineTargetOfActivePeers      :: !Int
       , ncDeadlineTargetOfKnownBigLedgerPeers       :: !Int
       , ncDeadlineTargetOfEstablishedBigLedgerPeers :: !Int
       , ncDeadlineTargetOfActiveBigLedgerPeers      :: !Int
       , ncSyncTargetOfRootPeers        :: !Int
       , ncSyncTargetOfKnownPeers       :: !Int
       , ncSyncTargetOfEstablishedPeers :: !Int
       , ncSyncTargetOfActivePeers      :: !Int
       , ncSyncTargetOfKnownBigLedgerPeers       :: !Int
       , ncSyncTargetOfEstablishedBigLedgerPeers :: !Int
       , ncSyncTargetOfActiveBigLedgerPeers      :: !Int

         -- Used to determine which set of peer targets to use
         -- by the diffusion layer when syncing
       , ncConsensusMode :: !ConsensusMode

         -- Minimum number of active big ledger peers we must be connected to
         -- in Genesis mode
       , ncMinBigLedgerPeersForTrustedState :: NumberOfBigLedgerPeers

         -- Enable Peer Sharing
       , ncPeerSharing :: PeerSharing

         -- Ouroboros Genesis
       , ncGenesisConfig :: GenesisConfig

       , ncResponderCoreAffinityPolicy :: ResponderCoreAffinityPolicy

         -- gRPC
       , ncRpcConfig :: RpcConfig

       , ncTxSubmissionLogicVersion :: TxSubmissionLogicVersion
       , ncTxSubmissionInitDelay :: TxSubmissionInitDelay
         -- | The tx-submission window and request size.  Only used with
         -- 'TxSubmissionLogicV2' on connections that negotiate
         -- @NodeToNodeV_16@ or later; otherwise the fixed window of 10 applies.
       , ncTxSubmissionConfig :: Cardano.NodeTxSubmissionConfig
       } deriving (Eq, Show)

-- | We expose the `Ouroboros.Network.Mux.ForkPolicy` as a `NodeConfiguration` field.
--
-- * `NoResponderCoreAffinity` corresponds to `Ouroboros.Network.Mux.noBindForkPolicy`
-- * `ResponderCoreAffinity` corresponds to `Ouroboros.Network.Mux.responderForkPolicy`
--   with a `mkSaltIO` generated salt and `getNumCapabilities`.
--
data ResponderCoreAffinityPolicy = NoResponderCoreAffinity | ResponderCoreAffinity deriving (Eq, Show, Generic, FromJSON)

-- | Convert `NCForkPolicy` to a `Ouroboros.Network.Mux.ForkPolicy`
getForkPolicy :: Hashable peerAddr => ResponderCoreAffinityPolicy -> IO (Mux.ForkPolicy peerAddr)
getForkPolicy = \case
  NoResponderCoreAffinity -> pure Mux.noBindForkPolicy
  ResponderCoreAffinity -> Mux.responderForkPolicy <$> mkSaltIO <*> getNumCapabilities

data PartialNodeConfiguration
  = PartialNodeConfiguration
      {  pncSocketConfig    :: !(Last SocketConfig)
         -- | Filepath of the configuration yaml file. This file determines
         -- all the configuration settings required for the cardano node
         -- (logging, tracing, protocol, slot length etc)
       , pncConfigFile      :: !(Last ConfigYamlFilePath)
       , pncTopologyFile    :: !(Last TopologyFile)
       , pncDatabaseFile    :: !(Last NodeDatabasePaths)
         -- | pncProtocolFiles can only be supplied with command line arguments.
       , pncProtocolFiles   :: !(Last ProtocolFilepaths)
       , pncValidateDB      :: !(Last Bool)
       , pncShutdownConfig  :: !(Last ShutdownConfig)

       , pncStartAsNonProducingNode :: !(Last Bool)

         -- Protocol-specific parameters:
       , pncProtocolConfig :: !(Last NodeProtocolConfiguration)

         -- Node parameters, not protocol-specific:
       , pncDiffusionMode      :: !(Last DiffusionMode)

       , pncExperimentalProtocolsEnabled :: !(Last Bool)
       , pncPerasEnabled :: !(Last Bool)

         -- BlockFetch configuration
       , pncMaxConcurrencyBulkSync :: !(Last MaxConcurrencyBulkSync)
       , pncMaxConcurrencyDeadline :: !(Last MaxConcurrencyDeadline)

       , pncTraceForwardSocket :: !(Last (HowToConnect, ForwarderMode))

         -- Configuration for testing purposes
       , pncMaybeMempoolCapacityOverride :: !(Last MempoolCapacityBytesOverride)

         -- LedgerDB configuration
       , pncLedgerDbConfig :: !(Last LedgerDbConfiguration)

         -- Network timeouts
       , pncProtocolIdleTimeout   :: !(Last DiffTime)
       , pncTimeWaitTimeout       :: !(Last DiffTime)
       , pncEgressPollInterval    :: !(Last DiffTime)
       , pncEgressBudgetMbps      :: !(Last Double)

       , pncChainSyncIdleTimeout      :: !(Last DiffTime)

       -- Mempool timeout configurations:
       , pncMempoolTimeoutSoft :: !(Last DiffTime)
       , pncMempoolTimeoutHard :: !(Last DiffTime)
       , pncMempoolTimeoutCapacity :: !(Last DiffTime)

       , pncPreparedForging :: !(Last Bool)
       , pncLeiosAdaptiveEndorsements :: !(Last (Maybe LeiosAdaptiveEbConfig))
       , pncLeiosAnnouncementAgeLimits :: !(Last LeiosAnnouncementAgeLimits)

         -- AcceptedConnectionsLimit
       , pncAcceptedConnectionsLimit :: !(Last AcceptedConnectionsLimit)

         -- P2P governor targets
       , pncDeadlineTargetOfRootPeers        :: !(Last Int)
       , pncDeadlineTargetOfKnownPeers       :: !(Last Int)
       , pncDeadlineTargetOfEstablishedPeers :: !(Last Int)
       , pncDeadlineTargetOfActivePeers      :: !(Last Int)
       , pncDeadlineTargetOfKnownBigLedgerPeers       :: !(Last Int)
       , pncDeadlineTargetOfEstablishedBigLedgerPeers :: !(Last Int)
       , pncDeadlineTargetOfActiveBigLedgerPeers      :: !(Last Int)
       , pncSyncTargetOfRootPeers                 :: !(Last Int)
       , pncSyncTargetOfKnownPeers                :: !(Last Int)
       , pncSyncTargetOfEstablishedPeers          :: !(Last Int)
       , pncSyncTargetOfActivePeers               :: !(Last Int)
       , pncSyncTargetOfKnownBigLedgerPeers       :: !(Last Int)
       , pncSyncTargetOfEstablishedBigLedgerPeers :: !(Last Int)
       , pncSyncTargetOfActiveBigLedgerPeers      :: !(Last Int)

         -- Minimum number of active big ledger peers we must be connected to
         -- in Genesis mode
       , pncMinBigLedgerPeersForTrustedState :: !(Last NumberOfBigLedgerPeers)

         -- Consensus mode for diffusion layer
       , pncConsensusMode :: !(Last ConsensusMode)

         -- Peer Sharing
       , pncPeerSharing :: !(Last PeerSharing)

         -- Ouroboros Genesis
       , pncGenesisConfigFlags :: !(Last GenesisConfigFlags)

       , pncResponderCoreAffinityPolicy :: !(Last ResponderCoreAffinityPolicy)

       , pncTxSubmissionLogicVersion :: !(Last TxSubmissionLogicVersion)
       , pncTxSubmissionInitDelay :: !(Last TxSubmissionInitDelay)
       , pncTxSubmissionMaxUnacknowledgedTxIds :: !(Last NumTxIdsToAck)
       , pncTxSubmissionMaxTxIdsToRequest :: !(Last NumTxIdsToReq)

         -- gRPC
       , pncRpcConfig :: !PartialRpcConfig
       } deriving (Eq, Generic, Show)

instance AdjustFilePaths PartialNodeConfiguration where
  adjustFilePaths f x =
    x { pncProtocolConfig = adjustFilePaths f (pncProtocolConfig x)
      , pncSocketConfig   = adjustFilePaths f (pncSocketConfig x)
      }

instance Semigroup PartialNodeConfiguration where
  (<>) = gmappend

instance FromJSON PartialNodeConfiguration where
  parseJSON =
    withObject "PartialNodeConfiguration" $ \v -> do
      pncStartAsNonProducingNode <- Last <$> v .:? "StartAsNonProducingNode"

      -- Node parameters, not protocol-specific
      pncSocketPath <- Last <$> v .:? "SocketPath"
      pncDatabaseFile <- Last <$> v .:? "DatabasePath"
      pncDiffusionMode
        <- Last . fmap getDiffusionMode <$> v .:? "DiffusionMode"
      pncExperimentalProtocolsEnabled <- fmap Last $ do
        mValue <- v .:? "ExperimentalProtocolsEnabled"

        mOldValue <- v .:? "TestEnableDevelopmentNetworkProtocols"

        when (isJust mOldValue) $ do
          when (mOldValue /= mValue) $
            fail "TestEnableDevelopmentNetworkProtocols has been renamed to ExperimentalProtocolsEnabled in the configuration file"

        pure mValue

      pncPerasEnabled <- Last <$> v .:? "PerasEnabled"

      -- Blockfetch parameters
      pncMaxConcurrencyBulkSync <- Last <$> v .:? "MaxConcurrencyBulkSync"
      pncMaxConcurrencyDeadline <- Last <$> v .:? "MaxConcurrencyDeadline"

      -- Protocol parameters
      protocol <-  v .:? "Protocol" .!= CardanoProtocol
      pncProtocolConfig <-
        case protocol of
          CardanoProtocol -> do
            hfp <- parseHardForkProtocol v
            fmap (Last . Just) $
              NodeProtocolConfigurationCardano
                <$> parseByronProtocol v
                <*> parseShelleyProtocol v
                <*> parseAlonzoProtocol v
                <*> parseConwayProtocol v
                <*> (if npcExperimentalHardForksEnabled hfp then Just <$> parseDijkstraProtocol v else pure Nothing)
                <*> pure hfp
                <*> parseCheckpoints v
      pncMaybeMempoolCapacityOverride <- Last <$> parseMempoolCapacityBytesOverride v

      -- LedgerDB configuration
      pncLedgerDbConfig  <- Last <$> parseLedgerDbConfig v

      -- Network timeouts
      pncProtocolIdleTimeout   <- Last <$> v .:? "ProtocolIdleTimeout"
      pncTimeWaitTimeout       <- Last <$> v .:? "TimeWaitTimeout"
      pncEgressPollInterval    <- Last <$> v .:? "EgressPollInterval"
      pncEgressBudgetMbps      <- Last <$> v .:? "EgressBudgetMbps"


      -- AcceptedConnectionsLimit
      pncAcceptedConnectionsLimit
        <- Last <$> v .:? "AcceptedConnectionsLimit"

      -- P2P Governor parameters, with conservative defaults.
      pncDeadlineTargetOfRootPeers        <- Last <$> v .:? "TargetNumberOfRootPeers"
      pncDeadlineTargetOfKnownPeers       <- Last <$> v .:? "TargetNumberOfKnownPeers"
      pncDeadlineTargetOfEstablishedPeers <- Last <$> v .:? "TargetNumberOfEstablishedPeers"
      pncDeadlineTargetOfActivePeers      <- Last <$> v .:? "TargetNumberOfActivePeers"
      pncDeadlineTargetOfKnownBigLedgerPeers       <- Last <$> v .:? "TargetNumberOfKnownBigLedgerPeers"
      pncDeadlineTargetOfEstablishedBigLedgerPeers <- Last <$> v .:? "TargetNumberOfEstablishedBigLedgerPeers"
      pncDeadlineTargetOfActiveBigLedgerPeers      <- Last <$> v .:? "TargetNumberOfActiveBigLedgerPeers"
      pncSyncTargetOfRootPeers        <- Last <$> v .:? "SyncTargetNumberOfRootPeers"
      pncSyncTargetOfKnownPeers       <- Last <$> v .:? "SyncTargetNumberOfKnownPeers"
      pncSyncTargetOfEstablishedPeers <- Last <$> v .:? "SyncTargetNumberOfEstablishedPeers"
      pncSyncTargetOfActivePeers      <- Last <$> v .:? "SyncTargetNumberOfActivePeers"
      pncSyncTargetOfKnownBigLedgerPeers       <- Last <$> v .:? "SyncTargetNumberOfKnownBigLedgerPeers"
      pncSyncTargetOfEstablishedBigLedgerPeers <- Last <$> v .:? "SyncTargetNumberOfEstablishedBigLedgerPeers"
      pncSyncTargetOfActiveBigLedgerPeers      <- Last <$> v .:? "SyncTargetNumberOfActiveBigLedgerPeers"
      -- Minimum number of active big ledger peers we must be connected to
      -- in Genesis mode
      pncMinBigLedgerPeersForTrustedState <- Last <$> v .:? "MinBigLedgerPeersForTrustedState"

      pncConsensusMode <- Last <$> v .:? "ConsensusMode"

      pncChainSyncIdleTimeout      <- Last <$> v .:? "ChainSyncIdleTimeout"

      pncMempoolTimeoutSoft <- Last <$> v .:? "MempoolTimeoutSoft"
      pncMempoolTimeoutHard <- Last <$> v .:? "MempoolTimeoutHard"
      pncMempoolTimeoutCapacity <- Last <$> v .:? "MempoolTimeoutCapacity"

      pncPreparedForging <- Last <$> v .:? "PreparedForging"
      pncLeiosAdaptiveEndorsements <-
        Last <$> (traverse parseLeiosAdaptiveEndorsements =<< v .:? "LeiosAdaptiveEndorsements")
      pncLeiosAnnouncementAgeLimits <-
        Last <$> (traverse parseLeiosAnnouncementAgeLimits =<< v .:? "LeiosAnnouncementAgeLimits")

      -- Peer Sharing
      pncPeerSharing <- Last <$> v .:? "PeerSharing"

      -- pncConsensusMode determines whether Genesis is enabled in the first place.
      pncGenesisConfigFlags <- Last <$> v .:? "LowLevelGenesisOptions"

      pncResponderCoreAffinityPolicy <-
            (\a b -> Last a <> Last b)
        <$> v .:? "ResponderCoreAffinityPolicy"
        <*> v .:? "ForkPolicy" -- deprecated

      pncRpcConfig <- parsePartialRpcConfig v

      txSubmissionLogicVersion <- Last <$> v .:? "TxSubmissionLogicVersion"
      let parseInitDelay =
            maybe (pncTxSubmissionInitDelay defaultPartialNodeConfiguration) (fmap TxSubmissionInitDelay)
              <$> v .:? "TxSubmissionInitDelay"
      pncTxSubmissionInitDelay <- parseInitDelay
      pncTxSubmissionMaxUnacknowledgedTxIds <-
        Last . fmap NumTxIdsToAck <$> v .:? "TxSubmissionMaxUnacknowledgedTxIds"
      pncTxSubmissionMaxTxIdsToRequest <-
        Last . fmap NumTxIdsToReq <$> v .:? "TxSubmissionMaxTxIdsToRequest"
      pure PartialNodeConfiguration {
             pncProtocolConfig
           , pncSocketConfig = Last . Just $ SocketConfig mempty mempty mempty pncSocketPath
           , pncDiffusionMode
           , pncExperimentalProtocolsEnabled
           , pncPerasEnabled
           , pncMaxConcurrencyBulkSync
           , pncMaxConcurrencyDeadline
           , pncTraceForwardSocket = mempty
           , pncConfigFile = mempty
           , pncTopologyFile = mempty
           , pncDatabaseFile
           , pncProtocolFiles = mempty
           , pncValidateDB = mempty
           , pncShutdownConfig = mempty
           , pncStartAsNonProducingNode
           , pncMaybeMempoolCapacityOverride
           , pncLedgerDbConfig
           , pncProtocolIdleTimeout
           , pncTimeWaitTimeout
           , pncChainSyncIdleTimeout
           , pncMempoolTimeoutSoft
           , pncMempoolTimeoutHard
           , pncMempoolTimeoutCapacity
           , pncPreparedForging
           , pncLeiosAdaptiveEndorsements
           , pncLeiosAnnouncementAgeLimits
           , pncEgressPollInterval
           , pncEgressBudgetMbps
           , pncAcceptedConnectionsLimit
           , pncDeadlineTargetOfRootPeers
           , pncDeadlineTargetOfKnownPeers
           , pncDeadlineTargetOfEstablishedPeers
           , pncDeadlineTargetOfActivePeers
           , pncDeadlineTargetOfKnownBigLedgerPeers
           , pncDeadlineTargetOfEstablishedBigLedgerPeers
           , pncDeadlineTargetOfActiveBigLedgerPeers
           , pncSyncTargetOfRootPeers
           , pncSyncTargetOfKnownPeers
           , pncSyncTargetOfEstablishedPeers
           , pncSyncTargetOfActivePeers
           , pncSyncTargetOfKnownBigLedgerPeers
           , pncSyncTargetOfEstablishedBigLedgerPeers
           , pncSyncTargetOfActiveBigLedgerPeers
           , pncMinBigLedgerPeersForTrustedState
           , pncConsensusMode
           , pncPeerSharing
           , pncGenesisConfigFlags
           , pncResponderCoreAffinityPolicy
           , pncRpcConfig
           , pncTxSubmissionLogicVersion = txSubmissionLogicVersion
           , pncTxSubmissionInitDelay
           , pncTxSubmissionMaxUnacknowledgedTxIds
           , pncTxSubmissionMaxTxIdsToRequest
           }
    where
      parseMempoolCapacityBytesOverride v = parseNoOverride <|> parseOverride
        where
          parseNoOverride = fmap (MempoolCapacityBytesOverride . ByteSize32) <$> v .:? "MempoolCapacityBytesOverride"
          parseOverride = do
            maybeString :: Maybe String <- v .:? "MempoolCapacityBytesOverride"
            case maybeString of
              Just "NoOverride" -> return (Just NoMempoolCapacityBytesOverride)
              Just invalid ->  fmap Just . Aeson.parseFail $ mconcat
                [ "Invalid value for 'MempoolCapacityBytesOverride'.  "
                , "Expecting byte count or NoOverride.  Value was: "
                , show invalid
                ]
              Nothing -> return Nothing

      defaultSnapshotFrequencyArgs = case spaFrequency defaultSnapshotPolicyArgs of
        SnapshotFrequency sfa -> sfa
        DisableSnapshots -> error "defaultSnapshotPolicyArgs unexpectedly disables snapshots"

      parseLedgerDbConfig v = do
        let snapInterval x = do
              si <- x .:? "SnapshotInterval"
              when (any (<= 0) si) $ fail $ "Non-positive SnapshotInterval: " <> show si
              pure $ fmap (RequestedSnapshotInterval . fromJust . nonZero) si
            snapNum x      = fmap NumOfDiskSnapshots <$> x .:? "NumOfDiskSnapshots"

        mTopLevelSnapInterval <- snapInterval v
        mTopLevelSnapNum <- snapNum v

        let topLevelOptionsSet =
                   zip
                    [void mTopLevelSnapInterval, void mTopLevelSnapNum]
                    ["SnapshotInterval", "NumOfDiskSnapshots"]
            deprecatedOpts = DeprecatedOptions [ y | (x, y) <- topLevelOptionsSet, isJust x ]

        mLedgerDB <- v .:? "LedgerDB"
        case mLedgerDB of
           Nothing -> do
             let si = fromMaybe (sfaInterval defaultSnapshotFrequencyArgs) mTopLevelSnapInterval
                 sn = fromMaybe (spaNum defaultSnapshotPolicyArgs) mTopLevelSnapNum
                 sf = defaultSnapshotFrequencyArgs { sfaInterval = si }
                 spArgs = SnapshotPolicyArgs (SnapshotFrequency sf) sn
             return $ Just $ LedgerDbConfiguration spArgs DefaultQueryBatchSize V2InMemory deprecatedOpts

           Just ledgerDB -> flip (withObject "LedgerDB") ledgerDB $ \o -> do
             -- Parse snapshot options from an object, honouring any top-level
             -- (deprecated) SnapshotInterval / NumOfDiskSnapshots overrides.
             let parseSnapshotOpts s = do
                   sInterval  <- (getLast . (Last mTopLevelSnapInterval <>) . Last <$> snapInterval s) .!= sfaInterval defaultSnapshotFrequencyArgs
                   sNum       <- (getLast . (Last mTopLevelSnapNum <>) . Last <$> snapNum s)           .!= spaNum defaultSnapshotPolicyArgs
                   sOffset    <- s .:? "SlotOffset" .!= sfaOffset defaultSnapshotFrequencyArgs
                   sRateLimit <- (fmap secondsToDiffTime <$> s .:? "RateLimit") .!= sfaRateLimit defaultSnapshotFrequencyArgs
                   sMinDelay  <- s .:? "MinDelay"
                   sMaxDelay  <- s .:? "MaxDelay"
                   sDelayRange <-
                         case (sMinDelay, sMaxDelay) of
                           (Just minDelay, Just maxDelay) ->
                             if minDelay <= maxDelay then
                               pure (SnapshotDelayRange (secondsToDiffTime minDelay) (secondsToDiffTime maxDelay))
                             else fail $ "Invalid ledger snapshot delay range, MinDelay > MaxDelay: "
                                       <> show minDelay <> " > " <> show maxDelay
                           _ -> pure (sfaDelaySnapshotRange defaultSnapshotFrequencyArgs)
                   let sf = SnapshotFrequencyArgs {
                           sfaInterval = sInterval
                         , sfaOffset = sOffset
                         , sfaRateLimit = sRateLimit
                         , sfaDelaySnapshotRange = sDelayRange
                         }
                   pure $ SnapshotPolicyArgs (SnapshotFrequency sf) sNum

             qsize    <- (fmap RequestedQueryBatchSize <$> o .:? "QueryBatchSize") .!= DefaultQueryBatchSize
             backend  <- o .:? "Backend" .!= "V2InMemory"
             selector <- case backend of
               "V2InMemory" -> return V2InMemory
               "V2LSM" -> do
                 lsmPath :: Maybe FilePath <- o .:? "LSMDatabasePath"
                 lsmExportPath :: Maybe FilePath <- o .:? "LSMExportPath"
                 pure $ V2LSM lsmPath lsmExportPath
               _ -> fail $ "Malformed LedgerDB Backend: " <> backend

             -- Keys consumed by 'parseSnapshotOpts'.  Only one of `o` or the
             -- `Snapshots` object is ever read, so a key appearing in both
             -- places is a misconfiguration rather than an override.
             let snapshotOptionKeys =
                   [ "SnapshotInterval", "NumOfDiskSnapshots", "SlotOffset"
                   , "RateLimit", "MinDelay", "MaxDelay" ]
                 presentIn obj k = isJust <$> (obj .:? k :: Aeson.Parser (Maybe Value))

             -- A named policy (e.g. `Snapshots: Mithril`) selects a whole predefined
             -- set of args; an object is parsed field-by-field; absence falls back to
             -- the legacy top-level options for backward compatibility.
             mSnapshotsVal <- o .:? "Snapshots"
             spArgs <- case mSnapshotsVal of
               Nothing -> parseSnapshotOpts o
               Just sv -> do
                 -- Both a named policy and an object shadow the flat options, so
                 -- this check has to precede either branch.
                 shadowed <- filterM (presentIn o) snapshotOptionKeys
                 unless (null shadowed) $ fail $
                      "Snapshot options " <> show shadowed <> " are set directly under "
                   <> "`LedgerDB`, but a `LedgerDB.Snapshots` block is also present. "
                   <> "Only the latter is read. Move them into `LedgerDB.Snapshots`."
                 case sv of
                   String name -> case name of
                     "Mithril" -> pure mithrilSnapshotPolicyArgs
                     _ -> fail $ "Unknown named ledger snapshot policy: " <> Text.unpack name
                              <> ". Expected \"Mithril\" or an object with snapshot options."
                   _ -> withObject "Snapshots" parseSnapshotOpts sv

             pure $ Just $ LedgerDbConfiguration spArgs qsize selector deprecatedOpts

      parseByronProtocol v = do
        primary   <- v .:? "ByronGenesisFile"
        secondary <- v .:? "GenesisFile"
        npcByronGenesisFile <-
          case (primary, secondary) of
            (Just g, Nothing)  -> return g
            (Nothing, Just g)  -> return g
            (Nothing, Nothing) -> fail $ "Missing required field, either "
                                      ++ "ByronGenesisFile or GenesisFile"
            (Just _, Just _)   -> fail $ "Specify either ByronGenesisFile"
                                      ++ "or GenesisFile, but not both"
        npcByronGenesisFileHash <- v .:? "ByronGenesisHash"

        npcByronReqNetworkMagic     <- v .:? "RequiresNetworkMagic"
                                         .!= RequiresNoMagic
        npcByronPbftSignatureThresh <- v .:? "PBftSignatureThreshold"
        protVerMajor                <- v .: "LastKnownBlockVersion-Major"
        protVerMinor                <- v .: "LastKnownBlockVersion-Minor"
        protVerAlt                  <- v .: "LastKnownBlockVersion-Alt" .!= 0

        pure NodeByronProtocolConfiguration {
               npcByronGenesisFile
             , npcByronGenesisFileHash
             , npcByronReqNetworkMagic
             , npcByronPbftSignatureThresh
             , npcByronSupportedProtocolVersionMajor = protVerMajor
             , npcByronSupportedProtocolVersionMinor = protVerMinor
             , npcByronSupportedProtocolVersionAlt   = protVerAlt
             }

      parseShelleyProtocol v = do
        primary   <- v .:? "ShelleyGenesisFile"
        secondary <- v .:? "GenesisFile"
        npcShelleyGenesisFile <-
          case (primary, secondary) of
            (Just g, Nothing)  -> return g
            (Nothing, Just g)  -> return g
            (Nothing, Nothing) -> fail $ "Missing required field, either "
                                      ++ "ShelleyGenesisFile or GenesisFile"
            (Just _, Just _)   -> fail $ "Specify either ShelleyGenesisFile"
                                      ++ "or GenesisFile, but not both"
        npcShelleyGenesisFileHash <- v .:? "ShelleyGenesisHash"

        pure NodeShelleyProtocolConfiguration {
               npcShelleyGenesisFile
             , npcShelleyGenesisFileHash
             }

      parseAlonzoProtocol v = do
        npcAlonzoGenesisFile     <- v .:  "AlonzoGenesisFile"
        npcAlonzoGenesisFileHash <- v .:? "AlonzoGenesisHash"
        pure NodeAlonzoProtocolConfiguration {
               npcAlonzoGenesisFile
             , npcAlonzoGenesisFileHash
             }

      parseConwayProtocol v = do
        npcConwayGenesisFile     <- v .:  "ConwayGenesisFile"
        npcConwayGenesisFileHash <- v .:? "ConwayGenesisHash"
        pure NodeConwayProtocolConfiguration {
               npcConwayGenesisFile
             , npcConwayGenesisFileHash
             }

      parseDijkstraProtocol v = do
        npcDijkstraGenesisFile     <- v .:  "DijkstraGenesisFile"
        npcDijkstraGenesisFileHash <- v .:? "DijkstraGenesisHash"
        pure NodeDijkstraProtocolConfiguration {
               npcDijkstraGenesisFile
             , npcDijkstraGenesisFileHash
             }

      parseHardForkProtocol v = do

        npcExperimentalHardForksEnabled <- do
          mValue <- v .:? "ExperimentalHardForksEnabled"

          mOldValue <- v .:? "TestEnableDevelopmentHardForkEras"

          when (isJust mOldValue) $ do
            when (mOldValue /= mValue) $
              fail "TestEnableDevelopmentHardForkEras has been renamed to ExperimentalHardForksEnabled in the configuration file"

          pure (fromMaybe False mValue)

        npcTestShelleyHardForkAtEpoch   <- v .:? "TestShelleyHardForkAtEpoch"
        npcTestShelleyHardForkAtVersion <- v .:? "TestShelleyHardForkAtVersion"

        npcTestAllegraHardForkAtEpoch   <- v .:? "TestAllegraHardForkAtEpoch"
        npcTestAllegraHardForkAtVersion <- v .:? "TestAllegraHardForkAtVersion"

        npcTestMaryHardForkAtEpoch   <- v .:? "TestMaryHardForkAtEpoch"
        npcTestMaryHardForkAtVersion <- v .:? "TestMaryHardForkAtVersion"

        npcTestAlonzoHardForkAtEpoch   <- v .:? "TestAlonzoHardForkAtEpoch"
        npcTestAlonzoHardForkAtVersion <- v .:? "TestAlonzoHardForkAtVersion"

        npcTestBabbageHardForkAtEpoch   <- v .:? "TestBabbageHardForkAtEpoch"
        npcTestBabbageHardForkAtVersion <- v .:? "TestBabbageHardForkAtVersion"

        npcTestConwayHardForkAtEpoch   <- v .:? "TestConwayHardForkAtEpoch"
        npcTestConwayHardForkAtVersion <- v .:? "TestConwayHardForkAtVersion"

        (npcTestDijkstraHardForkAtEpoch, npcTestDijkstraHardForkAtVersion) <- if npcExperimentalHardForksEnabled
           then (,) <$>  v .:? "TestDijkstraHardForkAtEpoch" <*> v .:? "TestDijkstraHardForkAtVersion"
           else pure (Nothing, Nothing)

        pure NodeHardForkProtocolConfiguration
          { npcExperimentalHardForksEnabled

          , npcTestShelleyHardForkAtEpoch
          , npcTestShelleyHardForkAtVersion

          , npcTestAllegraHardForkAtEpoch
          , npcTestAllegraHardForkAtVersion

          , npcTestMaryHardForkAtEpoch
          , npcTestMaryHardForkAtVersion

          , npcTestAlonzoHardForkAtEpoch
          , npcTestAlonzoHardForkAtVersion

          , npcTestBabbageHardForkAtEpoch
          , npcTestBabbageHardForkAtVersion

          , npcTestConwayHardForkAtEpoch
          , npcTestConwayHardForkAtVersion

          , npcTestDijkstraHardForkAtEpoch
          , npcTestDijkstraHardForkAtVersion
          }

      parseCheckpoints v = do
        npcCheckpointsFile     <- v .:? "CheckpointsFile"
        npcCheckpointsFileHash <- v .:? "CheckpointsFileHash"
        pure NodeCheckpointsConfiguration
          { npcCheckpointsFile
          , npcCheckpointsFileHash
          }

      parsePartialRpcConfig v = do
        enableRpc <- Last <$> v .:? "EnableRpc"
        mSocketPath <- v .:? "RpcSocketPath"
        mListenAddress <- fmap unNodeHostIPAddress <$> v .:? "RpcListenAddress"
        mListenPort :: Maybe Word16 <- v .:? "RpcListenPort"
        mTlsFiles <- parseRpcTlsFiles v
        rpcEndpoint <- case (mSocketPath, mListenAddress, mListenPort, mTlsFiles) of
          (Just _, Just _, _, _) -> fail "RpcSocketPath and RpcListenAddress are mutually exclusive"
          (Just _, _, Just _, _) -> fail "RpcSocketPath and RpcListenPort are mutually exclusive"
          (Just _, _, _, Just _) -> fail "RpcSocketPath and TLS configuration are mutually exclusive"
          (Just socketPath, Nothing, Nothing, Nothing) -> pure . Just $ RpcEndpointUnixSocket socketPath
          (Nothing, Just _, Nothing, _) -> fail "RpcListenAddress requires RpcListenPort to be set"
          (Nothing, _, Nothing, Just _) -> fail "TLS configuration requires RpcListenPort to be set"
          (Nothing, _, Just listenPort, Just tlsFiles) ->
            pure . Just $
              RpcEndpointHttps (fromMaybe defaultRpcListenAddress mListenAddress) (fromIntegral listenPort) tlsFiles
          (Nothing, _, Just listenPort, Nothing) ->
            pure . Just $
              RpcEndpointHttp (fromMaybe defaultRpcListenAddress mListenAddress) (fromIntegral listenPort)
          (Nothing, Nothing, Nothing, Nothing) -> pure Nothing
        pure (mempty :: PartialRpcConfig){isEnabled = enableRpc, rpcEndpoint = Last rpcEndpoint}

      parseRpcTlsFiles v = do
        mCertificateFile <- v .:? "RpcTlsCertificateFile"
        mPrivateKeyFile <- v .:? "RpcTlsPrivateKeyFile"
        mChainCertificateFiles <- v .:? "RpcTlsChainCertificateFiles"
        case (mCertificateFile, mPrivateKeyFile) of
          (Just certificateFile, Just privateKeyFile) ->
            pure . Just $
              RpcTlsFiles
                { certificateFile
                , privateKeyFile
                , chainCertificateFiles = fromMaybe [] mChainCertificateFiles
                }
          (Nothing, Nothing)
            | Just _ <- mChainCertificateFiles ->
                fail "RpcTlsChainCertificateFiles requires RpcTlsCertificateFile and RpcTlsPrivateKeyFile to be set"
            | otherwise -> pure Nothing
          _ -> fail "RpcTlsCertificateFile and RpcTlsPrivateKeyFile must be set together"

-- | Default configuration is mainnet
defaultPartialNodeConfiguration :: PartialNodeConfiguration
defaultPartialNodeConfiguration =
  PartialNodeConfiguration
    { pncConfigFile = Last . Just $ ConfigYamlFilePath "configuration/cardano/mainnet-config.json"
    , pncDatabaseFile = Last . Just $ OnePathForAllDbs "mainnet/db/"
    , pncSocketConfig = Last . Just $ SocketConfig mempty mempty mempty mempty
    , pncDiffusionMode = Last $ Just InitiatorAndResponderDiffusionMode
    , pncExperimentalProtocolsEnabled = Last $ Just False
    , pncPerasEnabled = Last $ Just False
    , pncTopologyFile = Last . Just $ TopologyFile "configuration/cardano/mainnet-topology.json"
    , pncProtocolFiles = Last . Just $ ProtocolFilepaths Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    , pncValidateDB = Last $ Just False
    , pncShutdownConfig = Last . Just $ ShutdownConfig Nothing Nothing
    , pncStartAsNonProducingNode = Last $ Just False
    , pncProtocolConfig = mempty
    , -- Leaving these unset means "do not override the block-fetch defaults",
      -- which are 1 and 1 (see 'Cardano.defaultBlockFetchConfiguration'). State
      -- that value instead of implying it, so that the configuration the node
      -- runs on says what the concurrency is. cardano-config's own default layer
      -- pins the same 1, so the two must be changed together, and either one
      -- changing on its own shows up as a divergence at startup.
      pncMaxConcurrencyBulkSync = Last (Just (MaxConcurrencyBulkSync 1))
    , pncMaxConcurrencyDeadline = Last (Just (MaxConcurrencyDeadline 1))
    , pncTraceForwardSocket = mempty
    , pncMaybeMempoolCapacityOverride = mempty
    , pncLedgerDbConfig =
        Last $ Just $
          LedgerDbConfiguration
            defaultSnapshotPolicyArgs
            DefaultQueryBatchSize
            V2InMemory
            noDeprecatedOptions
    , pncProtocolIdleTimeout      = Last (Just Ouroboros.defaultProtocolIdleTimeout)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultProtocolIdleTimeout
    , pncTimeWaitTimeout          = Last (Just Ouroboros.defaultTimeWaitTimeout)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultTimeWaitTimeout
    , pncEgressPollInterval       = Last (Just Ouroboros.defaultEgressPollInterval)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultEgressPollInterval
    , pncEgressBudgetMbps         = Last (Just 250)
    , pncAcceptedConnectionsLimit = Last (Just Ouroboros.defaultAcceptedConnectionsLimit)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultAcceptedConnectionsLimit
    , pncChainSyncIdleTimeout     =
        Last (Just (case Cardano.defaultChainSyncIdleTimeout of
                      Cardano.ChainSyncIdleTimeout t -> t
                      -- 'customizeChainSyncTimeout' in "Cardano.Node.Run" reads
                      -- 0 back as "no idle timeout".
                      Cardano.ChainSyncNoIdleTimeout -> 0))
      -- https://ouroboros-network.cardano.intersectmbo.org/cardano-diffusion/Cardano-Network-Diffusion-Configuration.html#v:defaultChainSyncIdleTimeout
    , pncMempoolTimeoutSoft       = mempty
    , pncMempoolTimeoutHard       = mempty
    , pncMempoolTimeoutCapacity   = mempty
      -- As cardano-config's PreparedForging defaults to.
    , pncPreparedForging          = Last (Just True)
    , pncLeiosAdaptiveEndorsements = mempty
    , pncLeiosAnnouncementAgeLimits = mempty

    -- these targets are set properly in makeNodeConfiguration below
    , pncDeadlineTargetOfRootPeers                 = mempty
    , pncDeadlineTargetOfKnownPeers                = mempty
    , pncDeadlineTargetOfEstablishedPeers          = mempty
    , pncDeadlineTargetOfActivePeers               = mempty
    , pncDeadlineTargetOfKnownBigLedgerPeers       = mempty
    , pncDeadlineTargetOfEstablishedBigLedgerPeers = mempty
    , pncDeadlineTargetOfActiveBigLedgerPeers      = mempty
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultDeadlineTargets

    , pncSyncTargetOfRootPeers                     = Last (Just $ targetNumberOfRootPeers                 Cardano.defaultSyncTargets)
    , pncSyncTargetOfKnownPeers                    = Last (Just $ targetNumberOfKnownPeers                Cardano.defaultSyncTargets)
    , pncSyncTargetOfEstablishedPeers              = Last (Just $ targetNumberOfEstablishedPeers          Cardano.defaultSyncTargets)
    , pncSyncTargetOfActivePeers                   = Last (Just $ targetNumberOfActivePeers               Cardano.defaultSyncTargets)
    , pncSyncTargetOfKnownBigLedgerPeers           = Last (Just $ targetNumberOfKnownBigLedgerPeers       Cardano.defaultSyncTargets)
    , pncSyncTargetOfEstablishedBigLedgerPeers     = Last (Just $ targetNumberOfEstablishedBigLedgerPeers Cardano.defaultSyncTargets)
    , pncSyncTargetOfActiveBigLedgerPeers          = Last (Just $ targetNumberOfActiveBigLedgerPeers      Cardano.defaultSyncTargets)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/cardano-diffusion/Cardano-Network-Diffusion-Configuration.html#v:defaultSyncTargets

    , pncMinBigLedgerPeersForTrustedState = Last (Just Cardano.defaultNumberOfBigLedgerPeers)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/cardano-diffusion/Cardano-Network-Diffusion-Configuration.html#v:defaultNumberOfBigLedgerPeers
    , pncConsensusMode = Last (Just defaultConsensusMode)
      -- https://ouroboros-network.cardano.intersectmbo.org/ouroboros-network/Ouroboros-Network-Diffusion-Configuration.html#v:defaultConsensusMode
    , pncPeerSharing   = mempty
      -- the default is defined in `makeNodeConfiguration`
    , pncGenesisConfigFlags = Last (Just defaultGenesisConfigFlags)
      -- https://ouroboros-consensus.cardano.intersectmbo.org/haddocks/ouroboros-consensus-diffusion/Ouroboros-Consensus-Node-Genesis.html#v:defaultGenesisConfigFlags
    , pncResponderCoreAffinityPolicy = Last $ Just NoResponderCoreAffinity
    , pncRpcConfig = mempty

    , pncTxSubmissionLogicVersion = Last $ Just TxSubmissionLogicV1
    , pncTxSubmissionInitDelay = Last $ Just defaultTxSubmissionInitDelay
    , pncTxSubmissionMaxUnacknowledgedTxIds =
        Last $ Just $ Cardano.maxNumUnacknowledgedTxIds Cardano.defaultNodeTxSubmissionConfig
    , pncTxSubmissionMaxTxIdsToRequest =
        Last $ Just $ Cardano.maxNumTxIdsToRequest Cardano.defaultNodeTxSubmissionConfig
    }

lastOption :: Parser a -> Parser (Last a)
lastOption = fmap Last . optional

lastToEither :: String -> Last a -> Either String a
lastToEither msg = maybe (Left msg) Right . getLast

makeNodeConfiguration :: PartialNodeConfiguration -> Either String NodeConfiguration
makeNodeConfiguration pnc = do
  configFile <- lastToEither "Missing YAML config file" $ pncConfigFile pnc
  topologyFile <- lastToEither "Missing TopologyFile" $ pncTopologyFile pnc
  databaseFile <- lastToEither "Missing DatabaseFile" $ pncDatabaseFile pnc
  validateDB <- lastToEither "Missing ValidateDB" $ pncValidateDB pnc
  startAsNonProducingNode <- lastToEither "Missing StartAsNonProducingNode" $ pncStartAsNonProducingNode pnc
  protocolConfig <- lastToEither "Missing ProtocolConfig" $ pncProtocolConfig pnc
  protocolFiles <- lastToEither "Missing ProtocolFiles" $ pncProtocolFiles pnc
  diffusionMode <- lastToEither "Missing DiffusionMode" $ pncDiffusionMode pnc
  shutdownConfig <- lastToEither "Missing ShutdownConfig" $ pncShutdownConfig pnc
  socketConfig <- lastToEither "Missing SocketConfig" $ pncSocketConfig pnc

  let PeerSelectionTargets {
        targetNumberOfRootPeers, targetNumberOfKnownPeers,
        targetNumberOfEstablishedPeers, targetNumberOfActivePeers,
        targetNumberOfKnownBigLedgerPeers, targetNumberOfEstablishedBigLedgerPeers,
        targetNumberOfActiveBigLedgerPeers
        } = Ouroboros.defaultDeadlineTargets $ if hasProtocolFile protocolFiles
              then BlockProducer else Relay
      (<>!) defaults override = fromJust . getLast $ pure defaults <> override

      ncDeadlineTargetOfRootPeers =
        targetNumberOfRootPeers <>! pncDeadlineTargetOfRootPeers pnc
      ncDeadlineTargetOfKnownPeers =
        targetNumberOfKnownPeers <>! pncDeadlineTargetOfKnownPeers pnc
      ncDeadlineTargetOfEstablishedPeers =
        targetNumberOfEstablishedPeers <>! pncDeadlineTargetOfEstablishedPeers pnc
      ncDeadlineTargetOfActivePeers =
        targetNumberOfActivePeers <>! pncDeadlineTargetOfActivePeers pnc
      ncDeadlineTargetOfKnownBigLedgerPeers =
        targetNumberOfKnownBigLedgerPeers <>! pncDeadlineTargetOfKnownBigLedgerPeers pnc
      ncDeadlineTargetOfEstablishedBigLedgerPeers =
        targetNumberOfEstablishedBigLedgerPeers <>! pncDeadlineTargetOfEstablishedBigLedgerPeers pnc
      ncDeadlineTargetOfActiveBigLedgerPeers =
        targetNumberOfActiveBigLedgerPeers <>! pncDeadlineTargetOfActiveBigLedgerPeers pnc

  ncSyncTargetOfRootPeers <-
    lastToEither "Missing SyncTargetNumberOfRootPeers"
    $ pncSyncTargetOfRootPeers pnc
  ncSyncTargetOfKnownPeers <-
    lastToEither "Missing SyncTargetNumberOfKnownPeers"
    $ pncSyncTargetOfKnownPeers pnc
  ncSyncTargetOfEstablishedPeers <-
    lastToEither "Missing SyncTargetNumberOfEstablishedPeers"
    $ pncSyncTargetOfEstablishedPeers pnc
  ncSyncTargetOfActivePeers <-
    lastToEither "Missing SyncTargetNumberOfActivePeers"
    $ pncSyncTargetOfActivePeers pnc
  ncSyncTargetOfKnownBigLedgerPeers <-
    lastToEither "Missing SyncTargetNumberOfKnownBigLedgerPeers"
    $ pncSyncTargetOfKnownBigLedgerPeers pnc
  ncSyncTargetOfEstablishedBigLedgerPeers <-
    lastToEither "Missing SyncTargetNumberOfEstablishedBigLedgerPeers"
    $ pncSyncTargetOfEstablishedBigLedgerPeers pnc
  ncSyncTargetOfActiveBigLedgerPeers <-
    lastToEither "Missing SyncTargetNumberOfActiveBigLedgerPeers"
    $ pncSyncTargetOfActiveBigLedgerPeers pnc
  ncMinBigLedgerPeersForTrustedState <-
    lastToEither "Missing MinBigLedgerPeersForTrustedState"
    $ pncMinBigLedgerPeersForTrustedState pnc
  ncConsensusMode <-
    lastToEither "Missing ConsensusMode"
    $ pncConsensusMode pnc
  ncLedgerDbConfig <-
    lastToEither "Missing LedgerDb config"
    $ pncLedgerDbConfig pnc
  ncProtocolIdleTimeout <-
    lastToEither "Missing ProtocolIdleTimeout"
    $ pncProtocolIdleTimeout pnc
  ncTimeWaitTimeout <-
    lastToEither "Missing TimeWaitTimeout"
    $ pncTimeWaitTimeout pnc
  ncEgressPollInterval <-
    lastToEither "Missing EgressPollInterval"
    $ pncEgressPollInterval pnc
  ncEgressBudgetMbps <-
    lastToEither "Missing EgressBudgetMbps"
    $ pncEgressBudgetMbps pnc
  ncAcceptedConnectionsLimit <-
    lastToEither "Missing AcceptedConnectionsLimit" $
      pncAcceptedConnectionsLimit pnc
  ncChainSyncIdleTimeout <-
    Right
    $ maybe NoTimeoutOverride TimeoutOverride
    $ getLast
    $ pncChainSyncIdleTimeout pnc

  let mempoolTimeouts = ( getLast (pncMempoolTimeoutSoft pnc)
                        , getLast (pncMempoolTimeoutHard pnc)
                        , getLast (pncMempoolTimeoutCapacity pnc)
                        )
  (ncMempoolTimeoutSoft, ncMempoolTimeoutHard, ncMempoolTimeoutCapacity) <-
    case mempoolTimeouts of
      (Just s, Just h, Just c) -> pure (s, h, c)
      (Nothing, Nothing, Nothing) -> pure (1, 1.5, 5)
      _ -> Left "Mempool timeouts must be either all set or all unset"

  ncPreparedForging <-
    lastToEither "Missing PreparedForging"
    $ pncPreparedForging pnc

  let ncPeerSharing =
        case pncPeerSharing pnc of
          Last Nothing ->
            if hasProtocolFile protocolFiles
            then PeerSharingDisabled
            else PeerSharingEnabled
          Last (Just peerSharing) -> peerSharing

  mGenesisConfigFlags <- case ncConsensusMode of
    PraosMode -> pure Nothing
    GenesisMode ->
        fmap Just
      $ lastToEither "Missing GenesisConfigFlags"
      $ pncGenesisConfigFlags pnc
  let ncGenesisConfig = mkGenesisConfig mGenesisConfigFlags

  ncResponderCoreAffinityPolicy <- lastToEither "Missing ResponderCoreAffinityPolicy" $ pncResponderCoreAffinityPolicy pnc

  ncTxSubmissionLogicVersion <- lastToEither "Missing TxSubmissionLogicVersion" $ pncTxSubmissionLogicVersion pnc
  ncTxSubmissionInitDelay <- lastToEither "Missing TxSubmissionInitDelay" $ pncTxSubmissionInitDelay pnc
  txSubmissionMaxUnacknowledgedTxIds <-
    lastToEither "Missing TxSubmissionMaxUnacknowledgedTxIds" $ pncTxSubmissionMaxUnacknowledgedTxIds pnc
  txSubmissionMaxTxIdsToRequest <-
    lastToEither "Missing TxSubmissionMaxTxIdsToRequest" $ pncTxSubmissionMaxTxIdsToRequest pnc
  let ncTxSubmissionConfig =
        Cardano.NodeTxSubmissionConfig {
          Cardano.maxNumUnacknowledgedTxIds = txSubmissionMaxUnacknowledgedTxIds,
          Cardano.maxNumTxIdsToRequest      = txSubmissionMaxTxIdsToRequest
        }

  let deadlineTargets =
        PeerSelectionTargets {
          targetNumberOfRootPeers = ncDeadlineTargetOfRootPeers,
          targetNumberOfKnownPeers = ncDeadlineTargetOfKnownPeers,
          targetNumberOfEstablishedPeers = ncDeadlineTargetOfEstablishedPeers,
          targetNumberOfActivePeers = ncDeadlineTargetOfActivePeers,
          targetNumberOfKnownBigLedgerPeers = ncDeadlineTargetOfKnownBigLedgerPeers,
          targetNumberOfEstablishedBigLedgerPeers = ncDeadlineTargetOfEstablishedBigLedgerPeers,
          targetNumberOfActiveBigLedgerPeers = ncDeadlineTargetOfActiveBigLedgerPeers }
      syncTargets = PeerSelectionTargets {
        targetNumberOfRootPeers  = ncSyncTargetOfRootPeers,
        targetNumberOfKnownPeers = ncSyncTargetOfKnownPeers,
        targetNumberOfEstablishedPeers = ncSyncTargetOfEstablishedPeers,
        targetNumberOfActivePeers = ncSyncTargetOfActivePeers,
        targetNumberOfKnownBigLedgerPeers = ncSyncTargetOfKnownBigLedgerPeers,
        targetNumberOfEstablishedBigLedgerPeers = ncSyncTargetOfEstablishedBigLedgerPeers,
        targetNumberOfActiveBigLedgerPeers = ncSyncTargetOfActiveBigLedgerPeers  }

  unless (PeerSelection.sanePeerSelectionTargets deadlineTargets
          && PeerSelection.sanePeerSelectionTargets syncTargets) $
    Left $ "Invalid peer selection targets. Ensure that targets satisfy the "
           <> "inequalities of known >= established >= active >= 0"
           <> "for both deadline and sync target groups. The deadline group target names start with "
           <> "TargetNumber... while the sync group starts with SyncTarget... "

  -- TODO: This is not mandatory
  experimentalProtocols <-
    lastToEither "Missing ExperimentalProtocolsEnabled" $
      pncExperimentalProtocolsEnabled pnc

  perasEnabled <-
    lastToEither "Missing PerasEnabled" $
      pncPerasEnabled pnc

  ncRpcConfig <- makeRpcConfig $ (pncRpcConfig pnc){nodeSocketPath=ncSocketPath socketConfig}

  return $ NodeConfiguration
             { ncConfigFile = configFile
             , ncTopologyFile = topologyFile
             , ncDatabaseFile = databaseFile
             , ncProtocolFiles = protocolFiles
             , ncValidateDB = validateDB
             , ncShutdownConfig = shutdownConfig
             , ncStartAsNonProducingNode = startAsNonProducingNode
             , ncProtocolConfig = protocolConfig
             , ncSocketConfig = socketConfig
             , ncDiffusionMode = diffusionMode
             , ncExperimentalProtocolsEnabled = experimentalProtocols
             , ncPerasEnabled = perasEnabled
             , ncMaxConcurrencyBulkSync = getLast $ pncMaxConcurrencyBulkSync pnc
             , ncMaxConcurrencyDeadline = getLast $ pncMaxConcurrencyDeadline pnc
             , ncTraceForwardSocket = getLast $ pncTraceForwardSocket pnc
             , ncMaybeMempoolCapacityOverride = getLast $ pncMaybeMempoolCapacityOverride pnc
             , ncLedgerDbConfig
             , ncProtocolIdleTimeout
             , ncTimeWaitTimeout
             , ncChainSyncIdleTimeout
             , ncMempoolTimeoutSoft
             , ncMempoolTimeoutHard
             , ncMempoolTimeoutCapacity
             , ncPreparedForging
             , ncLeiosAdaptiveEndorsements = join $ getLast $ pncLeiosAdaptiveEndorsements pnc
             , ncLeiosAnnouncementAgeLimits = getLast $ pncLeiosAnnouncementAgeLimits pnc
             , ncEgressPollInterval
             , ncEgressBudgetMbps
             , ncAcceptedConnectionsLimit
             , ncDeadlineTargetOfRootPeers
             , ncDeadlineTargetOfKnownPeers
             , ncDeadlineTargetOfEstablishedPeers
             , ncDeadlineTargetOfActivePeers
             , ncDeadlineTargetOfKnownBigLedgerPeers
             , ncDeadlineTargetOfEstablishedBigLedgerPeers
             , ncDeadlineTargetOfActiveBigLedgerPeers
             , ncSyncTargetOfRootPeers
             , ncSyncTargetOfKnownPeers
             , ncSyncTargetOfEstablishedPeers
             , ncSyncTargetOfActivePeers
             , ncSyncTargetOfKnownBigLedgerPeers
             , ncSyncTargetOfEstablishedBigLedgerPeers
             , ncSyncTargetOfActiveBigLedgerPeers
             , ncMinBigLedgerPeersForTrustedState
             , ncPeerSharing
             , ncConsensusMode
             , ncGenesisConfig
             , ncResponderCoreAffinityPolicy
             , ncRpcConfig
             , ncTxSubmissionLogicVersion
             , ncTxSubmissionInitDelay
             , ncTxSubmissionConfig
             }

-- | The tx-submission logic the node runs, in the shape consensus takes it
-- (@rnTxSubmissionLogic@). The window and request size ('ncTxSubmissionConfig')
-- belong to the V2 logic only, so under V1 they are dropped.
ncTxSubmissionLogic :: NodeConfiguration -> Cfg.TxSubmissionLogic
ncTxSubmissionLogic nc =
  case ncTxSubmissionLogicVersion nc of
    TxSubmissionLogicV1 -> Cfg.TxSubmissionLogicV1
    TxSubmissionLogicV2 -> Cfg.TxSubmissionLogicV2 (ncTxSubmissionConfig nc)

ncProtocol :: NodeConfiguration -> Protocol
ncProtocol nc =
  case ncProtocolConfig nc of
    -- NodeProtocolConfigurationByron{}   -> ByronProtocol -- jky delete me
    -- NodeProtocolConfigurationShelley{} -> ShelleyProtocol -- jky delete me
    NodeProtocolConfigurationCardano{} -> CardanoProtocol

pncProtocol :: PartialNodeConfiguration -> Either Text Protocol
pncProtocol pnc =
  case pncProtocolConfig pnc of
    Last Nothing -> Left "Node protocol configuration not found"
    Last (Just NodeProtocolConfigurationCardano{}) -> Right CardanoProtocol

parseNodeConfigurationFP :: Maybe ConfigYamlFilePath -> IO PartialNodeConfiguration
parseNodeConfigurationFP Nothing = parseNodeConfigurationFP . getLast $ pncConfigFile defaultPartialNodeConfiguration
parseNodeConfigurationFP (Just (ConfigYamlFilePath fp)) = do
    nc <- decodeFileThrow fp
    -- Make all the files be relative to the location of the config file.
    pure $ adjustFilePaths (takeDirectory fp </>) nc

-- | As cardano-config's @LeiosAdaptiveEndorsements@: stating the object turns
-- the scaling on unless @Enabled@ is false, and a factor left out keeps the
-- consensus default.
parseLeiosAdaptiveEndorsements :: Value -> Aeson.Parser (Maybe LeiosAdaptiveEbConfig)
parseLeiosAdaptiveEndorsements = withObject "LeiosAdaptiveEndorsements" $ \o -> do
  enabled <- o .:? "Enabled" .!= True
  config <-
    MkLeiosAdaptiveEbConfig
      <$> o .:? "Decrease" .!= aebDecrease defaultLeiosAdaptiveEbConfig
      <*> o .:? "Increase" .!= aebIncrease defaultLeiosAdaptiveEbConfig
      <*> o .:? "MinScale" .!= aebMinScale defaultLeiosAdaptiveEbConfig
  pure $ if enabled then Just config else Nothing

-- | As cardano-config's @LeiosAnnouncementAgeLimits@, in seconds.
parseLeiosAnnouncementAgeLimits :: Value -> Aeson.Parser LeiosAnnouncementAgeLimits
parseLeiosAnnouncementAgeLimits = withObject "LeiosAnnouncementAgeLimits" $ \o -> do
  send <- o .: "Send"
  receive <- o .: "Receive"
  either (fail . show) pure $ mkLeiosAnnouncementAgeLimits send receive
