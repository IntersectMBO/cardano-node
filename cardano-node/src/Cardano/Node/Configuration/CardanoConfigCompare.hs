-- | Diff the node's POM-resolved 'NodeConfiguration' against the one produced by
-- the @cardano-config@ adapter ('Cardano.Node.Configuration.CardanoConfigAdapter').
--
-- Both sides are the node's own 'NodeConfiguration', so every field is compared
-- in the node's own representation — a reported divergence reflects a genuine
-- difference in the resolved value, with no representation mismatch and no
-- deferred set. A field the adapter cannot yet populate from cardano-config keeps
-- the node default and therefore surfaces here as a divergence (see
-- 'Cardano.Node.Configuration.CardanoConfigAdapter.adapterGaps'), with one
-- exception: the Byron supported-protocol-version trio, which is excluded from
-- the comparison (see 'ignoreByronSupportedVersion'). Some fields that the two
-- sides spell differently but resolve to the same value are normalised before
-- comparing (see 'ignoreAbsentMempoolOverride' and 'ignoreDefaultLsmPath').
module Cardano.Node.Configuration.CardanoConfigCompare
  ( compareConfigurations
  , deprecatedFlagWarnings
  ) where

import           Cardano.Node.Configuration.LedgerDB (LedgerDbConfiguration (..),
                   LedgerDbSelectorFlag (..))
import           Cardano.Node.Configuration.POM (NodeConfiguration (..), ncTxSubmissionLogic)
import           Cardano.Node.Types (NodeByronProtocolConfiguration (..),
                   NodeProtocolConfiguration (..))
import           Ouroboros.Consensus.Mempool (MempoolCapacityBytesOverride (..))

-- | Diagnose node CLI flags that cardano-config's own CLI parser rejects, in
-- terms the operator can act on. All of these flags are deprecated: the three
-- legacy aliases have a new spelling cardano-config accepts, and the two mempool
-- flags have been removed by design (mempool capacity is a config-file setting
-- now). Given the node's argv flag list, returns one guidance line per offending
-- flag found. A pure function so the dual-parse warning path is unit-testable.
deprecatedFlagWarnings :: [String] -> [String]
deprecatedFlagWarnings = concatMap diagnose
  where
    -- Deprecated alias -> new (cardano-config-accepted) spelling.
    renamed =
      [ ("--delegation-certificate", "--byron-delegation-certificate")
      , ("--signing-key",            "--byron-signing-key")
      , ("--non-producing-node",     "--start-as-non-producing-node")
      ]
    -- Deprecated and removed by design; not something cardano-config should grow.
    removed = ["--mempool-capacity-override", "--no-mempool-capacity-override"]

    diagnose tok =
      -- Accept both @--flag value@ and @--flag=value@ spellings.
      let opt = takeWhile (/= '=') tok
      in case lookup opt renamed of
           Just new ->
             [ "warning: deprecated CLI flag '" <> opt <> "'; use '" <> new
                 <> "' (required for cardano-config parsing / the upcoming config parser)" ]
           Nothing
             | opt `elem` removed ->
                 [ "warning: '" <> opt <> "' is deprecated and no longer supported; remove it"
                     <> " and set 'MempoolCapacityBytesOverride' in the configuration file instead" ]
             | otherwise -> []

-- | Compare a POM-resolved configuration (first argument) against the
-- adapter-produced one (second argument), field by field. Returns one line per
-- diverging field; an empty list means they agree on everything compared.
compareConfigurations :: NodeConfiguration -> NodeConfiguration -> [String]
compareConfigurations pom adapted =
    concat
      [ -- Protocol config, compared per era/component for readable diffs.
        compareProtocol (ncProtocolConfig pom) (ncProtocolConfig adapted)
      , cmp "ValidateDB" ncValidateDB
      , cmp "TopologyFile" ncTopologyFile
      , cmp "DatabaseFile" ncDatabaseFile
      , cmp "StartAsNonProducingNode" ncStartAsNonProducingNode
      , cmp "ProtocolFiles" ncProtocolFiles
      , cmp "ShutdownConfig" ncShutdownConfig
      , cmp "SocketConfig" ncSocketConfig
      , cmp "DiffusionMode" ncDiffusionMode
      , cmp "ExperimentalProtocolsEnabled" ncExperimentalProtocolsEnabled
      , cmp "PerasEnabled" ncPerasEnabled
      , cmp "MaxConcurrencyBulkSync" ncMaxConcurrencyBulkSync
      , cmp "MaxConcurrencyDeadline" ncMaxConcurrencyDeadline
      , cmp "TraceForwardSocket" ncTraceForwardSocket
      , cmpValues "MaybeMempoolCapacityOverride"
          (ignoreAbsentMempoolOverride (ncMaybeMempoolCapacityOverride pom))
          (ignoreAbsentMempoolOverride (ncMaybeMempoolCapacityOverride adapted))
      , cmpValues "LedgerDbConfig"
          (ignoreDefaultLsmPath (ncLedgerDbConfig pom))
          (ignoreDefaultLsmPath (ncLedgerDbConfig adapted))
      , cmp "ProtocolIdleTimeout" ncProtocolIdleTimeout
      , cmp "TimeWaitTimeout" ncTimeWaitTimeout
      , cmp "EgressPollInterval" ncEgressPollInterval
      , cmp "EgressBudgetMbps" ncEgressBudgetMbps
      , cmp "ChainSyncIdleTimeout" ncChainSyncIdleTimeout
      , cmp "MempoolTimeoutSoft" ncMempoolTimeoutSoft
      , cmp "MempoolTimeoutHard" ncMempoolTimeoutHard
      , cmp "MempoolTimeoutCapacity" ncMempoolTimeoutCapacity
      , cmp "PreparedForging" ncPreparedForging
      , cmp "LeiosAdaptiveEndorsements" ncLeiosAdaptiveEndorsements
      , cmp "LeiosAnnouncementAgeLimits" ncLeiosAnnouncementAgeLimits
      , cmp "AcceptedConnectionsLimit" ncAcceptedConnectionsLimit
      , cmp "DeadlineTargetOfRootPeers" ncDeadlineTargetOfRootPeers
      , cmp "DeadlineTargetOfKnownPeers" ncDeadlineTargetOfKnownPeers
      , cmp "DeadlineTargetOfEstablishedPeers" ncDeadlineTargetOfEstablishedPeers
      , cmp "DeadlineTargetOfActivePeers" ncDeadlineTargetOfActivePeers
      , cmp "DeadlineTargetOfKnownBigLedgerPeers" ncDeadlineTargetOfKnownBigLedgerPeers
      , cmp "DeadlineTargetOfEstablishedBigLedgerPeers" ncDeadlineTargetOfEstablishedBigLedgerPeers
      , cmp "DeadlineTargetOfActiveBigLedgerPeers" ncDeadlineTargetOfActiveBigLedgerPeers
      , cmp "SyncTargetOfRootPeers" ncSyncTargetOfRootPeers
      , cmp "SyncTargetOfKnownPeers" ncSyncTargetOfKnownPeers
      , cmp "SyncTargetOfEstablishedPeers" ncSyncTargetOfEstablishedPeers
      , cmp "SyncTargetOfActivePeers" ncSyncTargetOfActivePeers
      , cmp "SyncTargetOfKnownBigLedgerPeers" ncSyncTargetOfKnownBigLedgerPeers
      , cmp "SyncTargetOfEstablishedBigLedgerPeers" ncSyncTargetOfEstablishedBigLedgerPeers
      , cmp "SyncTargetOfActiveBigLedgerPeers" ncSyncTargetOfActiveBigLedgerPeers
      , cmp "ConsensusMode" ncConsensusMode
      , cmp "MinBigLedgerPeersForTrustedState" ncMinBigLedgerPeersForTrustedState
      , cmp "PeerSharing" ncPeerSharing
      , cmp "GenesisConfig" ncGenesisConfig
      , cmp "ResponderCoreAffinityPolicy" ncResponderCoreAffinityPolicy
      , cmp "RpcConfig" ncRpcConfig
      , -- The logic as consensus takes it, not its two parts: under V1 the
        -- node's own parser keeps a window and request size the configuration
        -- states, which cardano-config drops, and neither reaches the node.
        cmp "TxSubmissionLogic" ncTxSubmissionLogic
      , cmp "TxSubmissionInitDelay" ncTxSubmissionInitDelay
      ]
  where
    cmp :: (Eq a, Show a) => String -> (NodeConfiguration -> a) -> [String]
    cmp label accessor = cmpValues label (accessor pom) (accessor adapted)

-- | Report a divergence between two values of the same type.
cmpValues :: (Eq a, Show a) => String -> a -> a -> [String]
cmpValues label a b
  | a == b = []
  | otherwise = [label <> ": node=" <> show a <> " vs cardano-config=" <> show b]

-- | Compare the Cardano protocol configuration per component (each era's genesis
-- settings, the hard-fork triggers and the checkpoints) for readable diffs.
compareProtocol :: NodeProtocolConfiguration -> NodeProtocolConfiguration -> [String]
compareProtocol
  (NodeProtocolConfigurationCardano b1 s1 a1 c1 d1 h1 k1)
  (NodeProtocolConfigurationCardano b2 s2 a2 c2 d2 h2 k2) =
    concat
      [ cmpValues "Byron protocol config"
          (ignoreByronSupportedVersion b1) (ignoreByronSupportedVersion b2)
      , cmpValues "Shelley protocol config" s1 s2
      , cmpValues "Alonzo protocol config" a1 a2
      , cmpValues "Conway protocol config" c1 c2
      , cmpValues "Dijkstra protocol config" d1 d2
      , cmpValues "HardFork protocol config" h1 h2
      , cmpValues "Checkpoints protocol config" k1 k2
      ]

-- | Blank the Byron supported-protocol-version trio, so that it takes no part in
-- the Byron comparison.
--
-- cardano-config does not model the @LastKnownBlockVersion-*@ keys at all (its
-- @migrate@ drops them), so the adapter supplies a fixed value and the two sides
-- differ for every configuration that sets a different one. The value is the
-- version the node endorses in the Byron era's update mechanism, which no
-- Cardano chain past the Byron era still runs, so the difference tells the
-- operator nothing to act on and is not worth reporting.
ignoreByronSupportedVersion ::
  NodeByronProtocolConfiguration -> NodeByronProtocolConfiguration
ignoreByronSupportedVersion byronConfig =
  byronConfig
    { npcByronSupportedProtocolVersionMajor = 0
    , npcByronSupportedProtocolVersionMinor = 0
    , npcByronSupportedProtocolVersionAlt = 0
    }

-- | Fold the two spellings of "no mempool capacity override" together.
--
-- POM keeps 'Just NoMempoolCapacityBytesOverride' for a configuration that
-- writes @MempoolCapacityBytesOverride: NoOverride@, and 'Nothing' for one that
-- writes no such key. cardano-config models no override as absence and has no
-- way to spell the explicit form, so a configuration that writes it diverges
-- here on spelling alone. Both leave the mempool at the kernel default, which is
-- 'NoMempoolCapacityBytesOverride' already: the override is applied only when it
-- is 'Just' (see @llrnCustomiseNodeKernelArgs@ in "Ouroboros.Consensus.Node").
ignoreAbsentMempoolOverride ::
  Maybe MempoolCapacityBytesOverride -> Maybe MempoolCapacityBytesOverride
ignoreAbsentMempoolOverride (Just NoMempoolCapacityBytesOverride) = Nothing
ignoreAbsentMempoolOverride other = other

-- | Fold the two spellings of "the default LSM database path" together.
--
-- POM keeps 'Nothing' for a @V2LSM@ backend whose configuration writes no
-- @LSMDatabasePath@, whereas cardano-config resolves the absent path to its
-- default @"lsm"@. Both open the database at the same place: the node applies
-- that same default when it builds the backend arguments (see
-- 'Cardano.Node.Configuration.LedgerDB.selectorToArgs').
ignoreDefaultLsmPath :: LedgerDbConfiguration -> LedgerDbConfiguration
ignoreDefaultLsmPath
  (LedgerDbConfiguration snapshots batchSize (V2LSM Nothing exportPath) deprecated) =
    LedgerDbConfiguration snapshots batchSize (V2LSM (Just "lsm") exportPath) deprecated
ignoreDefaultLsmPath other = other
