{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}

{-# OPTIONS_GHC -Wno-partial-fields -Wno-orphans #-}

{- HLINT ignore "Redundant <$>" -}
{- HLINT ignore "Move filter" -}

module Cardano.Unlog.LogObject
  ( HostLogs (..)
  , TraceFreqs
  , hlRawLogObjects
  , hlTraceFreqs
  , RunLogs (..)
  , rlLogs
  , LogObject (..)
  , loPretty
  , logObjectStreamInterpreterKeys
  , legacyInterpretedNamespaces
  , LOBody (..)
  , CertOutcomeKind (..)
  , PreparedTxCounts (..)
  , PreparedPartial (..)
  , TxMeasure (..)
  , LOAnyType (..)
  , fromTextRef
  , textRefEquals
  )
where

import           Cardano.Analysis.API.Ground
import           Cardano.Logging.Resources.Types
import           Cardano.Prelude hiding (Text, show, toText)
import           Cardano.Util

import           Prelude (fail, show)

import qualified Data.Aeson as AE
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.Aeson.Types (Parser, parseMaybe)
import           Data.Data (Data)
import           Data.Hashable (hash)
import qualified Data.Map.Lazy as ML (Map)
import qualified Data.Map.Strict as Map
import           Data.Profile
import           Data.String (IsString (..))
import qualified Data.Text as LText
import qualified Data.Text.Read as LText (decimal)
import           Data.Text.Short (ShortText, fromText)
import qualified Data.Text.Short as Text
import           Data.Vector (Vector)


type Text       = ShortText

type TraceFreqs = ML.Map Text Int


-- | Us of the a TextRef replaces commonly expected string parses with references
--   into a Map, reducing memory footprint - given that large runs can contain
--   >25mio log objects.
data TextRef
    = TextRef {-# UNPACK #-} !Int
    | TextLit {-# UNPACK #-} !Text
  deriving Generic
  deriving anyclass NFData

toTextRef :: Text -> TextRef
toTextRef t = let h = hash t in if Text.null (lookupTextRef h) then TextLit t else TextRef h

fromTextRef :: TextRef -> Text
fromTextRef (TextRef i) = lookupTextRef i
fromTextRef (TextLit t) = t

textRefEquals :: Text -> TextRef -> Bool
textRefEquals t = (t ==) . fromTextRef

instance Show TextRef where
  show (TextRef i) = show $ lookupTextRef i
  show (TextLit t) = show t

instance IsString TextRef where
  fromString = toTextRef . fromString

instance ToJSON TextRef where
  toJSON (TextRef i) = toJSON $ lookupTextRef i
  toJSON (TextLit t) = toJSON t

-- | Input data.
data HostLogs a
  = HostLogs
    { hlRawLogfiles    :: [FilePath]
    , hlRawLines       :: Int
    , hlRawTraceFreqs  :: TraceFreqs
    , hlLogs           :: (LogObjectSource, a)
    , hlProfile        :: [ProfileEntry I]
    , hlRawFirstAt     :: Maybe UTCTime
    , hlRawLastAt      :: Maybe UTCTime
    , hlRawLastUTxOSize :: Maybe Word64  -- ^ UTxO size of the last LedgerMetrics
    , hlLoadedCount    :: Maybe Int  -- ^ log objects loaded, i.e. the length of 'hlLogs'' list
    }
  deriving (Generic, Functor, NFData)

deriving instance FromJSON a => FromJSON (HostLogs a)
deriving instance   ToJSON a =>   ToJSON (HostLogs a)

hlRawLogObjects :: HostLogs a -> Int
hlRawLogObjects = sum . Map.elems . hlRawTraceFreqs

hlTraceFreqs :: HostLogs a -> HostLogs TraceFreqs
hlTraceFreqs HostLogs{hlLogs = (source, _), ..} =
  HostLogs {hlLogs = (source, hlRawTraceFreqs), ..}

data RunLogs a
  = RunLogs
    { rlHostLogs      :: Map.Map Host (HostLogs a)
    , rlFilterDate    :: UTCTime
    }
  deriving (Generic, Functor, FromJSON, ToJSON, NFData)

rlLogs :: RunLogs a -> [(LogObjectSource, a)]
rlLogs = fmap hlLogs . Map.elems . rlHostLogs

data LogObject
  = LogObject
    { loAt   :: !UTCTime
    , loNS   :: !TextRef
    , loHost :: !Host
    , loTid  :: !TId
    , loBody :: !LOBody
    }
  deriving (Generic, Show)
  deriving anyclass NFData

instance ToJSON LogObject

deriving instance NFData a => NFData (Resources a)


loPretty :: LogObject -> LText.Text
loPretty LogObject{..} = mconcat
  [ stripS . LText.pack $ show loAt, " "
  , LText.pack $ show loBody ]
 where stripS x = fromMaybe x $ LText.stripSuffix " UTC" x

--
-- Compat wrappers:
--
--- Needed becayse Ouroboros.Network.Block.BlockNo(..) imports a newtype instance,
---  ..whereas node's logs might contain an { unBlockNo :: BlockNo } object.
newtype BlockNoCompat =
  BlockNoCompat { unBlockNo :: BlockNo }
  deriving stock Generic
  deriving anyclass FromJSON

--
-- LogObject stream interpretation
--
interpreters :: Map Text (Object -> Parser LOBody)
interpreters = Map.fromList
  -- Every second:
  [ (,) "Resources" $
    \v -> LOResources <$> parsePartialResourceStates (Object v)

  -- Leadership:
  , (,) "Forge.Loop.StartLeadershipCheck" $
    \v -> do
      slot <- v .: "slot"
      -- Nodes that check each slot in itself carry no "currentSlot".
      LOTraceStartLeadershipCheck slot <$> (v .:? "currentSlot" <&> fromMaybe slot)

  , (,) "Forge.Loop.BlockContext" $
    \v -> LOBlockContext
            <$> v .: "current slot"
            <*> ((v .: "tipBlockNo")
                 -- BlockContext's block number is inconsistent
                 -- with the rest of traces.
                 <&> BlockNo . fromIntegral . pred @Int)

  , (,) "Forge.Loop.LedgerState" $
    \v -> LOLedgerState
            <$> v .: "slot"

  , (,) "Forge.Loop.LedgerView" $
    \v -> LOLedgerView
            <$> v .: "slot"

  , (,) "Forge.Loop.NodeIsLeader" $
    \v -> LOTraceLeadershipDecided
            <$> v .: "slot"
            <*> pure True

  , (,) "Forge.Loop.NodeNotLeader" $
    \v -> LOTraceLeadershipDecided
            <$> v .: "slot"
            <*> pure False

  , (,) "Forge.Loop.ForgeTickedLedgerState" $
    \v -> LOTickedLedgerState
            <$> v .: "slot"

  , (,) "Forge.Loop.ForgingMempoolSnapshot" $
    \v -> LOMempoolSnapshot
            <$> v .: "slot"

  -- Preparing a block, ahead of its slot or in it:
  , (,) "Forge.Loop.StartPreparing" $
    \v -> LOStartPreparing
            <$> v .: "slot"
            <*> (fromText <$> v .: "tip")

  , (,) "Forge.Loop.NotCertifiable" $
    \v -> LOCertOutcome NotCertifiable . SJust
            <$> v .: "slot"
            <*> (fromText <$> v .: "reason")

  , (,) "Forge.Loop.Certifying" $
    \v -> LOCertOutcome Certifying . SJust
            <$> v .: "slot"
            <*> (fromText <$> v .: "endorserBlock")

  -- The announcing block as "<hash>@<slot>": the hash is the detail.
  , (,) "Forge.Loop.NoLeiosCert" $
    \v -> do
      announcing :: LText.Text <- v .: "announcingBlock"
      pure $ case LText.splitOn "@" announcing of
        [h, s] | Right (slot, "") <- LText.decimal s
               -> LOCertOutcome NoLeiosCert (SJust $ SlotNo slot) (fromText h)
        _      -> LOCertOutcome NoLeiosCert SNothing (fromText announcing)

  , (,) "Forge.Loop.NoEndorserBlock" $
    \v -> LOCertOutcome NoEndorserBlock . SJust
            <$> v .: "slot"
            <*> (fromText <$> v .: "endorserBlock")

  -- The detail is "<endorser block>|<error>".
  , (,) "Forge.Loop.EndorserBlockNotApplicable" $
    \v -> do
      eb  :: LText.Text <- v .: "endorserBlock"
      err :: LText.Text <- v .: "error"
      LOCertOutcome EndorserBlockNotApplicable . SJust
        <$> v .: "slot"
        <*> pure (fromText $ eb <> "|" <> err)

  , (,) "Forge.Loop.EndorserBlockCutShort" $
    \v -> LOCertOutcome EndorserBlockCutShort . SJust
            <$> v .: "slot"
            <*> (fromText <$> v .: "endorserBlock")

  , (,) "Forge.Loop.PreparedTxs" $
    \v -> LOPreparedTxs
            <$> v .: "slot"
            <*> (PreparedTxCounts
                 <$> (v .: "rankingBlockTxs"  >>= txCount)
                 <*> (v .: "endorserBlockTxs" >>= txCount))
            <*> (PreparedPartial <$> v .: "partial")

  , (,) "Forge.Loop.StartForgePrepared" $
    \v -> LOStartForge
            <$> v .: "slot"
            <*> pure True

  , (,) "Forge.Loop.StartForgeUnprepared" $
    \v -> LOStartForge
            <$> v .: "slot"
            <*> pure False

  -- Forging:
  , (,) "Forge.Loop.ForgedBlock" $
    \v -> LOBlockForged
            <$> v .: "slot"
            <*> v .: "blockNo"
            <*> v .: "block"
            <*> v .: "blockPrev"
            <*> (strictMaybe <$> v .:? "certifiedEndorserBlock")
            <*> (strictMaybe <$> v .:? "measure")

  , (,) "Forge.Loop.ForgedEndorserBlock" $
    \v -> do
      eb :: Object <- v .: "endorserBlock"
      LOForgedEndorserBlock
        <$> v .: "slot"
        <*> eb .: "hash"
        <*> v .: "rankingBlock"
        <*> eb .: "references"
        <*> eb .: "size"
        <*> v .: "txReferencesSize"
        <*> v .: "measure"

  -- The vote on the endorser block a block announced, as one node's tally settled it.
  , (,) "Leios.VoteState.Certified" $
    \v -> LOEbQuorum
            <$> v .: "rbHash"
            <*> pure True

  , (,) "Leios.VoteState.QuorumMissed" $
    \v -> LOEbQuorum
            <$> v .: "rbHash"
            <*> pure False

  -- Receipt:
  , (,) "ChainSync.Client.DownloadedHeader" $
    \v -> LOChainSyncClientSeenHeader
            <$> v .: "slot"
            <*> ((v .: "blockNo")
                 <|>
                 ((v .: "blockNo") <&>
                  \(BlockNoCompat x) -> x))
            <*> v .: "block"

  , (,) "BlockFetch.Client.SendFetchRequest" $
    \v -> LOBlockFetchClientRequested
            <$> v .: "head"
            <*> v .: "length"

  , (,) "BlockFetch.Client.CompletedBlockFetch" $
    \v -> LOBlockFetchClientCompletedFetch
            <$> v .: "block"

  -- Forwarding:
  , (,) "ChainSync.ServerHeader.Update" $
    \v -> case ( KeyMap.lookup "risingEdge" v
               , KeyMap.lookup "blockingRead" v
               , KeyMap.lookup "rollBackTo" v) of
            -- Each update is traced twice; the node only ever marks the rising edge
            -- ("risingEdge": true), the falling edge comes without the field.
            (re, _, _) | re /= Just (Bool True) -> pure $ LOAny LAFallingEdge v
            (_, Just (Bool False), _) -> pure $ LOAny LANonBlocking v
            (_, _, Just _)            -> pure $ LOAny LARollback    v
            -- Rising edge of a blocking roll-forward:
            _ -> do
              blockLegacy <- v .:? "block"
              block       <- v .:? "addBlock"
              pure $
                LOChainSyncServerSendHeader
                ((block <|> blockLegacy)
                  & fromMaybe (error $ "Incompatible LOChainSyncServerSendHeader: " <> show v)
                  & Text.take 64
                  & Hash)

  , (,) "BlockFetch.Server.SendBlock" $
    \v -> LOBlockFetchServerSending
            <$> v .: "block"

  -- Adoption:
  , (,) "ChainDB.AddBlockEvent.AddedToCurrentChain" $
    \v -> LOBlockAddedToCurrentChain
            <$> ((v .: "newtip")     <&> hashFromPoint)
            <*> pure SNothing
            <*> pure 1
            -- The block number is optional: any other shape reads as none, keeping the adoption.
            <*> (v .:? "newSuffixSelectView" <&> \case
                   Just (Object o) -> maybe SNothing SJust (parseMaybe (.: "blockNo") o)
                   _               -> SNothing)

  , (,) "Forge.Loop.AdoptedBlock" $
    \v -> LOBlockAddedToCurrentChain
            <$> v .: "blockHash"
            <*> ((v .: "blockSize") <&> SJust)
            <*> pure 1
            <*> pure SNothing

  -- Ledger related:
  , (,) "ChainDB.LedgerEvent.Snapshot.TookSnapshot" $
    \v -> do
      enclosedTime :: Object <- v .: "enclosedTime"
      -- Current tracing uses {"edge": <seconds>} on completion and
      -- {"edge": "Starting"} on the rising edge. Try that shape first; if
      -- "edge" isn't a NominalDiffTime (missing, or the "Starting" string),
      -- fall back to the older {"tag":...,"contents": <seconds>?} shape --
      -- whose own rising edge (no "contents") also yields Nothing, so either
      -- format's start event ends up SNothing without a separate case.
      mDuration <- (Just <$> enclosedTime .: "edge")
                   <|> enclosedTime .:? "contents"
      pure $ LOLedgerTookSnapshot $ strictMaybe mDuration
  -- example traces (current format):
  -- {"at":"2026-09-07T13:04:33.037388555Z","ns":"ChainDB.LedgerEvent.Snapshot.TookSnapshot","data":{"enclosedTime":{"edge":"Starting"},"kind":"TookSnapshot","snapshot":{"kind":"snapshot"},"tip":"RealPoint (SlotNo 981) 4c9e24c2c79ff3cc0fe8df3f4277bb53b4bc2757a2ebd6cc739f591dd6d84c79"},"sev":"Info","thread":"50","host":"node-1"}
  -- {"at":"2026-09-07T13:04:44.865133877Z","ns":"ChainDB.LedgerEvent.Snapshot.TookSnapshot","data":{"enclosedTime":{"edge":11.82772269},"kind":"TookSnapshot","snapshot":{"kind":"snapshot"},"tip":"RealPoint (SlotNo 981) 4c9e24c2c79ff3cc0fe8df3f4277bb53b4bc2757a2ebd6cc739f591dd6d84c79"},"sev":"Info","thread":"50","host":"node-1"}
  -- example traces (older format, still accepted for backward compat):
  -- {"at":"2026-09-10T12:28:28.864828281Z","ns":"ChainDB.LedgerEvent.Snapshot.TookSnapshot","data":{"enclosedTime":{"tag":"RisingEdge"},"kind":"TookSnapshot","snapshot":{"kind":"snapshot"},"tip":"RealPoint (SlotNo 56096) a071837adb7010366e7ff8ed344b2f9232dbbfe077a1e040a621431ff4de27ce"},"sev":"Info","thread":"102","host":"node-1"}
  -- {"at":"2026-09-10T12:28:48.984750482Z","ns":"ChainDB.LedgerEvent.Snapshot.TookSnapshot","data":{"enclosedTime":{"contents":20.119900237,"tag":"FallingEdgeWith"},"kind":"TookSnapshot","snapshot":{"kind":"snapshot"},"tip":"RealPoint (SlotNo 56096) a071837adb7010366e7ff8ed344b2f9232dbbfe077a1e040a621431ff4de27ce"},"sev":"Info","thread":"102","host":"node-1"}

  , (,) "LedgerMetrics" $
    \v -> LOLedgerMetrics
            <$> v .: "slot"
            <*> v .: "utxoSize"
            <*> v .: "chainDensity"

  -- Tx receive path & mempool:
  , (,) "TxSubmission.TxInbound.Collected" $
    \v -> LOTxsCollected
            <$> v .: "count"

  , (,) "TxSubmission.TxInbound.Processed" $
    \v -> LOTxsProcessed
            <$> v .: "accepted"
            <*> v .: "rejected"

  , (,) "Mempool.AddedTx" $
    \v -> do
      x :: Object <- v .: "mempoolSize"
      LOMempoolTxs <$> x .: "numTxs"

  , (,) "Mempool.RemoveTxs" $
    \v -> do
      x :: Object <- v .: "mempoolSize"
      LOMempoolTxs <$> x .: "numTxs"

  , (,) "Mempool.RejectedTx" $
    \_ -> pure LOMempoolRejectedTx

  -- Generator:
  , (,) "Benchmark.BenchTxSubSummary" $
    \v -> do
       x :: Object <- v .: "summary"
       LOGeneratorSummary
         <$> ((x .: "ssFailures" :: Parser [Text])
              <&> null)
         <*> x .: "ssTxSent"
         <*> x .: "ssElapsed"
         <*> x .: "ssThreadwiseTps"
  ]
 where
   hashFromPoint :: LText.Text -> Hash
   hashFromPoint = Hash . fromText . LText.take 64



logObjectStreamInterpreterKeys :: [Text]
logObjectStreamInterpreterKeys = Map.keys interpreters

-- | Interpreted namespaces of node builds before 11.3, which no longer emit them.
legacyInterpretedNamespaces :: [Text]
legacyInterpretedNamespaces =
  [ "Forge.Loop.BlockContext"
  , "Forge.Loop.LedgerView"
  ]

data LOBody
  -- Every second:
  = LOResources !ResourceStats
  -- Leadership:
  | LOTraceStartLeadershipCheck
      !SlotNo -- ^ the slot checked
      !SlotNo -- ^ the slot the check happens in: earlier when the block is prepared ahead
  | LOBlockContext
    { loSlotNo           :: !SlotNo
    , loBlockNo          :: !BlockNo
    }
  | LOLedgerState
    { loSlotNo           :: !SlotNo
    }
  | LOLedgerView
    { loSlotNo           :: !SlotNo
    }
  | LOTraceLeadershipDecided
    { loSlotNo           :: !SlotNo
    , loLeader           :: !Bool
    }
  | LOTickedLedgerState
    { loSlotNo           :: !SlotNo
    }
  | LOMempoolSnapshot
    { loSlotNo           :: !SlotNo
    }
  | LOStartPreparing
    { loSlotNo           :: !SlotNo
    , loTip              :: !ShortText -- ^ the point prepared on, as logged
    }
  | LOCertOutcome
    { loCertOutcome      :: !CertOutcomeKind
    , loCertSlot         :: !(SMaybe SlotNo) -- ^ as logged: the slot prepared for, an endorser block's, or none
    , loCertDetail       :: !ShortText       -- ^ as logged: reason, endorser block (with the error, if any), announcing block
    }
  | LOPreparedTxs
    { loSlotNo           :: !SlotNo
    , loTxCounts         :: !PreparedTxCounts
    , loPartial          :: !PreparedPartial
    }
  | LOStartForge
    { loSlotNo           :: !SlotNo
    , loPrepared         :: !Bool -- ^ forging the block prepared for this slot
    }
  -- Forging:
  | LOBlockForged
    { loSlotNo           :: !SlotNo
    , loBlockNo          :: !BlockNo
    , loBlock            :: !Hash
    , loPrev             :: !Hash
    , loCertified        :: !(SMaybe Hash)      -- ^ the endorser block this block certifies
    , loMeasure          :: !(SMaybe TxMeasure) -- ^ the block's transactions; not traced before node 11.3
    }
  | LOForgedEndorserBlock
    { loSlotNo           :: !SlotNo
    , loEndorserBlock    :: !Hash
    , loRankingBlock     :: !Hash      -- ^ the block announcing it
    , loEbReferences     :: !Word32    -- ^ transactions referenced
    , loEbSize           :: !Word32    -- ^ bytes
    , loEbTxRefsSize     :: !Word32    -- ^ bytes of the transaction references
    , loEbMeasure        :: !TxMeasure -- ^ the referenced transactions
    }
  | LOEbQuorum
    { loRankingBlock     :: !Hash      -- ^ the block announcing the endorser block
    , loQuorum           :: !Bool      -- ^ the votes reached the quorum (else: missed it)
    }
  -- Receipt:
  | LOChainSyncClientSeenHeader
    { loSlotNo           :: !SlotNo
    , loBlockNo          :: !BlockNo
    , loBlock            :: !Hash
    }
  | LOBlockFetchClientRequested
    { loBlock            :: !Hash
    , loLength           :: !Int
    }
  | LOBlockFetchClientCompletedFetch
    { loBlock            :: !Hash
    }
  -- Forwarding:
  | LOChainSyncServerSendHeader
    { loBlock            :: !Hash
    }
  | LOBlockFetchServerSending
    { loBlock            :: !Hash
    }
  -- Adoption:
  | LOBlockAddedToCurrentChain
    { loBlock            :: !Hash
    , loSize             :: !(SMaybe Int)
    , loLength           :: !Int           -- ^ chain length delta: not traced, always 1
    , loTipBlockNo       :: !(SMaybe BlockNo) -- ^ the new tip's block number (ChainDB only)
    }
  -- Ledger related:
  | LOLedgerTookSnapshot
    { loEnclosedTime     :: !(SMaybe NominalDiffTime)
    }
  | LOLedgerMetrics
    { loSlotNo           :: !SlotNo
    , loUtxoSize         :: !Word64
    , loChainDensity     :: !Double
    }
  -- Tx receive path & mempool:
  | LOTxsAcked !(Vector Text)     -- Note: There currently appears to be no specific trace carrying that information; this was based on "TraceBenchTxSubServAck"; left in as a placeholder for now.
  | LOTxsCollected !Word64
  | LOTxsProcessed !Word64 !Int
  | LOMempoolTxs !Word64
  | LOMempoolRejectedTx
  -- Generator:
  | LOGeneratorSummary !Bool !Word64 !NominalDiffTime ![Double]
  -- Everything else:
  | LOAny !LOAnyType !Object
  | LODecodeError
    { loRawText :: !ShortText
    , loError   :: !ShortText
    }
  deriving (Eq, Generic, Show, Data)
  deriving anyclass NFData

data LOAnyType
  = LAFallingEdge
  | LANonBlocking
  | LARollback
  | LANoInterpreter
  deriving (Eq, Generic, NFData, Show, ToJSON, Data)

deriving instance Eq       ResourceStats
deriving instance Data     ResourceStats

instance ToJSON LOBody

-- | How preparing a block settled whether it certifies an endorser block. Each preparation has
-- exactly one. The order is part of the SQLite format (stored as its index): only append.
data CertOutcomeKind
  = NotCertifiable
  | NoLeiosCert
  | NoEndorserBlock
  | EndorserBlockNotApplicable
  | EndorserBlockCutShort
  | Certifying
  deriving (Bounded, Data, Enum, Eq, Generic, Ord, Show)
  deriving anyclass NFData

instance ToJSON CertOutcomeKind
instance FromJSON CertOutcomeKind

-- | Transactions selected for a block, and for the endorser block it announces.
data PreparedTxCounts
  = PreparedTxCounts
  { ptcRankingBlock  :: !Word32
  , ptcEndorserBlock :: !Word32
  }
  deriving (Data, Eq, Generic, Show)
  deriving anyclass NFData

instance ToJSON PreparedTxCounts
instance FromJSON PreparedTxCounts

-- | Whether the time limit cut the transaction selection short.
newtype PreparedPartial = PreparedPartial Bool
  deriving (Data, Eq, Generic, Show)
  deriving anyclass NFData

instance ToJSON PreparedPartial

-- | The size and execution units of a block's transactions, as the forger traces them.
data TxMeasure
  = TxMeasure
  { tmTxSizeBytes         :: !Word32
  , tmExUnitsMemory       :: !Word64
  , tmExUnitsSteps        :: !Word64
  , tmRefScriptsSizeBytes :: !Word32
  }
  deriving (Data, Eq, Generic, Show)
  deriving anyclass NFData

instance ToJSON TxMeasure

instance FromJSON TxMeasure where
  parseJSON = AE.withObject "TxMeasure" $ \v ->
    TxMeasure
      <$> v .: "txSizeBytes"
      <*> v .: "exUnitsMemory"
      <*> v .: "exUnitsSteps"
      <*> v .: "refScriptsSizeBytes"

txCount :: Int -> Parser Word32
txCount n
  | n < 0 || n > fromIntegral (maxBound :: Word32) = fail $ "transaction count out of range: " <> show n
  | otherwise = pure $ fromIntegral n

instance FromJSON LogObject where
  parseJSON = AE.withObject "LogObject" $ \v -> do
    body :: Object <- v .: "data"
    ns   :: Text   <- fromText <$> v .: "ns"
    LogObject
      <$> v .: "at"
      <*> pure (toTextRef ns)
      <*> v .: "host"
      <*> v .: "thread"
      <*> case Map.lookup ns interpreters of
            Just interp -> interp body
            Nothing -> pure $ LOAny LANoInterpreter v

-- | Only what locli can't do without is required: CPU time, RSS and thread count.
--   Everything else is optional (the observability spec's GC fields only exist for a managed
--   runtime) and reads as 0 when absent; reports tell such a 0 from a measured one by
--   plausibility ('Cardano.Report.fieldsZeroIsUnreported').
parsePartialResourceStates :: Value -> Parser (Resources Word64)
parsePartialResourceStates =
  AE.withObject "NodeSetup" $
    \o -> do
      rCentiCpu   <- o .:  "CentiCpu"
      rCentiGC    <- o .:? "CentiGC"    .!= 0
      rCentiMut   <- o .:? "CentiMut"   .!= 0
      rGcsMajor   <- o .:? "GcsMajor"   .!= 0
      rGcsMinor   <- o .:? "GcsMinor"   .!= 0
      rAlloc      <- o .:? "Alloc"      .!= 0
      rLive       <- o .:? "Live"       .!= 0
      rHeap       <- o .:? "Heap"       .!= 0
      rRSS        <- o .:  "RSS"
      rCentiBlkIO <- o .:? "CentiBlkIO" .!= 0
      rNetRd      <- o .:? "NetRd"      .!= 0
      rNetWr      <- o .:? "NetWr"      .!= 0
      rFsRd       <- o .:? "FsRd"       .!= 0
      rFsWr       <- o .:? "FsWr"       .!= 0
      rThreads    <- o .:  "Threads"
      pure Resources{..}

{-# NOINLINE lookupTextRef #-}
lookupTextRef :: Int -> Text
lookupTextRef ref = Map.findWithDefault Text.empty ref dict
  where
    dict    = Map.fromList [(hash t, t) | t <- allKeys ++ newTr]
    allKeys = Map.keys interpreters
              & filter (not . Text.null)

    -- Common string parses from new tracing with no known interpreter.
    -- When parsing, those are replaced by their hashes, as the parser would
    -- redundantly allocate >2.7mio Text values per node on the heap for a cluster run,
    -- blowing up RAM for analysis. To recreate:
    -- * Count absolute occurrences on a node's log output: awk 'NR >40' stdout | jq '.ns' | sort | uniq -c | sort -rn
    -- * Make sure there's no parser for the namespace defined in `interpreters` above
    -- * Add `.ns` Text values for high frequency traces verbatim to the list
    newTr =
      [ "AcknowledgedFetchRequest"
      , "AddedFetchRequest"
      , "BlockFetch.Client.AcknowledgedFetchRequest"
      , "BlockFetch.Client.AddedFetchRequest"
      , "BlockFetch.Client.CompletedFetchBatch"
      , "BlockFetch.Client.StartedFetchBatch"
      , "BlockFetch.Remote.Receive.BatchDone"
      , "BlockFetch.Remote.Receive.Block"
      , "BlockFetch.Remote.Receive.StartBatch"
      , "BlockFetchServer"
      , "ChainDB.AddBlockEvent.AddBlockValidation.UpdateLedgerDb"
      , "ChainDB.AddBlockEvent.AddBlockValidation.ValidCandidate"
      , "ChainDB.AddBlockEvent.AddedBlockToQueue"
      , "ChainDB.AddBlockEvent.AddedBlockToVolatileDB"
      , "ChainDB.AddBlockEvent.ChangingSelection"
      , "ChainDB.AddBlockEvent.IgnoreBlockAlreadyInVolatileDB"
      , "ChainDB.AddBlockEvent.PipeliningEvent.OutdatedTentativeHeader"
      , "ChainDB.AddBlockEvent.PipeliningEvent.SetTentativeHeader"
      , "ChainDB.AddBlockEvent.PoppedBlockFromQueue"
      , "ChainDB.AddBlockEvent.TryAddToCurrentChain"
      , "ChainDB.CopyToImmutableDBEvent.CopiedBlockToImmutableDB"
      , "ChainDB.FollowerEvent.NewFollower"
      , "ChainDB.GCEvent.ScheduledGC"
      , "ChainDB.IteratorEvent.StreamFromVolatileDB"
      , "ChainSync.Client.JumpingInstructionIs"
      , "ChainSync.Client.JumpingWaitingForNextInstruction"
      , "ChainSyncServer.Update"
      , "CompletedFetchBatch"
      , "CopiedBlockToImmutableDB"
      , "DownloadedHeader"
      , "Forge.ForgingStats"
      , "Forge.StateInfo.StateInfo"
      , "ForgingStats"
      , "IgnoreBlockAlreadyInVolatileDB"
      , "Net.Handshake.Local.Receive.ProposeVersions"
      , "Net.Handshake.Local.Send.AcceptVersion"
      , "OutdatedTentativeHeader"
      , "Recv"
      , "ResourceStats"
      , "SetTentativeHeader"
      , "StartedFetchBatch"
      , "StateQueryServer.Receive.Query"
      , "StateQueryServer.Receive.Release"
      , "StreamFromVolatileDB"
      , "TraceAddBlockEvent.ChangingSelection"
      , "TraceAddBlockEvent.PoppedBlockFromQueue"
      , "TxSubmission.TxInbound.AddedToMempool"
      , "TxSubmission.TxInbound.CanRequestMoreTxs"
      , "TxSubmission.TxInbound.CannotRequestMoreTxs"
      , "TxSubmission.TxInbound.RejectedFromMempool"
      , "UpdateLedgerDbTraceEvent.StartedPushingBlockToTheLedgerDb"
      ]
