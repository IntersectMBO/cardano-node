{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The node's Leios events, logged as the Leios prototype logs them under
-- @Consensus.LeiosKernel@, so that the Leios visualizer, the acceptance demo
-- and the dashboards read a production node like a prototype one.
module Cardano.Node.Tracing.Tracers.LeiosKernel
  ( LeiosKernelEvent (..)
  , leiosKernelFromForge
  , leiosKernelFromVoting
  , leiosKernelFromVoteState
  , leiosKernelFromFetchClient
  , leiosKernelFromDb
  , leiosKernelFromAdaptiveEb
  , LeiosKernelMetrics (..)
  , LeiosPeerEvent (..)
  , leiosPeerFromNotifyClient
  , leiosPeerFromFetchServer
  ) where

import           Cardano.Crypto.Hash (hashToStringAsHex)
import           Cardano.Crypto.Leios (LeiosSeatId (..), Weight)
import           Cardano.Logging
import           Ouroboros.Consensus.Block (ConvertRawHash, HeaderHash, SlotNo (..), realPointSlot)
import           Ouroboros.Consensus.Block.SupportsLeios (ValidationSummary (..))
import           Ouroboros.Consensus.Leios.AdaptiveEndorsements (TraceLeiosAdaptiveEb (..))
import           Ouroboros.Consensus.Leios.Types (EndorserBlock, EndorserBlockHash, LeiosPoint (..),
                   LeiosVote (..), RankingBlockHash (..), encodeEndorserBlockSize,
                   endorserBlockHash, endorserBlockReferences)
import           Ouroboros.Consensus.Leios.VoteState (TraceLeiosVoteState (..))
import           Ouroboros.Consensus.Leios.Voting (TraceLeiosVoting (..))
import           Ouroboros.Consensus.MiniProtocol.LeiosFetch.Trace (FetchArrivalBytes (..),
                   LeiosBlockTxSources (..), LeiosTxCacheInsertBodySummary (..),
                   TraceLeiosFetchClientEvent (..), TraceLeiosFetchServerEvent (..))
import           Ouroboros.Consensus.MiniProtocol.LeiosNotify.Trace (TraceLeiosNotifyClientEvent (..))
import           Ouroboros.Consensus.Node.Tracers (TraceForgeEvent (..))
import           Ouroboros.Consensus.Storage.LeiosDB.Trace (LeiosDbStats (..), TraceLeiosDb (..))
import           Ouroboros.Consensus.Tracing.Render (renderHeaderHash)

import           Data.Aeson (Value (String), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import           Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import           Data.Time (DiffTime, NominalDiffTime)

data LeiosKernelEvent
  = LeiosBlockForged SlotNo EndorserBlock
  | LeiosBlockAnnounced Text.Text LeiosPoint
  | LeiosBlockCertified SlotNo LeiosPoint
  | LeiosBlockAcquired LeiosPoint (Maybe NominalDiffTime)
  | LeiosBlockTxsAcquired LeiosPoint (Maybe NominalDiffTime)
  | LeiosEbValidated LeiosPoint Int Int
  | LeiosVoted LeiosPoint LeiosVote
  | LeiosNotVoted LeiosPoint Text.Text
  | LeiosCertified SlotNo RankingBlockHash
  | LeiosAdaptiveEb TraceLeiosAdaptiveEb
  | LeiosVoteAwaitingWindow LeiosVote NominalDiffTime
  | LeiosAggregationFailed RankingBlockHash Text.Text
  | LeiosQuorumMissed RankingBlockHash Rational
  | LeiosFetchBodyArrival LeiosPoint FetchArrivalBytes
  | LeiosFetchTxsArrival LeiosPoint FetchArrivalBytes
  | LeiosBodyHits LeiosPoint LeiosBlockTxSources (Maybe LeiosTxCacheInsertBodySummary)
  | LeiosDbWriteJobDone String DiffTime
  | LeiosDbWriterQueueFull String
  | LeiosDbWriteAbandoned String
  | LeiosDbStatsEvent LeiosDbStats
  | LeiosFetchTimings LeiosPoint String [(String, DiffTime)]

-- | A forged endorser block is also announced by the ranking block forged with
-- it.
leiosKernelFromForge :: forall blk. ConvertRawHash blk => TraceForgeEvent blk -> [LeiosKernelEvent]
leiosKernelFromForge = \case
  TraceForgedEndorserBlock slot rbHash eb _ ->
    [ LeiosBlockForged slot eb
    , LeiosBlockAnnounced (renderRbHash rbHash) (MkLeiosPoint slot (endorserBlockHash eb))
    ]
  TraceForgedCertifyingBlock slot _ announcing ebHash ->
    [LeiosBlockCertified slot (MkLeiosPoint (realPointSlot announcing) ebHash)]
  _ -> []
 where
  renderRbHash :: HeaderHash blk -> Text.Text
  renderRbHash = renderHeaderHash (Proxy @blk)

leiosKernelFromVoting :: TraceLeiosVoting -> [LeiosKernelEvent]
leiosKernelFromVoting = \case
  TraceLeiosEbValidated point (MkValidationSummary reapplied applied) _duration ->
    [LeiosEbValidated point reapplied applied]
  TraceLeiosVoted point vote -> [LeiosVoted point vote]
  TraceLeiosNotVoted point reason -> [LeiosNotVoted point (Text.pack (show reason))]
  -- Traced under Leios.Voting only.
  TraceLeiosEbValidating{} -> []
  TraceLeiosEbTxApplying{} -> []

leiosKernelFromVoteState :: TraceLeiosVoteState -> [LeiosKernelEvent]
leiosKernelFromVoteState = \case
  TraceLeiosCertified slot rbHash _ -> [LeiosCertified slot rbHash]
  TraceLeiosVoteAwaitingWindow vote early -> [LeiosVoteAwaitingWindow vote early]
  TraceLeiosAggregationFailed rbHash err -> [LeiosAggregationFailed rbHash (Text.pack (show err))]
  TraceLeiosQuorumMissed rbHash weight -> [LeiosQuorumMissed rbHash weight]
  _ -> []

leiosKernelFromAdaptiveEb :: TraceLeiosAdaptiveEb -> [LeiosKernelEvent]
leiosKernelFromAdaptiveEb ev = [LeiosAdaptiveEb ev]

leiosKernelFromFetchClient :: TraceLeiosFetchClientEvent peer -> [LeiosKernelEvent]
leiosKernelFromFetchClient = \case
  TraceLeiosFetchClientBlockAcquired point age -> [LeiosBlockAcquired point age]
  TraceLeiosFetchClientBlockTxsAcquired point age -> [LeiosBlockTxsAcquired point age]
  TraceLeiosFetchClientBlockArrived _peer point bytes -> [LeiosFetchBodyArrival point bytes]
  TraceLeiosFetchClientTxsArrived _peer point bytes -> [LeiosFetchTxsArrival point bytes]
  TraceLeiosFetchClientBlockTxSources point sources summary -> [LeiosBodyHits point sources summary]
  TraceLeiosFetchClientTimings point what marks -> [LeiosFetchTimings point what marks]

leiosKernelFromDb :: TraceLeiosDb -> [LeiosKernelEvent]
leiosKernelFromDb = \case
  TraceLeiosDbWriteJobDone job duration -> [LeiosDbWriteJobDone job duration]
  TraceLeiosDbWriterQueueFull job -> [LeiosDbWriterQueueFull job]
  TraceLeiosDbWriteAbandoned job -> [LeiosDbWriteAbandoned job]
  TraceLeiosDbStats stats -> [LeiosDbStatsEvent stats]
  _ -> []

instance LogFormatting LeiosKernelEvent where
  forMachine _dtal = \case
    LeiosBlockForged slot eb ->
      mconcat
        [ "kind" .= String "LeiosBlockForged"
        , "slot" .= slot
        , "hash" .= hex (endorserBlockHash eb)
        , "numTxs" .= length (endorserBlockReferences eb)
        , "ebSize" .= encodeEndorserBlockSize eb
        , "closureSize" .= sum (map snd (endorserBlockReferences eb))
        ]
    LeiosBlockAnnounced rbHash (MkLeiosPoint ebSlot ebHash) ->
      mconcat
        [ "kind" .= String "LeiosBlockAnnounced"
        , "rbHash" .= rbHash
        , "ebSlot" .= ebSlot
        , "ebHash" .= hex ebHash
        ]
    LeiosBlockCertified atSlot (MkLeiosPoint ebSlot ebHash) ->
      mconcat
        [ "kind" .= String "LeiosBlockCertified"
        , "atSlot" .= atSlot
        , "ebSlot" .= ebSlot
        , "ebHash" .= hex ebHash
        ]
    LeiosBlockAcquired point age ->
      mconcat $ ["kind" .= String "LeiosBlockAcquired", pointFields point]
        <> foldMap (\a -> ["bodyAgeSeconds" .= (realToFrac a :: Double)]) age
    LeiosBlockTxsAcquired point age ->
      mconcat $ ["kind" .= String "LeiosBlockTxsAcquired", pointFields point]
        <> foldMap (\a -> ["closureAgeSeconds" .= (realToFrac a :: Double)]) age
    LeiosEbValidated point reapplied applied ->
      mconcat
        [ "kind" .= String "LeiosEbValidated"
        , pointFields point
        , "reapplied" .= reapplied
        , "applied" .= applied
        ]
    LeiosVoted point MkLeiosVote{voteAnnouncingRbHash, voteSeatId, voteSignature} ->
      mconcat
        [ "kind" .= String "LeiosVoted"
        , pointFields point
        , "vote" .= voteObject (MkLeiosVote voteAnnouncingRbHash voteSeatId voteSignature)
        ]
    LeiosNotVoted point reason ->
      mconcat ["kind" .= String "LeiosNotVoted", pointFields point, "reason" .= reason]
    LeiosCertified (SlotNo ebSlot) rbHash ->
      mconcat ["kind" .= String "LeiosCertified", "ebSlot" .= ebSlot, "rbHash" .= rbHex rbHash]
    LeiosVoteAwaitingWindow vote early ->
      mconcat
        [ "kind" .= String "LeiosVoteAwaitingWindow"
        , "vote" .= voteObject vote
        , "earlySeconds" .= (realToFrac early :: Double)
        ]
    LeiosAggregationFailed rbHash err ->
      mconcat ["kind" .= String "LeiosAggregationFailed", "rbHash" .= rbHex rbHash, "error" .= err]
    LeiosQuorumMissed rbHash weight ->
      mconcat
        [ "kind" .= String "LeiosQuorumMissed"
        , "rbHash" .= rbHex rbHash
        , "tally" .= (fromRational weight :: Double)
        ]
    LeiosAdaptiveEb TraceLeiosAdaptiveEb{aebPoint, aebCertifiable, aebQuorumReached, aebCapacityScale} ->
      mconcat
        [ "kind" .= String "LeiosAdaptiveEb"
        , pointFields aebPoint
        , "missedQuorum" .= (aebCertifiable && not aebQuorumReached)
        , "certifiable" .= aebCertifiable
        , "ebCapacityScale" .= aebCapacityScale
        ]
    LeiosFetchBodyArrival point bytes ->
      mconcat ["kind" .= String "LeiosFetchBodyArrival", pointFields point, arrivalFields bytes]
    LeiosFetchTxsArrival point bytes ->
      mconcat ["kind" .= String "LeiosFetchTxsArrival", pointFields point, arrivalFields bytes]
    LeiosBodyHits point MkLeiosBlockTxSources{btsLocalFills, btsMempool, btsRemaining} summary ->
      mconcat $
        [ "kind" .= String "LeiosBodyHits"
        , pointFields point
        , "localFills" .= btsLocalFills
        , "mempoolHits" .= btsMempool
        , "missedBoth" .= btsRemaining
        ]
          <> foldMap summaryFields summary
    LeiosDbWriteJobDone job duration ->
      mconcat
        [ "kind" .= String "LeiosDbWriteJobDone"
        , "job" .= job
        , "durationMillis" .= (realToFrac duration * 1000 :: Double)
        ]
    LeiosDbWriterQueueFull job ->
      mconcat ["kind" .= String "LeiosDbWriterQueueFull", "job" .= job]
    LeiosDbWriteAbandoned job ->
      mconcat ["kind" .= String "LeiosDbWriteAbandoned", "job" .= job]
    LeiosFetchTimings point what marks ->
      mconcat
        [ "kind" .= String "LeiosFetchTimings"
        , pointFields point
        , "what" .= what
        , "millis" .= Aeson.object [Key.fromString l .= (realToFrac d * 1000 :: Double) | (l, d) <- marks]
        ]
    LeiosDbStatsEvent LeiosDbStats{volatileEbs, immutableEbs, walBytes} ->
      mconcat
        [ "kind" .= String "LeiosDbStats"
        , "volatileEbs" .= volatileEbs
        , "immutableEbs" .= immutableEbs
        , "walBytes" .= walBytes
        ]
   where
    hex :: EndorserBlockHash -> Value
    hex = String . Text.pack . hashToStringAsHex

    rbHex :: RankingBlockHash -> Value
    rbHex = String . Text.pack . hashToStringAsHex . unRankingBlockHash

    pointFields (MkLeiosPoint (SlotNo ebSlot) ebHash) =
      mconcat ["ebHash" .= hex ebHash, "ebSlot" .= ebSlot]

    arrivalFields MkFetchArrivalBytes{fabInvalid, fabEvicted, fabGood, fabExtra} =
      mconcat
        [ "invalidBytes" .= fabInvalid
        , "evictedBytes" .= fabEvicted
        , "goodBytes" .= fabGood
        , "extraBytes" .= fabExtra
        ]

    summaryFields MkLeiosTxCacheInsertBodySummary{ibsTxsInEb, ibsAcquired, ibsValidated, ibsCacheTxCount, ibsCacheCapacity} =
      [ "txsInEb" .= ibsTxsInEb
      , "acquired" .= ibsAcquired
      , "validated" .= ibsValidated
      , "cacheTxCount" .= ibsCacheTxCount
      , "cacheLoad" .= (fromIntegral ibsCacheTxCount / fromIntegral (max 1 ibsCacheCapacity) :: Double)
      ]

instance MetaTrace LeiosKernelEvent where
  namespaceFor = \case
    LeiosBlockForged{} -> Namespace [] ["BlockForged"]
    LeiosBlockAnnounced{} -> Namespace [] ["BlockAnnounced"]
    LeiosBlockCertified{} -> Namespace [] ["BlockCertified"]
    LeiosBlockAcquired{} -> Namespace [] ["BlockAcquired"]
    LeiosBlockTxsAcquired{} -> Namespace [] ["BlockTxsAcquired"]
    LeiosEbValidated{} -> Namespace [] ["EbValidated"]
    LeiosVoted{} -> Namespace [] ["Voted"]
    LeiosNotVoted{} -> Namespace [] ["NotVoted"]
    LeiosCertified{} -> Namespace [] ["Certified"]
    LeiosAdaptiveEb{} -> Namespace [] ["AdaptiveEb"]
    LeiosVoteAwaitingWindow{} -> Namespace [] ["VoteAwaitingWindow"]
    LeiosAggregationFailed{} -> Namespace [] ["AggregationFailed"]
    LeiosQuorumMissed{} -> Namespace [] ["QuorumMissed"]
    LeiosFetchBodyArrival{} -> Namespace [] ["FetchBodyArrival"]
    LeiosFetchTxsArrival{} -> Namespace [] ["FetchTxsArrival"]
    LeiosBodyHits{} -> Namespace [] ["BodyHits"]
    LeiosDbWriteJobDone{} -> Namespace [] ["Db", "WriteJobDone"]
    LeiosDbWriterQueueFull{} -> Namespace [] ["Db", "WriterQueueFull"]
    LeiosDbWriteAbandoned{} -> Namespace [] ["Db", "WriteAbandoned"]
    LeiosDbStatsEvent{} -> Namespace [] ["Db"]
    LeiosFetchTimings{} -> Namespace [] ["FetchTimings"]

  severityFor (Namespace _ ["FetchBodyArrival"]) _ = Just Debug
  severityFor (Namespace _ ["FetchTxsArrival"]) _ = Just Debug
  severityFor (Namespace _ ["Db", "WriteJobDone"]) _ = Just Debug
  severityFor (Namespace _ ["FetchTimings"]) _ = Just Debug
  severityFor (Namespace _ ["VoteAwaitingWindow"]) _ = Just Debug
  severityFor (Namespace _ ["AggregationFailed"]) _ = Just Warning
  severityFor _ _ = Just Info

  documentFor _ = Just "A Leios event, logged as the Leios prototype logs it."

  allNamespaces =
    map (Namespace [])
      [ ["BlockForged"], ["BlockAnnounced"], ["BlockCertified"], ["BlockAcquired"]
      , ["BlockTxsAcquired"], ["EbValidated"], ["Voted"], ["NotVoted"], ["Certified"]
      , ["AdaptiveEb"], ["VoteAwaitingWindow"], ["AggregationFailed"], ["QuorumMissed"]
      , ["FetchTimings"], ["FetchBodyArrival"], ["FetchTxsArrival"], ["BodyHits"], ["Db"]
      , ["Db", "WriteJobDone"], ["Db", "WriterQueueFull"], ["Db", "WriteAbandoned"] ]

-- | A vote, as the prototype logs it.
voteObject :: LeiosVote -> Value
voteObject MkLeiosVote{voteAnnouncingRbHash, voteSeatId} =
  Aeson.object
    [ "rbHash" .= String (Text.pack (hashToStringAsHex (unRankingBlockHash voteAnnouncingRbHash)))
    , "voterId" .= leiosSeatIndex voteSeatId
    ]

-- | The prototype's LeiosFetch metrics, of the events they come from. These go
-- to EKG directly, whatever the severity the events are logged at.
newtype LeiosKernelMetrics = LeiosKernelMetrics LeiosKernelEvent

instance LogFormatting LeiosKernelMetrics where
  forMachine _dtal _ = mempty

  asMetrics (LeiosKernelMetrics ev) = case ev of
    LeiosFetchBodyArrival _ bytes -> arrivalMetrics "leiosFetchBody" bytes
    LeiosFetchTxsArrival _ bytes -> arrivalMetrics "leiosFetchTxs" bytes
    _ -> []
   where
    arrivalMetrics prefix MkFetchArrivalBytes{fabInvalid, fabEvicted, fabGood, fabExtra} =
      [ CounterM (prefix <> "InvalidBytes") (Just (fromIntegral fabInvalid))
      , CounterM (prefix <> "EvictedBytes") (Just (fromIntegral fabEvicted))
      , CounterM (prefix <> "GoodBytes") (Just (fromIntegral fabGood))
      , CounterM (prefix <> "ExtraBytes") (Just (fromIntegral fabExtra))
      ]

-- | A Leios event concerning one peer, logged with that peer under
-- Consensus.LeiosPeer: votes it sent us, and what we serve it.
data LeiosPeerEvent
  = LeiosPeerVoteAcquired LeiosVote Weight Weight
  | LeiosPeerVoteTooLate LeiosVote
  | LeiosPeerBlockRequested LeiosPoint
  | LeiosPeerBlockServed LeiosPoint Int
  | LeiosPeerBlockTxsRequested LeiosPoint Int
  | LeiosPeerBlockTxsServed LeiosPoint Int Int
  | LeiosPeerInvalidRequest Text.Text
  | LeiosPeerDbFailure (Maybe LeiosPoint) Text.Text

leiosPeerFromNotifyClient :: TraceLeiosNotifyClientEvent -> [LeiosPeerEvent]
leiosPeerFromNotifyClient = \case
  TraceLeiosNotifyClientVoteAdded vote weight tally -> [LeiosPeerVoteAcquired vote weight tally]
  TraceLeiosNotifyClientVoteArrivedTooLate vote -> [LeiosPeerVoteTooLate vote]

leiosPeerFromFetchServer :: TraceLeiosFetchServerEvent -> [LeiosPeerEvent]
leiosPeerFromFetchServer = \case
  TraceLeiosFetchServerBlockRequested point -> [LeiosPeerBlockRequested point]
  TraceLeiosFetchServerBlockServed point bytes -> [LeiosPeerBlockServed point bytes]
  TraceLeiosFetchServerTxsRequested point n -> [LeiosPeerBlockTxsRequested point n]
  TraceLeiosFetchServerTxsServed point n bytes -> [LeiosPeerBlockTxsServed point n bytes]
  TraceLeiosFetchServerInvalidRequest exn -> [LeiosPeerInvalidRequest (Text.pack (show exn))]
  TraceLeiosFetchServerBlockDbFailure point exn -> [LeiosPeerDbFailure (Just point) (Text.pack (show exn))]
  TraceLeiosFetchServerTxsDbFailure point _ exn -> [LeiosPeerDbFailure (Just point) (Text.pack (show exn))]
  TraceLeiosFetchServerOpenReaderDbFailure exn -> [LeiosPeerDbFailure Nothing (Text.pack (show exn))]

instance LogFormatting LeiosPeerEvent where
  forMachine _dtal = \case
    LeiosPeerVoteAcquired vote weight tally ->
      mconcat
        [ "kind" .= String "LeiosVoteAcquired"
        , "vote" .= voteObject vote
        , "weight" .= (fromRational weight :: Double)
        , "tally" .= (fromRational tally :: Double)
        ]
    LeiosPeerVoteTooLate vote ->
      mconcat ["kind" .= String "LeiosVoteTooLate", "vote" .= voteObject vote]
    LeiosPeerBlockRequested point ->
      mconcat ["kind" .= String "LeiosBlockRequested", peerPointFields point]
    LeiosPeerBlockServed point bytes ->
      mconcat ["kind" .= String "LeiosBlockServed", peerPointFields point, "ebBytesSize" .= bytes]
    LeiosPeerBlockTxsRequested point n ->
      mconcat ["kind" .= String "LeiosBlockTxsRequested", peerPointFields point, "numTxs" .= n]
    LeiosPeerBlockTxsServed point n bytes ->
      mconcat
        [ "kind" .= String "LeiosBlockTxsServed"
        , peerPointFields point
        , "numTxs" .= n
        , "txsBytesSize" .= bytes
        ]
    LeiosPeerInvalidRequest err ->
      mconcat ["kind" .= String "LeiosInvalidRequest", "error" .= err]
    LeiosPeerDbFailure mPoint err ->
      mconcat ["kind" .= String "LeiosDbFailure", foldMap peerPointFields mPoint, "error" .= err]
   where
    peerPointFields (MkLeiosPoint (SlotNo ebSlot) ebHash) =
      mconcat ["ebHash" .= String (Text.pack (hashToStringAsHex ebHash)), "ebSlot" .= ebSlot]

instance MetaTrace LeiosPeerEvent where
  namespaceFor = \case
    LeiosPeerVoteAcquired{} -> Namespace [] ["VoteAcquired"]
    LeiosPeerVoteTooLate{} -> Namespace [] ["VoteTooLate"]
    LeiosPeerBlockRequested{} -> Namespace [] ["BlockRequested"]
    LeiosPeerBlockServed{} -> Namespace [] ["BlockServed"]
    LeiosPeerBlockTxsRequested{} -> Namespace [] ["BlockTxsRequested"]
    LeiosPeerBlockTxsServed{} -> Namespace [] ["BlockTxsServed"]
    LeiosPeerInvalidRequest{} -> Namespace [] ["InvalidRequest"]
    LeiosPeerDbFailure{} -> Namespace [] ["DbFailure"]

  severityFor (Namespace _ ["VoteAcquired"]) _ = Just Debug
  severityFor (Namespace _ ["BlockRequested"]) _ = Just Debug
  severityFor (Namespace _ ["BlockTxsRequested"]) _ = Just Debug
  severityFor (Namespace _ ["InvalidRequest"]) _ = Just Warning
  severityFor (Namespace _ ["DbFailure"]) _ = Just Warning
  severityFor _ _ = Just Info

  documentFor _ = Just "A Leios event concerning one peer: a vote it sent, or what the node serves it."

  allNamespaces =
    map (Namespace [])
      [ ["VoteAcquired"], ["VoteTooLate"], ["BlockRequested"], ["BlockServed"]
      , ["BlockTxsRequested"], ["BlockTxsServed"], ["InvalidRequest"], ["DbFailure"] ]
