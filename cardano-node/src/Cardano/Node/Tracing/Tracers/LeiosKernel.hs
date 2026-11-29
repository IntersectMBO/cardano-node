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
  ) where

import           Cardano.Crypto.Hash (hashToStringAsHex)
import           Cardano.Crypto.Leios (LeiosSeatId (..))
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
                   TraceLeiosFetchClientEvent (..))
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
  TraceLeiosEbValidated point (MkValidationSummary reapplied applied) ->
    [LeiosEbValidated point reapplied applied]
  TraceLeiosVoted point vote -> [LeiosVoted point vote]
  TraceLeiosNotVoted point reason -> [LeiosNotVoted point (Text.pack (show reason))]

leiosKernelFromVoteState :: TraceLeiosVoteState -> [LeiosKernelEvent]
leiosKernelFromVoteState = \case
  TraceLeiosCertified slot rbHash _ -> [LeiosCertified slot rbHash]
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
    LeiosVoted point MkLeiosVote{voteAnnouncingRbHash, voteSeatId} ->
      mconcat
        [ "kind" .= String "LeiosVoted"
        , pointFields point
        , "vote" .= Aeson.object
            [ "rbHash" .= rbHex voteAnnouncingRbHash
            , "voterId" .= leiosSeatIndex voteSeatId
            ]
        ]
    LeiosNotVoted point reason ->
      mconcat ["kind" .= String "LeiosNotVoted", pointFields point, "reason" .= reason]
    LeiosCertified (SlotNo ebSlot) rbHash ->
      mconcat ["kind" .= String "LeiosCertified", "ebSlot" .= ebSlot, "rbHash" .= rbHex rbHash]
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
  severityFor _ _ = Just Info

  documentFor _ = Just "A Leios event, logged as the Leios prototype logs it."

  allNamespaces =
    map (Namespace [])
      [ ["BlockForged"], ["BlockAnnounced"], ["BlockCertified"], ["BlockAcquired"]
      , ["BlockTxsAcquired"], ["EbValidated"], ["Voted"], ["NotVoted"], ["Certified"]
      , ["AdaptiveEb"]
      , ["FetchTimings"], ["FetchBodyArrival"], ["FetchTxsArrival"], ["BodyHits"], ["Db"]
      , ["Db", "WriteJobDone"], ["Db", "WriterQueueFull"], ["Db", "WriteAbandoned"] ]
