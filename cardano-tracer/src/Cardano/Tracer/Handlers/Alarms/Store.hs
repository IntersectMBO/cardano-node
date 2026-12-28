{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | An in-memory, append-only alarm store. Deliberately not persisted to
-- disk: the design doc (@cardano-tracer/docs/alarm-system-concept.md@)
-- explicitly leaves the storage backend as an open decision, so history is
-- lost across a @cardano-tracer@ restart in this sketch. The concrete
-- backend is meant to sit behind this small handle so a persistent
-- implementation can be swapped in later without changing callers.
module Cardano.Tracer.Handlers.Alarms.Store
  ( AlarmStoreHandle
  , newAlarmStore
  , insertOrGetExisting
  , readHistory
  , pruneOnce
  ) where

import           Cardano.Tracer.Configuration (AlarmsRetentionConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.Time (getTimeMs)

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.Async (async, link)
import           Control.Concurrent.STM (atomically)
import           Control.Concurrent.STM.TVar (TVar, modifyTVar', newTVarIO, readTVar, readTVarIO,
                   stateTVar, writeTVar)
import           Control.Monad (forever)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import           Data.Word (Word64)

data AlarmStoreHandle = AlarmStoreHandle
  { ashEvents    :: !(TVar (Map AlarmCursor AlarmEvent))
  , ashIndex     :: !(TVar (Map (AlarmSource, Text) AlarmCursor)) -- ^ (source, sourceEventId) -> cursor, for idempotency
  , ashNextSeq   :: !(TVar Word64)
    -- ^ the next cursor. It starts at 'firstCursorAt' the start time, not at
    --   0, so that the cursors of a later run are above those of an earlier one
  , ashFirstSeq  :: !Word64 -- ^ the first cursor of this run
  , ashStartTag  :: !Text -- ^ process-start timestamp (ms); prefixes generated eventIds
  , ashRetention :: !AlarmsRetentionConfig
  }

-- | Prune every 60 seconds when any retention limit is configured. A
--   configuration read from a file always has one ('wellFormed'); only a
--   store created without any, as some tests do, runs no pruner.
pruneIntervalMicros :: Int
pruneIntervalMicros = 60 * 1000 * 1000

-- | The first cursor of a run that starts at the given time (milliseconds
--   since the epoch). The history is lost at a restart, but a reader may
--   still hold a cursor of the earlier run; were the cursors to start at 0
--   again, that reader would miss every alarm until the new cursors had
--   passed its old one. A run would have to store more than 1000 alarms per
--   millisecond of its lifetime to reach the first cursor of the next run.
firstCursorAt :: Word64 -> Word64
firstCursorAt startMs = startMs * 1000

newAlarmStore :: AlarmsRetentionConfig -> IO AlarmStoreHandle
newAlarmStore retention = do
  events   <- newTVarIO Map.empty
  index    <- newTVarIO Map.empty
  startMs  <- getTimeMs
  let firstSeq = firstCursorAt (fromIntegral (max 0 startMs))
  nextSeq  <- newTVarIO firstSeq
  let handle = AlarmStoreHandle events index nextSeq firstSeq (Text.pack (show startMs)) retention
  case (arcMaxAgeSecs retention, arcMaxEvents retention) of
    (Nothing, Nothing) -> pure ()
    _ -> async (runPruner handle) >>= link
  pure handle
 where
  runPruner :: AlarmStoreHandle -> IO ()
  runPruner handle = forever $ do
    now <- getCurrentTime
    pruneOnce handle now
    threadDelay pruneIntervalMicros

-- | Insert a new event, or return the already-accepted event for a replayed
--   @(source, sourceEventId)@ pair without dispatching it again. One STM
--   transaction, so two concurrent submissions of the same key can never
--   both "win".
insertOrGetExisting
  :: AlarmStoreHandle
  -> AlarmSource
  -> UTCTime -- ^ receivedAt
  -> IngressRequest
  -> IO (AlarmCursor, AlarmEvent, Bool) -- ^ (cursor, event, was newly created)
insertOrGetExisting handle src now req =
  atomically do
    idx <- readTVar (ashIndex handle)
    case Map.lookup (src, irSourceEventId req) idx of
      Just cursor -> do
        evs <- readTVar (ashEvents handle)
        case Map.lookup cursor evs of
          Just ev -> pure (cursor, ev, False)
          -- Indexed but pruned already: treat as a fresh submission. This
          -- can only happen if pruning ever removed an event without also
          -- removing its index entry -- 'pruneOnce' takes care to avoid
          -- that, but resolving to a fresh insert here is a safe fallback
          -- either way.
          Nothing -> insertNew
      Nothing -> insertNew
 where
  insertNew = do
    seqNum <- stateTVar (ashNextSeq handle) (\n -> (n, n + 1))
    let cursor = AlarmCursor seqNum
        -- The event id counts from 0 within the run, as before.
        eid    = ashStartTag handle <> "-" <> Text.pack (show (seqNum - ashFirstSeq handle))
        ev = AlarmEvent
          { schemaVersion = 1
          , eventId       = eid
          , sourceEventId = irSourceEventId req
          , raisedAt      = irRaisedAt req
          , receivedAt    = now
          , source        = src
          , ruleId        = irRuleId req
          , severity      = irSeverity req
          , summary       = irSummary req
          , scope         = irScope req
          , labels        = irLabels req
          , details       = irDetails req
          }
    modifyTVar' (ashEvents handle) (Map.insert cursor ev)
    modifyTVar' (ashIndex handle) (Map.insert (src, irSourceEventId req) cursor)
    pure (cursor, ev, True)

-- | Cursor-ordered, filtered history read, strictly after the given cursor
--   (exclusive), capped at @limit@ results.
readHistory :: AlarmStoreHandle -> Maybe AlarmCursor -> Int -> AlarmFilter -> IO [(AlarmCursor, AlarmEvent)]
readHistory handle after limit filt = do
  evs <- readTVarIO (ashEvents handle)
  let later      = maybe evs (\c -> Map.dropWhileAntitone (<= c) evs) after
      candidates = [ (c, ev) | (c, ev) <- Map.toAscList later, matchesFilter filt ev ]
  pure (take (max 0 limit) candidates)

-- | Apply the configured age\/count retention limits. Removing an event from
--   'ashEvents' always removes its @(source, sourceEventId)@ entry from
--   'ashIndex' in the /same/ transaction -- if these two maps were ever
--   allowed to drift, a resubmission of a since-pruned key would return a
--   cursor that no longer resolves in 'readHistory'.
pruneOnce :: AlarmStoreHandle -> UTCTime -> IO ()
pruneOnce handle now = atomically do
  evs <- readTVar (ashEvents handle)
  let kept    = applyCount (applyAge evs)
      dropped = Map.difference evs kept
  writeTVar (ashEvents handle) kept
  modifyTVar' (ashIndex handle) (removeDropped dropped)
 where
  retention = ashRetention handle

  applyAge :: Map AlarmCursor AlarmEvent -> Map AlarmCursor AlarmEvent
  applyAge evs = case arcMaxAgeSecs retention of
    Nothing         -> evs
    Just maxAgeSecs -> Map.filter (\ev -> diffUTCTime now (receivedAt ev) <= fromIntegral maxAgeSecs) evs

  applyCount :: Map AlarmCursor AlarmEvent -> Map AlarmCursor AlarmEvent
  applyCount evs = case arcMaxEvents retention of
    Nothing    -> evs
    Just maxN  -> Map.fromDistinctDescList (take (fromIntegral maxN) (Map.toDescList evs))

  removeDropped
    :: Map AlarmCursor AlarmEvent
    -> Map (AlarmSource, Text) AlarmCursor
    -> Map (AlarmSource, Text) AlarmCursor
  removeDropped dropped idx = foldr Map.delete idx keysToRemove
   where
    keysToRemove = [ (source ev, sourceEventId ev) | ev <- Map.elems dropped ]
