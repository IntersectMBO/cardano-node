{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The escalation of accepted alarms to their delivery paths. Two levels:
--
--   * A 'DeliveryPath' makes one delivery attempt and reports a
--     'DeliveryResult': delivered, or failed with a reason and whether a
--     retry could help. It never retries, sleeps or keeps state.
--
--   * The manager keeps one 'EscalationState' per alarm and path, and moves
--     it with the pure 'step':
--
--     > Escalating --attempt--> Delivered
--     >                    \--> PermanentlyFailed      (not retryable, or no attempt left)
--     >                    \--> Retrying --due--> attempt, as above
--     > Escalating, Retrying --shutdown--> Cancelled
--
--     Every change of state is traced. Paths are independent: an alarm that
--     fails on one path is still delivered on the others. A failure is final
--     for its path; there is no escalation to another path.
--
-- Bounds: a path holds at most its capacity of unfinished alarms (another
-- one fails at once, with "queue full", before any attempt), and keeps at
-- most as many finished ones, each for at most @keepFinished@.
module Cardano.Tracer.Handlers.Alarms.Escalation
  ( -- * One delivery attempt
    DeliveryResult (..)
  , DeliveryPath (..)
    -- * The state machine
  , RetryPolicy (..)
  , EscalationState (..)
  , isTerminal
  , attemptsMade
  , backoffAfter
  , step
    -- * The manager
  , EscalationManager
  , newEscalationManager
  , escalate
  , cancelEscalations
  , escalationStates
  , attemptDeadlineSecs
  ) where

import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (Trace, TracerTrace (..), traceWith)

import           Control.Concurrent.Async (Async, async, cancel, link)
import           Control.Concurrent.MVar (MVar, newMVar, withMVar)
import           Control.Concurrent.STM (STM, atomically, check, readTVar, readTVarIO, stateTVar,
                   writeTVar)
import           Control.Concurrent.STM.TVar (TVar, modifyTVar', newTVarIO)
import           Control.Exception (SomeAsyncException, SomeException, catch, displayException,
                   fromException, throwIO)
import           Control.Monad (forM, void, when)
import           Data.Foldable (for_)
import           Data.List (sortOn)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import           Data.Word (Word64)
import           System.Timeout (timeout)

--------------------------------------------------------------------------------
-- One delivery attempt
--------------------------------------------------------------------------------

-- | The result of one delivery attempt.
data DeliveryResult
  = DeliverySucceeded
  | DeliveryFailed !Text !Bool
    -- ^ why, and whether the same request could succeed later (a rate
    --   limit, a server or network error). Whether it is retried is the
    --   manager's decision.
  deriving stock (Eq, Show)

-- | A destination an alarm is escalated to: a @webhook@, @pagerduty@ or
--   @file@ consumer.
data DeliveryPath = DeliveryPath
  { dpKind     :: !Text         -- ^ the consumer type, for messages
  , dpName     :: !Text         -- ^ the consumer's name, in every trace
  , dpEnabled  :: !Bool
  , dpFilter   :: !AlarmFilter  -- ^ the alarms this path receives
  , dpCapacity :: !Int          -- ^ unfinished alarms it holds at most
  , dpRetry    :: !RetryPolicy
  , dpDeliver  :: !(AlarmEvent -> IO DeliveryResult)
    -- ^ one attempt; must not retry or wait for a retry itself
  }

--------------------------------------------------------------------------------
-- The state machine
--------------------------------------------------------------------------------

data RetryPolicy = RetryPolicy
  { rpMaxAttempts    :: !Int              -- ^ attempts in all, at least 1
  , rpInitialBackoff :: !NominalDiffTime  -- ^ the wait after the first failed attempt
  , rpMaxBackoff     :: !NominalDiffTime  -- ^ the longest wait
  }
  deriving stock (Eq, Show)

-- | The escalation of one alarm on one path.
data EscalationState
  = Escalating
    -- ^ accepted, waiting for its first attempt
  | Retrying !Int !UTCTime !Text
    -- ^ attempts made, when the next one is due, the last failure
  | Delivered !Int !UTCTime
    -- ^ attempts made, when
  | PermanentlyFailed !Int !UTCTime !Text
    -- ^ attempts made (0: refused before an attempt), when, why
  | Cancelled !Int !UTCTime
    -- ^ attempts made, when: the tracer stopped before an outcome
  deriving stock (Eq, Show)

isTerminal :: EscalationState -> Bool
isTerminal = \case
  Escalating{}        -> False
  Retrying{}          -> False
  Delivered{}         -> True
  PermanentlyFailed{} -> True
  Cancelled{}         -> True

attemptsMade :: EscalationState -> Int
attemptsMade = \case
  Escalating                -> 0
  Retrying n _ _            -> n
  Delivered n _             -> n
  PermanentlyFailed n _ _   -> n
  Cancelled n _             -> n

-- | When a terminal state was reached.
finishedAt :: EscalationState -> Maybe UTCTime
finishedAt = \case
  Delivered _ t           -> Just t
  PermanentlyFailed _ t _ -> Just t
  Cancelled _ t           -> Just t
  _                       -> Nothing

-- | The wait after the n-th failed attempt (n >= 1):
--   @min maxBackoff (initialBackoff * 2^(n-1))@.
backoffAfter :: RetryPolicy -> Int -> NominalDiffTime
backoffAfter RetryPolicy{rpInitialBackoff, rpMaxBackoff} n =
  min rpMaxBackoff (rpInitialBackoff * 2 ^ max 0 (n - 1))

-- | The state after an attempt, made at @now@, ended with the given result.
--   A terminal state is never left: the result of an attempt that was
--   cancelled while it ran changes nothing.
step :: RetryPolicy -> UTCTime -> EscalationState -> DeliveryResult -> EscalationState
step policy now st result
  | isTerminal st = st
  | otherwise = case result of
      DeliverySucceeded -> Delivered n now
      DeliveryFailed reason retryable
        | not retryable ->
            PermanentlyFailed n now reason
        | n >= rpMaxAttempts policy ->
            PermanentlyFailed n now
              ("exhausted after " <> Text.pack (show n) <> " attempts: " <> reason)
        | otherwise ->
            Retrying n (addUTCTime (backoffAfter policy n) now) reason
 where
  n = attemptsMade st + 1

--------------------------------------------------------------------------------
-- The manager
--------------------------------------------------------------------------------

data EscalationManager = EscalationManager
  { emTracer       :: !(Trace IO TracerTrace)
  , emPaths        :: ![PathRuntime]
  , emWorkers      :: ![Async ()]
  , emKeepFinished :: !NominalDiffTime
  , emStopped      :: !(TVar Bool)
  }

data PathRuntime = PathRuntime
  { prPath :: !DeliveryPath
  , prJobs :: !(TVar (Map Word64 Job))  -- ^ by order of arrival
  , prNext :: !(TVar Word64)            -- ^ the next arrival's key; changes on every arrival
  , prLock :: !(MVar ())
    -- ^ held across a change of a state and its trace, so that the traces
    --   of one path come in the order of the changes
  }

-- | Change states and trace the changes, as one step for observers of the
--   path's traces.
changeAndTrace
  :: EscalationManager -> PathRuntime -> STM [(AlarmEvent, EscalationState)] -> IO ()
changeAndTrace mgr PathRuntime{prPath, prLock} change =
  withMVar prLock \() -> do
    changed <- atomically change
    for_ changed (uncurry (traceState mgr prPath))

data Job = Job
  { jobEvent   :: !AlarmEvent
  , jobArrived :: !UTCTime  -- ^ the due time of the first attempt
  , jobState   :: !EscalationState
  }

-- | When the job's next attempt is due; 'Nothing' once it is finished.
jobDue :: Job -> Maybe UTCTime
jobDue Job{jobArrived, jobState} = case jobState of
  Escalating       -> Just jobArrived
  Retrying _ due _ -> Just due
  _                -> Nothing

-- | Start one worker per enabled path. Each worker is 'link'ed to the
--   caller, so a crash of the manager itself surfaces; a failure of a
--   delivery attempt is an ordinary 'DeliveryFailed'.
newEscalationManager
  :: Trace IO TracerTrace
  -> NominalDiffTime  -- ^ how long a finished escalation is kept
  -> [DeliveryPath]
  -> IO EscalationManager
newEscalationManager tracer keepFinished paths = do
  stopped  <- newTVarIO False
  runtimes <- forM (filter dpEnabled paths) \path ->
    PathRuntime path <$> newTVarIO Map.empty <*> newTVarIO 0 <*> newMVar ()
  let mgr0 = EscalationManager tracer runtimes [] keepFinished stopped
  workers <- forM runtimes \pr -> do
    w <- async (runPath mgr0 pr)
    link w
    pure w
  pure mgr0 { emWorkers = workers }

-- | Hand a newly accepted alarm to every enabled path whose filter matches.
--   Never blocks on a delivery: a path that already holds its capacity of
--   unfinished alarms fails this one at once.
escalate :: EscalationManager -> AlarmEvent -> IO ()
escalate mgr ev =
  for_ (emPaths mgr) \pr@PathRuntime{prPath} ->
    when (matchesFilter (dpFilter prPath) ev) do
      now <- getCurrentTime
      changeAndTrace mgr pr do
        stopped <- readTVar (emStopped mgr)
        jobs    <- pruneFinished mgr now pr
        let unfinished = Map.size (Map.filter (not . isTerminal . jobState) jobs)
        if stopped then pure [(ev, Cancelled 0 now)]
        else if unfinished >= dpCapacity prPath then pure [(ev, PermanentlyFailed 0 now "queue full")]
        else do
          key <- stateTVar (prNext pr) \k -> (k, k + 1)
          modifyTVar' (prJobs pr) (Map.insert key (Job ev now Escalating))
          pure [(ev, Escalating)]

-- | Stop escalating: every unfinished escalation becomes 'Cancelled' and is
--   traced as such, and the workers are stopped. Called when the tracer is
--   about to stop; an attempt that is under way is abandoned. Calling it
--   again does nothing more.
cancelEscalations :: EscalationManager -> IO ()
cancelEscalations mgr = do
  atomically (writeTVar (emStopped mgr) True)
  now <- getCurrentTime
  for_ (emPaths mgr) \pr -> changeAndTrace mgr pr do
    jobs <- readTVar (prJobs pr)
    let open   = Map.filter (not . isTerminal . jobState) jobs
        closed = Map.map (\j -> j { jobState = Cancelled (attemptsMade (jobState j)) now }) open
    writeTVar (prJobs pr) (Map.union closed jobs)
    pure [ (jobEvent, jobState) | Job{jobEvent, jobState} <- Map.elems closed ]
  mapM_ cancel (emWorkers mgr)

-- | Every escalation the manager holds: path name, alarm id, state, in order
--   of path and arrival.
escalationStates :: EscalationManager -> IO [(Text, AlarmId, EscalationState)]
escalationStates mgr =
  concat <$> forM (emPaths mgr) \PathRuntime{prPath, prJobs} -> do
    jobs <- readTVarIO prJobs
    pure [ (dpName prPath, eventId jobEvent, jobState) | Job{jobEvent, jobState} <- Map.elems jobs ]

--------------------------------------------------------------------------------
-- The worker of one path
--------------------------------------------------------------------------------

data Next
  = Stop
  | Attempt !Word64 !Job
  | Wait !(Maybe UTCTime) !Word64
    -- ^ until the next due or expiry time, if any, or until 'prNext' differs
    --   from this value: a new alarm

-- | Attempt the job whose attempt is due first, one at a time. While none
--   is due, wait until one is, a new alarm arrives, or a finished one is to
--   be dropped.
runPath :: EscalationManager -> PathRuntime -> IO ()
runPath mgr pr@PathRuntime{prPath} = loop
 where
  loop = do
    now  <- getCurrentTime
    next <- atomically do
      stopped <- readTVar (emStopped mgr)
      if stopped then pure Stop else do
        jobs <- pruneFinished mgr now pr
        let due    = sortOn fst [ ((t, k), j) | (k, j) <- Map.toList jobs, Just t <- [jobDue j] ]
            expiry = [ addUTCTime (emKeepFinished mgr) t
                     | j <- Map.elems jobs, Just t <- [finishedAt (jobState j)] ]
        -- No 'retry' here: it would undo the pruning above.
        case due of
          ((t, k), j) : _ | t <= now -> pure (Attempt k j)
          _ -> Wait (minimumMay ([ t | ((t, _), _) <- take 1 due ] <> expiry))
                 <$> readTVar (prNext pr)
    case next of
      Stop -> pure ()
      Wait wakeAt seen -> do
        let arrival = atomically do
              stopped <- readTVar (emStopped mgr)
              k       <- readTVar (prNext pr)
              check (stopped || k /= seen)
        case wakeAt of
          Nothing -> arrival
          Just t  -> do
            let micros = ceiling (realToFrac (diffUTCTime t now) * 1_000_000 :: Double)
            void (timeout (max 1 (min (maxBound `div` 2) micros)) arrival)
        loop
      Attempt key Job{jobEvent} -> do
        result <- attemptSafely (dpDeliver prPath) jobEvent
        done   <- getCurrentTime
        changeAndTrace mgr pr do
          jobs <- readTVar (prJobs pr)
          case Map.lookup key jobs of
            Just j | not (isTerminal (jobState j)) -> do
              let st' = step (dpRetry prPath) done (jobState j) result
              writeTVar (prJobs pr) (Map.insert key j { jobState = st' } jobs)
              pure [(jobEvent, st')]
            _ -> pure []  -- cancelled while it ran
        loop

minimumMay :: Ord a => [a] -> Maybe a
minimumMay [] = Nothing
minimumMay xs = Just (minimum xs)

-- | One attempt. A synchronous exception from the path is a retryable
--   failure, not a crash of the worker; cancellation is rethrown. So is an
--   attempt that has no result after 'attemptDeadlineSecs': a path has one
--   worker, and an attempt that never returned would hold up every later
--   alarm of the path.
attemptSafely :: (AlarmEvent -> IO DeliveryResult) -> AlarmEvent -> IO DeliveryResult
attemptSafely deliver ev = do
  result <- timeout (attemptDeadlineSecs * 1_000_000) $
    deliver ev `catch` \(e :: SomeException) ->
      case fromException e :: Maybe SomeAsyncException of
        Just _  -> throwIO e
        Nothing -> pure (DeliveryFailed ("exception: " <> Text.pack (displayException e)) True)
  pure case result of
    Just r  -> r
    Nothing -> DeliveryFailed
      ("no result within " <> Text.pack (show attemptDeadlineSecs) <> " s") True

-- | How long one attempt may take, in seconds. Above the HTTP client's own
--   30 s for connecting and the answer's status line and headers.
attemptDeadlineSecs :: Int
attemptDeadlineSecs = 60

-- | Drop the finished escalations older than 'emKeepFinished', and the
--   oldest finished ones beyond the path's capacity; return what is left.
pruneFinished :: EscalationManager -> UTCTime -> PathRuntime -> STM (Map Word64 Job)
pruneFinished mgr now PathRuntime{prPath, prJobs} = do
  jobs <- readTVar prJobs
  let finished = sortOn fst [ (t, k) | (k, j) <- Map.toList jobs, Just t <- [finishedAt (jobState j)] ]
      (expired, kept) = span (\(t, _) -> diffUTCTime now t > emKeepFinished mgr) finished
      excess = take (length kept - dpCapacity prPath) kept
      drop'  = map snd (expired <> excess)
  if null drop'
    then pure jobs
    else do
      let jobs' = foldr Map.delete jobs drop'
      writeTVar prJobs jobs'
      pure jobs'

--------------------------------------------------------------------------------
-- Traces
--------------------------------------------------------------------------------

traceState :: EscalationManager -> DeliveryPath -> AlarmEvent -> EscalationState -> IO ()
traceState mgr DeliveryPath{dpName, dpRetry} ev = traceWith (emTracer mgr) . \case
  Escalating -> TracerAlarmEscalating
    { ttAlarmEscalatingConsumer = dpName
    , ttAlarmEscalatingEventId  = eventId ev
    , ttAlarmEscalatingRuleId   = unRuleId (ruleId ev)
    , ttAlarmEscalatingSeverity = severity ev
    }
  Retrying n _ reason -> TracerAlarmRetrying
    { ttAlarmRetryingConsumer    = dpName
    , ttAlarmRetryingEventId     = eventId ev
    , ttAlarmRetryingAttempt     = n
    , ttAlarmRetryingMaxAttempts = rpMaxAttempts dpRetry
    , ttAlarmRetryingBackoffSecs = realToFrac (backoffAfter dpRetry n)
    , ttAlarmRetryingReason      = reason
    }
  Delivered n _ -> TracerAlarmDelivered
    { ttAlarmDeliveredConsumer = dpName
    , ttAlarmDeliveredEventId  = eventId ev
    , ttAlarmDeliveredAttempts = n
    }
  PermanentlyFailed n _ reason -> TracerAlarmPermanentlyFailed
    { ttAlarmPermanentlyFailedConsumer = dpName
    , ttAlarmPermanentlyFailedEventId  = eventId ev
    , ttAlarmPermanentlyFailedAttempts = n
    , ttAlarmPermanentlyFailedReason   = reason
    }
  Cancelled n _ -> TracerAlarmCancelled
    { ttAlarmCancelledConsumer = dpName
    , ttAlarmCancelledEventId  = eventId ev
    , ttAlarmCancelledAttempts = n
    }
