{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The central alarm registry: static consumers (fixed at startup) sitting
-- on top of the append-only store. Mirrors the brainstorm design doc's
-- @AlarmRegistry@ sketch. Like
-- "Cardano.Tracer.Handlers.Alarms.Types"\/"...Store", this module never
-- imports "Cardano.Tracer.Environment".
module Cardano.Tracer.Handlers.Alarms.Registry
  ( AlarmRegistry
  , newAlarmRegistry
  , timeseriesQueryTimeoutSecs
  , shutdownAlarmRegistry
  , acceptEvent
  , rejectEvent
  , checkTraceObjectsForAlarms
  , readHistoryFiltered
  , runTimeseriesEvaluator
  , evaluateTimeseriesRule
  , evaluateTimeseriesRules
  , traceHistoryRead
  , lookupProducerCredential
  , lookupReaderCredential
  , openProducerCredential
  ) where

import           Cardano.Logging.Types (TraceObject)
import           Cardano.Timeseries.AsText (asText)
import           Cardano.Timeseries.Component (TimeseriesHandle, execute)
import           Cardano.Tracer.Configuration (AlarmsConfig (..), AlarmsEscalationConfig (..),
                   AlarmsLimitsConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Auth
import           Cardano.Tracer.Handlers.Alarms.Consumers
import           Cardano.Tracer.Handlers.Alarms.Escalation (EscalationManager, cancelEscalations,
                   escalate, newEscalationManager)
import           Cardano.Tracer.Handlers.Alarms.Store
import           Cardano.Tracer.Handlers.Alarms.TimeseriesRules
import           Cardano.Tracer.Handlers.Alarms.TraceRules (TraceAlarmRule, traceAlarmSource,
                   traceRuleFromConfig, traceRuleRequest)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TracerTrace (..), Trace, traceWith)

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.Async (async, link)
import           Control.Concurrent.MVar (MVar, newMVar, withMVar)
import           Control.DeepSeq (force)
import           Control.Exception (SomeAsyncException, SomeException, catch, displayException,
                   evaluate, fromException, throwIO)
import           Control.Monad (forever)
import           Data.Foldable (for_)
import           Data.Maybe (fromMaybe, isJust, mapMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (UTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Data.Word (Word64)
import           System.Timeout (timeout)

data AlarmRegistry = AlarmRegistry
  { arStore                        :: !AlarmStoreHandle
  , arConsumers                    :: ![AlarmConsumer]         -- ^ static, fixed at startup
  , arEscalation                   :: !EscalationManager
    -- ^ escalates every new alarm to the consumers that are delivery paths
  , arTraceRules                   :: ![TraceAlarmRule]
  , arTimeseriesRules              :: ![TimeseriesAlarmRule]
  , arTimeseriesStatePath          :: !(Maybe FilePath)
  , arTimeseriesQueryTimeoutSecs   :: !Word64
    -- ^ Hard cap (seconds) on one timeseries query, including the
    --   evaluation of its lazy result (see 'evaluateTimeseriesRule'). A
    --   query that overruns is abandoned and traced as an evaluation
    --   failure; the rule's series state is left untouched, so the next
    --   tick tries again.
  , arStateLock                    :: !(MVar ())
    -- ^ Serialises 'saveTimeseriesState': every rule's thread saves the
    --   state of all rules, through the same temporary file.
  , arAuth                         :: !AuthTables
  , arTracer                       :: !(Trace IO TracerTrace)
  }

-- | Default timeseries-query timeout when no 'alcTimeseriesQueryTimeoutSecs'
--   is configured. 10 s matches the chosen operator-facing default.
defaultTimeseriesQueryTimeoutSecs :: Word64
defaultTimeseriesQueryTimeoutSecs = 10

newAlarmRegistry :: Trace IO TracerTrace -> AlarmsConfig -> IO AlarmRegistry
newAlarmRegistry tracer AlarmsConfig
  { alRetention, alConsumers, alAuthentication, alLimits, alEscalation
  , alTraceRules, alTimeseriesRules, alTimeseriesStatePath
  } = do
  store      <- newAlarmStore alRetention
  authT      <- loadCredentials alAuthentication
  consumers  <- traverse consumerFromConfig alConsumers
  escalation <- newEscalationManager tracer
                  (fromIntegral (fromMaybe defaultKeepFinishedSecs
                                   (alEscalation >>= aecKeepFinishedSecs)))
                  (mapMaybe consumerPath consumers)
  tsRules   <- traverse timeseriesRuleFromConfig (fromMaybe [] alTimeseriesRules)
  for_ alTimeseriesStatePath \path -> do
    persisted <- loadTimeseriesState path
    seedRuleStates persisted tsRules
  stateLock <- newMVar ()
  let qTimeoutSecs =
        fromMaybe defaultTimeseriesQueryTimeoutSecs
          (alLimits >>= alcTimeseriesQueryTimeoutSecs)
  pure AlarmRegistry
    { arStore                        = store
    , arConsumers                    = consumers
    , arEscalation                   = escalation
    , arTraceRules                   = maybe [] (map traceRuleFromConfig) alTraceRules
    , arTimeseriesRules              = tsRules
    , arTimeseriesStatePath          = alTimeseriesStatePath
    , arTimeseriesQueryTimeoutSecs   = qTimeoutSecs
    , arStateLock                    = stateLock
    , arAuth                         = authT
    , arTracer                       = tracer
    }

-- | The cap on one timeseries query, in seconds: @limits.timeseriesQueryTimeoutSecs@,
--   10 by default.
timeseriesQueryTimeoutSecs :: AlarmRegistry -> Word64
timeseriesQueryTimeoutSecs = arTimeseriesQueryTimeoutSecs

-- | How long a finished escalation is kept when @escalation@ does not say.
defaultKeepFinishedSecs :: Word64
defaultKeepFinishedSecs = 3600

-- | Called when the tracer is about to stop: every unfinished escalation is
--   cancelled and traced as 'TracerAlarmCancelled'.
shutdownAlarmRegistry :: AlarmRegistry -> IO ()
shutdownAlarmRegistry = cancelEscalations . arEscalation

-- | Accept a (possibly duplicate) producer submission. On a genuinely new
--   event: insert into the store, trace it on the @log@ consumers, and
--   escalate it to the delivery paths (which never blocks: see
--   "Cardano.Tracer.Handlers.Alarms.Escalation"). On a replay of an already-accepted
--   @(source, sourceEventId)@: skip dispatch -- "does not dispatch it
--   twice", per the design doc.
acceptEvent :: AlarmRegistry -> AlarmSource -> IngressRequest -> IO (AlarmEvent, Bool)
acceptEvent registry src req = do
  receivedAt <- getCurrentTime
  (_cursor, ev, wasCreated) <- insertOrGetExisting (arStore registry) src receivedAt req
  if wasCreated
    then do
      traceWith (arTracer registry) TracerAlarmAccepted
        { ttAlarmAcceptedSource   = unAlarmSource src
        , ttAlarmAcceptedRuleId   = unRuleId (ruleId ev)
        , ttAlarmAcceptedSeverity = severity ev
        }
      for_ (arConsumers registry) \consumer -> dispatchLog (arTracer registry) consumer ev
      escalate (arEscalation registry) ev
    else
      traceWith (arTracer registry) TracerAlarmDuplicate
        { ttAlarmDuplicateSource        = unAlarmSource src
        , ttAlarmDuplicateSourceEventId = sourceEventId ev
        }
  pure (ev, wasCreated)

-- | Trace a rejected (invalid, unauthenticated, or oversized) ingress
--   request. Never goes through 'acceptEvent' -- a rejected request never
--   reaches the store.
rejectEvent :: AlarmRegistry -> Text -> IO ()
rejectEvent registry reason =
  traceWith (arTracer registry) TracerAlarmRejected { ttAlarmRejectedReason = reason }

-- | Check every received trace message against the configured trace
--   severity rules and submit each match through the normal 'acceptEvent'
--   path. Within a rule's suppression window, repeated matches share their
--   idempotency key, so 'acceptEvent' reports them as duplicates and
--   dispatches nothing.
checkTraceObjectsForAlarms :: AlarmRegistry -> Text -> [TraceObject] -> IO ()
checkTraceObjectsForAlarms registry nodeName traceObjects =
  for_ (arTraceRules registry) \rule ->
    for_ (mapMaybe (traceRuleRequest rule nodeName) traceObjects)
         (acceptEvent registry traceAlarmSource)

readHistoryFiltered :: AlarmRegistry -> Maybe AlarmCursor -> Int -> AlarmFilter -> IO [(AlarmCursor, AlarmEvent)]
readHistoryFiltered registry = readHistory (arStore registry)

-- | Emit a meta-trace recording a successful history read: which reader
--   credential fired it and how many events the response carried. Consumers
--   of the ingress path have 'TracerAlarmAccepted'/'TracerAlarmDuplicate';
--   this is the corresponding observability hook for the read path.
traceHistoryRead :: AlarmRegistry -> Text -> Int -> IO ()
traceHistoryRead registry readerName resultCount =
  traceWith (arTracer registry) TracerAlarmHistoryRead
    { ttAlarmHistoryReader      = readerName
    , ttAlarmHistoryResultCount = resultCount
    }

-- | Spawn one supervised thread per timeseries rule. Each ticks on the
--   rule's evaluateEverySecs interval and pushes any resulting alarms
--   through 'acceptEvent'.
runTimeseriesEvaluator :: AlarmRegistry -> TimeseriesHandle -> IO ()
runTimeseriesEvaluator registry tsHandle =
  for_ (arTimeseriesRules registry) \rule -> do
    a <- async (evaluatorLoop registry tsHandle rule)
    link a

evaluatorLoop :: AlarmRegistry -> TimeseriesHandle -> TimeseriesAlarmRule -> IO ()
evaluatorLoop registry tsHandle rule = forever $ do
  threadDelay (fromIntegral (tarEvaluateEvery rule) * 1_000_000)
  now <- getCurrentTime
  evaluateTimeseriesRule registry tsHandle now rule

-- | Evaluate one rule at an explicit timestamp: run its query against
--   the store, decode the samples, advance the per-series state
--   machines, and push any resulting alarms through 'acceptEvent'.
--   A query that runs longer than 'timeseriesQueryTimeoutSecs', query
--   and shape failures, exceptions, and a state file that cannot be
--   written are traced as evaluation failures, never published as alarms
--   and never thrown: the evaluator thread is 'link'ed to the main thread,
--   so an escaping exception would stop @cardano-tracer@. The evaluation
--   time is an argument (rather than 'getCurrentTime') so tests can drive
--   rules deterministically; the production 'evaluatorLoop' passes the
--   current time.
evaluateTimeseriesRule :: AlarmRegistry -> TimeseriesHandle -> UTCTime -> TimeseriesAlarmRule -> IO ()
evaluateTimeseriesRule registry tsHandle now rule =
  traceFailures failed "evaluation failed: " do
    -- 'execute' evaluates the query to weak head normal form (its package
    -- is compiled with Strict). The result is forced fully inside the
    -- timeout as well, so no part of the query's work can run on after
    -- the timeout has returned.
    outcome <- timeout (fromIntegral timeoutSecs * 1_000_000) $
      execute tsHandle (round (utcTimeToPOSIXSeconds now * 1000)) (tarQuery rule)
        >>= traverse (evaluate . force)
    case outcome of
      Nothing ->
        failed ("query timed out after " <> Text.pack (show timeoutSecs) <> " s")
      Just (Left err) ->
        failed (asText err)
      Just (Right val) -> case decodeSamples val of
        Nothing -> failed "unexpected value shape from query"
        Just samples -> do
          reqs <- evaluateOnce rule now samples
          for_ reqs (acceptEvent registry timeseriesAlarmSource)
          for_ (arTimeseriesStatePath registry) \path ->
            traceFailures failed ("cannot save the state to " <> Text.pack path <> ": ") $
              withMVar (arStateLock registry) \() ->
                saveTimeseriesState path (arTimeseriesRules registry)
 where
  failed :: Text -> IO ()
  failed reason =
    traceWith (arTracer registry) TracerAlarmTimeseriesEvalFailed
      { ttAlarmTimeseriesEvalFailedRule   = unRuleId (tarRuleId rule)
      , ttAlarmTimeseriesEvalFailedReason = reason
      }

  timeoutSecs :: Word64
  timeoutSecs = arTimeseriesQueryTimeoutSecs registry

-- | Run an action, and report a synchronous exception through the given
--   function, prefixed with a context, instead of letting it escape.
--   Asynchronous exceptions (cancellation, shutdown) are rethrown.
traceFailures :: (Text -> IO ()) -> Text -> IO () -> IO ()
traceFailures report context action = action `catch` handler
 where
  handler :: SomeException -> IO ()
  handler e
    | isJust (fromException e :: Maybe SomeAsyncException) = throwIO e
    | otherwise = report (context <> Text.pack (displayException e))

-- | Evaluate every configured timeseries rule once at the given
--   timestamp.
evaluateTimeseriesRules :: AlarmRegistry -> TimeseriesHandle -> UTCTime -> IO ()
evaluateTimeseriesRules registry tsHandle now =
  for_ (arTimeseriesRules registry) (evaluateTimeseriesRule registry tsHandle now)

lookupProducerCredential :: AlarmRegistry -> Text -> Maybe ProducerCredential
lookupProducerCredential registry = lookupProducer (arAuth registry)

lookupReaderCredential :: AlarmRegistry -> Text -> Maybe ReaderCredential
lookupReaderCredential registry = lookupReader (arAuth registry)

-- | The open (tokenless) producer credential, if one is configured. Only
--   for use when an ingress request carries no @Authorization@ header at
--   all -- see 'Cardano.Tracer.Handlers.Alarms.Server.handleIngress'.
openProducerCredential :: AlarmRegistry -> Maybe ProducerCredential
openProducerCredential registry = openProducer (arAuth registry)
