{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The escalation state machine ('step') and the manager that runs it, with
--   scripted delivery paths: each attempt answers the next result of a list.
--   Waits are a few milliseconds, so the retries take no real time.
module Cardano.Tracer.Test.Alarms.EscalationTests
  ( tests
  ) where

import           Cardano.Logging (SeverityS (..), Trace, contramapM')
import           Cardano.Tracer.Configuration (AlarmsConsumerConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Consumers (AlarmConsumer (..), consumerFromConfig)
import           Cardano.Tracer.Handlers.Alarms.Escalation
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TracerTrace (..))

import           Control.Concurrent (threadDelay)
import           Control.Exception (bracket, throwIO)
import qualified Data.Aeson as Aeson
import           Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import           Data.List (sort)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime)
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime)

import           Test.Tasty
import           Test.Tasty.QuickCheck hiding (labels)

tests :: TestTree
tests = testGroup "Test.Alarms.Escalation"
  [ testGroup "state machine"
      [ testProperty "a terminal state is never left"                 propTerminalNeverLeft
      , testProperty "a non-retryable failure is final at once"       propNotRetryableIsFinal
      , testProperty "at most maxAttempts attempts, then final"       propBoundedAttempts
      , testProperty "the wait doubles and never exceeds maxBackoff"  propBackoff
      , testProperty "a retry is due after the backoff"               propRetryDue
      ]
  , testGroup "manager"
      [ testProperty "delivered at once"                    (once propDeliveredAtOnce)
      , testProperty "retrying, then delivered"             (once propRetriedThenDelivered)
      , testProperty "a client error is not retried"        (once propNotRetried)
      , testProperty "exhausted after maxAttempts"          (once propExhausted)
      , testProperty "an exception is a retryable failure"  (once propExceptionRetried)
      , testProperty "a full path refuses the alarm"        (once propQueueFull)
      , testProperty "paths are independent"                (once propPathsIndependent)
      , testProperty "a path only gets matching alarms"     (once propFilter)
      , testProperty "shutdown cancels with a trace"        (once propCancelled)
      , testProperty "finished escalations are dropped"     (once propKeepFinished)
      ]
  , testGroup "stdout path"
      [ testProperty "failPermanent: failed after one attempt"           (once propStdoutPermanent)
      , testProperty "failTransient: retried, exhausted after maxAttempts" (once propStdoutTransient)
      , testProperty "config: minimal entry and round trip"             (once propStdoutConfig)
      ]
  ]

--------------------------------------------------------------------------------
-- The state machine
--------------------------------------------------------------------------------

genPolicy :: Gen RetryPolicy
genPolicy = do
  attempts <- chooseInt (1, 12)
  initial  <- secs <$> chooseInt (1, 60)
  longest  <- secs <$> chooseInt (1, 600)
  pure (RetryPolicy attempts initial (max initial longest))
 where
  secs = fromIntegral

genResult :: Gen DeliveryResult
genResult = frequency
  [ (1, pure DeliverySucceeded)
  , (3, DeliveryFailed "server 503" <$> arbitrary)
  ]

genTerminal :: Gen EscalationState
genTerminal = do
  n <- chooseInt (0, 12)
  oneof
    [ pure (Delivered n t0)
    , pure (PermanentlyFailed n t0 "client 400")
    , pure (Cancelled n t0)
    ]

genOpen :: Gen EscalationState
genOpen = oneof
  [ pure Escalating
  , (\n -> Retrying n t0 "server 503") <$> chooseInt (1, 11)
  ]

t0 :: UTCTime
t0 = posixSecondsToUTCTime 1_766_000_000

propTerminalNeverLeft :: Property
propTerminalNeverLeft =
  forAll genPolicy \policy -> forAll genTerminal \st -> forAll genResult \r ->
    step policy t0 st r === st

propNotRetryableIsFinal :: Property
propNotRetryableIsFinal =
  forAll genPolicy \policy -> forAll genOpen \st ->
    step policy t0 st (DeliveryFailed "client 400" False)
      === PermanentlyFailed (attemptsMade st + 1) t0 "client 400"

-- | From 'Escalating', whatever the results, the escalation is final after
--   at most 'rpMaxAttempts' attempts, and only an attempt changes the count.
propBoundedAttempts :: Property
propBoundedAttempts =
  forAll genPolicy \policy ->
    forAll (vectorOf (rpMaxAttempts policy) genResult) \results ->
      let states   = scanl (step policy t0) Escalating results
          counts   = map attemptsMade states
      in conjoin
           [ counterexample (show states) (all isTerminal (drop (length states - 1) states))
           , counterexample (show counts) (all (<= rpMaxAttempts policy) counts)
           , counterexample "a state reached before the end is kept" $
               and [ s' == s | (s, s') <- zip states (drop 1 states), isTerminal s ]
           ]

propBackoff :: Property
propBackoff = forAll genPolicy \policy ->
  let waits = map (backoffAfter policy) [1 .. 40]
  in conjoin
       [ counterexample "first wait" $
           take 1 waits === [min (rpMaxBackoff policy) (rpInitialBackoff policy)]
       , counterexample "never above maxBackoff" (all (<= rpMaxBackoff policy) waits)
       , counterexample "never shorter than the one before" (and (zipWith (<=) waits (drop 1 waits)))
       , counterexample "reaches maxBackoff" (drop 39 waits === [rpMaxBackoff policy])
       ]

propRetryDue :: Property
propRetryDue = forAll genPolicy \policy -> forAll genOpen \st ->
  let n = attemptsMade st + 1
  in n < rpMaxAttempts policy ==>
       step policy t0 st (DeliveryFailed "server 503" True)
         === Retrying n (addUTCTime (backoffAfter policy n) t0) "server 503"

--------------------------------------------------------------------------------
-- The manager
--------------------------------------------------------------------------------

-- | Waits of 10 to 40 ms, three attempts.
fast :: RetryPolicy
fast = RetryPolicy 3 0.01 0.04

propDeliveredAtOnce :: Property
propDeliveredAtOnce = ioProperty do
  (path, calls) <- scripted "p" fast [DeliverySucceeded]
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    seen  <- traces
    n     <- calls
    pure $ conjoin
      [ map snd3 final === ["1"]
      , map (isDelivered 1 . thd3) final === [True]
      , kinds seen === ["escalating", "delivered"]
      , n === 1
      ]

propRetriedThenDelivered :: Property
propRetriedThenDelivered = ioProperty do
  (path, calls) <- scripted "p" fast [retryable, retryable, DeliverySucceeded]
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    seen  <- traces
    n     <- calls
    pure $ conjoin
      [ counterexample (show final) (map (isDelivered 3 . thd3) final === [True])
      , kinds seen === ["escalating", "retrying 1", "retrying 2", "delivered"]
      , n === 3
      ]

propNotRetried :: Property
propNotRetried = ioProperty do
  (path, calls) <- scripted "p" fast [DeliveryFailed "client 400" False, DeliverySucceeded]
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    threadDelay 100_000  -- no retry may follow
    seen  <- traces
    n     <- calls
    pure $ conjoin
      [ counterexample (show final) case map thd3 final of
          [PermanentlyFailed 1 _ "client 400"] -> True
          _                                    -> False
      , kinds seen === ["escalating", "failed"]
      , n === 1
      ]

propExhausted :: Property
propExhausted = ioProperty do
  (path, calls) <- scripted "p" fast [retryable]
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    threadDelay 100_000
    seen  <- traces
    n     <- calls
    pure $ conjoin
      [ counterexample (show final) case map thd3 final of
          [PermanentlyFailed 3 _ why] -> "exhausted after 3 attempts" `Text.isPrefixOf` why
          _                              -> False
      , kinds seen === ["escalating", "retrying 1", "retrying 2", "failed"]
      , n === 3
      ]

propExceptionRetried :: Property
propExceptionRetried = ioProperty do
  ref <- newIORef (0 :: Int)
  let path = (plainPath "p" fast) { dpDeliver = \_ -> do
                n <- atomicModifyIORef' ref \k -> (k + 1, k + 1)
                if n == 1 then throwIO (userError "boom") else pure DeliverySucceeded }
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    seen  <- traces
    pure $ conjoin
      [ counterexample (show final) (map (isDelivered 2 . thd3) final === [True])
      , kinds seen === ["escalating", "retrying 1", "delivered"]
      ]

-- | Capacity 1, and the first alarm's attempt does not end: the second one
--   is refused before any attempt.
propQueueFull :: Property
propQueueFull = ioProperty do
  let path = (plainPath "p" fast) { dpCapacity = 1, dpDeliver = const hang }
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    escalate mgr (event "2")
    seen <- traces
    pure $ conjoin
      [ kinds seen === ["escalating", "failed"]
      , counterexample (show seen) $ any (\case
          TracerAlarmPermanentlyFailed{ ttAlarmPermanentlyFailedEventId = "2"
                                      , ttAlarmPermanentlyFailedAttempts = 0
                                      , ttAlarmPermanentlyFailedReason   = "queue full" } -> True
          _ -> False) seen
      ]

propPathsIndependent :: Property
propPathsIndependent = ioProperty do
  (bad, _)  <- scripted "bad" fast [DeliveryFailed "client 401" False]
  (good, _) <- scripted "good" fast [DeliverySucceeded]
  withManager 3600 [bad, good] \mgr _ -> do
    escalate mgr (event "1")
    final <- awaitFinalN 2 mgr
    pure $ conjoin
      [ [ (p, isDelivered 1 st) | (p, _, st) <- final ] === [("bad", False), ("good", True)]
      ]

propFilter :: Property
propFilter = ioProperty do
  (path, calls) <- scripted "critical-only" fast [DeliverySucceeded]
  let onlyCritical = path { dpFilter = emptyAlarmFilter { afMinSeverity = Just Critical } }
  withManager 3600 [onlyCritical] \mgr _ -> do
    escalate mgr (event "warning") { severity = Warning }
    escalate mgr (event "critical") { severity = Critical }
    final <- awaitFinal mgr
    n     <- calls
    pure $ conjoin [ map snd3 final === ["critical"], n === 1 ]

-- | On "waiting", both alarms wait for a retry 10 s away; on "stuck", the
--   first alarm is held by an attempt that does not end and the second one
--   waits behind it. Shutdown cancels all four escalations, each with a
--   trace that says how many attempts were made.
propCancelled :: Property
propCancelled = ioProperty do
  (waiting, _) <- scripted "waiting" (RetryPolicy 5 10 10) [retryable]
  let stuck = (plainPath "stuck" fast) { dpDeliver = const hang }
  (tracer, traces) <- capturingTracer
  mgr <- newEscalationManager tracer 3600 [waiting, stuck]
  escalate mgr (event "1")
  escalate mgr (event "2")
  _ <- awaitStates mgr \sts -> length [ () | ("waiting", _, Retrying{}) <- sts ] == 2
  cancelEscalations mgr
  final <- escalationStates mgr
  seen  <- traces
  let cancelled = [ (c, e, n) | TracerAlarmCancelled c e n <- seen ]
  pure $ conjoin
    [ counterexample (show final) $ all (\case (_, _, Cancelled{}) -> True; _ -> False) final
    , counterexample (show cancelled) $
        sort cancelled === sort [("waiting", "1", 1), ("waiting", "2", 1), ("stuck", "1", 0), ("stuck", "2", 0)]
    ]

-- | A finished escalation is dropped once it is older than @keepFinished@
--   (here 50 ms). That it was escalated and delivered first is taken from
--   the traces: its state may be gone before a poll sees it. With an hour
--   to keep it, the same escalation is still held.
propKeepFinished :: Property
propKeepFinished = ioProperty do
  (short, _) <- scripted "p" fast [DeliverySucceeded]
  (long, _)  <- scripted "p" fast [DeliverySucceeded]
  dropped <- withManager 0.05 [short] \mgr traces -> do
    escalate mgr (event "1")
    seen <- awaitTraces traces (elem "delivered" . kinds)
    left <- awaitStates mgr null
    pure (kinds seen, left)
  kept <- withManager 3600 [long] \mgr traces -> do
    escalate mgr (event "1")
    _ <- awaitTraces traces (elem "delivered" . kinds)
    threadDelay 200_000  -- four times the other manager's keepFinished
    map snd3 <$> escalationStates mgr
  pure $ conjoin
    [ counterexample "the alarm must have been delivered" (fst dropped === ["escalating", "delivered"])
    , counterexample "its state must be dropped after keepFinished" (snd dropped === [])
    , counterexample "with a long keepFinished it is still held" (kept === ["1"])
    ]

-- | Poll the traces, for at most 5 s, until they satisfy @done@.
awaitTraces :: IO [TracerTrace] -> ([TracerTrace] -> Bool) -> IO [TracerTrace]
awaitTraces traces done = go (500 :: Int)
 where
  go k = do
    seen <- traces
    if done seen || k <= 0 then pure seen else threadDelay 10_000 >> go (k - 1)

--------------------------------------------------------------------------------
-- The stdout path, built from its configuration. Only failing attempts here:
-- a delivered one prints, and the smoke test checks that.
--------------------------------------------------------------------------------

propStdoutPermanent :: Property
propStdoutPermanent = ioProperty do
  path <- stdoutPath Nothing (Just True)
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    threadDelay 100_000
    seen  <- traces
    pure $ conjoin
      [ counterexample (show final) case map thd3 final of
          [PermanentlyFailed 1 _ why] -> "failPermanent" `Text.isInfixOf` why
          _                           -> False
      , kinds seen === ["escalating", "failed"]
      ]

-- | Five failures asked for, three attempts allowed ('fast').
propStdoutTransient :: Property
propStdoutTransient = ioProperty do
  path <- stdoutPath (Just 5) Nothing
  withManager 3600 [path] \mgr traces -> do
    escalate mgr (event "1")
    final <- awaitFinal mgr
    seen  <- traces
    pure $ conjoin
      [ counterexample (show final) case map thd3 final of
          [PermanentlyFailed 3 _ why] -> "failTransient" `Text.isInfixOf` why
          _                           -> False
      , kinds seen === ["escalating", "retrying 1", "retrying 2", "failed"]
      ]

propStdoutConfig :: Property
propStdoutConfig = conjoin
  [ Aeson.decode "{\"type\":\"stdout\",\"name\":\"trial\"}" === Just (stdoutConfig Nothing Nothing)
  , Aeson.decode (Aeson.encode full) === Just full
  , counterexample "the keys" $
      Aeson.decode "{\"type\":\"stdout\",\"name\":\"trial\",\"failTransient\":2,\"failPermanent\":true}"
        === Just (stdoutConfig (Just 2) (Just True))
  ]
 where
  full = stdoutConfig (Just 2) (Just False)

stdoutConfig :: Maybe Int -> Maybe Bool -> AlarmsConsumerConfig
stdoutConfig failTransient failPermanent = AlarmsConsumerStdout
  { acsName          = "trial"
  , acsEnabled       = Nothing
  , acsFilter        = Nothing
  , acsQueueCapacity = Nothing
  , acsRetry         = Nothing
  , acsFailTransient = failTransient
  , acsFailPermanent = failPermanent
  }

-- | A stdout path from its configuration, with the waits of 'fast'.
stdoutPath :: Maybe Int -> Maybe Bool -> IO DeliveryPath
stdoutPath failTransient failPermanent =
  consumerFromConfig (stdoutConfig failTransient failPermanent) >>= \case
    ConsumerPath p -> pure p { dpRetry = fast }
    ConsumerLog{}  -> fail "stdoutPath: not a delivery path"

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

retryable :: DeliveryResult
retryable = DeliveryFailed "server 503" True

-- | A path that answers the given results in turn (the last one repeats),
--   and the number of attempts made so far.
scripted :: Text -> RetryPolicy -> [DeliveryResult] -> IO (DeliveryPath, IO Int)
scripted name policy results = do
  ref <- newIORef (0 :: Int)
  let answer _ = do
        n <- atomicModifyIORef' ref \k -> (k + 1, k)
        pure (results !! min n (length results - 1))
  pure ((plainPath name policy) { dpDeliver = answer }, readIORef ref)

plainPath :: Text -> RetryPolicy -> DeliveryPath
plainPath name policy = DeliveryPath
  { dpKind     = "test"
  , dpName     = name
  , dpEnabled  = True
  , dpFilter   = emptyAlarmFilter
  , dpCapacity = 10
  , dpRetry    = policy
  , dpDeliver  = \_ -> pure DeliverySucceeded
  }

-- | An attempt that only ends when it is cancelled.
hang :: IO DeliveryResult
hang = threadDelay 600_000_000 >> pure DeliverySucceeded

withManager
  :: NominalDiffTime -> [DeliveryPath]
  -> (EscalationManager -> IO [TracerTrace] -> IO a) -> IO a
withManager keep paths action = do
  (tracer, traces) <- capturingTracer
  bracket (newEscalationManager tracer keep paths) cancelEscalations \mgr ->
    action mgr (settledTraces mgr traces)

-- | The traces, once every finished escalation the manager holds has its
--   final trace. The manager commits a state before it emits the trace, so
--   a test that has just seen the state may be ahead of the trace; this
--   waits for it, for at most 5 s. The traces of one path are in order, so
--   the earlier ones are there by then as well.
settledTraces :: EscalationManager -> IO [TracerTrace] -> IO [TracerTrace]
settledTraces mgr traces = go (500 :: Int)
 where
  go k = do
    finished <- length . filter (isTerminal . thd3) <$> escalationStates mgr
    seen     <- traces
    let final = length (filter (`elem` ["delivered", "failed", "cancelled"]) (kinds seen))
    if final >= finished || k <= 0 then pure seen else threadDelay 10_000 >> go (k - 1)

capturingTracer :: IO (Trace IO TracerTrace, IO [TracerTrace])
capturingTracer = do
  ref <- newIORef []
  let record = either (const (pure ())) (\t -> atomicModifyIORef' ref \ts -> (t : ts, ())) . snd
  pure (contramapM' record, reverse <$> readIORef (ref :: IORef [TracerTrace]))

-- | Poll the manager's states, for at most 5 s, until they satisfy @done@.
awaitStates
  :: EscalationManager -> ([(Text, AlarmId, EscalationState)] -> Bool)
  -> IO [(Text, AlarmId, EscalationState)]
awaitStates mgr done = go (500 :: Int)
 where
  go k = do
    sts <- escalationStates mgr
    if done sts || k <= 0 then pure sts else threadDelay 10_000 >> go (k - 1)

awaitFinal :: EscalationManager -> IO [(Text, AlarmId, EscalationState)]
awaitFinal = awaitFinalN 1

-- | Wait for at least @n@ escalations, all finished.
awaitFinalN :: Int -> EscalationManager -> IO [(Text, AlarmId, EscalationState)]
awaitFinalN n mgr = awaitStates mgr \sts -> length sts >= n && all (isTerminal . thd3) sts

isDelivered :: Int -> EscalationState -> Bool
isDelivered n = \case
  Delivered k _ -> k == n
  _             -> False

-- | The escalation traces in a short form.
kinds :: [TracerTrace] -> [Text]
kinds = concatMap \case
  TracerAlarmEscalating{}                          -> ["escalating"]
  TracerAlarmRetrying{ttAlarmRetryingAttempt = n}  -> ["retrying " <> Text.pack (show n)]
  TracerAlarmDelivered{}                           -> ["delivered"]
  TracerAlarmPermanentlyFailed{}                   -> ["failed"]
  TracerAlarmCancelled{}                           -> ["cancelled"]
  _                                                -> []

event :: AlarmId -> AlarmEvent
event eid = AlarmEvent
  { schemaVersion = 1
  , eventId       = eid
  , sourceEventId = "test:" <> eid
  , raisedAt      = t0
  , receivedAt    = t0
  , source        = AlarmSource "test"
  , ruleId        = RuleId "rule"
  , severity      = Error
  , summary       = "test alarm"
  , scope         = Map.empty
  , labels        = Map.empty
  , details       = Nothing
  }

snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b

thd3 :: (a, b, c) -> c
thd3 (_, _, c) = c
