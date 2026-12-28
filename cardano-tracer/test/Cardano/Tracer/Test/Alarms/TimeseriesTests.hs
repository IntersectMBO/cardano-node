{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Level-1 tests for timeseries alarm rules, in the sense of
-- @cardano-tracer/docs/timeseries-alarm-testing.md@: samples inserted at
-- fixed timestamps, rules evaluated at fixed instants via
-- 'evaluateTimeseriesRules'. Each rule runs with quiet data and with
-- alarming data, and a rule that fails to evaluate fails the test.
-- Exercises query execution, sample decoding, the per-series @for@ state
-- machine, registry ingress, the query timeout, the state file, and
-- history readback.
module Cardano.Tracer.Test.Alarms.TimeseriesTests
  ( tests
  ) where

import           Cardano.Logging (SeverityF (..), SeverityS (..), Trace, contramapM')
import           Cardano.Timeseries.API (Config (..), Tree)
import           Cardano.Timeseries.Component (TimeseriesConfig (..), TimeseriesHandle)
import qualified Cardano.Timeseries.Component as Timeseries
import           Cardano.Tracer.Configuration
import           Cardano.Tracer.Handlers.Alarms.Registry
import           Cardano.Tracer.Handlers.Alarms.TimeseriesRules (SamplePoint (..), SeriesKey (..),
                   TimeseriesAlarmRule, loadTimeseriesState, ruleRequests,
                   timeseriesRuleFromConfig)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TraceBundle (..), TracerTrace (..), mkTraceBundle)

import           Control.Concurrent.Async (forConcurrently_)
import           Control.Exception (bracket)
import           Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import           Data.Foldable (for_)
import           Data.IORef (atomicModifyIORef', newIORef, readIORef)
import           Data.List (foldl', nub)
import qualified Data.Map.Strict as Map
import           Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Time.Clock (UTCTime)
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import           Data.Word (Word64)
import           System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import           System.IO (hClose, openTempFile)

import           Test.Tasty
import           Test.Tasty.QuickCheck hiding (labels)

-- The first three rules come from the Grafana catalogue in
-- @cardano-tracer/docs/grafana-alerts-as-timeseries-rules.md@; kes-low,
-- density-quantile and block-slot-lag from
-- @bench/cardano-timeseries-io/examples/query*.txt@.
tests :: TestTree
tests = testGroup "Test.Alarms.Timeseries"
  [ testGroup "mempool-high"
      [ testProperty "mempool below threshold raises no alarm"          propMempoolQuiet
      , testProperty "sustained high mempool raises exactly one alarm"  propMempoolAlarm
      ]
  , testGroup "blockheight-unchanged"
      [ testProperty "growing chain raises no alarm"                    propBlockheightQuiet
      , testProperty "stalled blockheight raises exactly one alarm"     propBlockheightAlarm
      ]
  , testGroup "high-ping-latency"
      [ testProperty "latency spike shorter than for raises no alarm"   propPingQuiet
      , testProperty "a dip below the threshold resets the for clock"   propPingDipResets
      , testProperty "sustained high latency raises exactly one alarm"  propPingAlarm
      ]
  , testGroup "state file"
      [ testProperty "an unwritable state path is traced, not thrown"   propStateSaveFailureTraced
      , testProperty "concurrent saves of two rules do not fail"        propConcurrentStateSaves
      , testProperty "a restart with the saved state raises no alarm again" propStateSurvivesRestart
      , testProperty "a state file that cannot be read is no state"     propUnreadableStateIsNoState
      ]
  , testGroup "series state machine (ruleRequests)"
      [ testProperty "the state holds exactly the series true at the last evaluation" propSeriesStateBound
      , testProperty "repeatEverySecs raises a reminder at each interval" propRepeatEvery
      , testProperty "a series that clears and holds again raises a new alarm" propFlapping
      , testProperty "a series that flaps faster than forSecs raises none" propFlappingBelowFor
      ]
  , testGroup "query timeout"
      [ testProperty "a timed-out query is traced and raises no alarm"  propTimedOutQueryTraced
      , testProperty "a slow query is abandoned at the timeout"         propSlowQueryCut
      , testProperty "the timeout comes from limits, default 10 s"      propQueryTimeoutConfigured
      ]
  -- Key Evolving Signatures.
  -- remainingKESPeriods_int now <= 42
  , testGroup "kes-low (QuickCheck-generated multi-node scenarios)"
      [ testProperty "all nodes above threshold raises no alarm"        propKesQuiet
      , testProperty "exactly the nodes at or below threshold alarm"    propKesAlarm
      ]
  -- 100 * quantile_by ("node_name") 0.2 (20 * density_real now) < 42
  , testGroup "density-quantile (SRE query11: 0.2-quantile by node_name)"
      [ testProperty "all densities high raises no alarm"               propDensityQuiet
      , testProperty "all densities low raises one alarm per node"      propDensityAlarm
      ]
  -- let maxBlock = max (blockNum_int now) in
  -- let maxSlot  = max (slotNum_int  now) in
  -- let block = map (\x -> abs (maxBlock - x) > 42) (blockNum_int now) in
  -- let slot  = map (\x -> abs (maxSlot  - x) < 42) (slotNum_int  now) in
  -- map (\p -> fst p) (filter (\x -> fst x && !(snd x)) (join block slot))
  , testGroup "block-slot-lag (SRE query1: block lag AND slot lag)"
      [ testProperty "all nodes tracking leader raises no alarm"        propLagQuiet
      , testProperty "one node behind on both raises exactly one alarm" propLagAlarm
      ]
  ]

--------------------------------------------------------------------------------
-- Fixture
--------------------------------------------------------------------------------

-- | Base timestamp (ms). Must stay above the Tree store's 300 s window
--   or the 'Word64' arithmetic underflows.
t0 :: Word64
t0 = 1_700_000_000_000

-- | Label shape matches "Cardano.Tracer.Acceptors.Utils".
testSeries :: Set.Set (Text, Text)
testSeries = Set.fromList [("node_name", "node-1")]

-- | The pruner compares against the real wall clock, so the retention
--   window must be large enough that its cutoff (now - retention) stays
--   below the fixed 2023-era sample timestamps, but small enough that the
--   'Word64' subtraction cannot wrap. 10^12 ms (~32 years) satisfies both
--   until about 2055. The pruning period must be 'Just': with 'Nothing'
--   the pruner parks forever on an MVar, and once the abandoned handle
--   becomes garbage the RTS deadlock detector kills it, rethrowing through
--   'link' into whatever test runs later.
testTimeseriesConfig :: TimeseriesConfig
testTimeseriesConfig = TimeseriesConfig
  { retentionMillis     = 1_000_000_000_000
  , pruningPeriodMillis = Just (24 * 60 * 60 * 1000)
  , interpCfg           = Config { defaultRangeSamplingRateMillis = 15_000 }
  }

mkAlarmsConfig :: AlarmsTimeseriesRuleConfig -> AlarmsConfig
mkAlarmsConfig rule = AlarmsConfig
  { alEndpoint          = Endpoint "127.0.0.1" 0 Nothing
  , alAllowOpenProducer = Just True
  , alAllowHttp         = Just True
  , alRetention         = AlarmsRetentionConfig Nothing Nothing
  , alLimits            = Nothing
  , alEscalation        = Nothing
  , alAuthentication    = AlarmsAuthConfig [] []
  , alConsumers         = []
  , alTraceRules      = Nothing
  , alTimeseriesRules = Just [rule]
  , alTimeseriesStatePath = Nothing
  }

-- | Round @k@ evaluates at @t0 + 30k@ seconds.
roundTime :: Word64 -> UTCTime
roundTime k = posixSecondsToUTCTime (fromIntegral (t0 `div` 1000 + 30 * k))

samplesEvery30s :: Word64 -> (Word64 -> Double) -> [(Word64, Double)]
samplesEvery30s count valueAt = [ (i * 30_000, valueAt i) | i <- [0 .. count - 1] ]

-- | Insert all samples up front (queries look backward, so late samples
--   are invisible to early rounds), evaluate at rounds @1..rounds@, and
--   return the history. Round 0 is skipped because @rate@ has no value
--   at a single-point window.
runScenario
  :: AlarmsTimeseriesRuleConfig
  -> Text                    -- ^ metric name
  -> [(Word64, Double)]      -- ^ samples: (ms after 't0', value)
  -> Word64                  -- ^ number of 30 s evaluation rounds
  -> IO [(AlarmCursor, AlarmEvent)]
runScenario rule metric samples rounds = do
  (tracer, evalFailures) <- capturingTracer
  events <- runScenarioWith tracer (mkAlarmsConfig rule) metric samples rounds
  failOnEvalFailures evalFailures
  pure events

-- | Several nodes, one sample each at 't0' + 1 s, one evaluation round.
runNodesScenario
  :: AlarmsTimeseriesRuleConfig
  -> [(Text, [(Text, Double)])]   -- ^ (node_name, metric samples)
  -> IO [(AlarmCursor, AlarmEvent)]
runNodesScenario rule nodes = do
  (tracer, evalFailures) <- capturingTracer
  handle   <- Timeseries.create @(Tree Double) mempty (Just testTimeseriesConfig)
  registry <- newAlarmRegistry tracer (mkAlarmsConfig rule)
  for_ nodes \(nm, metrics) ->
    Timeseries.insert handle (Set.singleton ("node_name", nm)) (t0 + 1_000) metrics
  evaluateTimeseriesRules registry handle (roundTime 1)
  failOnEvalFailures evalFailures
  readHistoryFiltered registry Nothing 100 emptyAlarmFilter

-- | A query that fails to evaluate raises no alarm, so without this every
--   "no alarm" property would pass for a broken query.
failOnEvalFailures :: IO [Text] -> IO ()
failOnEvalFailures evalFailures = do
  failures <- evalFailures
  unless (null failures) $
    fail ("the rule failed to evaluate: " <> show failures)

runScenarioWith
  :: Trace IO TracerTrace -> AlarmsConfig -> Text -> [(Word64, Double)] -> Word64
  -> IO [(AlarmCursor, AlarmEvent)]
runScenarioWith tracer cfg metric samples rounds = do
  (handle, registry) <- setupScenario tracer cfg metric samples
  for_ [1 .. rounds] (evaluateTimeseriesRules registry handle . roundTime)
  readHistoryFiltered registry Nothing 100 emptyAlarmFilter

setupScenario
  :: Trace IO TracerTrace -> AlarmsConfig -> Text -> [(Word64, Double)]
  -> IO (TimeseriesHandle, AlarmRegistry)
setupScenario tracer cfg metric samples = do
  -- A silent timeseries tracer: the real one prints every query to stdout.
  handle   <- Timeseries.create @(Tree Double) mempty (Just testTimeseriesConfig)
  registry <- newAlarmRegistry tracer cfg
  for_ samples \(offset, value) ->
    Timeseries.insert handle testSeries (t0 + offset) [(metric, value)]
  pure (handle, registry)

-- | Capture every message; return a reader for the eval-failure reasons.
capturingTracer :: IO (Trace IO TracerTrace, IO [Text])
capturingTracer = do
  ref <- newIORef []
  let record = either (const (pure ())) (\t -> atomicModifyIORef' ref \ts -> (t : ts, ())) . snd
      evalFailures = do
        traced <- readIORef ref
        pure [ why
             | TracerAlarmTimeseriesEvalFailed{ttAlarmTimeseriesEvalFailedReason = why}
                 <- reverse traced ]
  pure (contramapM' record, evalFailures)

--------------------------------------------------------------------------------
-- Assertions
--------------------------------------------------------------------------------

expectNoAlarm :: [(AlarmCursor, AlarmEvent)] -> Property
expectNoAlarm events =
  counterexample 
    ("unexpected alarms: " <> show (map snd events))
    (length events === 0)

-- | Exactly one alarm, carrying the rule id, severity, source, series
--   label, and a per-series source event id.
expectOneAlarm :: AlarmsTimeseriesRuleConfig -> [(AlarmCursor, AlarmEvent)] -> Property
expectOneAlarm rule = \case
  [(_, ev)] -> conjoin
    [ counterexample "ruleId"   (ruleId ev   === RuleId (atsRuleId rule))
    , counterexample "severity" (severity ev === unAlarmSeverity (atsSeverity rule))
    , counterexample "source"   (source ev   === AlarmSource "timeseries")
    , counterexample "summary"  (Just (summary ev) === atsSummary rule)
    , counterexample "node_name label"
        (Map.lookup "node_name" (labels ev) === Just "node-1")
    , counterexample ("sourceEventId: " <> show (sourceEventId ev))
        (property (("ts:" <> atsRuleId rule <> ":node_name=node-1:")
                     `Text.isPrefixOf` sourceEventId ev))
    ]
  events -> counterexample 
    ("expected exactly one alarm, got: " <> show (map snd events))
    (property False)

--------------------------------------------------------------------------------
-- mempool-high: instant threshold
--------------------------------------------------------------------------------

-- | Catalogue rule @cardano_node_mempool_high@. Bare metrics are
--   functions of time, hence the applied @now@.
mempoolRule :: AlarmsTimeseriesRuleConfig
mempoolRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "mempool-high"
  , atsSummary       = Just "More than 200 transactions in mempool for over 10 minutes"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = "cardano_node_metrics_txsInMempool_int now > 200"
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Just 600
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

mempoolMetric :: Text
mempoolMetric = "cardano_node_metrics_txsInMempool_int"

-- | Mempool stays between 120 and 180, never crossing the 200 threshold.
propMempoolQuiet :: Property
propMempoolQuiet = once $ ioProperty do
  events <- runScenario mempoolRule mempoolMetric
              (samplesEvery30s 25 \i -> 120 + fromIntegral (i `mod` 3) * 30)
              24
  pure (expectNoAlarm events)

-- | Mempool at 250 throughout; @for@=600s fires at round 21 and the
--   extra rounds verify the edge publishes only once.
propMempoolAlarm :: Property
propMempoolAlarm = once $ ioProperty do
  events <- runScenario mempoolRule mempoolMetric
              (samplesEvery30s 25 (const 250))
              24
  pure (expectOneAlarm mempoolRule events)

--------------------------------------------------------------------------------
-- blockheight-unchanged: rate over a range window
--------------------------------------------------------------------------------

-- | Catalogue rule @cardano_node_blockheight_unchanged@. Range form
--   takes no applied @now@; @==0@ keeps series flat over the window.
blockheightRule :: AlarmsTimeseriesRuleConfig
blockheightRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "blockheight-unchanged"
  , atsSummary       = Just "Blockheight unchanged for more than 7 minutes"
  , atsSeverity      = AlarmSeverity Critical
  , atsQuery         = "rate (cardano_node_metrics_blockNum_int[now - 5m; now]) == 0"
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Just 120
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

blockheightMetric :: Text
blockheightMetric = "cardano_node_metrics_blockNum_int"

-- | Chain grows one block per sample; rate stays positive.
propBlockheightQuiet :: Property
propBlockheightQuiet = once $ ioProperty do
  events <- runScenario blockheightRule blockheightMetric
              (samplesEvery30s 17 \i -> 1000 + fromIntegral i)
              16
  pure (expectNoAlarm events)

-- | Block height flat throughout; @for@=120s fires at round 5.
propBlockheightAlarm :: Property
propBlockheightAlarm = once $ ioProperty do
  events <- runScenario blockheightRule blockheightMetric
              (samplesEvery30s 17 (const 1000))
              16
  pure (expectOneAlarm blockheightRule events)

--------------------------------------------------------------------------------
-- high-ping-latency: avg_over_time over a range window
--------------------------------------------------------------------------------

-- | Catalogue rule @high_cardano_ping_latency@.
pingRule :: AlarmsTimeseriesRuleConfig
pingRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "high-ping-latency"
  , atsSummary       = Just "Average node ping latency above 500 ms"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = "avg_over_time (netdata_statsd_cardano_node_ping_latency_ms_gauge_value_average[now - 5m; now]) > 500"
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Just 3600
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

pingMetric :: Text
pingMetric = "netdata_statsd_cardano_node_ping_latency_ms_gauge_value_average"

-- | A 10 min latency spike, then recovery. Too short for @for@=60 min.
propPingQuiet :: Property
propPingQuiet = once $ ioProperty do
  events <- runScenario pingRule pingMetric
              (samplesEvery30s 61 \i -> if i < 20 then 600 else 100)
              60
  pure (expectNoAlarm events)

-- | 40 min high, a 5 min dip, 40 min high again: 80 min above the
--   threshold in total, but never 60 min in a row. The dip must reset the
--   pending state; an evaluator that kept counting from the first spike
--   would publish around round 121.
propPingDipResets :: Property
propPingDipResets = once $ ioProperty do
  events <- runScenario pingRule pingMetric
              (samplesEvery30s 171 \i -> if i < 80 || i >= 90 then 600 else 100)
              170
  pure (expectNoAlarm events)

-- | Latency sits at 800 ms for 62 min; @for@=3600s fires at round 121.
propPingAlarm :: Property
propPingAlarm = once $ ioProperty do
  events <- runScenario pingRule pingMetric
              (samplesEvery30s 125 (const 800))
              124
  pure (expectOneAlarm pingRule events)

--------------------------------------------------------------------------------
-- State file
--------------------------------------------------------------------------------

-- | An unwritable state path must not kill the evaluator: alarm still
--   fires, failed saves are traced.
propStateSaveFailureTraced :: Property
propStateSaveFailureTraced = once $ ioProperty do
  (tracer, evalFailures) <- capturingTracer
  let cfg = (mkAlarmsConfig mempoolRule)
              { alTimeseriesStatePath = Just "/nonexistent/cardano-tracer-test/state.json" }
  events   <- runScenarioWith tracer cfg mempoolMetric (samplesEvery30s 25 (const 250)) 24
  failures <- evalFailures
  pure $ conjoin
    [ expectOneAlarm mempoolRule events
    , counterexample "the failed saves must be traced" (not (null failures))
    , counterexample ("unexpected failures: " <> show failures)
        (all ("cannot save the state to " `Text.isPrefixOf`) failures)
    ]

-- | Rules share one state file. Concurrent saves must not race, and the
--   file must end up holding both rules.
propConcurrentStateSaves :: Property
propConcurrentStateSaves = once $ ioProperty $ withStatePath \path -> do
  (tracer, evalFailures) <- capturingTracer
  let cfg = (mkAlarmsConfig mempoolRule)
              { alTimeseriesRules     = Just [mempoolRule, mempoolRule { atsRuleId = "mempool-high-2" }]
              , alTimeseriesStatePath = Just path
              }
  (handle, registry) <- setupScenario tracer cfg mempoolMetric (samplesEvery30s 25 (const 250))
  forConcurrently_ [1 .. 4 :: Int] \_ ->
    for_ [1 .. 24] (evaluateTimeseriesRules registry handle . roundTime)
  failures <- evalFailures
  saved    <- Aeson.decodeFileStrict path :: IO (Maybe (Map.Map Text Aeson.Value))
  pure $ conjoin
    [ counterexample ("unexpected failures: " <> show failures) (null failures)
    , (Map.keys <$> saved) === Just ["mempool-high", "mempool-high-2"]
    ]

-- | Fresh temp path, removed on exit.
withStatePath :: (FilePath -> IO a) -> IO a
withStatePath = bracket acquire release
 where
  acquire = do
    tmpDir      <- getTemporaryDirectory
    (path, hdl) <- openTempFile tmpDir "alarm-timeseries-state.json"
    hClose hdl
    removeFile path
    pure path
  release path = do
    exists <- doesFileExist path
    when exists (removeFile path)

-- | The rule's state survives a restart: a second registry, built from
--   the same configuration, reads the state file and does not raise the
--   alarm of a condition that still holds. Without the file it does, once
--   @forSecs@ has passed again.
propStateSurvivesRestart :: Property
propStateSurvivesRestart = once $ ioProperty $ withStatePath \path -> do
  (tracer, evalFailures) <- capturingTracer
  let withState = (mkAlarmsConfig mempoolRule) { alTimeseriesStatePath = Just path }
      evaluate registry handle ks = for_ ks (evaluateTimeseriesRules registry handle . roundTime)
      history registry = readHistoryFiltered registry Nothing 100 emptyAlarmFilter
  (handle, firstRun) <- setupScenario tracer withState mempoolMetric (samplesEvery30s 60 (const 250))
  evaluate firstRun handle [1 .. 24]
  before    <- history firstRun
  restarted <- newAlarmRegistry tracer withState
  evaluate restarted handle [25 .. 50]
  later     <- history restarted
  forgetful <- newAlarmRegistry tracer (mkAlarmsConfig mempoolRule)
  evaluate forgetful handle [25 .. 50]
  control   <- history forgetful
  failures  <- evalFailures
  pure $ conjoin
    [ counterexample "the first run" (expectOneAlarm mempoolRule before)
    , counterexample "after a restart with the saved state" (expectNoAlarm later)
    , counterexample "after a restart without it, the alarm is raised again"
        (expectOneAlarm mempoolRule control)
    , counterexample ("unexpected failures: " <> show failures) (null failures)
    ]

-- | A state file that is not what the tracer wrote is treated as no
--   state, as a missing one is.
propUnreadableStateIsNoState :: Property
propUnreadableStateIsNoState = once $ ioProperty $ withStatePath \path -> do
  missing <- loadTimeseriesState path
  writeFile path "{ this is not the state"
  garbage <- loadTimeseriesState path
  writeFile path "{\"mempool-high\": 7}"
  otherShape <- loadTimeseriesState path
  pure $ conjoin
    [ missing    === Map.empty
    , garbage    === Map.empty
    , otherShape === Map.empty
    ]

--------------------------------------------------------------------------------
-- The series state machine, driven directly
--------------------------------------------------------------------------------

stateRule :: Word64 -> Maybe Word64 -> AlarmsTimeseriesRuleConfig
stateRule forSecs repeatSecs = mempoolRule
  { atsRuleId          = "state-machine"
  , atsForSecs         = Just forSecs
  , atsRepeatEverySecs = repeatSecs
  }

sampleOf :: Text -> Bool -> SamplePoint
sampleOf node = SamplePoint (Map.singleton "node_name" node)

keyOf :: Text -> SeriesKey
keyOf node = SeriesKey ("node_name=" <> node)

-- | Evaluate the rounds one after the other, 30 s apart, from an empty
--   state; return the final state's keys and the source event ids of the
--   alarms of each round.
runRounds :: TimeseriesAlarmRule -> [[SamplePoint]] -> (Set.Set SeriesKey, [[Text]])
runRounds rule rounds = (Map.keysSet final, reverse raised)
 where
  (final, raised) = foldl' step (Map.empty, []) (zip [1 ..] rounds)
  step (state, acc) (k, samples) =
    let (state', reqs) = ruleRequests rule (roundTime k) samples state
    in (state', map irSourceEventId reqs : acc)

-- | The bound on the rule state: whatever was evaluated before, the state
--   holds a series if and only if it was true at the last evaluation. A
--   series that turned false, or that is no longer in the result, is
--   dropped, so the state cannot grow beyond the series of one result.
propSeriesStateBound :: Property
propSeriesStateBound =
  forAll (elements [0, 30, 60, 600]) \forSecs ->
  forAll (elements [Nothing, Just 30, Just 90]) \repeatSecs ->
  forAll (listOf1 genRound) \rounds -> ioProperty do
    rule <- timeseriesRuleFromConfig (stateRule forSecs repeatSecs)
    let (keys, _)  = runRounds rule (map (map (uncurry sampleOf)) rounds)
        trueAtLast = Set.fromList [ keyOf node | (node, True) <- last rounds ]
    pure $ counterexample (show rounds) $
      keys === trueAtLast
 where
  -- Each of five series is absent, false or true in a round.
  genRound :: Gen [(Text, Bool)]
  genRound = concat <$> traverse
    (\node -> frequency [ (1, pure []), (1, pure [(node, False)]), (2, pure [(node, True)]) ])
    ["a", "b", "c", "d", "e"]

-- | While the condition holds, a rule with @repeatEverySecs: 90@ raises
--   the first alarm and a reminder every third round (the rounds are 30 s
--   apart); without @repeatEverySecs@ it raises the first alarm only.
propRepeatEvery :: Property
propRepeatEvery = once $ ioProperty do
  repeating <- timeseriesRuleFromConfig (stateRule 0 (Just 90))
  once'     <- timeseriesRuleFromConfig (stateRule 0 Nothing)
  let holding         = replicate 10 [sampleOf "a" True]
      (_, reminders)  = runRounds repeating holding
      (_, noRepeat)   = runRounds once' holding
  pure $ conjoin
    [ counterexample (show reminders) $
        map length reminders === [1, 0, 0, 1, 0, 0, 1, 0, 0, 1]
    , counterexample "each reminder is an alarm of its own"
        (let ids = concat reminders in nub ids === ids)
    , map length noRepeat === [1, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    ]

-- | Edge-triggered: each time the condition holds again after it cleared,
--   or after the series was missing, a new alarm is raised.
propFlapping :: Property
propFlapping = once $ ioProperty do
  rule <- timeseriesRuleFromConfig (stateRule 0 Nothing)
  let rounds = [ [sampleOf "a" True], [sampleOf "a" False], [sampleOf "a" True]
               , [], [sampleOf "a" True], [sampleOf "a" True] ]
      (_, raised) = runRounds rule rounds
  pure $ conjoin
    [ map length raised === [1, 0, 1, 0, 1, 0]
    , counterexample "three alarms, three source event ids"
        (length (nub (concat raised)) === 3)
    ]

-- | With @forSecs: 60@ a series that is true in every other round (30 s
--   apart) never holds for long enough: clearing resets the wait.
propFlappingBelowFor :: Property
propFlappingBelowFor = once $ ioProperty do
  rule <- timeseriesRuleFromConfig (stateRule 60 Nothing)
  let flapping = take 20 (cycle [[sampleOf "a" True], [sampleOf "a" False]])
      steady   = replicate 4 [sampleOf "a" True]
  pure $ conjoin
    [ counterexample "flapping" (concat (snd (runRounds rule flapping)) === [])
    , counterexample "steady: pending in rounds 1 and 2, raised in round 3"
        (map length (snd (runRounds rule steady)) === [0, 0, 1, 0])
    ]

--------------------------------------------------------------------------------
-- Query timeout
--------------------------------------------------------------------------------

-- | With a zero timeout the query never runs: the rule traces the timeout
--   and raises no alarm, although the same data raises one with the
--   default timeout. ('wellFormed' does not accept 0; the registry is
--   built directly here.)
propTimedOutQueryTraced :: Property
propTimedOutQueryTraced = once $ ioProperty do
  let run timeoutSecs = do
        (tracer, evalFailures) <- capturingTracer
        (handle, registry) <-
          setupScenario tracer (withQueryTimeout timeoutSecs (mkAlarmsConfig (kesRuleWith 42)))
            kesMetric [(1_000, 7)]
        evaluateTimeseriesRules registry handle (roundTime 1)
        (,) <$> readHistoryFiltered registry Nothing 100 emptyAlarmFilter <*> evalFailures
  (timedOut, failures) <- run (Just 0)
  (control, _)         <- run Nothing
  pure $ conjoin
    [ expectNoAlarm timedOut
    , failures === ["query timed out after 0 s"]
    , counterexample "without the timeout the same data raises the alarm"
        (length control === 1)
    ]

withQueryTimeout :: Maybe Word64 -> AlarmsConfig -> AlarmsConfig
withQueryTimeout secs cfg = cfg { alLimits = Just (AlarmsLimitsConfig Nothing secs) }

-- | A query that would run for minutes: a range of about 10^8
--   one-millisecond steps. With a timeout of 1 s the rule gives up; without
--   the timeout the query runs on and 'within' fails the property.
propSlowQueryCut :: Property
propSlowQueryCut = once . within 10_000_000 $ ioProperty do
  let rule = (kesRuleWith 42)
        { atsRuleId = "slow-query"
        , atsQuery  = "sum_over_time (\\t -> " <> kesMetric <> " t)[now - 30h; now : 1ms] > 0"
        }
  (tracer, evalFailures) <- capturingTracer
  (handle, registry) <-
    setupScenario tracer (withQueryTimeout (Just 1) (mkAlarmsConfig rule)) kesMetric [(1_000, 7)]
  evaluateTimeseriesRules registry handle (roundTime 1)
  failures <- evalFailures
  events   <- readHistoryFiltered registry Nothing 100 emptyAlarmFilter
  pure $ conjoin
    [ expectNoAlarm events
    , failures === ["query timed out after 1 s"]
    ]

propQueryTimeoutConfigured :: Property
propQueryTimeoutConfigured = once $ ioProperty do
  bundle     <- mkTraceBundle (SeverityF (Just Warning))
  byDefault  <- newAlarmRegistry (assorted bundle) (mkAlarmsConfig mempoolRule)
  configured <- newAlarmRegistry (assorted bundle)
                  (withQueryTimeout (Just 3) (mkAlarmsConfig mempoolRule))
  pure $ conjoin
    [ timeseriesQueryTimeoutSecs byDefault  === 10
    , timeseriesQueryTimeoutSecs configured === 3
    ]

--------------------------------------------------------------------------------
-- kes-low: multi-node instant threshold.
-- genKesQuiet: all nodes above threshold, no alarm.
-- genKesAlarm: one picked node at/below threshold, >=1 alarm.
--------------------------------------------------------------------------------

data KesScenario = KesScenario
  { ksThreshold  :: !Int
  , ksNodeValues :: ![(Text, Double)]
  }
  deriving stock (Eq, Show)

kesMetric :: Text
kesMetric = "remainingKESPeriods_int"

kesRuleWith :: Int -> AlarmsTimeseriesRuleConfig
kesRuleWith threshold = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "kes-low"
  , atsSummary       = Just "Remaining KES periods under threshold"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = kesMetric <> " now <= " <> Text.pack (show threshold)
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Nothing
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

nodeNameAt :: Int -> Text
nodeNameAt ix = "node-" <> Text.pack (show ix)

-- | All node values strictly above threshold.
genKesQuiet :: Gen KesScenario
genKesQuiet = do
  threshold <- choose (1, 1_000)
  n         <- choose (1, 6)
  values    <- vectorOf n (choose (threshold + 1, threshold + 10_000))
  pure KesScenario
    { ksThreshold  = threshold
    , ksNodeValues = zip (map nodeNameAt [0 .. n - 1]) (map fromIntegral values)
    }

-- | One picked node at/below threshold; the rest are free.
genKesAlarm :: Gen KesScenario
genKesAlarm = do
  threshold <- choose (1, 1_000)
  n         <- choose (1, 6)
  triggerIx <- choose (0, n - 1)
  values    <- traverse (genValue threshold triggerIx) [0 .. n - 1]
  pure KesScenario
    { ksThreshold  = threshold
    , ksNodeValues = zip (map nodeNameAt [0 .. n - 1]) (map fromIntegral values)
    }
 where
  -- The threshold itself is drawn often: @<=@ must include it.
  genValue threshold triggerIx ix
    | ix == triggerIx = frequency [(1, pure threshold), (3, choose (0, threshold))]
    | otherwise       = choose (0, threshold + 10_000)

runKesScenario :: KesScenario -> IO [(AlarmCursor, AlarmEvent)]
runKesScenario (KesScenario threshold nodeVals) =
  runNodesScenario (kesRuleWith threshold) [ (nm, [(kesMetric, v)]) | (nm, v) <- nodeVals ]

propKesQuiet :: Property
propKesQuiet = forAll genKesQuiet \scenario -> ioProperty do
  events <- runKesScenario scenario
  pure $ counterexample
    ("scenario: " <> show scenario <> "\nunexpected alarms: " <> show (map snd events))
    (length events === 0)

-- | Exactly the nodes at or below the threshold raise an alarm, one each.
propKesAlarm :: Property
propKesAlarm = forAll genKesAlarm \scenario@(KesScenario threshold nodeVals) -> ioProperty do
  events <- runKesScenario scenario
  let expected = Set.fromList [ nm | (nm, v) <- nodeVals, v <= fromIntegral threshold ]
  pure $ counterexample
    ("scenario: " <> show scenario <> "\nalarms: " <> show (map snd events))
    (alarmedNodes events === expected .&&. length events === Set.size expected)

-- | The @node_name@ labels of the raised alarms.
alarmedNodes :: [(AlarmCursor, AlarmEvent)] -> Set.Set Text
alarmedNodes events =
  Set.fromList (mapMaybe (Map.lookup "node_name" . labels . snd) events)

--------------------------------------------------------------------------------
-- density-quantile: quantile grouped by a per-node label (SRE query11).
--
-- 'quantile_by (ls) k' keeps 'ls' as the grouping key and aggregates
-- the rest away. With 'node_name' as the only varying label, each
-- group is a singleton and the quantile is identity — so the rule
-- actually fires PER NODE below the floor, not once globally. The
-- test honours the SRE query verbatim and asserts that cardinality:
-- quiet → 0 alarms; alarm → one alarm per node under 42 / (100 * 20).
--------------------------------------------------------------------------------

densityRule :: AlarmsTimeseriesRuleConfig
densityRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "density-quantile"
  , atsSummary       = Just "Slowest 20% of nodes below chain-density floor"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = "100 * quantile_by (\"node_name\") 0.2 (20 * density_real now) < 42"
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Nothing
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

densityMetric :: Text
densityMetric = "density_real"

newtype DensityScenario = DensityScenario { dsDensities :: [Double] }
  deriving stock (Eq, Show)

genDensityQuiet :: Gen DensityScenario
genDensityQuiet = do
  n  <- choose (3, 8)
  vs <- vectorOf n (choose (0.5, 1.0))
  pure (DensityScenario vs)

genDensityAlarm :: Gen DensityScenario
genDensityAlarm = do
  n  <- choose (3, 8)
  vs <- vectorOf n (choose (0.0, 0.01))
  pure (DensityScenario vs)

runDensityScenario :: DensityScenario -> IO [(AlarmCursor, AlarmEvent)]
runDensityScenario (DensityScenario vs) =
  runNodesScenario densityRule
    [ (nodeNameAt i, [(densityMetric, v)]) | (i, v) <- zip [0 ..] vs ]

propDensityQuiet :: Property
propDensityQuiet = forAll genDensityQuiet \scenario -> ioProperty do
  events <- runDensityScenario scenario
  pure $ counterexample
    ("scenario: " <> show scenario <> "\nunexpected alarms: " <> show (map snd events))
    (length events === 0)

propDensityAlarm :: Property
propDensityAlarm = forAll genDensityAlarm \(DensityScenario vs) -> ioProperty do
  events <- runDensityScenario (DensityScenario vs)
  pure $ counterexample
    ("densities: " <> show vs <> "\nexpected one alarm per node; got: " <> show events)
    (length events === length vs)

--------------------------------------------------------------------------------
-- block-slot-lag: dual-metric dual-condition filter (SRE query1).
--
-- A node is flagged when its blockNum lags the cross-node max by > 42
-- AND its slotNum also lags by >= 42 — i.e. the "fresh slot" excuse
-- does NOT hold. Generators: pin a leader at node 0 so the max is
-- known; quiet draws every other node within 40 on both metrics, or far
-- behind on blocks only (the excuse holds); alarm plants a single
-- trigger at node 1 that is >42 behind on blocks and >=42 on slots.
--------------------------------------------------------------------------------

blockSlotLagRule :: AlarmsTimeseriesRuleConfig
blockSlotLagRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "block-slot-lag"
  , atsSummary       = Just "Node >42 blocks AND >=42 slots behind leader"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = Text.intercalate "\n"
      [ "let maxBlock = max (blockNum_int now) in"
      , "let maxSlot  = max (slotNum_int  now) in"
      , "let block = map (\\x -> abs (maxBlock - x) > 42) (blockNum_int now) in"
      , "let slot  = map (\\x -> abs (maxSlot  - x) < 42) (slotNum_int  now) in"
      , "map (\\p -> fst p) (filter (\\x -> fst x && !(snd x)) (join block slot))"
      ]
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Nothing
  , atsRepeatEverySecs = Nothing
  , atsLabels        = Nothing
  }

newtype LagScenario = LagScenario
  { lsNodes :: [(Text, Double, Double)]   -- ^ (node_name, blockNum, slotNum)
  }
  deriving stock (Eq, Show)

genLagQuiet :: Gen LagScenario
genLagQuiet = do
  n          <- choose (3, 6)
  leaderBlk  <- choose (10_000, 100_000) :: Gen Int
  leaderSlot <- choose (50_000, 500_000) :: Gen Int
  nodes      <- traverse (quietNode leaderBlk leaderSlot) [0 .. n - 1]
  pure (LagScenario nodes)
 where
  quietNode leaderBlk leaderSlot 0 =
    pure (nodeNameAt 0, fromIntegral leaderBlk, fromIntegral leaderSlot)
  quietNode leaderBlk leaderSlot i = do
    b <- frequency [ (2, choose (leaderBlk - 40, leaderBlk))
                   , (1, choose (leaderBlk - 200, leaderBlk - 43)) ]  -- behind on blocks only
    s <- choose (leaderSlot - 40, leaderSlot)
    pure (nodeNameAt i, fromIntegral b, fromIntegral s)

genLagAlarm :: Gen LagScenario
genLagAlarm = do
  n          <- choose (3, 6)
  leaderBlk  <- choose (10_000, 100_000) :: Gen Int
  leaderSlot <- choose (50_000, 500_000) :: Gen Int
  blkLag     <- choose (43, 200)
  slotLag    <- frequency [(1, pure 42), (3, choose (43, 200))]  -- 42 is the >= boundary
  nodes      <- traverse (alarmNode leaderBlk leaderSlot blkLag slotLag) [0 .. n - 1]
  pure (LagScenario nodes)
 where
  alarmNode leaderBlk leaderSlot _ _ 0 =
    pure (nodeNameAt 0, fromIntegral leaderBlk, fromIntegral leaderSlot)
  alarmNode leaderBlk leaderSlot blkLag slotLag 1 =
    pure
      ( nodeNameAt 1
      , fromIntegral (leaderBlk  - blkLag)
      , fromIntegral (leaderSlot - slotLag)
      )
  alarmNode leaderBlk leaderSlot _ _ i = do
    b <- choose (leaderBlk  - 40, leaderBlk)
    s <- choose (leaderSlot - 40, leaderSlot)
    pure (nodeNameAt i, fromIntegral b, fromIntegral s)

runLagScenario :: LagScenario -> IO [(AlarmCursor, AlarmEvent)]
runLagScenario (LagScenario nodes) =
  runNodesScenario blockSlotLagRule
    [ (nm, [("blockNum_int", b), ("slotNum_int", s)]) | (nm, b, s) <- nodes ]

propLagQuiet :: Property
propLagQuiet = forAll genLagQuiet \scenario -> ioProperty do
  events <- runLagScenario scenario
  pure $ counterexample
    ("scenario: " <> show scenario <> "\nunexpected alarms: " <> show (map snd events))
    (length events === 0)

propLagAlarm :: Property
propLagAlarm = forAll genLagAlarm \scenario -> ioProperty do
  events <- runLagScenario scenario
  pure $ counterexample
    ("scenario: " <> show scenario <> "\nexpected exactly one alarm, for node-1; got: " <> show events)
    (length events === 1 .&&. alarmedNodes events === Set.singleton (nodeNameAt 1))
