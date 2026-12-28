{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Real property tests for the alarm subsystem. Each property targets a
-- concrete promise from @cardano-tracer/docs/alarm-system-concept.md@:
-- idempotency, cursor ordering, retention, filter algebra, reader
-- ceiling, and trace-rule flood suppression. Fixture-style tests (a
-- single hand-picked input) are kept only where the behaviour is truly
-- singleton — everything else is generator-driven.
module Cardano.Tracer.Test.Alarms.Tests
  ( tests
  ) where

import           Cardano.Logging (DetailLevel (..), SeverityF (..), SeverityS (..),
                   TraceObject (..))
import           Cardano.Tracer.Configuration
import           Cardano.Tracer.Handlers.Alarms.Auth (ProducerCredential (..), bearerToken,
                   loadCredentials, lookupProducer, openProducer)
import           Cardano.Tracer.Handlers.Alarms.Consumers (AlarmConsumer (..), classify,
                   consumerFromConfig)
import           Cardano.Tracer.Handlers.Alarms.Escalation (DeliveryPath (..), DeliveryResult (..),
                   RetryPolicy (..))
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (dedupKey, pagerDutyEvent,
                   pagerDutySeverity)
import           Cardano.Tracer.Handlers.Alarms.Registry
import           Cardano.Tracer.Handlers.Alarms.Store
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TraceBundle (..), mkTraceBundle)

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.Async (forConcurrently)
import           Control.Exception (IOException, bracket, try)
import           Control.Monad (void)
import           Data.Aeson (decode, encode)
import qualified Data.Aeson as Aeson

import qualified Data.Aeson.KeyMap as KeyMap
import           Data.Aeson.Types (parseEither)
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BSL
import           Data.Either (isLeft)
import           Data.Foldable (traverse_)
import           Data.Traversable (for)
import           Data.Word (Word64)
import qualified Data.List as List
import           Data.List.NonEmpty (NonEmpty (..))
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import           Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import           Network.HTTP.Types (hAuthorization)
import           Network.Wai (Request, defaultRequest, requestHeaders)
import           Paths_cardano_tracer (getDataFileName)
import           System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive,
                   removeFile)
import           System.FilePath ((</>))
import           System.IO (hClose, openTempFile)

import           Test.Tasty
import           Test.Tasty.QuickCheck hiding (classify, labels, tables)

--------------------------------------------------------------------------------
-- Test suite
--------------------------------------------------------------------------------

tests :: TestTree
tests = testGroup "Test.Alarms"
  [ testGroup "envelope"
      [ testProperty "severity vocabulary lowercase round-trip"      propSeverityRoundTrip
      , testProperty "AlarmEvent JSON round-trip"                    propAlarmEventRoundTrip
      ]
  , testGroup "store"
      [ testProperty "idempotent double-submit returns same eventId" propIdempotentSubmit
      , testProperty "concurrent submit creates exactly one"         propConcurrentSubmit
      , testProperty "prune then resubmit issues a fresh eventId"    propPruneThenResubmit
      , testProperty "cursor is strictly monotonic across inserts"   propCursorMonotonic
      , testProperty "retention maxEvents keeps the newest maxN"     propRetentionMaxEvents
      , testProperty "retention maxAgeSecs drops only older events" propRetentionMaxAge
      , testProperty "the cursors of a later run are above an earlier run's" propCursorsGrowAcrossRuns
      , testProperty "readHistory after=cursor returns what follows" propHistoryAfterExclusive
      ]
  , testGroup "filter algebra"
      [ testProperty "empty filter accepts every event"              propEmptyFilterAccepts
      , testProperty "scope is submap, not intersection"             propScopeIsSubmap
      , testProperty "minSeverity matches exactly the severities >= it" propMinSeverityInclusive
      , testProperty "filterNarrows is reflexive"                    propFilterNarrowsReflexive
      , testProperty "filterNarrows is transitive"                   propFilterNarrowsTransitive
      , testProperty "broader-than-ceiling filter is rejected"       propBroaderRejected
      , testProperty "relaxing any one ceiling constraint is rejected" propBroadeningRejected
      ]
  , testGroup "trace rules"
      [ testProperty "rule fires only at or above threshold"         propTraceRuleThreshold
      , testProperty "matches in one window collapse to one alarm"   propTraceRuleSuppression
      , testProperty "matches in a new window raise a fresh alarm"   propTraceRuleNewWindow
      ]
  , testGroup "producer auth"
      [ testProperty "open producer resolves for headerless requests"      propOpenProducerHonored
      , testProperty "unrecognised token is rejected despite open producer" propWrongTokenRejectedWithOpenProducer
      , testProperty "wellFormed accepts a single open producer with allowOpenProducer" propOpenProducerAllowedWhenWellFormed
      , testProperty "wellFormed rejects more than one open producer"      propRejectsMultipleOpenProducers
      , testProperty "wellFormed rejects an open producer without allowOpenProducer" propRejectsOpenProducerWithoutAllowOpenProducer
      , testProperty "empty producer or reader token file stops startup"   propEmptyTokenFileRejected
      , testProperty "an empty bearer value carries no token"              propEmptyBearerIsNoToken
      ]
  , testGroup "webhook"
      [ testProperty "bearerTokenFile parses, inline bearerToken is rejected" propWebhookTokenConfig
      ]
  , testGroup "file consumer"
      [ testProperty "writes one JSON line per alarm to the configured path" propFileConsumerWrites
      , testProperty "a write failure is a retryable failed delivery"        propFileConsumerWriteFailed
      ]
  , testGroup "http delivery"
      [ testProperty "a redirect is a permanent failure"                     propClassifyRedirect
      , testProperty "a first wait above the default longest raises it"      propRetryInitialAboveDefault
      ]
  , testGroup "pagerduty"
      [ testProperty "severity maps onto PagerDuty's four levels"    propPdSeverityTable
      , testProperty "dedup key ignores per-occurrence fields"       propDedupKeyStable
      , testProperty "dedup key separates rules and label values"    propDedupKeyDistinguishes
      , testProperty "dedup key fits 255 chars and stays distinct"   propDedupKeyBounded
      , testProperty "event is a trigger with the mapped fields"     propPdEventShape
      , testProperty "classify accepts any 2xx"                      propClassify
      , testProperty "consumer config parses and round-trips"        propPdConsumerConfig
      , testProperty "empty routing key file stops startup"          propPdEmptyKeyRejected
      , testProperty "duplicate name across consumer types rejected" propPdDuplicateName
      ]
  , testGroup "config strictness"
      [ testProperty "every alarm config object rejects an unknown key" propUnknownKeysRejected
      , testProperty "an unknown key in endpoint is rejected"           propUnknownEndpointKeyRejected
      , testProperty "configuration/alarms-example.json is valid"      propExampleConfigValid
      , testProperty "wellFormed bounds a consumer's retry policy"       propRetryBounds
      , testProperty "wellFormed rejects a negative failTransient"       propNegativeFailTransient
      ]
  , testGroup "limits"
      [ testProperty "limits without the query timeout still decodes"    propLimitsWithoutTimeout
      , testProperty "wellFormed bounds the query timeout to 1..86400 s" propQueryTimeoutBounds
      ]
  , testGroup "startup checks"
      [ testProperty "wellFormed rejects each alarm misconfiguration"    propStartupChecks
      , testProperty "wellFormed accepts the valid neighbours"           propStartupChecksAccept
      , testProperty "an omitted retention is the default"               propRetentionDefault
      , testProperty "a token shared by two credentials stops startup"   propDuplicateTokensRejected
      , testProperty "a query that does not parse stops startup"         propBadQueryStopsStartup
      , testProperty "a url that is no http(s) URL stops startup"        propBadUrlStopsStartup
      ]
  ]

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genSeverity :: Gen SeverityS
genSeverity = elements [Debug, Info, Notice, Warning, Error, Critical, Alert, Emergency]

genShortText :: Gen Text
genShortText = do
  n <- chooseInt (1, 16)
  Text.pack <$> vectorOf n (elements (['a'..'z'] <> ['0'..'9'] <> "_-"))

genSource :: Gen AlarmSource
genSource = AlarmSource <$> elements ["trace", "hermod-recon", "timeseries", "test-src"]

genRule :: Gen RuleId
genRule = RuleId <$> elements ["rule-a", "rule-b", "rule-c", "rule-d"]

genLabels :: Gen (Map Text Text)
genLabels = do
  n <- chooseInt (0, 3)
  Map.fromList <$> vectorOf n ((,) <$> elements ["team", "site", "region", "shard"]
                                    <*> elements ["ops", "dev", "eu", "us", "0", "1"])

genUTC :: Gen UTCTime
genUTC = do
  s <- chooseInteger (1_700_000_000, 1_900_000_000)
  pure (posixSecondsToUTCTime (fromIntegral s))

genIngress :: Gen IngressRequest
genIngress = IngressRequest
  <$> genShortText
  <*> genUTC
  <*> genRule
  <*> genSeverity
  <*> genShortText
  <*> genLabels
  <*> genLabels
  <*> pure Nothing

genEvent :: Gen AlarmEvent
genEvent = do
  ir  <- genIngress
  src <- genSource
  now <- genUTC
  eid <- genShortText
  pure AlarmEvent
    { schemaVersion = 1
    , eventId       = eid
    , sourceEventId = irSourceEventId ir
    , raisedAt      = irRaisedAt ir
    , receivedAt    = now
    , source        = src
    , ruleId        = irRuleId ir
    , severity      = irSeverity ir
    , summary       = irSummary ir
    , scope         = irScope ir
    , labels        = irLabels ir
    , details       = irDetails ir
    }

genFilter :: Gen AlarmFilter
genFilter = AlarmFilter
  <$> oneof [pure Nothing, Just <$> genSource]
  <*> oneof [pure Nothing, Just <$> genRule]
  <*> oneof [pure Nothing, Just <$> genSeverity]
  <*> genLabels
  <*> genLabels

--------------------------------------------------------------------------------
-- Envelope properties
--------------------------------------------------------------------------------

propSeverityRoundTrip :: Property
propSeverityRoundTrip = forAll genSeverity \sev ->
  parseAlarmSeverityText (alarmSeverityToText sev) === Just sev

propAlarmEventRoundTrip :: Property
propAlarmEventRoundTrip = forAll genEvent \ev ->
  decode (encode ev) === Just ev

--------------------------------------------------------------------------------
-- Store properties
--------------------------------------------------------------------------------

testSource :: AlarmSource
testSource = AlarmSource "hermod-recon"

mkRequestFromParts :: Text -> SeverityS -> IO IngressRequest
mkRequestFromParts sid sev = do
  now <- getCurrentTime
  pure IngressRequest
    { irSourceEventId = sid
    , irRaisedAt      = now
    , irRuleId        = RuleId "test-rule"
    , irSeverity      = sev
    , irSummary       = "test summary"
    , irScope         = Map.empty
    , irLabels        = Map.empty
    , irDetails       = Nothing
    }

propIdempotentSubmit :: Property
propIdempotentSubmit = forAll genShortText \sid -> forAll genSeverity \sev -> ioProperty do
  store <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
  req <- mkRequestFromParts sid sev
  now <- getCurrentTime
  (_, ev1, created1) <- insertOrGetExisting store testSource now req
  (_, ev2, created2) <- insertOrGetExisting store testSource now req
  pure $ conjoin
    [ counterexample "first submit must create"      (property created1)
    , counterexample "second submit must not create" (property (not created2))
    , counterexample "eventIds must match"           (eventId ev1 === eventId ev2)
    ]

propConcurrentSubmit :: Property
propConcurrentSubmit = forAll genShortText \sid -> forAll genSeverity \sev ->
  forAll (chooseInt (2, 32)) \fanout -> ioProperty do
    store <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
    req <- mkRequestFromParts sid sev
    now <- getCurrentTime
    results <- forConcurrently [1 .. fanout] \_ ->
      insertOrGetExisting store testSource now req
    let createdCount = length (filter (\(_, _, c) -> c) results)
    pure (createdCount === 1)

propPruneThenResubmit :: Property
propPruneThenResubmit = forAll genShortText \sid -> forAll genSeverity \sev -> ioProperty do
  store <- newAlarmStore (AlarmsRetentionConfig (Just 0) Nothing)
  req <- mkRequestFromParts sid sev
  now <- getCurrentTime
  (_, ev1, _) <- insertOrGetExisting store testSource now req
  -- One second later, not a second 'getCurrentTime': with maxAge 0 the store
  -- keeps an event of age 0, and two clock reads can return the same time.
  let later = addUTCTime 1 now
  pruneOnce store later
  (_, ev2, created2) <- insertOrGetExisting store testSource later req
  pure $ conjoin
    [ counterexample "resubmission after prune must create anew" (property created2)
    , counterexample "eventIds must differ"                       (eventId ev1 =/= eventId ev2)
    ]

propCursorMonotonic :: Property
propCursorMonotonic = forAll (chooseInt (2, 16)) \n -> ioProperty do
  store <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
  now   <- getCurrentTime
  cursors <- traverse (\i -> do
      req <- mkRequestFromParts (Text.pack ("evt-" <> show i)) Warning
      (cursor, _, _) <- insertOrGetExisting store testSource now req
      pure cursor) [1 .. n]
  pure (cursors === List.sort cursors .&&. length cursors === length (List.nub cursors))

-- | Insert N events; configure retention to keep K < N; after 'pruneOnce'
--   exactly the newest K remain.
propRetentionMaxEvents :: Property
propRetentionMaxEvents =
  forAll (chooseInt (4, 12)) \n ->
  forAll (chooseInt (1, n - 1)) \k -> ioProperty do
    store   <- newAlarmStore (AlarmsRetentionConfig Nothing (Just (fromIntegral k)))
    now     <- getCurrentTime
    cursors <- traverse (\i -> do
        req <- mkRequestFromParts (Text.pack ("evt-" <> show i)) Warning
        (cursor, _, _) <- insertOrGetExisting store testSource now req
        pure cursor) [1 .. n]
    pruneOnce store now
    kept <- readHistory store Nothing 100 emptyAlarmFilter
    pure $ counterexample "the newest k events must be kept"
      (map fst kept === drop (n - k) cursors)

-- | A maxAgeSeconds=1 prune drops an event received long ago and keeps
--   one received now.
propRetentionMaxAge :: Property
propRetentionMaxAge = forAll genShortText \sid -> ioProperty do
  store <- newAlarmStore (AlarmsRetentionConfig (Just 1) Nothing)
  now   <- getCurrentTime
  let long_ago = addUTCTime (negate 3600) now
  oldReq   <- mkRequestFromParts sid Warning
  freshReq <- mkRequestFromParts (sid <> "-fresh") Warning
  _                   <- insertOrGetExisting store testSource long_ago oldReq
  (freshCursor, _, _) <- insertOrGetExisting store testSource now freshReq
  pruneOnce store now
  kept <- readHistory store Nothing 100 emptyAlarmFilter
  pure $ counterexample "only the fresh event must survive"
    (map fst kept === [freshCursor])

-- | 'readHistory's 'after' parameter is exclusive: reading after the k-th
--   cursor returns exactly the events that follow it, in order.
propHistoryAfterExclusive :: Property
propHistoryAfterExclusive =
  forAll (chooseInt (2, 8)) \n ->
  forAll (chooseInt (0, n - 1)) \k -> ioProperty do
    store <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
    now   <- getCurrentTime
    traverse_ (\i -> do
        req <- mkRequestFromParts (Text.pack ("evt-" <> show i)) Warning
        insertOrGetExisting store testSource now req) [1 .. n]
    all_ <- readHistory store Nothing 100 emptyAlarmFilter
    case drop k all_ of
      [] -> pure (counterexample ("expected " <> show n <> " events, got " <> show (length all_)) False)
      (c, _) : following -> do
        rest <- readHistory store (Just c) 100 emptyAlarmFilter
        pure $ counterexample ("read after cursor " <> show c)
          (map fst rest === map fst following)

--------------------------------------------------------------------------------
-- Filter algebra properties
--------------------------------------------------------------------------------

-- | The empty filter accepts every event unconditionally.
propEmptyFilterAccepts :: Property
propEmptyFilterAccepts = forAll genEvent (property . matchesFilter emptyAlarmFilter)

-- | Concept doc: "requires the event to carry every key/value pair
-- listed here (a submap check), not just an intersection." Test: if
-- the filter demands a key the event does not have, the match must
-- fail even when the event has other scope entries.
propScopeIsSubmap :: Property
propScopeIsSubmap =
  forAll genEvent \ev ->
  forAll genLabels \extraScope ->
    let evWithScope = ev { scope = Map.union (scope ev) extraScope }
        filt = emptyAlarmFilter { afScope = Map.insert "not-in-event" "x" (scope evWithScope) }
    in property (not (matchesFilter filt evWithScope))

-- | 'minSeverity' is inclusive: an event matches exactly when its severity
-- is at or above the filter's minimum.
propMinSeverityInclusive :: Property
propMinSeverityInclusive =
  forAll genEvent \ev ->
  forAll genSeverity \minSev ->
    let filt = emptyAlarmFilter { afMinSeverity = Just minSev }
    in matchesFilter filt ev === (severity ev >= minSev)

-- | Any filter narrows itself. Reflexivity is the base case of the
--   ceiling algebra: without it a reader cannot even keep its own
--   credential's filter.
propFilterNarrowsReflexive :: Property
propFilterNarrowsReflexive = forAll genFilter \f ->
  property (filterNarrows f f)

-- | Generate a filter that narrows the given ceiling: fixed single-value
--   constraints are kept verbatim, open ones may become fixed, the minimum
--   severity may only rise, and the scope/label maps may only gain entries.
genNarrowing :: AlarmFilter -> Gen AlarmFilter
genNarrowing ceiling_ = do
  src   <- keepOrFix (afSource ceiling_) genSource
  rid   <- keepOrFix (afRuleId ceiling_) genRule
  sev   <- case afMinSeverity ceiling_ of
             Nothing -> oneof [pure Nothing, Just <$> genSeverity]
             Just s  -> Just <$> genSeverity `suchThat` (>= s)
  -- left-biased union: every ceiling entry survives with its value
  scp   <- Map.union (afScope ceiling_) <$> genLabels
  lbls  <- Map.union (afLabels ceiling_) <$> genLabels
  pure (AlarmFilter src rid sev scp lbls)
 where
  keepOrFix :: Maybe a -> Gen a -> Gen (Maybe a)
  keepOrFix (Just c) _   = pure (Just c)
  keepOrFix Nothing  gen = oneof [pure Nothing, Just <$> gen]

-- | If 'b' narrows 'a' and 'c' narrows 'b', then 'c' narrows 'a'.
--   Guarantees the ceiling relation composes across chained checks. The
--   chain is generated by construction ('genNarrowing') — random
--   independent filters almost never narrow each other, so an '==>'
--   precondition would discard virtually every case.
propFilterNarrowsTransitive :: Property
propFilterNarrowsTransitive =
  forAll genFilter \a ->
  forAll (genNarrowing a) \b ->
  forAll (genNarrowing b) \c ->
    counterexample ("a=" <> show a <> " b=" <> show b <> " c=" <> show c) $
      conjoin
        [ counterexample "generator must narrow: b vs a" (filterNarrows a b)
        , counterexample "generator must narrow: c vs b" (filterNarrows b c)
        , counterexample "transitivity violated: c vs a" (filterNarrows a c)
        ]

-- | Relaxing any single constraint of a ceiling is rejected. Together with
--   reflexivity this pins 'filterNarrows' down from both sides; without it
--   @filterNarrows _ _ = True@ would pass every property here.
propBroadeningRejected :: Property
propBroadeningRejected =
  forAll (genFilter `suchThat` (not . null . broadenings)) \ceiling_ ->
  forAll (oneof (broadenings ceiling_)) \requested ->
    counterexample ("ceiling=" <> show ceiling_ <> " requested=" <> show requested)
      (not (filterNarrows ceiling_ requested))

-- | Each generator relaxes one constraint of the ceiling and keeps the
--   rest: a fixed source or rule is dropped or changed, the minimum
--   severity is dropped or lowered, or one scope or label entry is removed
--   or given another value.
broadenings :: AlarmFilter -> [Gen AlarmFilter]
broadenings c = concat
  [ [ (\v -> c { afSource = v }) <$> oneof [pure Nothing, Just <$> genSource `suchThat` (/= s)]
    | Just s <- [afSource c] ]
  , [ (\v -> c { afRuleId = v }) <$> oneof [pure Nothing, Just <$> genRule `suchThat` (/= r)]
    | Just r <- [afRuleId c] ]
  , [ (\v -> c { afMinSeverity = v }) <$> oneof [pure Nothing, Just <$> elements [minBound .. pred m]]
    | Just m <- [afMinSeverity c], m > minBound ]
  , [ (\v -> c { afScope = v }) <$> relaxEntry (afScope c) | not (Map.null (afScope c)) ]
  , [ (\v -> c { afLabels = v }) <$> relaxEntry (afLabels c) | not (Map.null (afLabels c)) ]
  ]
 where
  relaxEntry :: Map Text Text -> Gen (Map Text Text)
  relaxEntry m = do
    (k, v) <- elements (Map.toList m)
    oneof [ pure (Map.delete k m)
          , (\v' -> Map.insert k v' m) <$> genShortText `suchThat` (/= v)
          ]

-- | Broadening is rejected: given a ceiling that fixes 'source', a
--   requested filter that drops the source field or picks a different
--   value is not permitted.
propBroaderRejected :: Property
propBroaderRejected =
  let ceiling_    = emptyAlarmFilter { afSource = Just (AlarmSource "trace") }
      dropped     = emptyAlarmFilter -- afSource = Nothing broadens the ceiling
      differing   = emptyAlarmFilter { afSource = Just (AlarmSource "somewhere-else") }
  in conjoin
       [ counterexample "dropping 'source' must be rejected"        (not (filterNarrows ceiling_ dropped))
       , counterexample "differing 'source' value must be rejected" (not (filterNarrows ceiling_ differing))
       ]

--------------------------------------------------------------------------------
-- Trace-rule properties
--------------------------------------------------------------------------------

-- | One trace rule at Error threshold, 60s suppression window.
testAlarmsConfig :: AlarmsConfig
testAlarmsConfig = AlarmsConfig
  { alEndpoint          = Endpoint "127.0.0.1" 0 Nothing
  , alAllowOpenProducer = Just True
  , alAllowHttp         = Just True
  , alRetention         = defaultRetention
  , alLimits            = Nothing
  , alEscalation        = Nothing
  , alAuthentication    = AlarmsAuthConfig [] []
  , alConsumers         = []
  , alTraceRules      = Just
      [ AlarmsTraceRuleConfig
          { atrRuleId          = "error-traces"
          , atrSummary         = Nothing
          , atrThreshold       = AlarmSeverity Error
          , atrSuppressForSecs = Just 60
          , atrLabels          = Nothing
          }
      ]
  , alTimeseriesRules = Nothing
  , alTimeseriesStatePath = Nothing
  }

newTestRegistry :: IO AlarmRegistry
newTestRegistry = do
  bundle <- mkTraceBundle (SeverityF (Just Warning))
  newAlarmRegistry (assorted bundle) testAlarmsConfig

mkTraceObject :: SeverityS -> UTCTime -> TraceObject
mkTraceObject sev at = TraceObject
  { toHuman     = Nothing
  , toMachine   = "{\"msg\":\"test\"}"
  , toNamespace = ["Test", "Alarm"]
  , toSeverity  = sev
  , toDetails   = DNormal
  , toTimestamp = at
  , toHostname  = "localhost"
  , toThreadId  = "1"
  }

-- | Round a UTCTime down to the nearest 'window'-second boundary.
snapToWindow :: Integer -> UTCTime -> UTCTime
snapToWindow window t =
  let epoch = floor (utcTimeToPOSIXSeconds t) :: Integer
      snap  = (epoch `div` window) * window
  in posixSecondsToUTCTime (fromIntegral snap)

-- | For any severity, the rule fires iff sev >= threshold.
propTraceRuleThreshold :: Property
propTraceRuleThreshold = forAll genSeverity \sev -> ioProperty do
  registry <- newTestRegistry
  now      <- getCurrentTime
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject sev now]
  events <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  let expected = if sev >= Error then 1 else 0
  pure (length events === expected)

-- | Two matches at the same severity within one 60s window collapse to a
--   single alarm; a higher severity in the same window raises a fresh
--   alarm (severity is part of the dedup key).
propTraceRuleSuppression :: Property
propTraceRuleSuppression = ioProperty $ do
  registry <- newTestRegistry
  now      <- getCurrentTime
  let boundary = snapToWindow 60 now
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject Error boundary]
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject Error (addUTCTime 20 boundary)]
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject Critical (addUTCTime 40 boundary)]
  events <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure (length events === 2)

-- | A match one full window after another raises a fresh alarm. The
-- second timestamp is +60s from a window boundary, guaranteed to land
-- in the next window index.
propTraceRuleNewWindow :: Property
propTraceRuleNewWindow = ioProperty $ do
  registry <- newTestRegistry
  now      <- getCurrentTime
  let boundary = snapToWindow 60 now
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject Error boundary]
  checkTraceObjectsForAlarms registry "node-1" [mkTraceObject Error (addUTCTime 60 boundary)]
  events <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure (length events === 2)

--------------------------------------------------------------------------------
-- Producer auth properties
--------------------------------------------------------------------------------

-- | Write @tokenText@ to a fresh temp file for the duration of @action@,
--   mirroring how a real token-bearing producer's @tokenFile@ is read by
--   'loadCredentials'. Removed afterwards regardless of outcome.
withTokenFile :: Text -> (FilePath -> IO a) -> IO a
withTokenFile tokenText = bracket acquire removeFile
 where
  acquire = do
    tmpDir      <- getTemporaryDirectory
    (path, hdl) <- openTempFile tmpDir "alarm-producer-token"
    TIO.hPutStr hdl tokenText
    hClose hdl
    pure path

-- | An "open" (tokenless) producer config: 'pcTokenFile' is 'Nothing'.
openProducerConfigWithSource :: Text -> AlarmSource -> ProducerCredentialConfig
openProducerConfigWithSource name src = ProducerCredentialConfig
  { pcName      = name
  , pcTokenFile = Nothing
  , pcSource    = unAlarmSource src
  }

-- | 'loadCredentials' resolves a configured open (tokenless) producer into
--   'AuthTables', and 'Auth.openProducer'\/'Registry.openProducerCredential'
--   surface it -- this is what a headerless ingress request is attributed
--   to (see 'Cardano.Tracer.Handlers.Alarms.Server.resolveProducerCredential').
propOpenProducerHonored :: Property
propOpenProducerHonored = forAll genShortText \name -> forAll genSource \src -> ioProperty do
  let authConfig = AlarmsAuthConfig
        { aacProducers = [openProducerConfigWithSource name src]
        , aacReaders   = []
        }
  tables <- loadCredentials authConfig
  pure (openProducer tables === Just (ProducerCredential src))

-- | An unrecognised bearer token must still be rejected (no producer
--   credential resolves) even when an open producer is configured
--   alongside a token producer -- the open-producer fallback is only for
--   requests carrying no @Authorization@ header at all, never for a
--   present-but-wrong one. A correctly-presented token still resolves, and
--   the open producer remains available for headerless requests, so all
--   three coexist correctly in the same tables.
propWrongTokenRejectedWithOpenProducer :: Property
propWrongTokenRejectedWithOpenProducer =
  forAll genShortText \tokenProducerName ->
  forAll genSource \tokenSrc ->
  forAll genSource \openSrc ->
  forAll genShortText \goodToken ->
  forAll (genShortText `suchThat` (/= goodToken)) \badToken ->
    ioProperty $ withTokenFile goodToken \tokenFile -> do
      let authConfig = AlarmsAuthConfig
            { aacProducers =
                [ ProducerCredentialConfig
                    { pcName      = tokenProducerName
                    , pcTokenFile = Just tokenFile
                    , pcSource    = unAlarmSource tokenSrc
                    }
                , openProducerConfigWithSource "open" openSrc
                ]
            , aacReaders = []
            }
      tables <- loadCredentials authConfig
      pure $ conjoin
        [ counterexample "correct token must resolve to its own producer"
            (lookupProducer tables goodToken === Just (ProducerCredential tokenSrc))
        , counterexample "unrecognised token must be rejected outright, not fall back to open"
            (lookupProducer tables badToken === Nothing)
        , counterexample "open producer must remain available for headerless requests"
            (openProducer tables === Just (ProducerCredential openSrc))
        ]

-- | A token file that is empty after stripping whitespace stops startup,
--   for producers and readers alike: its token would be the empty string,
--   which an empty bearer value would match.
propEmptyTokenFileRejected :: Property
propEmptyTokenFileRejected = once $ ioProperty $ withTokenFile " \n" \tokenFile -> do
  producer <- try @IOException $ loadCredentials AlarmsAuthConfig
    { aacProducers = [ProducerCredentialConfig
                        { pcName = "p", pcTokenFile = Just tokenFile, pcSource = "test-src" }]
    , aacReaders   = []
    }
  reader <- try @IOException $ loadCredentials AlarmsAuthConfig
    { aacProducers = []
    , aacReaders   = [ReaderCredentialConfig
                        { rcName = "r", rcTokenFile = tokenFile
                        , rcAllowHistory = Just True, rcFilter = Nothing }]
    }
  pure $ conjoin
    [ counterexample "an empty producer token file must be rejected" (isLeft producer)
    , counterexample "an empty reader token file must be rejected"   (isLeft reader)
    ]

-- | @Bearer@ followed only by whitespace carries no token, so it can never
--   match a credential. U+00A0 is whitespace to 'Text.strip' but not to the
--   HTTP parser, which therefore leaves it in the header value.
propEmptyBearerIsNoToken :: Property
propEmptyBearerIsNoToken = once $ conjoin
  [ counterexample (show v) (bearerToken (withAuthorization v) === expected)
  | (v, expected) <-
      [ ("Bearer ",           Nothing)
      , ("Bearer \t ",        Nothing)
      , ("Bearer \xc2\xa0",   Nothing)
      , ("Bearer abc",        Just "abc")
      , ("Bearer  abc \xc2\xa0", Just "abc")
      , ("Basic abc",         Nothing)
      ]
  ]
 where
  withAuthorization :: ByteString -> Request
  withAuthorization v = defaultRequest { requestHeaders = [(hAuthorization, v)] }

--------------------------------------------------------------------------------
-- Config validation ('wellFormed') properties
--------------------------------------------------------------------------------

-- | A minimal, otherwise-valid 'TracerConfig' wrapping the given
--   'AlarmsConfig' -- only the fields 'wellFormed' actually inspects
--   (network, logging, the three service endpoints, alarms) need be
--   non-degenerate.
tracerConfigWithAlarms :: AlarmsConfig -> TracerConfig
tracerConfigWithAlarms alarmsCfg = TracerConfig
  { networkMagic     = 42
  , network          = AcceptAt (LocalPipe "cardano-tracer-test-alarms.sock")
  , loRequestNum     = Nothing
  , ekgRequestFreq   = Nothing
  , hasEKG           = Nothing
  , hasPrometheus    = Nothing
  , hasTimeseries    = Nothing
  , alarms           = Just alarmsCfg
  , tlsCertificate   = Nothing
  , hasForwarding    = Nothing
  , logging          = LoggingParams "cardano-tracer-test-logs" FileMode ForHuman :| []
  , rotation         = Nothing
  , verbosity        = Nothing
  , metricsNoSuffix  = Nothing
  , metricsHelp      = Nothing
  , resourceFreq     = Nothing
  , ekgRequestFull   = Nothing
  , prometheusLabels = Nothing
  }

-- | 'wellFormed' rejects the config, with an error mentioning @substr@.
expectRejectedContaining :: String -> TracerConfig -> Property
expectRejectedContaining substr cfg = case wellFormed cfg of
  Left msg -> counterexample msg (substr `List.isInfixOf` msg)
  Right () -> counterexample "expected wellFormed to reject this config, but it was accepted" False

openProducerConfig :: Text -> ProducerCredentialConfig
openProducerConfig name = ProducerCredentialConfig
  { pcName = name, pcTokenFile = Nothing, pcSource = name }

-- | Sanity control: a single open producer with 'alAllowOpenProducer' set
--   is accepted -- without this, the two rejection properties below could
--   pass vacuously for an unrelated reason.
propOpenProducerAllowedWhenWellFormed :: Property
propOpenProducerAllowedWhenWellFormed = forAll genShortText \name ->
  let cfg = tracerConfigWithAlarms $ testAlarmsConfig
        { alAuthentication = AlarmsAuthConfig [openProducerConfig name] []
        }
  in wellFormed cfg === Right ()

-- | Two open (tokenless) producers are ambiguous -- an unauthenticated
--   request could not be attributed to either -- so 'wellFormed' rejects
--   the config outright, regardless of 'alAllowOpenProducer'.
propRejectsMultipleOpenProducers :: Property
propRejectsMultipleOpenProducers =
  forAll genShortText \n1 -> forAll (genShortText `suchThat` (/= n1)) \n2 ->
    expectRejectedContaining "more than one open" $
      tracerConfigWithAlarms testAlarmsConfig
        { alAuthentication = AlarmsAuthConfig [openProducerConfig n1, openProducerConfig n2] []
        }

-- | A single open producer still requires an explicit
--   @allowOpenProducer: true@ acknowledgement; 'Nothing' and 'Just False'
--   are both rejected.
propRejectsOpenProducerWithoutAllowOpenProducer :: Property
propRejectsOpenProducerWithoutAllowOpenProducer =
  forAll genShortText \name -> forAll (elements [Nothing, Just False]) \allowOpen ->
    expectRejectedContaining "requires allowOpenProducer" $
      tracerConfigWithAlarms testAlarmsConfig
        { alAllowOpenProducer = allowOpen
        , alAuthentication    = AlarmsAuthConfig [openProducerConfig name] []
        }

--------------------------------------------------------------------------------
-- PagerDuty consumer properties (docs/alarm-pagerduty-sync.md)
--------------------------------------------------------------------------------

propPdSeverityTable :: Property
propPdSeverityTable = once $
  map pagerDutySeverity [minBound .. maxBound]
    === ["info", "info", "info", "warning", "error", "critical", "critical", "critical"]

-- | Repeats of one condition must share the key, so they are merged into the
--   open PagerDuty alert: the per-occurrence fields do not enter it.
propDedupKeyStable :: Property
propDedupKeyStable =
  forAll genEvent \ev ->
  forAll genShortText \eid ->
  forAll genShortText \sid ->
  forAll genUTC \raised ->
  forAll genUTC \received ->
    dedupKey ev === dedupKey ev { eventId       = eid
                                , sourceEventId = sid
                                , raisedAt      = raised
                                , receivedAt    = received
                                }

propDedupKeyDistinguishes :: Property
propDedupKeyDistinguishes =
  forAll genEvent \ev ->
  forAll (genRule `suchThat` (/= ruleId ev)) \otherRule ->
  forAll genShortText \v ->
    let withNode n = ev { labels = Map.insert "node" n (labels ev) }
    in conjoin
         [ counterexample "different ruleId"
             (dedupKey ev =/= dedupKey ev { ruleId = otherRule })
         , counterexample "different label value"
             (dedupKey (withNode v) =/= dedupKey (withNode (v <> "x")))
         ]

-- | The label @zz@ sorts last, so for long values the two keys differ only
--   beyond the 238 characters that are kept verbatim: the hash must tell them
--   apart.
propDedupKeyBounded :: Property
propDedupKeyBounded =
  forAll genEvent \ev -> forAll (chooseInt (0, 600)) \n ->
    let keyWithTail t = dedupKey ev { labels = Map.insert "zz" (Text.replicate n "v" <> t) (labels ev) }
        ka = keyWithTail "a"
        kb = keyWithTail "b"
    in conjoin
         [ counterexample (show ka) (Text.length ka <= 255)
         , counterexample "keys differing only at the end must stay distinct" (ka =/= kb)
         , counterexample "a short key must be used as is" (n > 50 || not ("#" `Text.isInfixOf` ka))
         ]

propPdEventShape :: Property
propPdEventShape = forAll genEvent \ev0 -> forAll (chooseInt (0, 2000)) \n ->
  let ev = ev0 { summary = Text.replicate n "s"
               , details = Just (Aeson.String "secret evidence")
               }
      v  = pagerDutyEvent "the-key" ev
  in conjoin
       [ jsonAt ["routing_key"] v           === Just (Aeson.String "the-key")
       , jsonAt ["event_action"] v          === Just (Aeson.String "trigger")
       , jsonAt ["dedup_key"] v             === Just (Aeson.String (dedupKey ev))
       , jsonAt ["payload", "severity"] v   === Just (Aeson.String (pagerDutySeverity (severity ev)))
       , jsonAt ["payload", "class"] v      === Just (Aeson.String (unRuleId (ruleId ev)))
       , jsonAt ["payload", "component"] v  === Just (Aeson.String (unAlarmSource (source ev)))
       , jsonAt ["payload", "summary"] v    === Just (Aeson.String (Text.take 1024 (summary ev)))
       , counterexample "details must not be sent"
           (not ("secret evidence" `Text.isInfixOf` Text.pack (show v)))
       ]

propClassify :: Property
propClassify = once $ conjoin
  [ classify 200 === DeliverySucceeded
  , classify 202 === DeliverySucceeded
  , classify 204 === DeliverySucceeded
  , classify 400 === DeliveryFailed "client 400" False
  , classify 404 === DeliveryFailed "client 404" False
  , classify 429 === DeliveryFailed "429 rate-limited" True
  , classify 503 === DeliveryFailed "server 503" True
  ]

propPdConsumerConfig :: Property
propPdConsumerConfig = once $ conjoin
  [ counterexample "minimal entry with defaults" $
      decode "{\"type\":\"pagerduty\",\"name\":\"oncall\",\"routingKeyFile\":\"/run/key\"}"
        === Just minimal
  , counterexample "routingKeyFile is required" $
      (decode "{\"type\":\"pagerduty\",\"name\":\"oncall\"}" :: Maybe AlarmsConsumerConfig)
        === Nothing
  , counterexample "ToJSON round-trips" $
      decode (encode full) === Just full
  ]
 where
  minimal = AlarmsConsumerPagerDuty
    { acpName           = "oncall"
    , acpEnabled        = Nothing
    , acpFilter         = Nothing
    , acpRoutingKeyFile = "/run/key"
    , acpUrl            = Nothing
    , acpQueueCapacity  = Nothing
    , acpRetry          = Nothing
    }
  -- Spelled out, not as an update of 'minimal': a record update on the sum
  -- type 'AlarmsConsumerConfig' fails -Wincomplete-record-updates on GHC 9.12.
  full = AlarmsConsumerPagerDuty
    { acpName           = "oncall"
    , acpEnabled        = Just False
    , acpFilter         = Nothing
    , acpRoutingKeyFile = "/run/key"
    , acpUrl            = Just "http://127.0.0.1:9999/v2/enqueue"
    , acpQueueCapacity  = Just 10
    , acpRetry          = Just (AlarmsRetryConfig (Just 4) Nothing (Just 30))
    }

propPdEmptyKeyRejected :: Property
propPdEmptyKeyRejected = once $ ioProperty $ withTokenFile "  \n" \keyFile -> do
  r <- try @IOException $ consumerFromConfig AlarmsConsumerPagerDuty
         { acpName           = "oncall"
         , acpEnabled        = Nothing
         , acpFilter         = Nothing
         , acpRoutingKeyFile = keyFile
         , acpUrl            = Nothing
         , acpQueueCapacity  = Nothing
         , acpRetry          = Nothing
         }
  pure (counterexample "an empty routing key must be rejected" (isLeft r))

-- | The webhook's token comes from a file; the configuration, which is
--   traced at startup, holds only the path. An inline @bearerToken@ is
--   rejected rather than ignored, so a webhook cannot silently lose its
--   authentication.
propWebhookTokenConfig :: Property
propWebhookTokenConfig = once $ conjoin
  [ counterexample "bearerTokenFile parses" $
      decode "{\"type\":\"webhook\",\"name\":\"hook\",\"url\":\"https://example.org/hook\",\"bearerTokenFile\":\"/run/token\"}"
        === Just hook
  , counterexample "ToJSON shows the path and round-trips" $
      conjoin
        [ jsonAt ["bearerTokenFile"] (Aeson.toJSON hook) === Just (Aeson.String "/run/token")
        , decode (encode hook) === Just hook
        ]
  , counterexample "an inline bearerToken is rejected" $
      (decode "{\"type\":\"webhook\",\"name\":\"hook\",\"url\":\"https://example.org/hook\",\"bearerToken\":\"secret\"}"
         :: Maybe AlarmsConsumerConfig)
        === Nothing
  ]
 where
  hook = AlarmsConsumerWebhook
    { acwName            = "hook"
    , acwEnabled         = Nothing
    , acwFilter          = Nothing
    , acwUrl             = "https://example.org/hook"
    , acwBearerTokenFile = Just "/run/token"
    , acwQueueCapacity   = Nothing
    , acwRetry           = Nothing
    }

propPdDuplicateName :: Property
propPdDuplicateName = once $
  expectRejectedContaining "duplicate consumer names" $
    tracerConfigWithAlarms testAlarmsConfig
      { alConsumers =
          [ AlarmsConsumerLog "oncall" Nothing Nothing
          , AlarmsConsumerPagerDuty "oncall" Nothing Nothing "/run/key" Nothing Nothing Nothing
          ]
      }

--------------------------------------------------------------------------------
-- File consumer
--------------------------------------------------------------------------------

-- | Each delivery on the file path appends one line, the JSON-encoded
--   'AlarmEvent': the file's lines decode to the delivered events, in order.
--   Several events, so that a path that overwrote the file would fail.
propFileConsumerWrites :: Property
propFileConsumerWrites = forAll (listOf1 genEvent) \evs -> ioProperty $ withTempPath \path -> do
  consumer <- consumerFromConfig (fileConsumerAt path)
  results  <- traverse (deliverOn consumer) evs
  contents <- BSL.readFile path
  let fileLines = BSL.split 10 contents
  pure $ conjoin
    [ results === map (const (Just DeliverySucceeded)) evs
    , counterexample "the file must end with a newline" (last fileLines === "")
    , map decode (init fileLines) === map Just evs
    ]

-- | A write that fails (here: the file's directory is gone) is a failed
--   delivery that may be retried, not an exception.
propFileConsumerWriteFailed :: Property
propFileConsumerWriteFailed = forAll genEvent \ev -> ioProperty do
  tmpDir      <- getTemporaryDirectory
  (dir, hdl)  <- openTempFile tmpDir "alarm-file-consumer"  -- a unique name for the directory
  hClose hdl
  removeFile dir
  createDirectory dir
  let path = dir </> "alarms.jsonl"
  consumer <- consumerFromConfig (fileConsumerAt path)
  removeDirectoryRecursive dir
  result <- deliverOn consumer ev
  pure $ counterexample ("expected a retryable failure; got: " <> show result) $
    case result of
      Just (DeliveryFailed reason True) -> "write failed" `Text.isPrefixOf` reason
      _                                 -> False

-- | One attempt on a consumer that is a delivery path.
deliverOn :: AlarmConsumer -> AlarmEvent -> IO (Maybe DeliveryResult)
deliverOn consumer ev = case consumer of
  ConsumerPath DeliveryPath{dpDeliver} -> Just <$> dpDeliver ev
  ConsumerLog{}                        -> pure Nothing

fileConsumerAt :: FilePath -> AlarmsConsumerConfig
fileConsumerAt path = AlarmsConsumerFile
  { acfName          = "test-file"
  , acfEnabled       = Nothing
  , acfFilter        = Nothing
  , acfPath          = path
  , acfQueueCapacity = Nothing
  , acfRetry         = Nothing
  }

-- | Fresh empty file path on disk; removed after use.
withTempPath :: (FilePath -> IO a) -> IO a
withTempPath = bracket acquire removeFile
 where
  acquire = do
    tmpDir      <- getTemporaryDirectory
    (path, hdl) <- openTempFile tmpDir "alarm-file-consumer"
    hClose hdl
    pure path

-- | The JSON value at a path of object keys.
jsonAt :: [Aeson.Key] -> Aeson.Value -> Maybe Aeson.Value
jsonAt []       v                  = Just v
jsonAt (k : ks) (Aeson.Object obj) = KeyMap.lookup k obj >>= jsonAt ks
jsonAt _        _                  = Nothing

--------------------------------------------------------------------------------
-- Config strictness
--------------------------------------------------------------------------------

-- | Every object of the @alarms@ section, with all optional fields set,
--   survives a JSON round trip, and the same object with an extra key is
--   rejected naming that key. aeson ignores unknown keys by default, so a
--   misspelled optional key would otherwise be dropped silently.
propUnknownKeysRejected :: Property
propUnknownKeysRejected = once $ conjoin
  [ strictRoundTrip "filter"              sampleFilter
  , strictRoundTrip "producer"            sampleProducer
  , strictRoundTrip "reader"              sampleReader
  , strictRoundTrip "authentication"      sampleAuth
  , strictRoundTrip "retention"           (AlarmsRetentionConfig (Just 600) (Just 1000))
  , strictRoundTrip "limits"              (AlarmsLimitsConfig (Just 4096) (Just 10))
  , strictRoundTrip "log consumer"        sampleLogConsumer
  , strictRoundTrip "webhook consumer"    sampleWebhookConsumer
  , strictRoundTrip "pagerduty consumer"  samplePagerDutyConsumer
  , strictRoundTrip "file consumer"       sampleFileConsumer
  , strictRoundTrip "stdout consumer"     sampleStdoutConsumer
  , strictRoundTrip "retry"               (AlarmsRetryConfig (Just 5) (Just 2) (Just 30))
  , strictRoundTrip "escalation"          (AlarmsEscalationConfig (Just 600))
  , strictRoundTrip "trace rule"          sampleTraceRule
  , strictRoundTrip "timeseries rule"     sampleTimeseriesRule
  , strictRoundTrip "alarms"              sampleAlarmsConfig
  ]

-- | 'Endpoint' is shared with the rest of the configuration, which stays
--   lenient; inside @alarms@ its keys are checked as well.
propUnknownEndpointKeyRejected :: Property
propUnknownEndpointKeyRejected = once $
  let json = case Aeson.toJSON sampleAlarmsConfig of
        Aeson.Object o
          | Just endpoint <- KeyMap.lookup "endpoint" o ->
              Aeson.Object (KeyMap.insert "endpoint" (insertKey "epFroceSSL" endpoint) o)
        other -> other
  in case parseEither (Aeson.parseJSON @AlarmsConfig) json of
       Left err -> counterexample err (property ("epFroceSSL" `List.isInfixOf` err))
       Right _  -> counterexample "an unknown endpoint key was accepted" False

-- | A retry policy must allow at least one attempt and wait at least 1 s.
propRetryBounds :: Property
propRetryBounds = once $ conjoin
  [ counterexample (show r) $
      expectRejectedContaining "retry needs" (withRetry r)
  | r <- [ AlarmsRetryConfig (Just 0) Nothing Nothing
         , AlarmsRetryConfig (Just 101) Nothing Nothing
         , AlarmsRetryConfig Nothing (Just 0) Nothing
         , AlarmsRetryConfig Nothing (Just 10) (Just 5)
         ]
  ] .&&. wellFormed (withRetry (AlarmsRetryConfig (Just 100) (Just 5) (Just 5))) === Right ()
 where
  withRetry r = tracerConfigWithAlarms testAlarmsConfig
    { alAuthentication = AlarmsAuthConfig [openProducerConfig "p"] []
    , alConsumers = [ AlarmsConsumerStdout "out" Nothing Nothing Nothing (Just r) Nothing Nothing ]
    }

propNegativeFailTransient :: Property
propNegativeFailTransient = once $
  expectRejectedContaining "failTransient must not be negative" $
    tracerConfigWithAlarms testAlarmsConfig
      { alAuthentication = AlarmsAuthConfig [openProducerConfig "p"] []
      , alConsumers = [ AlarmsConsumerStdout "out" Nothing Nothing Nothing Nothing (Just (-1)) Nothing ]
      }

-- | The example configuration shipped with the package parses and passes
--   'wellFormed'.
propExampleConfigValid :: Property
propExampleConfigValid = once $ ioProperty do
  path   <- getDataFileName "configuration/alarms-example.json"
  parsed <- Aeson.eitherDecodeFileStrict path
  pure $ case parsed of
    Left err  -> counterexample err False
    Right cfg -> wellFormed cfg === Right ()

-- | Configurations written before the query timeout existed keep working.
propLimitsWithoutTimeout :: Property
propLimitsWithoutTimeout = once $
  Aeson.eitherDecode "{\"maxEventBytes\":4096}"
    === Right (AlarmsLimitsConfig (Just 4096) Nothing)

-- | 0 would time out every query, and the value must fit in 'Int' as
--   microseconds.
propQueryTimeoutBounds :: Property
propQueryTimeoutBounds = once $ conjoin
  [ counterexample ("timeseriesQueryTimeoutSecs = " <> show secs) $
      case wellFormed (withTimeout secs) of
        Left msg -> counterexample msg $
          not accepted && "timeseriesQueryTimeoutSecs" `List.isInfixOf` msg
        Right () -> counterexample "accepted" accepted
  | (secs, accepted) <- [(0, False), (1, True), (10, True), (86_400, True), (86_401, False)]
  ]
 where
  -- Otherwise valid: one open producer, allowed by 'testAlarmsConfig'.
  withTimeout secs = tracerConfigWithAlarms testAlarmsConfig
    { alAuthentication = AlarmsAuthConfig [openProducerConfig "p"] []
    , alLimits         = Just (AlarmsLimitsConfig Nothing (Just secs))
    }

-- | The value survives a JSON round trip, and the same object with an extra
--   key is rejected with an error naming that key.
strictRoundTrip :: forall a. (Aeson.FromJSON a, Aeson.ToJSON a, Eq a, Show a) => String -> a -> Property
strictRoundTrip name x = counterexample name $ case Aeson.toJSON x of
  Aeson.Object o -> conjoin
    [ counterexample "round trip" (parseEither Aeson.parseJSON (Aeson.Object o) === Right x)
    , case parseEither (Aeson.parseJSON @a) (insertKey "bogusKey" (Aeson.Object o)) of
        Left err -> counterexample err (property ("bogusKey" `List.isInfixOf` err))
        Right _  -> counterexample "an unknown key was accepted" False
    ]
  other -> counterexample ("not an object: " <> show other) False

-- | Add a key to a JSON object; other values are left alone.
insertKey :: Aeson.Key -> Aeson.Value -> Aeson.Value
insertKey k (Aeson.Object o) = Aeson.Object (KeyMap.insert k (Aeson.Number 1) o)
insertKey _ other            = other

sampleFilter :: AlarmFilterConfig
sampleFilter = AlarmFilterConfig
  { afcSource      = Just "hermod-recon"
  , afcRuleId      = Just "chain-growth"
  , afcMinSeverity = Just (AlarmSeverity Warning)
  , afcScope       = Just (Map.fromList [("nodeId", "relay-1")])
  , afcLabels      = Just (Map.fromList [("team", "node-operations")])
  }

sampleProducer :: ProducerCredentialConfig
sampleProducer = ProducerCredentialConfig
  { pcName = "hermod", pcTokenFile = Just "/run/p.token", pcSource = "hermod-recon" }

sampleReader :: ReaderCredentialConfig
sampleReader = ReaderCredentialConfig
  { rcName = "dashboard", rcTokenFile = "/run/r.token"
  , rcAllowHistory = Just True, rcFilter = Just sampleFilter }

sampleAuth :: AlarmsAuthConfig
sampleAuth = AlarmsAuthConfig { aacProducers = [sampleProducer], aacReaders = [sampleReader] }

sampleLogConsumer :: AlarmsConsumerConfig
sampleLogConsumer = AlarmsConsumerLog
  { aclName = "audit", aclEnabled = Just True, aclFilter = Just sampleFilter }

sampleWebhookConsumer :: AlarmsConsumerConfig
sampleWebhookConsumer = AlarmsConsumerWebhook
  { acwName            = "hook"
  , acwEnabled         = Just False
  , acwFilter          = Just sampleFilter
  , acwUrl             = "https://example.org/hook"
  , acwBearerTokenFile = Just "/run/hook.token"
  , acwQueueCapacity   = Just 10
  , acwRetry           = Just (AlarmsRetryConfig (Just 5) (Just 2) (Just 30))
  }

samplePagerDutyConsumer :: AlarmsConsumerConfig
samplePagerDutyConsumer = AlarmsConsumerPagerDuty
  { acpName           = "oncall"
  , acpEnabled        = Just True
  , acpFilter         = Just sampleFilter
  , acpRoutingKeyFile = "/run/pd.key"
  , acpUrl            = Just "https://events.eu.pagerduty.com/v2/enqueue"
  , acpQueueCapacity  = Just 10
  , acpRetry          = Just (AlarmsRetryConfig Nothing Nothing (Just 300))
  }

sampleFileConsumer :: AlarmsConsumerConfig
sampleFileConsumer = AlarmsConsumerFile
  { acfName          = "jsonl"
  , acfEnabled       = Just True
  , acfFilter        = Just sampleFilter
  , acfPath          = "/var/log/cardano-tracer/alarms.jsonl"
  , acfQueueCapacity = Just 50
  , acfRetry         = Nothing
  }

sampleStdoutConsumer :: AlarmsConsumerConfig
sampleStdoutConsumer = AlarmsConsumerStdout
  { acsName          = "trial"
  , acsEnabled       = Just True
  , acsFilter        = Nothing
  , acsQueueCapacity = Nothing
  , acsRetry         = Just (AlarmsRetryConfig (Just 3) (Just 1) (Just 1))
  , acsFailTransient = Just 2
  , acsFailPermanent = Just False
  }

sampleTraceRule :: AlarmsTraceRuleConfig
sampleTraceRule = AlarmsTraceRuleConfig
  { atrRuleId          = "error-traces"
  , atrSummary         = Just "A trace message with severity error or above"
  , atrThreshold       = AlarmSeverity Error
  , atrSuppressForSecs = Just 60
  , atrLabels          = Just (Map.fromList [("team", "node-operations")])
  }

sampleTimeseriesRule :: AlarmsTimeseriesRuleConfig
sampleTimeseriesRule = AlarmsTimeseriesRuleConfig
  { atsRuleId        = "mempool-high"
  , atsSummary       = Just "More than 200 transactions in mempool"
  , atsSeverity      = AlarmSeverity Warning
  , atsQuery         = "cardano_node_metrics_txsInMempool_int now > 200"
  , atsEvaluateEverySecs = 30
  , atsForSecs       = Just 600
  , atsRepeatEverySecs = Just 3600
  , atsLabels        = Just (Map.fromList [("team", "node-operations")])
  }

sampleAlarmsConfig :: AlarmsConfig
sampleAlarmsConfig = AlarmsConfig
  { alEndpoint            = Endpoint "127.0.0.1" 3210 (Just False)
  , alAllowOpenProducer   = Just True
  , alAllowHttp           = Just True
  , alRetention           = AlarmsRetentionConfig (Just 600) (Just 1000)
  , alLimits              = Just (AlarmsLimitsConfig (Just 4096) (Just 10))
  , alEscalation          = Just (AlarmsEscalationConfig (Just 600))
  , alAuthentication      = sampleAuth
  , alConsumers           = [ sampleLogConsumer, sampleWebhookConsumer, samplePagerDutyConsumer
                            , sampleFileConsumer, sampleStdoutConsumer ]
  , alTraceRules          = Just [sampleTraceRule]
  , alTimeseriesRules     = Just [sampleTimeseriesRule]
  , alTimeseriesStatePath = Just "/var/lib/cardano-tracer/alarm-state.json"
  }

--------------------------------------------------------------------------------
-- Startup checks
--------------------------------------------------------------------------------

-- | An alarm section that passes 'wellFormed', to vary one thing at a time.
validAlarms :: AlarmsConfig
validAlarms = testAlarmsConfig
  { alAuthentication = AlarmsAuthConfig [openProducerConfig "p"] [] }

timeseriesEndpoint :: TracerConfig -> TracerConfig
timeseriesEndpoint cfg = cfg { hasTimeseries = Just (Endpoint "127.0.0.1" 3300 Nothing) }

aTimeseriesRule :: Text -> AlarmsTimeseriesRuleConfig
aTimeseriesRule rid = AlarmsTimeseriesRuleConfig
  { atsRuleId            = rid
  , atsSummary           = Nothing
  , atsSeverity          = AlarmSeverity Warning
  , atsQuery             = "m now > 1"
  , atsEvaluateEverySecs = 30
  , atsForSecs           = Nothing
  , atsRepeatEverySecs   = Nothing
  , atsLabels            = Nothing
  }

aTraceRule :: Text -> Maybe Word64 -> AlarmsTraceRuleConfig
aTraceRule rid suppress = AlarmsTraceRuleConfig rid Nothing (AlarmSeverity Error) suppress Nothing

aReader :: AlarmFilterConfig -> ReaderCredentialConfig
aReader f = ReaderCredentialConfig
  { rcName = "r", rcTokenFile = "/run/r.token", rcAllowHistory = Just True, rcFilter = Just f }

noFilterConfig :: AlarmFilterConfig
noFilterConfig = AlarmFilterConfig Nothing Nothing Nothing Nothing Nothing

tlsEndpoint :: Endpoint
tlsEndpoint = Endpoint "127.0.0.1" 0 (Just True)

-- | Each misconfiguration that would otherwise only show while the tracer
--   runs, or not at all, is rejected by 'wellFormed' with its own message.
propStartupChecks :: Property
propStartupChecks = once $ conjoin
  [ counterexample what (expectRejectedContaining message cfg)
  | (what, message, cfg) <-
      [ ( "a retention without any limit", "retention needs"
        , with \c -> c { alRetention = AlarmsRetentionConfig Nothing Nothing } )
      , ( "a retention with maxAgeSecs 0", "retention needs"
        , with \c -> c { alRetention = AlarmsRetentionConfig (Just 0) (Just 10) } )
      , ( "a retention with maxEvents 0", "retention needs"
        , with \c -> c { alRetention = AlarmsRetentionConfig (Just 10) (Just 0) } )
      , ( "TLS without a certificate", "asks for TLS"
        , with \c -> c { alEndpoint = tlsEndpoint, alAllowHttp = Nothing } )
      , ( "TLS without a certificate, allowHttp false", "asks for TLS"
        , with \c -> c { alEndpoint = tlsEndpoint, alAllowHttp = Just False } )
      , ( "a reader filter with a scope", "must not contain scope or labels"
        , with \c -> c { alAuthentication = AlarmsAuthConfig []
            [aReader noFilterConfig { afcScope = Just (Map.singleton "nodeId" "n") }] } )
      , ( "a reader filter with labels", "must not contain scope or labels"
        , with \c -> c { alAuthentication = AlarmsAuthConfig []
            [aReader noFilterConfig { afcLabels = Just (Map.singleton "team" "ops") }] } )
      , ( "a producer with the source trace", "must not be trace or timeseries"
        , with \c -> c { alAuthentication = AlarmsAuthConfig
            [ProducerCredentialConfig "p" (Just "/run/p.token") "trace"] [] } )
      , ( "a producer with the source timeseries", "must not be trace or timeseries"
        , with \c -> c { alAuthentication = AlarmsAuthConfig
            [ProducerCredentialConfig "p" (Just "/run/p.token") "timeseries"] [] } )
      , ( "two trace rules with one ruleId", "duplicate ruleId in traceRules"
        , with \c -> c { alTraceRules = Just [aTraceRule "r" Nothing, aTraceRule "r" (Just 60)] } )
      , ( "two timeseries rules with one ruleId", "duplicate ruleId in timeseriesRules"
        , timeseriesEndpoint $ with \c -> c
            { alTimeseriesRules = Just [aTimeseriesRule "r", (aTimeseriesRule "r") { atsQuery = "m now > 2" }] } )
      , ( "a trace rule with suppressForSecs 0", "suppressForSecs must be at least 1"
        , with \c -> c { alTraceRules = Just [aTraceRule "r" (Just 0)] } )
      , ( "a timeseries rule with evaluateEverySecs 0", "evaluateEverySecs must be between"
        , timeseriesEndpoint $ with \c -> c
            { alTimeseriesRules = Just [(aTimeseriesRule "r") { atsEvaluateEverySecs = 0 }] } )
      , ( "a timeseries rule with evaluateEverySecs 86401", "evaluateEverySecs must be between"
        , timeseriesEndpoint $ with \c -> c
            { alTimeseriesRules = Just [(aTimeseriesRule "r") { atsEvaluateEverySecs = 86401 }] } )
      , ( "timeseries rules without hasTimeseries", "timeseriesRules require hasTimeseries"
        , with \c -> c { alTimeseriesRules = Just [aTimeseriesRule "r"] } )
      , ( "a queueCapacity of 0", "queueCapacity must be at least 1"
        , with \c -> c { alConsumers =
            [AlarmsConsumerStdout "out" Nothing Nothing (Just 0) Nothing Nothing Nothing] } )
      ]
  ]
 where
  with f = tracerConfigWithAlarms (f validAlarms)

-- | The control for 'propStartupChecks': the same configurations, one step
--   to the valid side, pass. Without it the rejections could all be due to
--   something else in the fixture.
propStartupChecksAccept :: Property
propStartupChecksAccept = once $ conjoin
  [ counterexample what (wellFormed cfg === Right ())
  | (what, cfg) <-
      [ ( "the fixture itself", with id )
      , ( "a retention by age only"
        , with \c -> c { alRetention = AlarmsRetentionConfig (Just 1) Nothing } )
      , ( "a retention by count only"
        , with \c -> c { alRetention = AlarmsRetentionConfig Nothing (Just 1) } )
      , ( "TLS without a certificate, allowHttp true"
        , with \c -> c { alEndpoint = tlsEndpoint, alAllowHttp = Just True } )
      , ( "TLS with a certificate"
        , (with \c -> c { alEndpoint = tlsEndpoint, alAllowHttp = Nothing })
            { tlsCertificate = Just (Certificate "cert.pem" "key.pem" Nothing) } )
      , ( "a reader filter with source, ruleId and minSeverity"
        , with \c -> c { alAuthentication = AlarmsAuthConfig []
            [aReader (AlarmFilterConfig (Just "trace") (Just "r") (Just (AlarmSeverity Warning))
                        Nothing Nothing)] } )
      , ( "two rules with different ruleIds, of either kind"
        , timeseriesEndpoint $ with \c -> c
            { alTraceRules      = Just [aTraceRule "r" (Just 1), aTraceRule "s" Nothing]
            , alTimeseriesRules = Just [aTimeseriesRule "r", (aTimeseriesRule "s") { atsEvaluateEverySecs = 86400 }]
            } )
      , ( "a queueCapacity of 1"
        , with \c -> c { alConsumers =
            [AlarmsConsumerStdout "out" Nothing Nothing (Just 1) Nothing Nothing Nothing] } )
      ]
  ]
 where
  with f = tracerConfigWithAlarms (f validAlarms)

-- | Without a @retention@ key the alarms are still pruned: by the default.
propRetentionDefault :: Property
propRetentionDefault = once $
  case Aeson.eitherDecode minimalAlarms of
    Left err  -> counterexample err False
    Right cfg -> conjoin
      [ alRetention cfg === defaultRetention
      , defaultRetention === AlarmsRetentionConfig (Just 604800) (Just 100000)
      ]
 where
  minimalAlarms = BSL.concat
    [ "{\"endpoint\":{\"epHost\":\"127.0.0.1\",\"epPort\":3210},"
    , "\"authentication\":{\"producers\":[],\"readers\":[]},\"consumers\":[]}"
    ]

-- | Two producers, or two readers, with one token: a request with that
--   token could be either of them.
propDuplicateTokensRejected :: Property
propDuplicateTokensRejected = forAll genShortText \token -> ioProperty $
  withTokenFile token \file1 -> withTokenFile (token <> "\n") \file2 -> do
    let producer name file = ProducerCredentialConfig name (Just file) "test-src"
        reader   name file = ReaderCredentialConfig name file (Just True) Nothing
    producers <- try @IOException . void $
      loadCredentials (AlarmsAuthConfig [producer "a" file1, producer "b" file2] [])
    readers   <- try @IOException . void $
      loadCredentials (AlarmsAuthConfig [] [reader "a" file1, reader "b" file2])
    -- One token for a producer and for a reader is no clash: the tables
    -- are separate.
    mixed     <- try @IOException . void $
      loadCredentials (AlarmsAuthConfig [producer "a" file1] [reader "b" file2])
    pure $ conjoin
      [ counterexample "two producers with one token must be rejected" (isLeft producers)
      , counterexample "two readers with one token must be rejected"   (isLeft readers)
      , counterexample "a producer and a reader may share a token"     (not (isLeft mixed))
      ]

-- | A rule whose query can never be evaluated is reported when the tracer
--   starts, not at every evaluation.
propBadQueryStopsStartup :: Property
propBadQueryStopsStartup = once $ ioProperty do
  bundle <- mkTraceBundle (SeverityF (Just Warning))
  let registryWith q = try @IOException . void $ newAlarmRegistry (assorted bundle) validAlarms
        { alTimeseriesRules = Just [(aTimeseriesRule "broken") { atsQuery = q }] }
  bad  <- registryWith "m now >"
  good <- registryWith "m now > 1"
  pure $ conjoin
    [ case bad of
        Left e   -> counterexample (show e) $
          ("rule broken does not parse" `List.isInfixOf` show e)
        Right () -> counterexample "a query that does not parse was accepted" False
    , counterexample ("a query that parses was rejected: " <> show good) (not (isLeft good))
    ]

-- | A webhook or PagerDuty URL that cannot be posted to is reported when
--   the tracer starts. The message does not repeat the URL, which may hold
--   a secret.
propBadUrlStopsStartup :: Property
propBadUrlStopsStartup = once $ ioProperty do
  let webhook url = AlarmsConsumerWebhook "hook" Nothing Nothing url Nothing Nothing Nothing
      build       = try @IOException . void . consumerFromConfig . webhook
  noUrl     <- build "not a url/SECRET"
  otherUrl  <- build "ftp://example.org/SECRET"
  httpUrl   <- build "http://127.0.0.1:1/hook"
  httpsUrl  <- build "https://example.org/hook"
  pure $ conjoin
    [ counterexample (show bad) $ case bad of
        Left e   -> ("consumer hook is not a valid http(s) URL" `List.isInfixOf` show e)
                      && not ("SECRET" `List.isInfixOf` show e)
        Right () -> False
    | bad <- [noUrl, otherUrl]
    ] .&&. conjoin
    [ counterexample (show ok) (not (isLeft ok)) | ok <- [httpUrl, httpsUrl] ]

--------------------------------------------------------------------------------
-- HTTP delivery
--------------------------------------------------------------------------------

-- | A redirect is not followed and cannot pass later: the URL is wrong.
propClassifyRedirect :: Property
propClassifyRedirect = once $ conjoin
  [ counterexample (show code) $ case classify code of
      DeliveryFailed _ retryable -> not retryable
      DeliverySucceeded          -> False
  | code <- [300, 301, 302, 303, 307, 308, 399]
  ]

-- | A configured first wait is not cut down to the type's default longest
--   wait (60 s for a webhook).
propRetryInitialAboveDefault :: Property
propRetryInitialAboveDefault = once $ ioProperty do
  let webhook retry = AlarmsConsumerWebhook "hook" Nothing Nothing "http://127.0.0.1:1/hook"
                        Nothing Nothing (Just retry)
      waits consumer = case consumer of
        ConsumerPath path -> Just (rpInitialBackoff (dpRetry path), rpMaxBackoff (dpRetry path))
        ConsumerLog{}     -> Nothing
      policyOf = fmap waits . consumerFromConfig . webhook
  onlyInitial <- policyOf (AlarmsRetryConfig Nothing (Just 120) Nothing)
  both        <- policyOf (AlarmsRetryConfig Nothing (Just 120) (Just 600))
  defaults    <- policyOf (AlarmsRetryConfig Nothing Nothing Nothing)
  pure $ conjoin
    [ onlyInitial === Just (120, 120)
    , both        === Just (120, 600)
    , defaults    === Just (1, 60)
    ]

--------------------------------------------------------------------------------
-- Cursors across runs
--------------------------------------------------------------------------------

-- | The history is lost at a restart, but a cursor a reader kept from the
--   earlier run must still be below every cursor of the new run, or the
--   reader would miss alarms. Two stores, the second created later, stand
--   for the two runs. The event ids still count from 0 in each run.
propCursorsGrowAcrossRuns :: Property
propCursorsGrowAcrossRuns = forAll (chooseInt (1, 50)) \n -> ioProperty do
  now     <- getCurrentTime
  earlier <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
  olds    <- for [1 .. n] \i -> do
    req <- mkRequestFromParts (Text.pack (show i)) Error
    insertOrGetExisting earlier testSource now req
  threadDelay 2_000  -- the later run starts at a later millisecond
  later   <- newAlarmStore (AlarmsRetentionConfig Nothing Nothing)
  req     <- mkRequestFromParts "first-of-the-later-run" Error
  (new, newEv, _) <- insertOrGetExisting later testSource now req
  pure $ conjoin
    [ counterexample "a cursor of the earlier run is not below the later run's first"
        (property (all (\(old, _, _) -> old < new) olds))
    , counterexample ("eventId " <> show (eventId newEv))
        (property ("-0" `Text.isSuffixOf` eventId newEv))
    ]
