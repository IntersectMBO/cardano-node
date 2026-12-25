{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @pagerduty@ consumer against a fake PagerDuty Events API v2 endpoint
-- (see @cardano-tracer/docs/alarm-pagerduty-sync.md@, section "Testing"). The
-- fake answers like the real one: @202@ with PagerDuty's documented body, or a
-- scripted @429@. The consumer must POST the documented event shape without an
-- @Authorization@ header, stop after a @202@, and retry after a @429@. The
-- same fake endpoint checks that a @webhook@ consumer sends the token from its
-- @bearerTokenFile@.
module Cardano.Tracer.Test.Alarms.PagerDutyTests
  ( tests
  ) where

import           Cardano.Logging (SeverityF (..), SeverityS (..), Trace, contramapM')
import           Cardano.Tracer.Configuration (AlarmsConsumerConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Consumers (AlarmConsumer (..), consumerFromConfig,
                   dispatch)
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (dedupKey)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TraceBundle (..), TracerTrace (..), mkTraceBundle)

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.Async (cancel)
import           Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import           Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import           Control.Exception (bracket)
import           Data.Aeson (Value (..), decode)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import           Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import           Data.Maybe (isJust, isNothing)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import           Data.Time.Clock (getCurrentTime)
import           Network.HTTP.Types (Header, Status, hAuthorization, hContentType, status202,
                   status400, status429, status500)
import           Network.Wai (Application, rawPathInfo, requestHeaders, requestMethod, responseLBS,
                   strictRequestBody)
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (getTemporaryDirectory, removeFile)
import           System.IO (hClose, openTempFile)
import           System.Timeout (timeout)

import           Test.Tasty
import           Test.Tasty.QuickCheck

tests :: TestTree
tests = testGroup "Test.Alarms.PagerDuty"
  [ testProperty "202: one POST with the documented event"   (once prop202)
  , testProperty "429 then 202: retried with the same body"  (once prop429ThenRetry)
  , testProperty "webhook: Bearer token from bearerTokenFile" (once propWebhookBearer)
  , testProperty "202 traces TracerAlarmDelivered"           (once propDeliveredOutcome)
  , testProperty "400 traces TracerAlarmPermanentlyFailed"   (once propPermanentOutcome)
  , testProperty "5x 500 traces TracerAlarmPermanentlyFailed (exhausted)" (once propExhaustedOutcome)
  ]

-- | A @202@ is a delivery: exactly one request, carrying the event shape
--   from the concept's mapping table.
prop202 :: Property
prop202 = ioProperty $ withPagerDutyConsumer [status202] \seen consumer -> do
  ev <- sampleEvent
  dispatchOnce consumer ev
  first  <- timeout 5_000_000 (readChan seen)
  -- The first retry would come after 1 s; a 202 must not be retried.
  second <- timeout 1_500_000 (readChan seen)
  pure $ case first of
    Nothing -> counterexample "no request reached the fake Events API" False
    Just Seen{..} -> conjoin
      [ seenMethod === "POST"
      , seenPath   === "/v2/enqueue"
      , lookup hContentType seenHeaders === Just "application/json"
      , counterexample "PagerDuty authenticates by routing_key, not by header"
          (isNothing (lookup hAuthorization seenHeaders))
      , field ["routing_key"]         seenBody === Just (String routingKey)
      , field ["event_action"]        seenBody === Just (String "trigger")
      , field ["dedup_key"]           seenBody === Just (String (dedupKey ev))
      , field ["payload", "severity"] seenBody === Just (String "critical")
      , field ["payload", "source"]   seenBody === Just (String "timeseries")
      , counterexample "a 202 must not be retried" (isNothing second)
      ]

-- | A @429@ is transient: the same event is sent again after the backoff,
--   and the @202@ that follows ends the delivery.
prop429ThenRetry :: Property
prop429ThenRetry = ioProperty $ withPagerDutyConsumer [status429, status202] \seen consumer -> do
  ev <- sampleEvent
  dispatchOnce consumer ev
  first  <- timeout 5_000_000 (readChan seen)
  second <- timeout 5_000_000 (readChan seen)
  third  <- timeout 1_500_000 (readChan seen)
  pure $ conjoin
    [ counterexample "no first request"         (isJust first)
    , counterexample "no retry after the 429"   (isJust second)
    , counterexample "the retry must resend the same event"
        ((seenBody <$> first) === (seenBody <$> second))
    , counterexample "no further request after the 202" (isNothing third)
    ]

--------------------------------------------------------------------------------
-- Escalation outcomes via the dummy path
--------------------------------------------------------------------------------

-- | A single @202@ transitions the alarm to @Delivered@, and
--   'TracerAlarmDelivered' fires exactly once.
propDeliveredOutcome :: Property
propDeliveredOutcome = ioProperty $
  withPagerDutyConsumerTraced [status202] \seen _consumer _tracer drained -> do
    _ <- timeout 2_000_000 (readChan seen)
    waitForOutcome drained
    evs <- drained
    pure $ counterexample (show evs) $ conjoin
      [ counterexample "no TracerAlarmDelivered" $
          any isDelivered evs
      , counterexample "no PermanentlyFailed must fire on a 202" $
          not (any isPermanentlyFailed evs)
      ]
 where
  isDelivered TracerAlarmDelivered{} = True
  isDelivered _                      = False

-- | A @400@ is a permanent failure after a single attempt:
--   'TracerAlarmPermanentlyFailed' fires, 'TracerAlarmRetrying' does not.
propPermanentOutcome :: Property
propPermanentOutcome = ioProperty $
  withPagerDutyConsumerTraced [status400] \seen _consumer _tracer drained -> do
    _ <- timeout 2_000_000 (readChan seen)
    waitForOutcome drained
    evs <- drained
    pure $ counterexample (show evs) $ conjoin
      [ counterexample "no TracerAlarmPermanentlyFailed" $
          any isPermanentlyFailed evs
      , counterexample "no TracerAlarmRetrying must fire on a 4xx" $
          not (any isRetrying evs)
      ]
 where
  isRetrying TracerAlarmRetrying{} = True
  isRetrying _                      = False

-- | Five @500@s run the retry budget out and trace
--   'TracerAlarmPermanentlyFailed' with a reason that names \"exhausted\".
propExhaustedOutcome :: Property
propExhaustedOutcome = ioProperty $
  withPagerDutyConsumerTraced
    [status500, status500, status500, status500, status500]
    \_seen _consumer _tracer drained -> do
      waitForOutcome drained
      evs <- drained
      pure $ counterexample (show evs) $ conjoin
        [ counterexample "no final TracerAlarmPermanentlyFailed" $
            any isPermanentlyFailed evs
        , counterexample "reason should name exhaustion" $
            any isExhaustedReason evs
        ]
 where
  isExhaustedReason TracerAlarmPermanentlyFailed{ttAlarmPermanentlyFailedReason = r}
    = "exhausted" `Text.isPrefixOf` r
  isExhaustedReason _ = False

isPermanentlyFailed :: TracerTrace -> Bool
isPermanentlyFailed TracerAlarmPermanentlyFailed{} = True
isPermanentlyFailed _                              = False

-- | Give the HTTP worker a moment to emit its terminal trace after the
--   final HTTP response. Polls up to 5s.
waitForOutcome :: IO [TracerTrace] -> IO ()
waitForOutcome drained = go (50 :: Int)
 where
  go 0 = pure ()
  go n = do
    evs <- drained
    if any terminal evs then pure () else threadDelay 100_000 >> go (n - 1)
  terminal TracerAlarmDelivered{}         = True
  terminal TracerAlarmPermanentlyFailed{} = True
  terminal _                              = False

-- | A @webhook@ consumer reads its token from @bearerTokenFile@ (stripped of
--   the trailing newline) and sends it as a Bearer header, with the
--   'AlarmEvent' itself as the body.
propWebhookBearer :: Property
propWebhookBearer = ioProperty $
  withFakeEndpoint [status202] \seen baseUrl ->
    withKeyFile "webhook-token\n" \tokenFile ->
      withConsumer AlarmsConsumerWebhook
        { acwName            = "hook"
        , acwEnabled         = Nothing
        , acwFilter          = Nothing
        , acwUrl             = baseUrl <> "/hook"
        , acwBearerTokenFile = Just tokenFile
        , acwQueueCapacity   = Nothing
        , acwMaxBackoffSecs  = Just 1
        }
        \consumer -> do
          ev <- sampleEvent
          dispatchOnce consumer ev
          first <- timeout 5_000_000 (readChan seen)
          pure $ case first of
            Nothing -> counterexample "no request reached the fake endpoint" False
            Just Seen{..} -> conjoin
              [ seenPath === "/hook"
              , lookup hAuthorization seenHeaders === Just "Bearer webhook-token"
              , lookup hContentType seenHeaders === Just "application/json"
              , (eventId <$> (decode seenBody :: Maybe AlarmEvent)) === Just (eventId ev)
              ]

--------------------------------------------------------------------------------
-- Fake Events API
--------------------------------------------------------------------------------

-- | One request as the fake endpoint received it.
data Seen = Seen
  { seenMethod  :: !ByteString
  , seenPath    :: !ByteString
  , seenHeaders :: ![Header]
  , seenBody    :: !LBS.ByteString
  }

-- | Records every request and answers with the scripted statuses in turn;
--   the last one repeats. The body is PagerDuty's documented answer.
fakeEventsApi :: MVar [Status] -> Chan Seen -> Application
fakeEventsApi script seen req respond = do
  body <- strictRequestBody req
  writeChan seen (Seen (requestMethod req) (rawPathInfo req) (requestHeaders req) body)
  status <- modifyMVar script \case
    [s]        -> pure ([s], s)
    s : rest   -> pure (rest, s)
    []         -> pure ([], status202)
  respond $ responseLBS status [(hContentType, "application/json")]
    "{\"status\":\"success\",\"message\":\"Event processed\",\"dedup_key\":\"test\"}"

-- | Runs a @pagerduty@ consumer that points at a fresh fake endpoint. The
--   key file ends in a newline, which the consumer must strip. The backoff
--   cap is 1 s to keep the retry test short.
withPagerDutyConsumer :: [Status] -> (Chan Seen -> AlarmConsumer -> IO a) -> IO a
withPagerDutyConsumer statuses action =
  withFakeEndpoint statuses \seen baseUrl ->
    withKeyFile (routingKey <> "\n") \keyFile ->
      withConsumer AlarmsConsumerPagerDuty
        { acpName           = "pd"
        , acpEnabled        = Nothing
        , acpFilter         = Nothing
        , acpRoutingKeyFile = keyFile
        , acpUrl            = Just (baseUrl <> "/v2/enqueue")
        , acpQueueCapacity  = Nothing
        , acpMaxBackoffSecs = Just 1
        }
        (action seen)

-- | Variant of 'withPagerDutyConsumer' that captures every emitted
--   'TracerTrace' and dispatches the alarm through the capturing tracer
--   (both the worker's and the dispatch's traces end up in one list).
withPagerDutyConsumerTraced
  :: [Status]
  -> (Chan Seen -> AlarmConsumer -> Trace IO TracerTrace -> IO [TracerTrace] -> IO a)
  -> IO a
withPagerDutyConsumerTraced statuses action =
  withFakeEndpoint statuses \seen baseUrl ->
    withKeyFile (routingKey <> "\n") \keyFile -> do
      (tracer, drained) <- capturingTracer
      bracket
        (consumerFromConfig tracer AlarmsConsumerPagerDuty
            { acpName           = "pd"
            , acpEnabled        = Nothing
            , acpFilter         = Nothing
            , acpRoutingKeyFile = keyFile
            , acpUrl            = Just (baseUrl <> "/v2/enqueue")
            , acpQueueCapacity  = Nothing
            , acpMaxBackoffSecs = Just 1
            })
        stopWorker
        \consumer -> do
          ev <- sampleEvent
          dispatch tracer consumer ev
          action seen consumer tracer drained
 where
  stopWorker = \case
    ConsumerHttp{chWorker} -> cancel chWorker
    ConsumerLog{}          -> pure ()
    ConsumerFile{}         -> pure ()

-- | Capture every 'TracerTrace' emitted via the returned tracer; the second
--   action yields the captured sequence in emission order.
capturingTracer :: IO (Trace IO TracerTrace, IO [TracerTrace])
capturingTracer = do
  ref <- newIORef []
  let record = either (const (pure ())) (\t -> atomicModifyIORef' ref \ts -> (t : ts, ())) . snd
      drained = reverse <$> readIORef ref
  pure (contramapM' record, drained)

-- | A fresh fake endpoint answering the scripted statuses. The action gets
--   the requests it receives and its base URL.
withFakeEndpoint :: [Status] -> (Chan Seen -> Text -> IO a) -> IO a
withFakeEndpoint statuses action = do
  script <- newMVar statuses
  seen   <- newChan
  testWithApplication (pure (fakeEventsApi script seen)) \port ->
    action seen ("http://127.0.0.1:" <> Text.pack (show port))

-- | Builds a consumer from its configuration and stops its worker afterwards.
withConsumer :: AlarmsConsumerConfig -> (AlarmConsumer -> IO a) -> IO a
withConsumer cfg action = do
  bundle <- mkTraceBundle (SeverityF (Just Warning))
  bracket (consumerFromConfig (assorted bundle) cfg) stopWorker action
 where
  stopWorker = \case
    ConsumerHttp{chWorker} -> cancel chWorker
    ConsumerLog{}          -> pure ()
    ConsumerFile{}         -> pure ()

dispatchOnce :: AlarmConsumer -> AlarmEvent -> IO ()
dispatchOnce consumer ev = do
  bundle <- mkTraceBundle (SeverityF (Just Warning))
  dispatch (assorted bundle) consumer ev

withKeyFile :: Text -> (FilePath -> IO a) -> IO a
withKeyFile content = bracket acquire removeFile
 where
  acquire = do
    tmpDir      <- getTemporaryDirectory
    (path, hdl) <- openTempFile tmpDir "pagerduty-routing-key"
    TIO.hPutStr hdl content
    hClose hdl
    pure path

routingKey :: Text
routingKey = "test-routing-key"

-- | A timeseries alarm: no 'scope', so @payload.source@ falls back to the
--   alarm source.
sampleEvent :: IO AlarmEvent
sampleEvent = do
  now <- getCurrentTime
  pure AlarmEvent
    { schemaVersion = 1
    , eventId       = "1-1"
    , sourceEventId = "ts:high-ping-latency:node=relay-1:1"
    , raisedAt      = now
    , receivedAt    = now
    , source        = AlarmSource "timeseries"
    , ruleId        = RuleId "high-ping-latency"
    , severity      = Critical
    , summary       = "Average node ping latency is above 500 ms"
    , scope         = Map.empty
    , labels        = Map.fromList [("node", "relay-1")]
    , details       = Nothing
    }

-- | The JSON value at a path of object keys in a request body.
field :: [Aeson.Key] -> LBS.ByteString -> Maybe Value
field path body = decode body >>= go path
 where
  go []       v          = Just v
  go (k : ks) (Object o) = KeyMap.lookup k o >>= go ks
  go _        _          = Nothing
