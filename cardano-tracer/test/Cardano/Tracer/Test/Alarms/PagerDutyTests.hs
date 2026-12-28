{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @pagerduty@ consumer against a fake PagerDuty Events API v2 endpoint
-- (see @cardano-tracer/docs/alarm-pagerduty-sync.md@, section "Testing"). The
-- fake answers like the real one: @202@ with PagerDuty's documented body, or a
-- scripted error. The alarm goes through the escalation manager, as in the
-- tracer, with waits of milliseconds: the consumer must POST the documented
-- event shape without an @Authorization@ header, stop after a @202@, be
-- retried after a @429@ or @500@, and not be retried after a @400@. The same
-- fake endpoint checks that a @webhook@ consumer sends the token from its
-- @bearerTokenFile@.
module Cardano.Tracer.Test.Alarms.PagerDutyTests
  ( tests
  ) where

import           Cardano.Logging (Trace, contramapM')
import           Cardano.Logging.Types (SeverityS (..))
import           Cardano.Tracer.Configuration (AlarmsConsumerConfig (..), AlarmsRetryConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Consumers (AlarmConsumer (..), consumerFromConfig)
import           Cardano.Tracer.Handlers.Alarms.Escalation
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (dedupKey)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TracerTrace (..))

import           Control.Concurrent (threadDelay)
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
import           Network.HTTP.Types (Header, Status, hAuthorization, hContentType, hLocation,
                   status202, status302, status307, status400, status429, status500, statusCode)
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
  [ testProperty "202: one POST with the documented event"     (once prop202)
  , testProperty "429 then 202: retried with the same body"    (once prop429ThenRetry)
  , testProperty "webhook: Bearer token from bearerTokenFile"  (once propWebhookBearer)
  , testProperty "202 is delivered"                            (once propDeliveredOutcome)
  , testProperty "400 fails at once, without a retry"          (once propPermanentOutcome)
  , testProperty "500s are retried until maxAttempts"          (once propExhaustedOutcome)
  , testProperty "retry policy: configured fields and defaults" (once propRetryPolicyConfig)
  , testProperty "302: not followed, failed at once"            (once (propRedirectNotFollowed status302))
  , testProperty "307: not followed, the token stays here"      (once (propRedirectNotFollowed status307))
  ]

-- | A @202@ is a delivery: exactly one request, carrying the event shape
--   from the concept's mapping table.
prop202 :: Property
prop202 = ioProperty $ withPagerDutyPath [status202] \seen escalateIt _ -> do
  ev <- sampleEvent
  escalateIt ev
  first  <- timeout 5_000_000 (readChan seen)
  -- A retry would come after 10 ms; a 202 must not be retried.
  second <- timeout 300_000 (readChan seen)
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
prop429ThenRetry = ioProperty $ withPagerDutyPath [status429, status202] \seen escalateIt _ -> do
  ev <- sampleEvent
  escalateIt ev
  first  <- timeout 5_000_000 (readChan seen)
  second <- timeout 5_000_000 (readChan seen)
  third  <- timeout 300_000 (readChan seen)
  pure $ conjoin
    [ counterexample "no first request"         (isJust first)
    , counterexample "no retry after the 429"   (isJust second)
    , counterexample "the retry must resend the same event"
        ((seenBody <$> first) === (seenBody <$> second))
    , counterexample "no further request after the 202" (isNothing third)
    ]

--------------------------------------------------------------------------------
-- Escalation outcomes
--------------------------------------------------------------------------------

propDeliveredOutcome :: Property
propDeliveredOutcome = ioProperty $
  withPagerDutyPath [status202] \_ escalateIt traces -> do
    sampleEvent >>= escalateIt
    evs <- waitForOutcome traces
    pure $ counterexample (show evs) $ outcomes evs === ["escalating", "delivered 1"]

-- | A @400@ will not pass on a second try: failed after a single attempt.
propPermanentOutcome :: Property
propPermanentOutcome = ioProperty $
  withPagerDutyPath [status400] \_ escalateIt traces -> do
    sampleEvent >>= escalateIt
    evs <- waitForOutcome traces
    pure $ counterexample (show evs) $ outcomes evs === ["escalating", "failed 1: client 400"]

-- | @500@s are retried; the third attempt is the last ('fastRetry').
propExhaustedOutcome :: Property
propExhaustedOutcome = ioProperty $
  withPagerDutyPath [status500] \_ escalateIt traces -> do
    sampleEvent >>= escalateIt
    evs <- waitForOutcome traces
    pure $ counterexample (show evs) $
      outcomes evs ===
        [ "escalating", "retrying 1", "retrying 2"
        , "failed 3: exhausted after 3 attempts: server 500" ]

-- | A consumer's @retry@ object overrides the defaults field by field.
propRetryPolicyConfig :: Property
propRetryPolicyConfig = ioProperty $ withKeyFile "key\n" \keyFile -> do
  dflt <- policyOf (pagerDuty keyFile Nothing)
  own  <- policyOf (pagerDuty keyFile (Just (AlarmsRetryConfig (Just 2) Nothing (Just 30))))
  pure $ conjoin
    [ dflt === Just (RetryPolicy 12 1 300)
    , own  === Just (RetryPolicy 2 1 30)
    ]
 where
  policyOf cfg = consumerFromConfig cfg >>= \case
    ConsumerPath p -> pure (Just (dpRetry p))
    ConsumerLog{}  -> pure Nothing
  pagerDuty keyFile retry = AlarmsConsumerPagerDuty
    { acpName           = "pd"
    , acpEnabled        = Nothing
    , acpFilter         = Nothing
    , acpRoutingKeyFile = keyFile
    , acpUrl            = Nothing
    , acpQueueCapacity  = Nothing
    , acpRetry          = retry
    }

-- | The escalation traces in a short form.
outcomes :: [TracerTrace] -> [Text]
outcomes = concatMap \case
  TracerAlarmEscalating{}        -> ["escalating"]
  TracerAlarmRetrying{..}        -> ["retrying " <> tshow ttAlarmRetryingAttempt]
  TracerAlarmDelivered{..}       -> ["delivered " <> tshow ttAlarmDeliveredAttempts]
  TracerAlarmPermanentlyFailed{..} ->
    ["failed " <> tshow ttAlarmPermanentlyFailedAttempts <> ": " <> ttAlarmPermanentlyFailedReason]
  TracerAlarmCancelled{}         -> ["cancelled"]
  _                              -> []
 where
  tshow = Text.pack . show

-- | The traces once the escalation is delivered or has failed; polls for at
--   most 5 s.
waitForOutcome :: IO [TracerTrace] -> IO [TracerTrace]
waitForOutcome traces = go (500 :: Int)
 where
  go n = do
    evs <- traces
    if any terminal evs || n <= 0 then pure evs else threadDelay 10_000 >> go (n - 1)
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
      withPath AlarmsConsumerWebhook
        { acwName            = "hook"
        , acwEnabled         = Nothing
        , acwFilter          = Nothing
        , acwUrl             = baseUrl <> "/hook"
        , acwBearerTokenFile = Just tokenFile
        , acwQueueCapacity   = Nothing
        , acwRetry           = Nothing
        }
        \escalateIt _ -> do
          ev <- sampleEvent
          escalateIt ev
          first <- timeout 5_000_000 (readChan seen)
          pure $ case first of
            Nothing -> counterexample "no request reached the fake endpoint" False
            Just Seen{..} -> conjoin
              [ seenPath === "/hook"
              , lookup hAuthorization seenHeaders === Just "Bearer webhook-token"
              , lookup hContentType seenHeaders === Just "application/json"
              , (eventId <$> (decode seenBody :: Maybe AlarmEvent)) === Just (eventId ev)
              ]

-- | A redirect is not followed. The fake endpoint would answer the
--   redirected request with @202@: a client that followed a @302@ would
--   repeat the POST as a GET without the alarm and report a delivery; one
--   that followed a @307@ would send the token on. Here the alarm fails at
--   once, and the endpoint sees the one POST only.
propRedirectNotFollowed :: Status -> Property
propRedirectNotFollowed redirect = ioProperty $
  withFakeEndpoint [redirect, status202] \seen baseUrl ->
    withKeyFile "webhook-token\n" \tokenFile ->
      withPath AlarmsConsumerWebhook
        { acwName            = "hook"
        , acwEnabled         = Nothing
        , acwFilter          = Nothing
        , acwUrl             = baseUrl <> "/hook"
        , acwBearerTokenFile = Just tokenFile
        , acwQueueCapacity   = Nothing
        , acwRetry           = Nothing
        }
        \escalateIt traces -> do
          sampleEvent >>= escalateIt
          evs    <- waitForOutcome traces
          first  <- timeout 5_000_000 (readChan seen)
          second <- timeout 300_000 (readChan seen)
          pure $ conjoin
            [ counterexample (show evs) $ outcomes evs ===
                [ "escalating"
                , "failed 1: redirect " <> Text.pack (show (statusCode redirect)) <> ", not followed" ]
            , counterexample "the POST" $
                fmap (\Seen{..} -> (seenMethod, seenPath)) first === Just ("POST", "/hook")
            , counterexample "a second request: the redirect was followed" (isNothing second)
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
  -- A redirect names another path of this endpoint, which would answer
  -- with the next status of the script, were it followed.
  let location = [ (hLocation, "/redirected") | statusCode status `div` 100 == 3 ]
  respond $ responseLBS status ((hContentType, "application/json") : location)
    "{\"status\":\"success\",\"message\":\"Event processed\",\"dedup_key\":\"test\"}"

-- | Escalates alarms to a @pagerduty@ consumer that points at a fresh fake
--   endpoint. The key file ends in a newline, which the consumer must strip.
withPagerDutyPath
  :: [Status]
  -> (Chan Seen -> (AlarmEvent -> IO ()) -> IO [TracerTrace] -> IO a)
  -> IO a
withPagerDutyPath statuses action =
  withFakeEndpoint statuses \seen baseUrl ->
    withKeyFile (routingKey <> "\n") \keyFile ->
      withPath AlarmsConsumerPagerDuty
        { acpName           = "pd"
        , acpEnabled        = Nothing
        , acpFilter         = Nothing
        , acpRoutingKeyFile = keyFile
        , acpUrl            = Just (baseUrl <> "/v2/enqueue")
        , acpQueueCapacity  = Nothing
        , acpRetry          = Nothing
        }
        (action seen)

-- | Builds a consumer from its configuration, with 'fastRetry' instead of
--   its own policy, and runs an escalation manager over it; the action gets
--   the manager's 'escalate' and the traces so far.
withPath
  :: AlarmsConsumerConfig
  -> ((AlarmEvent -> IO ()) -> IO [TracerTrace] -> IO a)
  -> IO a
withPath cfg action = do
  path <- consumerFromConfig cfg >>= \case
    ConsumerPath p -> pure p { dpRetry = fastRetry }
    ConsumerLog{}  -> fail "withPath: not a delivery path"
  (tracer, traces) <- capturingTracer
  bracket (newEscalationManager tracer 3600 [path]) cancelEscalations \mgr ->
    action (escalate mgr) traces

-- | Three attempts, waits of 10 to 20 ms.
fastRetry :: RetryPolicy
fastRetry = RetryPolicy 3 0.01 0.02

capturingTracer :: IO (Trace IO TracerTrace, IO [TracerTrace])
capturingTracer = do
  ref <- newIORef []
  let record = either (const (pure ())) (\t -> atomicModifyIORef' ref \ts -> (t : ts, ())) . snd
  pure (contramapM' record, reverse <$> readIORef ref)

-- | A fresh fake endpoint answering the scripted statuses. The action gets
--   the requests it receives and its base URL.
withFakeEndpoint :: [Status] -> (Chan Seen -> Text -> IO a) -> IO a
withFakeEndpoint statuses action = do
  script <- newMVar statuses
  seen   <- newChan
  testWithApplication (pure (fakeEventsApi script seen)) \port ->
    action seen ("http://127.0.0.1:" <> Text.pack (show port))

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
