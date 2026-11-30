{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | The @pagerduty@ consumer against a fake PagerDuty Events API v2 endpoint
-- (see @cardano-tracer/docs/alarm-pagerduty-sync.md@, section "Testing"). The
-- fake answers like the real one: @202@ with PagerDuty's documented body, or a
-- scripted @429@. The consumer must POST the documented event shape without an
-- @Authorization@ header, stop after a @202@, and retry after a @429@.
module Cardano.Tracer.Test.Alarms.PagerDutyTests
  ( tests
  ) where

import           Cardano.Logging (SeverityF (..), SeverityS (..))
import           Cardano.Tracer.Configuration (AlarmsConsumerConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Consumers (AlarmConsumer (..), consumerFromConfig,
                   dispatch)
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (dedupKey)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TraceBundle (..), mkTraceBundle)

import           Control.Concurrent.Async (cancel)
import           Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import           Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import           Control.Exception (bracket)
import           Data.Aeson (Value (..), decode)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import           Data.Maybe (isJust, isNothing)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import           Data.Time.Clock (getCurrentTime)
import           Network.HTTP.Types (Header, Status, hAuthorization, hContentType, status202,
                   status429)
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
withPagerDutyConsumer statuses action = do
  script <- newMVar statuses
  seen   <- newChan
  testWithApplication (pure (fakeEventsApi script seen)) \port ->
    withKeyFile (routingKey <> "\n") \keyFile -> do
      let cfg = AlarmsConsumerPagerDuty
            { acpName           = "pd"
            , acpEnabled        = True
            , acpFilter         = Nothing
            , acpRoutingKeyFile = keyFile
            , acpUrl            = Just ("http://127.0.0.1:" <> Text.pack (show port) <> "/v2/enqueue")
            , acpQueueCap       = Nothing
            , acpMaxBackoff     = Just 1
            }
      bracket (consumerFromConfig cfg) stopWorker (action seen)
 where
  stopWorker = \case
    ConsumerHttp{chWorker} -> cancel chWorker
    ConsumerLog{}          -> pure ()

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
