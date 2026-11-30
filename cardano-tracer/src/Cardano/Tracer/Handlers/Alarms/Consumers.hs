{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- 'AlarmConsumer' is a sum type whose two constructors define disjoint record
-- fields (cl* for 'ConsumerLog', ch* for 'ConsumerHttp'). Every use is via
-- 'RecordWildCards'\/'NamedFieldPuns' pattern binding, never as a selector.
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | Statically configured alarm dispatch targets. Two variants:
--
--   * 'ConsumerLog' — synchronous meta-trace with the alarm payload.
--   * 'ConsumerHttp' — the @webhook@ and @pagerduty@ consumer types. Enqueues
--     onto a bounded 'TBQueue'; a worker thread POSTs each event with
--     exponential backoff on transient failures (429, 5xx and network
--     errors) and drop-on-permanent-failure (other 4xx). The two types
--     differ only in the request: @webhook@ posts the 'AlarmEvent' itself,
--     @pagerduty@ a PagerDuty Events API v2 event built by
--     "Cardano.Tracer.Handlers.Alarms.PagerDuty". Never blocks the caller:
--     when the queue is full, the submission is dropped and logged to
--     stderr, matching the concept doc's requirement that a slow destination
--     must not block ingestion.
module Cardano.Tracer.Handlers.Alarms.Consumers
  ( AlarmConsumer (..)
  , consumerFromConfig
  , dispatch
    -- * Exposed for tests
  , Outcome (..)
  , classify
  ) where

import           Cardano.Tracer.Configuration (AlarmFilterConfig, AlarmsConsumerConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Auth (readTokenFile)
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (defaultPagerDutyUrl, pagerDutyEvent)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TracerTrace (..), Trace, traceWith)

import           Control.Concurrent (threadDelay)
import           Control.Concurrent.Async (Async, async, link)
import           Control.Concurrent.STM (atomically)
import           Control.Concurrent.STM.TBQueue (TBQueue, isFullTBQueue, newTBQueueIO, readTBQueue,
                   writeTBQueue)
import           Control.Exception (SomeException, try)
import           Control.Monad (forever, when)
import           Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import           Network.HTTP.Client (HttpException, Manager, RequestBody (..),
                   defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody,
                   requestHeaders, responseStatus)
import           Network.HTTP.Client.TLS (tlsManagerSettings)
import           Network.HTTP.Types (Header, Status (..))
import           System.IO (stderr)

data AlarmConsumer
  = ConsumerLog
      { clName    :: !Text
      , clEnabled :: !Bool
      , clFilter  :: !AlarmFilter
      }
  | ConsumerHttp
      { chKind    :: !Text                -- ^ @webhook@ or @pagerduty@, for log lines
      , chName    :: !Text
      , chEnabled :: !Bool
      , chFilter  :: !AlarmFilter
      , chQueue   :: !(TBQueue AlarmEvent)
      , chWorker  :: !(Async ())
      }

-- | Translate a config entry into a runtime consumer. For the HTTP types,
--   allocates the bounded queue, spawns the delivery worker, and 'link's it
--   to the caller so a worker crash surfaces. A @pagerduty@ consumer reads
--   its routing key here, once; an empty key file stops startup.
consumerFromConfig :: AlarmsConsumerConfig -> IO AlarmConsumer
consumerFromConfig = \case
  AlarmsConsumerLog{aclName, aclEnabled, aclFilter} -> pure ConsumerLog
    { clName    = aclName
    , clEnabled = aclEnabled
    , clFilter  = maybe emptyAlarmFilter filterFromConfig aclFilter
    }
  AlarmsConsumerWebhook{..} ->
    httpConsumer acwEnabled acwFilter acwQueueCap (fromMaybe 60 acwMaxBackoff) HttpTarget
      { htKind    = "webhook"
      , htName    = acwName
      , htUrl     = acwUrl
      , htHeaders = jsonHeader : bearerHeader acwBearerToken
      , htBody    = encode
      }
  AlarmsConsumerPagerDuty{..} -> do
    routingKey <- readTokenFile acpRoutingKeyFile
    when (Text.null routingKey) $
      ioError . userError $ "alarm consumer " <> Text.unpack acpName
                         <> ": routing key file is empty: " <> acpRoutingKeyFile
    httpConsumer acpEnabled acpFilter acpQueueCap (fromMaybe 300 acpMaxBackoff) HttpTarget
      { htKind    = "pagerduty"
      , htName    = acpName
      , htUrl     = fromMaybe defaultPagerDutyUrl acpUrl
      , htHeaders = [jsonHeader]              -- PagerDuty authenticates by routing_key
      , htBody    = encode . pagerDutyEvent routingKey
      }
 where
  jsonHeader = ("Content-Type", "application/json")
  bearerHeader = maybe [] \t -> [("Authorization", "Bearer " <> BSC.pack (Text.unpack t))]

httpConsumer
  :: Bool -> Maybe AlarmFilterConfig -> Maybe Int -> Int -> HttpTarget -> IO AlarmConsumer
httpConsumer enabled mFilter mQueueCap maxBackoff target = do
  queue   <- newTBQueueIO (fromIntegral (max 1 (fromMaybe 1000 mQueueCap)))
  manager <- if "https://" `Text.isPrefixOf` htUrl target
               then newManager tlsManagerSettings
               else newManager defaultManagerSettings
  worker  <- async (runHttpWorker target (max 1 maxBackoff) manager queue)
  link worker
  pure ConsumerHttp
    { chKind    = htKind target
    , chName    = htName target
    , chEnabled = enabled
    , chFilter  = maybe emptyAlarmFilter filterFromConfig mFilter
    , chQueue   = queue
    , chWorker  = worker
    }

dispatch :: Trace IO TracerTrace -> AlarmConsumer -> AlarmEvent -> IO ()
dispatch tracer consumer ev = case consumer of
  ConsumerLog{clName, clEnabled, clFilter}
    | clEnabled && matchesFilter clFilter ev -> traced clName
    | otherwise                              -> pure ()
  ConsumerHttp{chKind, chName, chEnabled, chFilter, chQueue}
    | chEnabled && matchesFilter chFilter ev -> do
        enqueued <- atomically $ do
          full <- isFullTBQueue chQueue
          if full then pure False
                  else writeTBQueue chQueue ev >> pure True
        if enqueued
          then traced chName
          else logLocal
                 (chKind <> " queue full [" <> chName <> "]; dropped eventId "
                                                <> eventId ev)
    | otherwise -> pure ()
 where
  traced :: Text -> IO ()
  traced consumerName =
    traceWith tracer TracerAlarmDispatched
      { ttAlarmDispatchedConsumer = consumerName
      , ttAlarmDispatchedSource   = unAlarmSource (source ev)
      , ttAlarmDispatchedRuleId   = unRuleId (ruleId ev)
      , ttAlarmDispatchedSeverity = severity ev
      , ttAlarmDispatchedSummary  = summary ev
      }

--------------------------------------------------------------------------------
-- HTTP worker
--------------------------------------------------------------------------------

-- | Where and how an HTTP consumer posts an event.
data HttpTarget = HttpTarget
  { htKind    :: !Text
  , htName    :: !Text
  , htUrl     :: !Text
  , htHeaders :: ![Header]
  , htBody    :: !(AlarmEvent -> LBS.ByteString)
  }

runHttpWorker :: HttpTarget -> Int -> Manager -> TBQueue AlarmEvent -> IO ()
runHttpWorker target maxBackoff manager queue = forever $ do
  ev <- atomically (readTBQueue queue)
  deliverWithRetry target maxBackoff manager ev 1

deliverWithRetry :: HttpTarget -> Int -> Manager -> AlarmEvent -> Int -> IO ()
deliverWithRetry target@HttpTarget{htKind, htName} maxBackoff manager ev backoff = do
  outcome <- attempt target manager ev
  case outcome of
    Delivered -> pure ()
    PermanentFailure reason -> logLocal
      (htKind <> " [" <> htName <> "] dropped " <> eventId ev
                       <> " (permanent: " <> reason <> ")")
    Transient reason -> do
      logLocal (htKind <> " [" <> htName <> "] retrying " <> eventId ev
                               <> " in " <> tshow backoff <> "s (" <> reason <> ")")
      threadDelay (backoff * 1_000_000)
      deliverWithRetry target maxBackoff manager ev (min maxBackoff (backoff * 2))

data Outcome = Delivered | PermanentFailure !Text | Transient !Text
  deriving stock (Eq, Show)

attempt :: HttpTarget -> Manager -> AlarmEvent -> IO Outcome
attempt HttpTarget{htUrl, htHeaders, htBody} manager ev = do
  reqR <- try @SomeException (parseRequest (Text.unpack htUrl))
  case reqR of
    Left e -> pure (PermanentFailure ("cannot parse URL: " <> tshow e))
    Right base -> do
      let req = base
            { method         = "POST"
            , requestBody    = RequestBodyLBS (htBody ev)
            , requestHeaders = htHeaders
            }
      respR <- try @HttpException (httpLbs req manager)
      case respR of
        Left  e    -> pure (Transient ("network error: " <> tshow e))
        Right resp -> pure (classify (statusCode (responseStatus resp)))

-- | Any 2xx is success; PagerDuty, for one, answers @202 Accepted@.
classify :: Int -> Outcome
classify code
  | code >= 200 && code < 300 = Delivered
  | code == 429               = Transient "429 rate-limited"
  | code >= 500 && code < 600 = Transient ("server " <> tshow code)
  | code >= 400 && code < 500 = PermanentFailure ("client " <> tshow code)
  | otherwise                 = Transient ("unexpected " <> tshow code)

--------------------------------------------------------------------------------
-- Local logging (never re-enters the alarm pipeline)
--------------------------------------------------------------------------------

logLocal :: Text -> IO ()
logLocal = TIO.hPutStrLn stderr

tshow :: Show a => a -> Text
tshow = Text.pack . show
