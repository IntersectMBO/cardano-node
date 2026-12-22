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
--   * 'ConsumerHttp' — @webhook@ and @pagerduty@. Enqueues onto a bounded
--     'TBQueue'; the worker POSTs with exponential backoff capped at
--     'maxAttempts' and drops on permanent failures. A full queue traces
--     'TracerAlarmDropped' instead of blocking.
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
import           Control.Concurrent.Async (Async, AsyncCancelled, async, link)
import           Control.Concurrent.MVar (MVar, newMVar, withMVar)
import           Control.Concurrent.STM (atomically)
import           Control.Concurrent.STM.TBQueue (TBQueue, isFullTBQueue, newTBQueueIO, readTBQueue,
                   writeTBQueue)
import           Control.Exception (SomeException, catch, throwIO, try)
import           Control.Monad (forever)
import           Data.Aeson (encode)
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Network.HTTP.Client (HttpException, Manager, RequestBody (..),
                   defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody,
                   requestHeaders, responseStatus)
import           Network.HTTP.Client.TLS (tlsManagerSettings)
import           Network.HTTP.Types (Header, Status (..))
import           System.IO (BufferMode (..), Handle, IOMode (..), hFlush, hSetBuffering, openFile)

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
  | ConsumerFile
      { cfName    :: !Text
      , cfEnabled :: !Bool
      , cfFilter  :: !AlarmFilter
      , cfHandle  :: !Handle              -- ^ the opened file, line-buffered
      , cfLock    :: !(MVar ())           -- ^ serialises concurrent writes
      }

-- | Translate a config entry into a runtime consumer. For the HTTP types,
--   allocates the bounded queue, spawns the delivery worker, and 'link's it
--   to the caller so a worker crash surfaces. Credential files (the
--   webhook's bearer token, PagerDuty's routing key) are read here, once;
--   a missing or empty file stops startup.
consumerFromConfig :: Trace IO TracerTrace -> AlarmsConsumerConfig -> IO AlarmConsumer
consumerFromConfig tracer = \case
  AlarmsConsumerLog{aclName, aclEnabled, aclFilter} -> pure ConsumerLog
    { clName    = aclName
    , clEnabled = fromMaybe True aclEnabled
    , clFilter  = maybe emptyAlarmFilter filterFromConfig aclFilter
    }
  AlarmsConsumerWebhook{..} -> do
    token <- traverse readTokenFile acwBearerTokenFile
    httpConsumer tracer (fromMaybe True acwEnabled) acwFilter acwQueueCapacity
      (fromMaybe 60 acwMaxBackoffSecs) HttpTarget
      { htKind    = "webhook"
      , htName    = acwName
      , htUrl     = acwUrl
      , htHeaders = jsonHeader : bearerHeader token
      , htBody    = encode
      }
  AlarmsConsumerPagerDuty{..} -> do
    routingKey <- readTokenFile acpRoutingKeyFile
    httpConsumer tracer (fromMaybe True acpEnabled) acpFilter acpQueueCapacity
      (fromMaybe 300 acpMaxBackoffSecs) HttpTarget
      { htKind    = "pagerduty"
      , htName    = acpName
      , htUrl     = fromMaybe defaultPagerDutyUrl acpUrl
      , htHeaders = [jsonHeader]              -- PagerDuty authenticates by routing_key
      , htBody    = encode . pagerDutyEvent routingKey
      }
  AlarmsConsumerFile{acfName, acfEnabled, acfFilter, acfPath} -> do
    h <- openFile acfPath AppendMode
    hSetBuffering h LineBuffering
    lock <- newMVar ()
    pure ConsumerFile
      { cfName    = acfName
      , cfEnabled = fromMaybe True acfEnabled
      , cfFilter  = maybe emptyAlarmFilter filterFromConfig acfFilter
      , cfHandle  = h
      , cfLock    = lock
      }
 where
  jsonHeader = ("Content-Type", "application/json")
  bearerHeader = maybe [] \t -> [("Authorization", "Bearer " <> BSC.pack (Text.unpack t))]

httpConsumer
  :: Trace IO TracerTrace -> Bool -> Maybe AlarmFilterConfig
  -> Maybe Int -> Int -> HttpTarget -> IO AlarmConsumer
httpConsumer tracer enabled mFilter mQueueCap maxBackoff target = do
  queue   <- newTBQueueIO (fromIntegral (max 1 (fromMaybe 1000 mQueueCap)))
  manager <- if "https://" `Text.isPrefixOf` htUrl target
               then newManager tlsManagerSettings
               else newManager defaultManagerSettings
  worker  <- async (runHttpWorker tracer target (max 1 maxBackoff) manager queue)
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
    | clEnabled, matchesFilter clFilter ev -> traced clName
    | otherwise                              -> pure ()
  ConsumerHttp{chKind, chName, chEnabled, chFilter, chQueue}
    | chEnabled, matchesFilter chFilter ev -> do
        enqueued <- atomically $ do
          full <- isFullTBQueue chQueue
          if full then pure False
                  else writeTBQueue chQueue ev >> pure True
        if enqueued
          then traced chName
          else traceWith tracer TracerAlarmDropped
                 { ttAlarmDroppedConsumer = chName
                 , ttAlarmDroppedEventId  = eventId ev
                 , ttAlarmDroppedReason   = chKind <> " queue full"
                 }
    | otherwise -> pure ()
  ConsumerFile{cfName, cfEnabled, cfFilter, cfHandle, cfLock}
    | cfEnabled, matchesFilter cfFilter ev -> do
        r <- try @SomeException $ withMVar cfLock \_ -> do
          LBS.hPut cfHandle (encode ev)
          LBS.hPut cfHandle "\n"
          hFlush cfHandle
        case r of
          Right () -> traced cfName
          Left  e  -> traceWith tracer TracerAlarmDropped
                        { ttAlarmDroppedConsumer = cfName
                        , ttAlarmDroppedEventId  = eventId ev
                        , ttAlarmDroppedReason   = "write failed: " <> tshow e
                        }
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

-- | Cap on delivery attempts per event.
maxAttempts :: Int
maxAttempts = 5

runHttpWorker
  :: Trace IO TracerTrace -> HttpTarget -> Int -> Manager
  -> TBQueue AlarmEvent -> IO ()
runHttpWorker tracer target@HttpTarget{htName} maxBackoff manager queue = forever $ do
  ev <- atomically (readTBQueue queue)
  deliverWithRetry tracer target maxAttempts maxBackoff manager ev 1
    `catch` \(e :: AsyncCancelled) -> do
      traceWith tracer TracerAlarmCancelled
        { ttAlarmCancelledConsumer = htName
        , ttAlarmCancelledEventId  = eventId ev
        }
      throwIO e

deliverWithRetry
  :: Trace IO TracerTrace -> HttpTarget -> Int -> Int -> Manager -> AlarmEvent
  -> Int -> IO ()
deliverWithRetry tracer target@HttpTarget{htName} attemptsLeft maxBackoff manager ev backoff = do
  outcome <- attempt target manager ev
  case outcome of
    Delivered -> traceWith tracer TracerAlarmDelivered
      { ttAlarmDeliveredConsumer = htName
      , ttAlarmDeliveredEventId  = eventId ev
      }
    PermanentFailure reason -> traceWith tracer TracerAlarmPermanentlyFailed
      { ttAlarmPermanentlyFailedConsumer = htName
      , ttAlarmPermanentlyFailedEventId  = eventId ev
      , ttAlarmPermanentlyFailedReason   = reason
      }
    Transient reason
      | attemptsLeft <= 1 -> traceWith tracer TracerAlarmPermanentlyFailed
          { ttAlarmPermanentlyFailedConsumer = htName
          , ttAlarmPermanentlyFailedEventId  = eventId ev
          , ttAlarmPermanentlyFailedReason   =
              "exhausted after " <> tshow maxAttempts <> " attempts: " <> reason
          }
      | otherwise -> do
          traceWith tracer TracerAlarmRetrying
            { ttAlarmRetryingConsumer     = htName
            , ttAlarmRetryingEventId      = eventId ev
            , ttAlarmRetryingReason       = reason
            , ttAlarmRetryingBackoffSecs  = backoff
            , ttAlarmRetryingAttemptsLeft = attemptsLeft - 1
            }
          threadDelay (backoff * 1_000_000)
          deliverWithRetry tracer target (attemptsLeft - 1) maxBackoff manager ev
                           (min maxBackoff (backoff * 2))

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

tshow :: Show a => a -> Text
tshow = Text.pack . show
