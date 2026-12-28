{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- 'AlarmConsumer' has one record constructor ('ConsumerLog') next to a plain
-- one; its fields are only used by pattern binding, never as selectors.
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | The statically configured alarm consumers, built from their
--   configuration:
--
--   * @log@ — a synchronous meta-trace with the alarm payload. It cannot
--     fail, so it is not escalated.
--   * @webhook@, @pagerduty@, @file@ and @stdout@ — delivery paths. Each
--     makes /one/ attempt per call and reports a 'DeliveryResult'; retries,
--     their limits and the traces of every state are the business of
--     "Cardano.Tracer.Handlers.Alarms.Escalation". @webhook@ posts the
--     'AlarmEvent' itself, @pagerduty@ a PagerDuty Events API v2 event built
--     by "Cardano.Tracer.Handlers.Alarms.PagerDuty", @file@ appends the
--     event as one JSON line to a file, and @stdout@ prints it as one JSON
--     line. @stdout@ is for tests and trials: it can be made to fail, so
--     that every escalation outcome can be reached on purpose.
module Cardano.Tracer.Handlers.Alarms.Consumers
  ( AlarmConsumer (..)
  , consumerFromConfig
  , consumerPath
  , dispatchLog
    -- * Exposed for tests
  , classify
  , retryPolicy
  ) where

import           Cardano.Tracer.Configuration (AlarmFilterConfig, AlarmsConsumerConfig (..),
                   AlarmsRetryConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Auth (readTokenFile)
import           Cardano.Tracer.Handlers.Alarms.Escalation (DeliveryPath (..), DeliveryResult (..),
                   RetryPolicy (..))
import           Cardano.Tracer.Handlers.Alarms.PagerDuty (defaultPagerDutyUrl, pagerDutyEvent)
import           Cardano.Tracer.Handlers.Alarms.Types
import           Cardano.Tracer.MetaTrace (TracerTrace (..), Trace, traceWith)

import           Control.Exception (IOException, SomeException, try)
import           Data.Aeson (encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import           Data.IORef (IORef, atomicModifyIORef', newIORef)
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Word (Word64)
import           Network.HTTP.Client (HttpException (..), Manager, RequestBody (..),
                   defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody,
                   requestHeaders, responseStatus)
import           Network.HTTP.Client.TLS (tlsManagerSettings)
import           Network.HTTP.Types (Header, Status (..))
import           System.IO (IOMode (..), hFlush, stdout, withFile)

data AlarmConsumer
  = ConsumerLog
      { clName    :: !Text
      , clEnabled :: !Bool
      , clFilter  :: !AlarmFilter
      }
  | ConsumerPath !DeliveryPath

consumerPath :: AlarmConsumer -> Maybe DeliveryPath
consumerPath = \case
  ConsumerPath p -> Just p
  ConsumerLog{}  -> Nothing

-- | Translate a config entry into a runtime consumer. Credential files (the
--   webhook's bearer token, PagerDuty's routing key) are read here, once; a
--   missing or empty file stops startup, and so does a @file@ consumer's
--   file that cannot be opened for appending.
consumerFromConfig :: AlarmsConsumerConfig -> IO AlarmConsumer
consumerFromConfig = \case
  AlarmsConsumerLog{aclName, aclEnabled, aclFilter} -> pure ConsumerLog
    { clName    = aclName
    , clEnabled = fromMaybe True aclEnabled
    , clFilter  = filterOf aclFilter
    }
  AlarmsConsumerWebhook{..} -> do
    token <- traverse readTokenFile acwBearerTokenFile
    httpPath HttpTarget
      { htKind    = "webhook"
      , htName    = acwName
      , htUrl     = acwUrl
      , htHeaders = jsonHeader : bearerHeader token
      , htBody    = encode
      }
      (fromMaybe True acwEnabled) acwFilter acwQueueCapacity
      (retryPolicy webhookRetry acwRetry)
  AlarmsConsumerPagerDuty{..} -> do
    routingKey <- readTokenFile acpRoutingKeyFile
    httpPath HttpTarget
      { htKind    = "pagerduty"
      , htName    = acpName
      , htUrl     = fromMaybe defaultPagerDutyUrl acpUrl
      , htHeaders = [jsonHeader]              -- PagerDuty authenticates by routing_key
      , htBody    = encode . pagerDutyEvent routingKey
      }
      (fromMaybe True acpEnabled) acpFilter acpQueueCapacity
      (retryPolicy pagerDutyRetry acpRetry)
  AlarmsConsumerFile{..} -> do
    withFile acfPath AppendMode (const (pure ()))  -- fail at startup, not at the first alarm
    pure $ ConsumerPath DeliveryPath
      { dpKind     = "file"
      , dpName     = acfName
      , dpEnabled  = fromMaybe True acfEnabled
      , dpFilter   = filterOf acfFilter
      , dpCapacity = capacityOf acfQueueCapacity
      , dpRetry    = retryPolicy fileRetry acfRetry
      , dpDeliver  = appendLine acfPath
      }
  AlarmsConsumerStdout{..} -> do
    attempts <- newIORef 0
    pure $ ConsumerPath DeliveryPath
      { dpKind     = "stdout"
      , dpName     = acsName
      , dpEnabled  = fromMaybe True acsEnabled
      , dpFilter   = filterOf acsFilter
      , dpCapacity = capacityOf acsQueueCapacity
      , dpRetry    = retryPolicy stdoutRetry acsRetry
      , dpDeliver  = printLine (fromMaybe False acsFailPermanent) (fromMaybe 0 acsFailTransient) attempts
      }
 where
  jsonHeader = ("Content-Type", "application/json")
  bearerHeader = maybe [] \t -> [("Authorization", "Bearer " <> BSC.pack (Text.unpack t))]

filterOf :: Maybe AlarmFilterConfig -> AlarmFilter
filterOf = maybe emptyAlarmFilter filterFromConfig

capacityOf :: Maybe Int -> Int
capacityOf = max 1 . fromMaybe 1000

-- | The trace of the @log@ consumer; other consumers are escalated instead.
dispatchLog :: Trace IO TracerTrace -> AlarmConsumer -> AlarmEvent -> IO ()
dispatchLog tracer consumer ev = case consumer of
  ConsumerLog{clName, clEnabled, clFilter}
    | clEnabled, matchesFilter clFilter ev ->
        traceWith tracer TracerAlarmDispatched
          { ttAlarmDispatchedConsumer = clName
          , ttAlarmDispatchedSource   = unAlarmSource (source ev)
          , ttAlarmDispatchedRuleId   = unRuleId (ruleId ev)
          , ttAlarmDispatchedSeverity = severity ev
          , ttAlarmDispatchedSummary  = summary ev
          }
  _ -> pure ()

--------------------------------------------------------------------------------
-- Retry policies
--------------------------------------------------------------------------------

-- | The defaults of a consumer type: attempts in all, the first wait and the
--   longest wait, in seconds.
data RetryDefaults = RetryDefaults !Int !Word64 !Word64

-- | 8 attempts within about two minutes (waits 1, 2, 4 … 32, 60 s).
webhookRetry :: RetryDefaults
webhookRetry = RetryDefaults 8 1 60

-- | 12 attempts within about 18 minutes (waits 1, 2, 4 … 256, 300, 300 s):
--   an incident should survive a short outage of the Events API.
pagerDutyRetry :: RetryDefaults
pagerDutyRetry = RetryDefaults 12 1 300

-- | A local file either takes the line or does not: 3 attempts.
fileRetry :: RetryDefaults
fileRetry = RetryDefaults 3 1 10

-- | As for a file.
stdoutRetry :: RetryDefaults
stdoutRetry = fileRetry

retryPolicy :: RetryDefaults -> Maybe AlarmsRetryConfig -> RetryPolicy
retryPolicy (RetryDefaults attempts initial longest) cfg = RetryPolicy
  { rpMaxAttempts    = max 1 (pick arpMaxAttempts attempts)
  , rpInitialBackoff = fromIntegral (pick arpInitialBackoffSecs initial)
  , rpMaxBackoff     = fromIntegral (pick arpMaxBackoffSecs longest)
  }
 where
  pick :: (AlarmsRetryConfig -> Maybe a) -> a -> a
  pick field dflt = fromMaybe dflt (cfg >>= field)

--------------------------------------------------------------------------------
-- One HTTP attempt
--------------------------------------------------------------------------------

-- | Where and how an HTTP consumer posts an event.
data HttpTarget = HttpTarget
  { htKind    :: !Text
  , htName    :: !Text
  , htUrl     :: !Text
  , htHeaders :: ![Header]
  , htBody    :: !(AlarmEvent -> LBS.ByteString)
  }

httpPath :: HttpTarget -> Bool -> Maybe AlarmFilterConfig -> Maybe Int -> RetryPolicy -> IO AlarmConsumer
httpPath target enabled mFilter mCapacity policy = do
  manager <- if "https://" `Text.isPrefixOf` htUrl target
               then newManager tlsManagerSettings
               else newManager defaultManagerSettings
  pure $ ConsumerPath DeliveryPath
    { dpKind     = htKind target
    , dpName     = htName target
    , dpEnabled  = enabled
    , dpFilter   = filterOf mFilter
    , dpCapacity = capacityOf mCapacity
    , dpRetry    = policy
    , dpDeliver  = post target manager
    }

post :: HttpTarget -> Manager -> AlarmEvent -> IO DeliveryResult
post HttpTarget{htUrl, htHeaders, htBody} manager ev = do
  reqR <- try @SomeException (parseRequest (Text.unpack htUrl))
  case reqR of
    Left e -> pure (DeliveryFailed ("cannot parse URL: " <> tshow e) False)
    Right base -> do
      let req = base
            { method         = "POST"
            , requestBody    = RequestBodyLBS (htBody ev)
            , requestHeaders = htHeaders
            }
      respR <- try @HttpException (httpLbs req manager)
      pure case respR of
        Left  e    -> DeliveryFailed ("network error: " <> describe e) True
        Right resp -> classify (statusCode (responseStatus resp))
 where
  -- Without the request: its body holds PagerDuty's routing key, and the
  --   reason is traced.
  describe = \case
    HttpExceptionRequest _ content -> tshow content
    InvalidUrlException url reason -> Text.pack (url <> ": " <> reason)

-- | Any 2xx is success; PagerDuty, for one, answers @202 Accepted@. A rate
--   limit and server errors may pass; another client error will not.
classify :: Int -> DeliveryResult
classify code
  | code >= 200 && code < 300 = DeliverySucceeded
  | code == 429               = DeliveryFailed "429 rate-limited" True
  | code >= 500 && code < 600 = DeliveryFailed ("server " <> tshow code) True
  | code >= 400 && code < 500 = DeliveryFailed ("client " <> tshow code) False
  | otherwise                 = DeliveryFailed ("unexpected " <> tshow code) True

--------------------------------------------------------------------------------
-- One file attempt
--------------------------------------------------------------------------------

-- | Append the event as one JSON line. The file is opened for each alarm, so
--   it can be rotated or removed while the tracer runs.
appendLine :: FilePath -> AlarmEvent -> IO DeliveryResult
appendLine path ev = do
  r <- try @IOException $ withFile path AppendMode \h -> LBS.hPut h (encode ev <> "\n")
  pure case r of
    Right () -> DeliverySucceeded
    Left e   -> DeliveryFailed ("write failed: " <> tshow e) True

--------------------------------------------------------------------------------
-- One stdout attempt
--------------------------------------------------------------------------------

-- | Print the event as one JSON line, unless told to fail: with
--   @failPermanent@ every attempt fails and may not be retried; otherwise the
--   path's first @failTransient@ attempts (counted over all alarms) fail and
--   may be retried.
printLine :: Bool -> Int -> IORef Int -> AlarmEvent -> IO DeliveryResult
printLine failPermanent failTransient attempts ev = do
  n <- atomicModifyIORef' attempts \k -> (k + 1, k + 1)
  if failPermanent
    then pure (DeliveryFailed "failing on purpose (failPermanent)" False)
    else if n <= failTransient
      then pure (DeliveryFailed ("failing on purpose: attempt " <> tshow n <> " of the first "
                                   <> tshow failTransient <> " (failTransient)") True)
      else do
        BS.hPut stdout (LBS.toStrict (encode ev) <> "\n")  -- one write: a line of its own
        hFlush stdout
        pure DeliverySucceeded

tshow :: Show a => a -> Text
tshow = Text.pack . show
