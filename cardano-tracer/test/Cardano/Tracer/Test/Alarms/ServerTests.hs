{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The alarm HTTP API, over HTTP: the application of
-- "Cardano.Tracer.Handlers.Alarms.Server" behind a real server on a free
-- port, called with @http-client@. Covers what the unit tests of the store,
-- the filters and the credentials cannot see, because it is decided in the
-- request handlers: which credential a request gets, the status code of
-- every refusal, the body limit, and paging through the history.
module Cardano.Tracer.Test.Alarms.ServerTests
  ( tests
  ) where

import           Cardano.Logging.Types (SeverityS (..))
import           Cardano.Tracer.Configuration
import           Cardano.Tracer.Handlers.Alarms.Registry
import           Cardano.Tracer.Handlers.Alarms.Server (alarmsApp, maxHistoryLimit)
import           Cardano.Tracer.Handlers.Alarms.Types

import           Control.Exception (bracket)
import           Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import           Data.Foldable (for_, toList)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TIO
import           Data.Time.Clock (getCurrentTime)
import           Network.HTTP.Client (Manager, RequestBody (..), defaultManagerSettings, httpLbs,
                   method, newManager, parseRequest, requestBody, requestHeaders, responseBody,
                   responseStatus)
import           Network.HTTP.Types (Header, hAuthorization, hContentType, statusCode)
import           Network.Wai.Handler.Warp (testWithApplication)
import           System.Directory (getTemporaryDirectory, removeFile)
import           System.IO (hClose, openTempFile)

import           Test.Tasty
import           Test.Tasty.QuickCheck

tests :: TestTree
tests = testGroup "Test.Alarms.Server"
  [ testProperty "ingress: 201, then 200 for the same sourceEventId"     (once propIngress)
  , testProperty "ingress: 400, 401 and 404 for what it refuses"         (once propIngressRefusals)
  , testProperty "ingress: a body over maxEventBytes gets 400"           (once propBodyLimit)
  , testProperty "open producer: only for a request without a header"    (once propOpenProducerOverHttp)
  , testProperty "history: pages follow each other, the last is empty"   (once propPaging)
  , testProperty "history: 400 and 401 for what it cannot read"          (once propHistoryRefusals)
  , testProperty "history: 403 unless the request narrows the filter"    (once propReaderCeiling)
  , testProperty "history: a limit above the maximum is cut to it"       (once propLimitCut)
  ]

--------------------------------------------------------------------------------
-- Fixture
--------------------------------------------------------------------------------

producerToken, readerToken, narrowToken, noHistoryToken :: Text
producerToken  = "producer-token"
readerToken    = "reader-token"
narrowToken    = "narrow-reader-token"
noHistoryToken = "no-history-token"

-- | One token producer; three readers: one that may read everything, one
--   limited to @hermod-recon@ alarms at @warning@ or above, one without
--   history access. 'bodyLimit' is small, so the limit can be reached.
serverConfig :: Bool -> FilePath -> FilePath -> FilePath -> FilePath -> AlarmsConfig
serverConfig withOpenProducer pFile rFile nFile hFile = AlarmsConfig
  { alEndpoint            = Endpoint "127.0.0.1" 0 Nothing
  , alAllowOpenProducer   = Just withOpenProducer
  , alAllowHttp           = Nothing
  , alRetention           = defaultRetention
  , alLimits              = Just (AlarmsLimitsConfig (Just bodyLimit) Nothing)
  , alEscalation          = Nothing
  , alAuthentication      = AlarmsAuthConfig
      { aacProducers =
          ProducerCredentialConfig "with-token" (Just pFile) "hermod-recon"
            : [ ProducerCredentialConfig "open" Nothing "open-source" | withOpenProducer ]
      , aacReaders =
          [ ReaderCredentialConfig "all" rFile (Just True) Nothing
          , ReaderCredentialConfig "narrow" nFile (Just True) (Just AlarmFilterConfig
              { afcSource      = Just "hermod-recon"
              , afcRuleId      = Nothing
              , afcMinSeverity = Just (AlarmSeverity Warning)
              , afcScope       = Nothing
              , afcLabels      = Nothing
              })
          , ReaderCredentialConfig "no-history" hFile Nothing Nothing
          ]
      }
  , alConsumers           = []
  , alTraceRules          = Nothing
  , alTimeseriesRules     = Nothing
  , alTimeseriesStatePath = Nothing
  }

bodyLimit :: Num a => a
bodyLimit = 2048

-- | One HTTP call: method, path with query, headers, body; the answer's
--   status and body.
type Call = ByteString -> String -> [Header] -> LBS.ByteString -> IO (Int, LBS.ByteString)

-- | Run the alarm application on a free port. The action gets the call
--   function and the registry behind the server.
withServer :: Bool -> (Call -> AlarmRegistry -> IO a) -> IO a
withServer withOpenProducer action =
  withTokenFile producerToken \pFile -> withTokenFile readerToken \rFile ->
  withTokenFile narrowToken \nFile -> withTokenFile noHistoryToken \hFile -> do
    let cfg = serverConfig withOpenProducer pFile rFile nFile hFile
    registry <- newAlarmRegistry mempty cfg
    manager  <- newManager defaultManagerSettings
    testWithApplication (pure (alarmsApp cfg registry)) \port ->
      action (call manager port) registry

call :: Manager -> Int -> Call
call manager port verb path headers body = do
  base <- parseRequest ("http://127.0.0.1:" <> show port <> path)
  resp <- httpLbs base { method = verb, requestHeaders = headers, requestBody = RequestBodyLBS body }
                  manager
  pure (statusCode (responseStatus resp), responseBody resp)

withTokenFile :: Text -> (FilePath -> IO a) -> IO a
withTokenFile token = bracket acquire removeFile
 where
  acquire = do
    tmpDir      <- getTemporaryDirectory
    (path, hdl) <- openTempFile tmpDir "alarm-server-test-token"
    TIO.hPutStr hdl token
    hClose hdl
    pure path

bearer :: Text -> Header
bearer token = (hAuthorization, "Bearer " <> BSC.pack (Text.unpack token))

json :: Header
json = (hContentType, "application/json")

events :: String
events = "/alarms/v1/events"

alarm :: Text -> Text -> LBS.ByteString
alarm sid severityName = encode $ object
  [ "sourceEventId" .= sid
  , "raisedAt"      .= ("2026-12-07T10:00:00Z" :: Text)
  , "ruleId"        .= ("chain-growth" :: Text)
  , "severity"      .= severityName
  , "summary"       .= ("Chain did not grow" :: Text)
  ]

-- | The @sourceEventId@s of a history page, and its @nextCursor@.
page :: LBS.ByteString -> Maybe ([Text], Maybe Text)
page body = do
  Object o      <- decode body
  Array evs     <- KeyMap.lookup "events" o
  ids           <- traverse sourceEventIdOf (toList evs)
  cursor        <- case KeyMap.lookup "nextCursor" o of
    Just (String c) -> Just (Just c)
    Just Null       -> Just Nothing
    _               -> Nothing
  pure (ids, cursor)
 where
  sourceEventIdOf (Object ev) | Just (String sid) <- KeyMap.lookup "sourceEventId" ev = Just sid
  sourceEventIdOf _ = Nothing

field :: Text -> LBS.ByteString -> Maybe Value
field name body = do
  Object o <- decode body
  KeyMap.lookup (Key.fromText name) o

expectStatus :: String -> Int -> (Int, LBS.ByteString) -> Property
expectStatus what want (got, body) =
  counterexample (what <> ": expected " <> show want <> ", got " <> show got <> " " <> show body)
    (got === want)

--------------------------------------------------------------------------------
-- Ingress
--------------------------------------------------------------------------------

propIngress :: Property
propIngress = ioProperty $ withServer False \http registry -> do
  first  <- http "POST" events [bearer producerToken, json] (alarm "e1" "critical")
  repeated <- http "POST" events [bearer producerToken, json] (alarm "e1" "critical")
  stored <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure $ conjoin
    [ expectStatus "a new alarm" 201 first
    , field "created" (snd first) === Just (Bool True)
    , expectStatus "the same sourceEventId again" 200 repeated
    , field "created" (snd repeated) === Just (Bool False)
    , field "eventId" (snd repeated) === field "eventId" (snd first)
    , counterexample "the source comes from the credential"
        (map (source . snd) stored === [AlarmSource "hermod-recon"])
    ]

propIngressRefusals :: Property
propIngressRefusals = ioProperty $ withServer False \http registry -> do
  let post headers = http "POST" events headers
  results <- sequence
    [ (,) ("no token, and no open producer", 401) <$> post [json] (alarm "e" "error")
    , (,) ("an unknown token", 401)        <$> post [bearer "nobody", json] (alarm "e" "error")
    , (,) ("a reader's token", 401)        <$> post [bearer readerToken, json] (alarm "e" "error")
    , (,) ("no bearer scheme", 401)        <$> post [(hAuthorization, "Basic abc"), json] (alarm "e" "error")
    , (,) ("malformed JSON", 400)          <$> post [bearer producerToken, json] "{no"
    , (,) ("an empty body", 400)           <$> post [bearer producerToken, json] ""
    , (,) ("a missing field", 400)         <$> post [bearer producerToken, json] "{\"sourceEventId\":\"e\"}"
    , (,) ("an unknown severity", 400)     <$> post [bearer producerToken, json] (alarm "e" "loud")
    , (,) ("another path", 404)            <$> http "POST" "/alarms/v1/other" [bearer producerToken, json] (alarm "e" "error")
    , (,) ("another method", 404)          <$> http "PUT" events [bearer producerToken, json] (alarm "e" "error")
    ]
  stored <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure $ conjoin
    [ expectStatus what want answer | ((what, want), answer) <- results ]
    .&&. counterexample "a refused request must not be stored" (length stored === 0)

propBodyLimit :: Property
propBodyLimit = ioProperty $ withServer False \http registry -> do
  let padded n = encode $ object
        [ "sourceEventId" .= ("big" :: Text)
        , "raisedAt"      .= ("2026-12-07T10:00:00Z" :: Text)
        , "ruleId"        .= ("chain-growth" :: Text)
        , "severity"      .= ("error" :: Text)
        , "summary"       .= Text.replicate n "x"
        ]
      small = padded 100
      big   = padded bodyLimit
  tooBig <- http "POST" events [bearer producerToken, json] big
  stored <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  fits   <- http "POST" events [bearer producerToken, json] small
  pure $ conjoin
    [ counterexample "the fixture's sizes" $
        property (LBS.length small <= bodyLimit && LBS.length big > bodyLimit)
    , expectStatus "a body over the limit" 400 tooBig
    , counterexample "it must not be stored" (length stored === 0)
    , expectStatus "a body within the limit" 201 fits
    ]

-- | The open producer stands for a request that carries no @Authorization@
--   header, and for no other: a wrong token is refused, it does not fall
--   back to the open producer.
propOpenProducerOverHttp :: Property
propOpenProducerOverHttp = ioProperty $ withServer True \http registry -> do
  headerless <- http "POST" events [json] (alarm "open-1" "error")
  wrongToken <- http "POST" events [bearer "nobody", json] (alarm "open-2" "error")
  otherAuth  <- http "POST" events [(hAuthorization, "Basic abc"), json] (alarm "open-3" "error")
  emptyAuth  <- http "POST" events [(hAuthorization, "Bearer "), json] (alarm "open-4" "error")
  withToken  <- http "POST" events [bearer producerToken, json] (alarm "open-5" "error")
  stored     <- readHistoryFiltered registry Nothing 10 emptyAlarmFilter
  pure $ conjoin
    [ expectStatus "no Authorization header" 201 headerless
    , expectStatus "an unknown token" 401 wrongToken
    , expectStatus "another scheme" 401 otherAuth
    , expectStatus "an empty bearer value" 401 emptyAuth
    , expectStatus "the token producer's token" 201 withToken
    , [ (sourceEventId ev, source ev) | (_, ev) <- stored ]
        === [ ("open-1", AlarmSource "open-source"), ("open-5", AlarmSource "hermod-recon") ]
    ]

--------------------------------------------------------------------------------
-- History
--------------------------------------------------------------------------------

postAlarms :: Call -> [(Text, Text)] -> IO ()
postAlarms http posted =
  for_ posted \(sid, sev) -> http "POST" events [bearer producerToken, json] (alarm sid sev)

get :: Call -> Text -> String -> IO (Int, LBS.ByteString)
get http token query = http "GET" (events <> query) [bearer token] ""

propPaging :: Property
propPaging = ioProperty $ withServer False \http _ -> do
  postAlarms http [ (Text.pack ("e" <> show i), "error") | i <- [1 .. 5 :: Int] ]
  let pageOf query = do
        answer <- get http readerToken query
        pure (fst answer, page (snd answer))
      afterCursor cursor = "&after=" <> maybe "" Text.unpack cursor
  p1 <- pageOf "?limit=2"
  let c1 = snd p1 >>= snd
  p2 <- pageOf ("?limit=2" <> afterCursor c1)
  let c2 = snd p2 >>= snd
  p3 <- pageOf ("?limit=2" <> afterCursor c2)
  let c3 = snd p3 >>= snd
  p4 <- pageOf ("?limit=2" <> afterCursor c3)
  everything <- pageOf ""
  pure $ conjoin
    [ fmap fst (snd p1) === Just ["e1", "e2"]
    , fmap fst (snd p2) === Just ["e3", "e4"]
    , fmap fst (snd p3) === Just ["e5"]
    , counterexample "the page after the last alarm is empty, without a cursor"
        (snd p4 === Just ([], Nothing))
    , counterexample "every page is a 200" (map fst [p1, p2, p3, p4] === [200, 200, 200, 200])
    , fmap fst (snd everything) === Just ["e1", "e2", "e3", "e4", "e5"]
    ]

propHistoryRefusals :: Property
propHistoryRefusals = ioProperty $ withServer False \http _ -> do
  postAlarms http [("e1", "error")]
  results <- sequence
    [ (,) ("an unknown parameter", 400)      <$> get http readerToken "?bogus=1"
    , (,) ("an unknown severity", 400)       <$> get http readerToken "?minSeverity=loud"
    , (,) ("a cursor that is no number", 400) <$> get http readerToken "?after=abc"
    , (,) ("a limit that is no number", 400) <$> get http readerToken "?limit=many"
    , (,) ("a negative limit", 400)          <$> get http readerToken "?limit=-1"
    , (,) ("no token", 401)                  <$> http "GET" events [] ""
    , (,) ("an unknown token", 401)          <$> get http "nobody" ""
    , (,) ("a producer's token", 401)        <$> get http producerToken ""
    , (,) ("a reader without allowHistory", 403) <$> get http noHistoryToken ""
    , (,) ("a good request", 200)            <$> get http readerToken "?minSeverity=error&limit=1"
    ]
  pure $ conjoin [ expectStatus what want answer | ((what, want), answer) <- results ]

-- | The narrow reader may read @hermod-recon@ alarms at @warning@ or above.
--   A request must repeat the source and may raise the severity; it gets
--   exactly the alarms that match.
propReaderCeiling :: Property
propReaderCeiling = ioProperty $ withServer False \http registry -> do
  postAlarms http [("info-1", "info"), ("warning-1", "warning"), ("error-1", "error")]
  -- An alarm of another source, which the narrow reader must never see.
  now <- getCurrentTime
  _   <- acceptEvent registry (AlarmSource "trace") IngressRequest
           { irSourceEventId = "trace-1", irRaisedAt = now, irRuleId = RuleId "error-traces"
           , irSeverity = Error, irSummary = "s"
           , irScope = Map.empty, irLabels = Map.empty, irDetails = Nothing }
  refusals <- sequence
    [ (,) "without the source"       <$> get http narrowToken ""
    , (,) "without the severity"     <$> get http narrowToken "?source=hermod-recon"
    , (,) "with a lower severity"    <$> get http narrowToken "?source=hermod-recon&minSeverity=info"
    , (,) "with another source"      <$> get http narrowToken "?source=trace&minSeverity=warning"
    ]
  same   <- get http narrowToken "?source=hermod-recon&minSeverity=warning"
  higher <- get http narrowToken "?source=hermod-recon&minSeverity=error"
  wide   <- get http readerToken ""
  pure $ conjoin
    [ conjoin [ expectStatus what 403 answer | (what, answer) <- refusals ]
    , expectStatus "the reader's own filter" 200 same
    , fmap fst (page (snd same))   === Just ["warning-1", "error-1"]
    , fmap fst (page (snd higher)) === Just ["error-1"]
    , fmap fst (page (snd wide))   === Just ["info-1", "warning-1", "error-1", "trace-1"]
    ]

propLimitCut :: Property
propLimitCut = ioProperty $ withServer False \http registry -> do
  now <- getCurrentTime
  for_ [1 .. maxHistoryLimit + 5] \i ->
    acceptEvent registry (AlarmSource "hermod-recon") IngressRequest
      { irSourceEventId = Text.pack (show i), irRaisedAt = now, irRuleId = RuleId "r"
      , irSeverity = Error, irSummary = "s"
      , irScope = Map.empty, irLabels = Map.empty, irDetails = Nothing }
  answer <- get http readerToken ("?limit=" <> show (maxHistoryLimit * 10))
  pure $ conjoin
    [ expectStatus "a limit above the maximum" 200 answer
    , fmap (length . fst) (page (snd answer)) === Just maxHistoryLimit
    ]
