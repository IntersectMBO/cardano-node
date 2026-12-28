-- | Level-2 smoke test for the alarm HTTP surface. Spawns @cardano-tracer@
-- with a scratch config on a free port, polls the alarm endpoint until it
-- responds, then walks the auth/idempotency matrix. The alarm it posts is
-- escalated to three @stdout@ consumers that reach every outcome: one fails
-- once and is then delivered (printed), one fails permanently, and one waits
-- for a retry when the smoke test stops the tracer, so it must be traced as
-- cancelled. Self-contained: no shell, no curl. On any failure the tracer's
-- log is printed. The binary is taken from @CARDANO_TRACER@, falling back to
-- @cardano-tracer@ on the PATH. Level 1 (property tests in
-- test/Cardano/Tracer/Test/Alarms/) is run separately with @cabal test
-- cardano-tracer@.
{-# LANGUAGE OverloadedStrings #-}
module Main where

import           Control.Concurrent (threadDelay)
import           Control.Exception (SomeException, bracket, displayException, try)
import           Control.Monad (unless, void, when)
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import           Data.Maybe (fromMaybe)
import           GHC.Clock (getMonotonicTime)
import           Network.HTTP.Client (HttpException, Manager, Request (..), RequestBody (..),
                     Response (..), defaultManagerSettings, httpLbs,
                     managerResponseTimeout, newManager, parseRequest,
                     responseTimeoutMicro)
import           Network.HTTP.Types (hAuthorization, hContentType, statusCode)
import           Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), SocketType (Stream),
                     bind, close, defaultProtocol, socket, socketPort, tupleToHostAddress)
import           System.Environment (lookupEnv)
import           System.Exit (exitFailure)
import           System.FilePath ((</>))
import           System.IO (IOMode (..), hClose, hFlush, openFile, stdout)
import           System.IO.Temp (withSystemTempDirectory)
import           System.Process (ProcessHandle, StdStream (..), createProcess,
                     getProcessExitCode, proc, std_err, std_out, terminateProcess,
                     waitForProcess)
import           System.Timeout (timeout)

main :: IO ()
main = withSystemTempDirectory "alarms-smoke" $ \work -> do
  alarmPort <- freePort
  exe  <- fromMaybe "cardano-tracer" <$> lookupEnv "CARDANO_TRACER"
  let prod = "secret-producer"
      rdr  = "secret-reader"
      url  = "http://127.0.0.1:" ++ show alarmPort ++ "/alarms/v1/events"
      pTok = work </> "p.token"
      rTok = work </> "r.token"
      cfg  = work </> "tracer.yaml"
      sock = work </> "forwarder.sock"
      logs = work </> "logs"
      logp = work </> "tracer.log"

  writeFile pTok prod
  writeFile rTok rdr
  writeFile cfg (tracerYaml alarmPort sock logs pTok rTok)

  result <- try . timeout (120 * 1_000_000) $ do
    withTracer exe cfg logp $ \ph -> do
      waitReady ph url
      runChecks url (BS8.pack prod) (BS8.pack rdr)
      awaitLogLine logp delivered 15
    -- The tracer has stopped (SIGTERM) by now.
    checkEscalations logp
  case result of
    Right (Just ()) -> putStrLn "OK"
    Right Nothing   -> failWithLog logp "the smoke test did not finish within 120 s"
    Left (e :: SomeException) -> failWithLog logp (displayException e)

-- | A port nothing listens on right now, so parallel runs on one builder
--   do not collide.
freePort :: IO Int
freePort = bracket (socket AF_INET Stream defaultProtocol) close $ \s -> do
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  fromIntegral <$> socketPort s

tracerYaml :: Int -> FilePath -> FilePath -> FilePath -> FilePath -> String
tracerYaml alarmPort sock logs pTok rTok = unlines
  [ "networkMagic: 42"
  , "network: {tag: AcceptAt, contents: " ++ show sock ++ "}"
  , "logging: [{logRoot: " ++ show logs ++ ", logMode: FileMode, logFormat: ForMachine}]"
  , "alarms:"
  , "  alEndpoint: {epHost: \"127.0.0.1\", epPort: " ++ show alarmPort ++ ", epForceSSL: false}"
  , "  alAuthentication:"
  , "    aacProducers: [{pcName: p, pcTokenFile: " ++ show pTok ++ ", pcSource: hermod-recon}]"
  , "    aacReaders:   [{rcName: r, rcTokenFile: " ++ show rTok ++ ", rcAllowHistory: true}]"
  , "  alConsumers:"
  , "    - {type: log, name: audit-log, enabled: true}"
  , "    - {type: stdout, name: smoke-ok, failTransient: 1,"
  , "       retry: {maxAttempts: 3, initialBackoffSecs: 1, maxBackoffSecs: 1}}"
  , "    - {type: stdout, name: smoke-fail, failPermanent: true}"
  , "    - {type: stdout, name: smoke-pending, failTransient: 100,"
  , "       retry: {maxAttempts: 5, initialBackoffSecs: 60, maxBackoffSecs: 60}}"
  , "  alTraceRules: [{ruleId: error-traces, threshold: error, suppressForSecs: 60}]"
  ]

-- | Not 'withFile': it prefixes every exception thrown by the body with the
--   log's path, which garbles the failure message.
{- HLINT ignore withTracer "Use withFile" -}
withTracer :: FilePath -> FilePath -> FilePath -> (ProcessHandle -> IO a) -> IO a
withTracer exe cfg logp act =
  bracket (openFile logp WriteMode) hClose $ \logh ->
    bracket
      (createProcess (proc exe ["--config", cfg])
         { std_out = UseHandle logh, std_err = UseHandle logh })
      (\(_, _, _, ph) -> terminateProcess ph >> void (waitForProcess ph))
      (\(_, _, _, ph) -> act ph)

-- | Poll until the endpoint answers. Fails at once if the tracer exits
--   (bad config, port taken) and after 30 s if it never answers.
waitReady :: ProcessHandle -> String -> IO ()
waitReady ph url = do
  req   <- parseRequest url
  mgr   <- newManager defaultManagerSettings
    { managerResponseTimeout = responseTimeoutMicro 1_000_000 }
  start <- getMonotonicTime
  let probe = req { checkResponse = \_ _ -> return () }
      loop = do
        exited <- getProcessExitCode ph
        case exited of
          Just code -> fail ("cardano-tracer exited during startup: " ++ show code)
          Nothing -> do
            r <- try (httpLbs probe mgr) :: IO (Either HttpException (Response LBS.ByteString))
            elapsed <- subtract start <$> getMonotonicTime
            case r of
              Right _ -> return ()
              Left _
                | elapsed > 30 -> fail "cardano-tracer did not answer within 30 s"
                | otherwise    -> threadDelay 250_000 >> loop
  loop

runChecks :: String -> ByteString -> ByteString -> IO ()
runChecks url prod rdr = do
  mgr  <- newManager defaultManagerSettings
  base <- parseRequest url
  let ap   = (hAuthorization, "Bearer " <> prod)
      ar   = (hAuthorization, "Bearer " <> rdr)
      ct   = (hContentType, "application/json")
      body = "{\"sourceEventId\":\"s1\",\"raisedAt\":\"2026-08-11T12:00:00Z\",\"ruleId\":\"cg\",\"severity\":\"warning\",\"summary\":\"hi\"}"
      noCheck r = r { checkResponse = \_ _ -> return () }
      post hs b = noCheck base
        { method = "POST", requestHeaders = hs, requestBody = RequestBodyBS b }
      get' hs = noCheck base { method = "GET", requestHeaders = hs }

  b1 <- check mgr 201 (post [ap, ct] body)
  assertSub "\"created\":true"  b1

  b2 <- check mgr 200 (post [ap, ct] body)
  assertSub "\"created\":false" b2

  b3 <- check mgr 200 (get' [ar])
  assertSub "\"eventId\""       b3

  _  <- check mgr 401 (get' [])
  _  <- check mgr 401 (get' [(hAuthorization, "Bearer wrong")])
  _  <- check mgr 401 (post [ar, ct] body)
  _  <- check mgr 400 (post [ap, ct] "{no")
  return ()

--------------------------------------------------------------------------------
-- Escalation outcomes, read from the tracer's log
--------------------------------------------------------------------------------

-- | The trace of the alarm's delivery on @smoke-ok@: its second attempt.
delivered :: [ByteString]
delivered = ["\"kind\":\"TracerAlarmDelivered\"", "\"consumer\":\"smoke-ok\"", "\"attempts\":2"]

-- | After the tracer stopped: every outcome was traced, and the alarm was
--   printed once (the resubmission in 'runChecks' is a duplicate, not a new
--   alarm).
checkEscalations :: FilePath -> IO ()
checkEscalations logp = do
  ls <- BS8.lines <$> BS8.readFile logp
  let expect what needles =
        unless (any (\l -> all (`BS8.isInfixOf` l) needles) ls) $
          fail ("no trace of " ++ what ++ " in the tracer's log")
  expect "the retry on smoke-ok"
    ["\"kind\":\"TracerAlarmRetrying\"", "\"consumer\":\"smoke-ok\"", "\"attempt\":1"]
  expect "the delivery on smoke-ok" delivered
  expect "the permanent failure on smoke-fail"
    ["\"kind\":\"TracerAlarmPermanentlyFailed\"", "\"consumer\":\"smoke-fail\"", "\"attempts\":1"]
  expect "the cancellation on smoke-pending at shutdown"
    ["\"kind\":\"TracerAlarmCancelled\"", "\"consumer\":\"smoke-pending\"", "\"attempts\":1"]
  let printed = filter ("\"schemaVersion\":1" `BS8.isInfixOf`) ls
  unless (length printed == 1 && any ("\"sourceEventId\":\"s1\"" `BS8.isInfixOf`) printed) $
    fail ("expected the alarm printed once by smoke-ok, got " ++ show (length printed) ++ " lines")

-- | Poll the tracer's log until a line contains every needle.
awaitLogLine :: FilePath -> [ByteString] -> Double -> IO ()
awaitLogLine logp needles secs = do
  start <- getMonotonicTime
  let loop = do
        ls <- BS8.lines <$> BS8.readFile logp
        elapsed <- subtract start <$> getMonotonicTime
        if any (\l -> all (`BS8.isInfixOf` l) needles) ls
          then return ()
          else if elapsed > secs
            then fail ("no line with " ++ show needles ++ " in the tracer's log within "
                       ++ show secs ++ " s")
            else threadDelay 250_000 >> loop
  loop

check :: Manager -> Int -> Request -> IO LBS.ByteString
check mgr want req = do
  resp <- httpLbs req mgr
  let got = statusCode (responseStatus resp)
  when (got /= want) $
    fail $ BS8.unpack (method req) ++ " " ++ BS8.unpack (path req)
      ++ ": expected " ++ show want ++ ", got " ++ show got
      ++ ": " ++ LBS8.unpack (responseBody resp)
  return (responseBody resp)

assertSub :: ByteString -> LBS.ByteString -> IO ()
assertSub needle hay =
  unless (needle `BS8.isInfixOf` LBS.toStrict hay) $
    fail $ "missing " ++ BS8.unpack needle ++ " in " ++ LBS8.unpack hay

-- | Report the failure with the end of the tracer's log, then exit 1.
failWithLog :: FilePath -> String -> IO ()
failWithLog logp msg = do
  putStrLn ("FAIL: " ++ msg)
  logText <- try (BS8.readFile logp) :: IO (Either SomeException ByteString)
  putStrLn "--- end of tracer.log ---"
  case logText of
    Right txt -> mapM_ BS8.putStrLn (lastN 40 (BS8.lines txt))
    Left e    -> putStrLn ("(cannot read the log: " ++ displayException e ++ ")")
  hFlush stdout
  exitFailure
 where
  lastN n xs = drop (length xs - n) xs
