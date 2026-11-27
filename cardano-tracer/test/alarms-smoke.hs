-- | Level-2 smoke test for the alarm HTTP surface. Spawns @cardano-tracer@
-- with a scratch config, polls the alarm endpoint until it responds, then
-- walks the auth/idempotency matrix. Self-contained: no shell, no curl.
-- Level 1 (property tests in test/Cardano/Tracer/Test/Alarms/) is run
-- separately with @cabal test cardano-tracer@.
{-# LANGUAGE OverloadedStrings #-}
module Main where

import           Control.Concurrent (threadDelay)
import           Control.Exception (SomeException, bracket, try)
import           Control.Monad (unless, when)
import           Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import           Network.HTTP.Client (Manager, Request (..), RequestBody (..),
                     Response (..), defaultManagerSettings, httpLbs,
                     managerResponseTimeout, newManager, parseRequest,
                     responseTimeoutMicro)
import           Network.HTTP.Types (hAuthorization, hContentType, statusCode)
import           System.Exit (ExitCode (..), exitFailure, exitWith)
import           System.FilePath ((</>))
import           System.IO (IOMode (..), hClose, openFile)
import           System.IO.Temp (withSystemTempDirectory)
import           System.Process (StdStream (..), createProcess, proc, std_err,
                     std_out, terminateProcess, waitForProcess)

main :: IO ()
main = withSystemTempDirectory "alarms-smoke" $ \work -> do
  let prod = "secret-producer"
      rdr  = "secret-reader"
      url  = "http://127.0.0.1:3210/alarms/v1/events"
      pTok = work </> "p.token"
      rTok = work </> "r.token"
      cfg  = work </> "tracer.yaml"
      sock = work </> "forwarder.sock"
      logs = work </> "logs"
      logp = work </> "tracer.log"

  writeFile pTok prod
  writeFile rTok rdr
  writeFile cfg (tracerYaml sock logs pTok rTok)

  withTracer cfg logp $ do
    waitReady url
    runChecks url (BS8.pack prod) (BS8.pack rdr)
  putStrLn "OK"

tracerYaml :: FilePath -> FilePath -> FilePath -> FilePath -> String
tracerYaml sock logs pTok rTok = unlines
  [ "networkMagic: 42"
  , "network: {tag: AcceptAt, contents: " ++ show sock ++ "}"
  , "logging: [{logRoot: " ++ show logs ++ ", logMode: FileMode, logFormat: ForMachine}]"
  , "alarms:"
  , "  alEndpoint: {epHost: \"127.0.0.1\", epPort: 3210, epForceSSL: false}"
  , "  alAllowInsecure: true"
  , "  alAuthentication:"
  , "    aacProducers: [{pcName: p, pcTokenFile: " ++ show pTok ++ ", pcSource: hermod-recon}]"
  , "    aacReaders:   [{rcName: r, rcTokenFile: " ++ show rTok ++ ", rcAllowHistory: true}]"
  , "  alConsumers: [{type: log, name: audit-log, enabled: true}]"
  , "  alTraceRules: [{ruleId: error-traces, threshold: error, suppressForSecs: 60}]"
  ]

withTracer :: FilePath -> FilePath -> IO a -> IO a
withTracer cfg logp act =
  bracket (openFile logp WriteMode) hClose $ \logh ->
    bracket
      (createProcess (proc "cardano-tracer" ["--config", cfg])
         { std_out = UseHandle logh, std_err = UseHandle logh })
      (\(_, _, _, ph) -> do
         terminateProcess ph
         _ <- waitForProcess ph
         return ())
      (\_ -> act)

waitReady :: String -> IO ()
waitReady url = do
  req <- parseRequest url
  mgr <- newManager defaultManagerSettings
    { managerResponseTimeout = responseTimeoutMicro 1_000_000 }
  let probe = req { checkResponse = \_ _ -> return () }
      loop :: Int -> IO ()
      loop 0 = do
        putStrLn "tracer did not come up in 15s"
        exitFailure
      loop n = do
        r <- try (httpLbs probe mgr) :: IO (Either SomeException (Response LBS.ByteString))
        case r of
          Right _ -> return ()
          Left _  -> threadDelay 250_000 >> loop (n - 1)
  loop 60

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

check :: Manager -> Int -> Request -> IO LBS.ByteString
check mgr want req = do
  resp <- httpLbs req mgr
  let got = statusCode (responseStatus resp)
  when (got /= want) $ do
    putStrLn $ "expected " ++ show want ++ ", got " ++ show got
      ++ ": " ++ LBS8.unpack (responseBody resp)
    exitWith (ExitFailure 1)
  return (responseBody resp)

assertSub :: ByteString -> LBS.ByteString -> IO ()
assertSub needle hay =
  unless (needle `BS8.isInfixOf` LBS.toStrict hay) $ do
    putStrLn $ "missing " ++ BS8.unpack needle ++ " in " ++ LBS8.unpack hay
    exitFailure
