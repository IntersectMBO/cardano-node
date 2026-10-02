
module Cardano.Unlog.BackendDB
       ( prepareDB
       , readRunLogsBare
       , runLiftLogObjectsDB
       , LoadFromDB(..)
       , LoadLogObjects(..)
       , LoadSummaryOnly(..)

       -- specific SQLite queries or statements
       , getSummary
       , getLastUTxOSize
       , getTraceFreqs
       , selectAll
       , sqlGetEvent
       , sqlGetTxns
       , sqlGetResource
       , sqlGetSlot
       , sqlOrdered
       ) where

import           Cardano.Analysis.API.Ground (Host (..), JsonInputFile (..), LogObjectSource (..))
import           Cardano.Prelude (ExceptT (..), (<|>))
import           Cardano.Unlog.LogObject (HostLogs (..), LOBody (..), LogObject (..), RunLogs (..),
                   certifyingTraceFreqKey, fromTextRef)
import           Cardano.Unlog.LogObjectDB
import           Cardano.Util (sequenceConcurrentlyChunksOf, withTimingInfo)

import           Prelude hiding (log)

import           Control.Exception (SomeException (..), catch)
import           Control.Monad
import           Data.Aeson as Aeson (decode, eitherDecode)
import qualified Data.ByteString.Lazy.Char8 as BSL
import           Data.Kind (Type)
import           Data.List (sort)
import qualified Data.Map.Lazy as ML
import qualified Data.Map.Strict as Map
import           Data.Maybe
import qualified Data.Text.Short as ShortText (unpack)
import           Data.Time.Clock (UTCTime, getCurrentTime)
import           Data.Time.Format.ISO8601
import           Data.Word (Word64)
import           GHC.Conc (numCapabilities)
import           System.Directory (removeFile)

import           Database.Sqlite.Easy hiding (Text)


class LoadFromDB l where
  type family LoadResult l :: Type

  loadQuery       :: l -> Maybe SQL

  loadConvert     :: l -> SummaryDB -> [SQLData] -> LoadResult l

  loadTraceFreqs  :: l -> Bool
  loadTraceFreqs  = const False

  loadTimingInfo  :: l -> Bool
  loadTimingInfo  = const False

  -- | Refuse a DB that cannot answer a question its own tracefreq table says
  --   the logs could have answered. Nothing to check by default.
  loadSanity      :: l -> TraceFreqs -> [LoadResult l] -> Either String ()
  loadSanity _ _ _ = Right ()

data LoadLogObjects =
    LoadLogObjectsAll
  | LoadLogObjectsWith [SQLSelect6Cols]
  | LoadTraceFreqsOnly
  deriving (Eq, Show)

data LoadSummaryOnly =
    LoadSummaryOnly

instance LoadFromDB LoadLogObjects where
  type instance LoadResult LoadLogObjects = LogObject

  loadTraceFreqs = \case {LoadLogObjectsWith{} -> False; _ -> True}
  loadQuery = \case
    LoadLogObjectsAll          -> Just selectAll
    LoadLogObjectsWith selects -> Just $ sqlOrdered selects
    LoadTraceFreqsOnly         -> Nothing
  loadConvert    = const sqlToLogObject
  loadTimingInfo = (== LoadLogObjectsAll)

  -- A DB written before this locli knew the Leios certificate trace holds no
  -- 'LOBlockCertifiesPredecessorEb', and taking that absence for "no block certifies an
  -- endorser block" would be a silent wrong answer rather than a missing one:
  -- every Leios filter would quietly select nothing, or in the case of
  -- "not-certifies-predecessor-eb" everything. The tracefreq table settles which it is,
  -- because it counts the trace whether or not an interpreter existed for it.
  -- Only for 'LoadLogObjectsAll': the other modes select a subset of the
  -- tables on purpose, and 'loadTraceFreqs' does not even read the table for
  -- 'LoadLogObjectsWith'.
  loadSanity LoadLogObjectsAll traceFreqs los
    | logsHadIt && not streamHasIt = Left $ mconcat
        [ "This log object DB was written by a locli that did not interpret "
        , show certifyingTraceFreqKey, ", which the logs carried "
        , show (fromMaybe 0 inLogs), " times. Rebuild it from the node logs "
        , "(wb analyse re-creates it) rather than analyse a chain whose Leios "
        , "certificates are missing: every block would read as not certifying."
        ]
    | otherwise = Right ()
   where
    inLogs      = ML.lookup certifyingTraceFreqKey traceFreqs
    logsHadIt   = maybe False (> 0) inLogs
    streamHasIt = any isCertifying los
    isCertifying LogObject{loBody=LOBlockCertifiesPredecessorEb{}} = True
    isCertifying _                                                 = False
  loadSanity _ _ _ = Right ()

instance LoadFromDB LoadSummaryOnly where
  type instance LoadResult LoadSummaryOnly = SummaryDB

  loadQuery = const $ Just "SELECT null"
  loadConvert _ summary _ = summary


-- | The run's log manifest, as written by `wb analyse prepare-db`: per host, its DB and raw log files.
readRunLogsBare :: JsonInputFile a -> ExceptT String IO (RunLogs ())
readRunLogsBare rlf =
  ExceptT $ Aeson.eitherDecode <$> BSL.readFile (unJsonInputFile rlf)

runLiftLogObjectsDB :: LoadFromDB l => l -> RunLogs a -> ExceptT String IO (RunLogs [LoadResult l])
runLiftLogObjectsDB loadMode RunLogs{rlHostLogs, ..} = liftIO $ do
  hostLogs' <- Map.fromList
    <$> sequenceConcurrentlyChunksOf numCapabilities loadActions
  pure $ RunLogs{rlHostLogs = hostLogs', ..}
  where
    loadActions = map load (Map.toList rlHostLogs)
    timingInfo h
      | loadTimingInfo loadMode = withTimingInfo ("loadHostLogsDB/" ++ ShortText.unpack h)
      | otherwise               = id

    load (host@(Host h), hl) = timingInfo h $
      (,) host <$> loadHostLogsDB loadMode hl

-- If the logs have been split up into multiple files, e.g. by a log rotator,
-- this assumes sorting log files by *name* results in chronological order
-- of all *trace messages* contained in them.
prepareDB :: String -> [FilePath] -> FilePath -> ExceptT String IO ()
prepareDB machName (sort -> logFiles) outFile = liftIO $ do

  removeFile outFile `catch` \SomeException{} -> pure ()

  withTimingInfo ("prepareDB/" ++ machName) $ withDb dbName $ do
    mapM_ run createSchema

    tracefreqs <- foldM prepareFile (ML.empty :: TraceFreqs) logFiles

    transaction $ mapM_ runSqlRunnable (traceFreqsToSql tracefreqs)

    (tMin, tMax) <- liftIO $ tMinMax logFiles
    now          <- liftIO getCurrentTime
    let
      dbSummary = SummaryDB
        { sdbName     = fromString machName
        , sdbLines    = sum tracefreqs
        , sdbFirstAt  = tMin
        , sdbLastAt   = tMax
        , sdbCreated  = now
        }
    void $ runSqlRunnable $ summaryToSql dbSummary
  where
    dbName = fromString outFile

prepareFile :: TraceFreqs -> FilePath -> SQLite TraceFreqs
prepareFile tracefreqs log = do
  ls <- BSL.lines <$> liftIO (BSL.readFile log)
  transaction $ foldM go tracefreqs ls
  where
    alterFunc :: Maybe Int -> Maybe Int
    alterFunc = maybe (Just 1) (Just . succ)

    go acc line = case Aeson.eitherDecode line of
      Right logObject@LogObject{loNS} -> do
        forM_ (logObjectToSql logObject)
            runSqlRunnable

        let name = fromTextRef loNS
        pure $ ML.alter alterFunc name acc

      Left err -> runSqlRunnable (errorToSql err $ BSL.unpack line) >> pure acc

tMinMax :: [FilePath] -> IO (UTCTime, UTCTime)
tMinMax [] = fail "tMinMax: empty list of log files"
tMinMax [log] = do
  ls2 <- BSL.lines <$> BSL.readFile log
  let
    loMin :: LogObject
    loMax :: UTCTime
    loMin = head $ mapMaybe Aeson.decode ls2
    loMax = fromJust $ (loAt <$> Aeson.decode (last ls2)) <|> parseTimeStampFromPartial (last ls2)
  pure (loAt loMin, loMax)
tMinMax logs = do
  (tMin, _   ) <- tMinMax [head logs]
  (_   , tMax) <- tMinMax [last logs]
  pure (tMin, tMax)

-- extracts timestamp from the last log line even if incomplete (due to node shutdown) - sample data:
-- {"at":"2026-03-25T16:19:47.482228445Z","ns":"...",...
parseTimeStampFromPartial :: BSL.ByteString -> Maybe UTCTime
parseTimeStampFromPartial partial =
  formatParseM iso8601Format $ BSL.unpack ts
  where ts = BSL.takeWhile (/= '"') . BSL.drop 7 $ partial


-- selects the entire LogObject stream, containing all objects relevant for standard analysis
selectAll :: SQL
selectAll = sqlOrdered
  [ sqlGetEvent
  , sqlGetTxns
  , sqlGetResource
  , sqlGetSlot
  , sqlGetLMetrics
  ]

sqlGetEvent, sqlGetTxns, sqlGetResource, sqlGetSlot, sqlGetLMetrics :: SQLSelect6Cols
sqlGetEvent    = mkSQLSelectFrom "event"          Nothing                              (Just "slot")  (Just "block")     Nothing             (Just "hash")
sqlGetTxns     = mkSQLSelectFrom "txns"           Nothing                              (Just "count") (Just "rejected")  Nothing             (Just "tid")
sqlGetResource = mkSQLSelectFrom "resource"       (Just "LOResources")                 Nothing        Nothing            Nothing             (Just "as_blob")
sqlGetSlot     = mkSQLSelectFrom "slot"           (Just "LOTraceStartLeadershipCheck") (Just "slot")  (Just "utxo_size") (Just "chain_dens") Nothing
sqlGetLMetrics = mkSQLSelectFrom "ledgermetrics"  (Just "LOLedgerMetrics")             (Just "slot")  (Just "utxo_size") (Just "chain_dens") Nothing

getSummary :: SQLite SummaryDB
getSummary =
  fromSqlDataWithArgs . head
    <$> run "SELECT * FROM summary"

-- | The UTxO size of the host's last LedgerMetrics, if any.
getLastUTxOSize :: SQLite (Maybe Word64)
getLastUTxOSize =
  fmap fromSqlData . (listToMaybe <=< listToMaybe)
    <$> run "SELECT utxo_size FROM ledgermetrics ORDER BY at DESC LIMIT 1"

getTraceFreqs :: SQLite TraceFreqs
getTraceFreqs =
  ML.fromList . map fromSqlDataPair
    <$> run "SELECT * FROM tracefreq"

loadHostLogsDB :: LoadFromDB l => l -> HostLogs a -> IO (HostLogs [LoadResult l])
loadHostLogsDB loadMode HostLogs{..} =
  case fst hlLogs of
    log@(LogObjectSourceSQLite dbFile) ->
      withDb (fromString dbFile) $ do

        -- mini-migration for backwards compatibility with DBs based on the old TraceStartLeadershipCheckPlus
        _ <- run createLMetricsIfNotExists

        summary@SummaryDB{..} <- getSummary
        lastUTxOSize          <- getLastUTxOSize
        traceFreqs            <- if loadTraceFreqs loadMode
                                   then getTraceFreqs
                                   else pure hlRawTraceFreqs
        rows                  <- maybe (pure []) run (loadQuery loadMode)

        -- Count while the rows are at hand; forced, so the count doesn't keep them alive.
        let !loadedCount      = length rows
            rows'             = map (loadConvert loadMode summary) rows

        either (liftIO . fail) pure $ loadSanity loadMode traceFreqs rows'

        pure $ HostLogs
          { hlRawTraceFreqs   = traceFreqs
          , hlRawFirstAt      = Just sdbFirstAt
          , hlRawLastAt       = Just sdbLastAt
          , hlRawLastUTxOSize = lastUTxOSize
          , hlLoadedCount     = loadedCount <$ loadQuery loadMode  -- Nothing if the load mode runs no query
          , hlRawLines        = sdbLines
          , hlLogs            = (log, rows')
          , ..
          }
    other -> error $ "loadHostLogsDB: expected SQLite DB file, got " ++ show other
