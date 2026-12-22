{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Test.Unlog.LogObjectDB where

import           Cardano.Prelude

import           Cardano.Analysis.API.Ground (BlockNo (..), Hash (..), LogObjectSource (..), SlotNo (..))
import           Cardano.Unlog.BackendDB (LoadLogObjects (..), getLastUTxOSize, prepareDB, runLiftLogObjectsDB, selectAll)
import           Cardano.Unlog.LogObject
import           Cardano.Unlog.LogObjectDB
import           Cardano.Unlog.Resources (Resources (..))
import           Cardano.Util (StrictMaybe (..), zeroUTCTime)

import           Data.List ((\\))
import           Data.Time.Clock (NominalDiffTime, addUTCTime, diffUTCTime)
import qualified Data.Aeson as AE
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AE (parseEither)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Set as Set (difference, empty, fromList, intersection, notMember, toList)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Short as ST
import           System.FilePath ((</>))
import           System.IO.Temp (withSystemTempDirectory)

import           Database.Sqlite.Easy

import           Hedgehog


-- This property ensures there are converter implementations
-- for all LOBody constructors. These converters are used
-- to reliably reconstruct a LOBody value from a database result row.

prop_LOBody_converter_for_each_constructor = property $
  allLOBodyConstructors `Set.difference` knownLOBodyConstructors
  ===
  Set.empty

-- This property round-trips a fixture log stream through an in-memory
-- SQLite DB (the exact same schema & marshalling `locli` uses for real
-- runs) and checks every LogObject's LOBody survives unchanged.
--
-- `loNS` and `loTid` are deliberately not compared: the DB schema does not
-- (and is not meant to) preserve them for most LOBody constructors -- see
-- `sqlToLogObject`. `LOAny`/`LOGeneratorSummary`/`LOTxsAcked` are never
-- written to the DB at all (`logObjectToSql` returns Nothing for them), so
-- they're excluded from the comparison the same way `logObjectToSql`
-- itself excludes them, rather than via a second, separately-maintained
-- list of exclusions.
--
-- To extend coverage: add lines to
-- test/data/logobject-roundtrip-fixture.jsonl, one representative raw
-- node trace line per LOBody shape you want exercised.

fixtureFile :: FilePath
fixtureFile = "test/data/logobject-roundtrip-fixture.jsonl"

-- | The fixture's log objects, decoded line by line as `prepare-db` does. Lines of namespaces
--   without an interpreter (`LOAny`) are dropped, as no analysis sees them; a line that doesn't
--   decode fails the test.
readFixture :: IO [LogObject]
readFixture = do
  ls <- filter (not . BS.null) . BS.lines <$> BS.readFile fixtureFile
  pure . flip mapMaybe ls $ \l -> case AE.eitherDecodeStrict l of
    Left err -> panic $ "fixture line doesn't decode: " <> show err <> "\n" <> decodeUtf8 l
    Right LogObject{loBody = LOAny{}} -> Nothing
    Right lo -> Just lo

-- `sqlToLogObject` only ever reads `sdbName` out of this; the rest are
-- unused placeholders for this test.
fixtureSummary :: SummaryDB
fixtureSummary = SummaryDB
  { sdbName     = "test-host"
  , sdbLines    = 0
  , sdbFirstAt  = zeroUTCTime
  , sdbLastAt   = zeroUTCTime
  , sdbCreated  = zeroUTCTime
  }

-- Comfortably larger than any observed rounding error in the UTCTime <->
-- Double (POSIX seconds) conversion `AsSQLData UTCTime` relies on, and far
-- below the ~0.1ms timestamp granularity that actually matters for
-- benchmarking analysis.
maxClockDrift :: NominalDiffTime
maxClockDrift = 0.00001 -- 10 microseconds

prop_LogObject_sqlite_roundtrip = withTests 1 $ property $ do
  logObjects <- evalIO readFixture
  let persistable = filter (isJust . logObjectToSql) logObjects

  readBack <- evalIO $ withDb ":memory:" $ do
    mapM_ run createSchema
    mapM_ (mapM_ runSqlRunnable . logObjectToSql) logObjects
    rows <- run selectAll
    pure $ map (sqlToLogObject fixtureSummary) rows

  length readBack === length persistable

  for_ (zip persistable readBack) $ \(orig, back) -> do
    loBody back === loBody orig
    assert $ abs (diffUTCTime (loAt back) (loAt orig)) <= maxClockDrift

-- An adoption from the ChainDB carries the new tip's block number (newSuffixSelectView.blockNo of
-- the real line), the forge loop's own adoption none.
prop_adoption_block_number_from_real_lines = withTests 1 $ property $ do
  ls <- evalIO $ filter (\l -> BS.isInfixOf "AddedToCurrentChain" l || BS.isInfixOf "Forge.Loop.AdoptedBlock" l)
                 . BS.lines <$> BS.readFile fixtureFile
  pairs <- forM ls \l -> do
    lo <- evalEither $ AE.eitherDecodeStrict @LogObject l
    expected <- evalEither $ AE.eitherDecodeStrict l >>= AE.parseEither (AE.withObject "line" \o -> do
      d <- o AE..: "data"
      v <- d AE..:? "newSuffixSelectView"
      maybe (pure Nothing) (AE..:? "blockNo") (v :: Maybe AE.Object))
    pure (loBody lo, expected)
  assert $ any (isJust . snd) pairs
  assert $ any (isNothing . snd) pairs
  for_ pairs \case
    (LOBlockAddedToCurrentChain{loTipBlockNo, loLength}, expected) -> do
      loTipBlockNo === maybe SNothing (SJust . BlockNo) expected
      loLength === 1
    (other, _) -> annotateShow other >> failure

-- An adoption row of a DB before 3.1 kept the chain length delta (always 1) in column block: it
-- reads back as block number 1, which only nodes without BlockContext consult.
prop_adoption_row_before_block_numbers = withTests 1 $ property $ do
  bodies <- evalIO $ withDb ":memory:" $ do
    mapM_ run createSchema
    void $ runWith "INSERT INTO event (at, cons, slot, block, hash) VALUES (?,?,?,?,?)"
      [SQLFloat 1.0, SQLText "LOBlockAddedToCurrentChain", SQLNull, SQLInteger 1, SQLText "abc"]
    map (loBody . sqlToLogObject fixtureSummary) <$> run selectAll
  bodies === [LOBlockAddedToCurrentChain (Hash "abc") SNothing 1 (SJust (BlockNo 1))]

-- The final UTxO size comes from the DB: the UTxO size of the latest LedgerMetrics by
-- timestamp, not by insertion order. Earlier LedgerMetrics with other UTxO sizes,
-- written first and last, must not be picked.
prop_last_utxo_size_from_db = withTests 1 $ property $ do
  logObjects <- evalIO readFixture
  let metrics = [ (loAt, lo, slot, utxo, density)
                | lo@LogObject{loAt, loBody = LOLedgerMetrics slot utxo density} <- logObjects ]
  (latestAt, latest, slot, latestUtxo, density) <-
    maybe failure pure . lastMay $ sortBy (comparing (\(at, _, _, _, _) -> at)) metrics
  let earlier h = latest { loAt   = addUTCTime (- (3600 * fromIntegral h)) latestAt
                         , loBody = LOLedgerMetrics slot (latestUtxo + h) density }

  (noMetrics, lastUtxo) <- evalIO $ withDb ":memory:" $ do
    mapM_ run createSchema
    none <- getLastUTxOSize
    mapM_ (mapM_ runSqlRunnable . logObjectToSql) (earlier 1 : logObjects <> [earlier 2])
    (none,) <$> getLastUTxOSize

  noMetrics === Nothing
  lastUtxo  === Just latestUtxo

-- Loading a host's DB (as `unlog-db` does) provides what the summary would otherwise
-- take from a pass over all of the host's log objects: their count, and the last UTxO size.
prop_loadHostLogsDB_counts_and_last_utxo = withTests 1 $ property $ do
  logObjects <- evalIO readFixture
  let persistable = filter (isJust . logObjectToSql) logObjects
      lastUtxo    = lastMay [ u | LogObject{loBody = LOLedgerMetrics{loUtxoSize = u}} <- logObjects ]

  hl <- evalEither =<< evalIO (withSystemTempDirectory "locli-test-db" $ \dir -> runExceptT $ do
    let db = dir </> "node-1.sqlite3"
    prepareDB "node-1" [fixtureFile] db
    rl <- runLiftLogObjectsDB LoadLogObjectsAll RunLogs
            { rlHostLogs = Map.singleton "node-1" (emptyHostLogs (LogObjectSourceSQLite db))
            , rlFilterDate = zeroUTCTime }
    maybe (throwError "no host") pure . head . Map.elems $ rlHostLogs rl)

  hlLoadedCount hl     === Just (length persistable)
  hlLoadedCount hl     === Just (length (snd (hlLogs hl)))
  hlRawLastUTxOSize hl === lastUtxo
  assert $ isJust lastUtxo

emptyHostLogs :: LogObjectSource -> HostLogs ()
emptyHostLogs src = HostLogs
  { hlRawLogfiles = [], hlRawLines = 0, hlRawTraceFreqs = mempty, hlLogs = (src, ())
  , hlProfile = [], hlRawFirstAt = Nothing, hlRawLastAt = Nothing
  , hlRawLastUTxOSize = Nothing, hlLoadedCount = Nothing }

-- Log manifests as written before these fields existed (and by the file backend) read
-- them as not available.
prop_hostLogs_without_db_fields_readable = withTests 1 $ property $ do
  let hl = HostLogs { hlRawLogfiles = ["node-1.json"], hlRawLines = 1, hlRawTraceFreqs = mempty
                    , hlLogs = (LogObjectSourceOther "node-1.json", ()), hlProfile = []
                    , hlRawFirstAt = Nothing, hlRawLastAt = Nothing
                    , hlRawLastUTxOSize = Just 1, hlLoadedCount = Just 1 }
  obj <- case AE.toJSON hl of
    AE.Object o -> pure o
    _           -> failure
  back :: HostLogs () <- evalEither . AE.parseEither AE.parseJSON . AE.Object $
    foldr KeyMap.delete obj ["hlRawLastUTxOSize", "hlLoadedCount"]
  hlRawLastUTxOSize back === Nothing
  hlLoadedCount back     === Nothing

-- A `Resources` sample with only the fields the observability spec requires (e.g. from a
-- runtime without GC) parses; the absent ones read as 0, also after a round-trip through the
-- DB. Without `CentiCpu`, it doesn't parse.
prop_resources_optional_fields = withTests 1 $ property $ do
  let line fields = "{\"at\":\"2026-11-10T10:00:00Z\",\"ns\":\"Resources\",\"data\":{\"kind\":\"Resources\"" <> fields <> "},\"sev\":\"Info\",\"thread\":\"1\",\"host\":\"node-x\"}"
  lo <- evalEither (AE.eitherDecodeStrict (line ",\"CentiCpu\":7,\"RSS\":1000,\"Threads\":4") :: Either [Char] LogObject)
  case loBody lo of
    LOResources r -> do
      (rCentiCpu r, rRSS r, rThreads r) === (7, 1000, 4)
      [rCentiGC r, rCentiMut r, rGcsMajor r, rGcsMinor r, rAlloc r, rLive r, rHeap r, rCentiBlkIO r, rNetRd r, rNetWr r, rFsRd r, rFsWr r]
        === replicate 12 0
    other -> annotateShow other >> failure
  back <- evalIO $ withDb ":memory:" $ do
    mapM_ run createSchema
    mapM_ runSqlRunnable (logObjectToSql lo)
    map (sqlToLogObject fixtureSummary) <$> run selectAll
  map loBody back === [loBody lo]
  assert . isLeft $ (AE.eitherDecodeStrict (line ",\"RSS\":1000,\"Threads\":4") :: Either [Char] LogObject)

-- This property ensures every namespace `locli` interprets is backed by a
-- real log line in the fixture, so an interpreter can't be added or renamed
-- without being verified against actual node output: namespaces and payload
-- shapes drift across node versions without notice.
-- The only exceptions are listed in `interpretedWithoutRealLine`.

-- The fixture holds both edges of one ChainSync server update (rising edge with
-- "risingEdge": true, falling edge without the field): only one is an announcement.
prop_chainSync_update_announced_once = withTests 1 $ property $ do
  logObjects <- evalIO readFixture
  length [ () | LogObject{loBody = LOChainSyncServerSendHeader{}} <- logObjects ] === 1

prop_interpreters_covered_by_fixture = withTests 1 $ property $ do
  fixtureLines <- evalIO $ BS.lines <$> BS.readFile fixtureFile
  namespaces   <- forM fixtureLines $ \l ->
    evalEither $ AE.eitherDecodeStrict l >>= AE.parseEither (AE.withObject "LogObject" (AE..: "ns"))
  let covered  = Set.fromList (namespaces :: [Text])
      keys     = Set.fromList (ST.toText <$> logObjectStreamInterpreterKeys)
      exempted = Set.fromList interpretedWithoutRealLine
  -- every interpreted namespace has a real line, unless exempted
  (filter (`Set.notMember` covered) (ST.toText <$> logObjectStreamInterpreterKeys)
    \\ interpretedWithoutRealLine)
    === []
  -- an exemption names an interpreted namespace that still lacks a real line
  Set.toList (exempted `Set.difference` keys)    === []
  Set.toList (exempted `Set.intersection` covered) === []

-- A legacy namespace (of node builds before 11.3) is one locli still interprets.
prop_legacy_namespaces_interpreted = withTests 1 $ property $
  filter (`notElem` logObjectStreamInterpreterKeys) legacyInterpretedNamespaces === []

-- Interpreted namespaces without a real log line yet: the certification outcomes of a node
-- that couldn't certify an endorser block. Their interpreters follow the payloads in
-- ouroboros-consensus' tracing (Ouroboros.Consensus.Tracing.Consensus); they store into the
-- same LOCertOutcome rows as the outcomes covered by the fixture.
interpretedWithoutRealLine :: [Text]
interpretedWithoutRealLine =
  [ "Forge.Loop.NoLeiosCert"
  , "Forge.Loop.NoEndorserBlock"
  , "Forge.Loop.EndorserBlockNotApplicable"
  , "Forge.Loop.EndorserBlockCutShort"
  ]

-- A DB from before table forge, of a node from before 11.3: its forged blocks are rows of table
-- event, with the block and the previous block only, and its logs carry none of the guarded
-- events. Loading it (as `unlog-db` does) adds the empty table forge, and the rows
-- read as blocks that certify nothing, without a measure.
prop_forged_block_from_db_before_forge_table = withTests 1 $ property $ do
  hl <- evalEither =<< evalIO (withSystemTempDirectory "locli-test-db" $ \dir -> runExceptT $ do
    db <- liftIO $ dbBeforeForgeTable dir
    liftIO . withDb (fromString db) . void $
      run ("DELETE FROM tracefreq WHERE msg IN (" <> guardedNamespaces <> ")")
    loadHost db)
  [ b | b@LOBlockForged{} <- loBody <$> snd (hlLogs hl) ]
    === [LOBlockForged (SlotNo 10) (BlockNo 3) (Hash "abc") (Hash "def") SNothing SNothing]

-- The same DB, with logs that carried the 11.3 forge-loop events: refused, rather than read as
-- blocks without a preparation, certificate or measure. (Without endorser blocks and votes in the
-- logs, so the forged blocks in table event are the only reason.)
prop_load_refuses_forged_blocks_in_table_event = withTests 1 $ property $ do
  res <- evalIO . withSystemTempDirectory "locli-test-db" $ \dir -> do
    db <- dbBeforeForgeTable dir
    withDb (fromString db) . void $
      run "DELETE FROM tracefreq WHERE msg IN ('Forge.Loop.ForgedEndorserBlock', 'Leios.VoteState.Certified', 'Leios.VoteState.QuorumMissed')"
    try @SomeException (runExceptT (loadHost db))
  case res of
    Left e  -> assert ("forged blocks in table event" `isInfixOf` displayException e)
    Right _ -> failure

-- A DB whose logs carried an interpreted 11.3 forge-loop event, without any of its rows: refused.
prop_load_refuses_missing_forge_loop_rows = withTests 1 $ property $ do
  res <- evalIO . withSystemTempDirectory "locli-test-db" $ \dir -> do
    let db = dir </> "node-1.sqlite3"
    void . runExceptT $ prepareDB "node-1" [fixtureFile] db
    withDb (fromString db) . void $ run "DELETE FROM event WHERE cons = 'LOStartPreparing'"
    try @SomeException (runExceptT (loadHost db))
  case res of
    Left e  -> assert ("holds no LOStartPreparing rows" `isInfixOf` displayException e)
    Right _ -> failure

-- A DB whose logs carried Leios votes, without any quorum rows: refused, rather than read as
-- endorser blocks whose vote nobody traced.
prop_load_refuses_missing_quorum_rows = withTests 1 $ property $ do
  res <- evalIO . withSystemTempDirectory "locli-test-db" $ \dir -> do
    let db = dir </> "node-1.sqlite3"
    void . runExceptT $ prepareDB "node-1" [fixtureFile] db
    withDb (fromString db) . void $ run "DELETE FROM event WHERE cons = 'LOEbQuorum'"
    try @SomeException (runExceptT (loadHost db))
  case res of
    Left e  -> assert ("holds no LOEbQuorum rows" `isInfixOf` displayException e)
    Right _ -> failure

dbBeforeForgeTable :: FilePath -> IO FilePath
dbBeforeForgeTable dir = do
  let db = dir </> "node-1.sqlite3"
  void . runExceptT $ prepareDB "node-1" [fixtureFile] db
  withDb (fromString db) $ do
    _ <- run "DROP TABLE forge"
    void $ runWith "INSERT INTO event (at, cons, slot, block, hash) VALUES (?,?,?,?,?)"
      [SQLFloat 1.0, SQLText "LOBlockForged", SQLInteger 10, SQLInteger 3, SQLText "abc|def"]
  pure db

loadHost :: FilePath -> ExceptT [Char] IO (HostLogs [LogObject])
loadHost db = do
  rl <- runLiftLogObjectsDB LoadLogObjectsAll RunLogs
          { rlHostLogs = Map.singleton "node-1" (emptyHostLogs (LogObjectSourceSQLite db))
          , rlFilterDate = zeroUTCTime }
  maybe (throwError "no host") pure . head . Map.elems $ rlHostLogs rl

-- The namespaces of the guarded events (prepared forging, Leios voting).
guardedNamespaces :: SQL
guardedNamespaces =
  "'Forge.Loop.StartPreparing', 'Forge.Loop.StartForgePrepared', 'Forge.Loop.StartForgeUnprepared', \
  \'Forge.Loop.PreparedTxs', 'Forge.Loop.NotCertifiable', 'Forge.Loop.NoLeiosCert', \
  \'Forge.Loop.NoEndorserBlock', 'Forge.Loop.EndorserBlockNotApplicable', \
  \'Forge.Loop.EndorserBlockCutShort', 'Forge.Loop.Certifying', 'Forge.Loop.ForgedEndorserBlock', \
  \'Leios.VoteState.Certified', 'Leios.VoteState.QuorumMissed'"

tests :: IO Bool
tests =
  checkSequential $$discover
