{-# LANGUAGE UndecidableInstances #-}

{-# OPTIONS_GHC -fno-warn-incomplete-uni-patterns #-}

-- | This module contains the schema in which `LogObjects`s are
--   stored to and retrieved from an SQLite database.
--
--   `logObjectToSql` provides the mapping for `LOBody` with its constructors of varying arity to different DB tables and columns.
--   `toLOBodyConverters` implements the reverse, mapping the columns of a result row to a `LOBody` value.
--
--   The `AsSqlData` type class provides lower level data marshalling.
--
module Cardano.Unlog.LogObjectDB
       ( AsSQLData (..)
       , SummaryDB (..)
       , SQLRunnable
       , SQLSelect6Cols
       , mkSQLSelectFrom
       , sqlAppend
       , sqlOrdered
       , TraceFreqs

       , sqlToLogObject
       , logObjectToSql
       , errorToSql
       , summaryToSql
       , traceFreqsToSql

       , createSchema
       , createLMetricsIfNotExists
       , createForgeIfNotExists
       , sqlGetForgedBlock
       , sqlGetForgedEndorserBlock
       , runSqlRunnable

       , fromSqlDataPair
       , toSqlDataPair
       , allLOBodyConstructors
       , knownLOBodyConstructors
       ) where

import           Cardano.Analysis.API.Ground
import           Cardano.Logging.Resources.Types (ResourceStats, Resources (..))
import           Cardano.Unlog.LogObject
import           Cardano.Util hiding (count)

import           Prelude

import           Data.Aeson as Aeson (decodeStrict, encode)
import           Data.Bool (bool)
import qualified Data.ByteString.Lazy.Char8 as BSL (toStrict)
import           Data.Data (dataTypeConstrs, dataTypeOf, showConstr, toConstr)
import           Data.Bits (shiftL, shiftR, (.&.), (.|.))
import           Data.Word (Word64)
import qualified Data.Map.Lazy as ML
import           Data.Maybe
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as TS (empty, intercalate, null, pack, splitOn, unpack)
import qualified Data.Text.Read as TS (decimal, rational)
import qualified Data.Text.Lazy as TL (Text, fromStrict, pack, toStrict)
import qualified Data.Text.Lazy.Builder as TL (toLazyText)
import qualified Data.Text.Lazy.Builder.RealFloat as TL (realFloat)
import qualified Data.Text.Short as ShortText (ShortText, empty, fromText, pack, toText)

import           Database.Sqlite.Easy hiding (Text)
import           Database.Sqlite.Easy.Internal (SQL (..))


data SummaryDB = SummaryDB
  { sdbName     :: Host
  , sdbLines    :: Int
  , sdbFirstAt  :: UTCTime
  , sdbLastAt   :: UTCTime
  , sdbCreated  :: UTCTime
  }

-- an SQL statement with its arguments
type SQLRunnable = (SQL, [SQLData])

-- | A select statement to retrieve log objects from the DB where the result set has exactly 6 columns,
--   with all 4 argument columns being nullable:
--   at (timestamp) | LogObject constructor (text) | int arg 1 | int arg 2 | float arg | text or blob arg
newtype SQLSelect6Cols = SQLSelect6Cols { unSQLSelect :: Text }
  deriving (Eq, Ord, Show)

-- | Smart constructor to ensure 6 columns in the result set. The 'at' column is assumed to exist in @table@.
mkSQLSelectFrom ::
     Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> SQLSelect6Cols
mkSQLSelectFrom table cons arg1 arg2 arg3 arg4 =
  SQLSelect6Cols $
    "SELECT " <> argList <> " FROM " <> table <> " "
  where
    argList = TS.intercalate "," $
      ["at", cons'] ++ map arg [arg1, arg2, arg3, arg4]
    cons' = maybe "cons" (\c -> "'" <> c <> "'") cons
    arg   = fromMaybe "null"

-- | Append (possibly WHERE clause filters) to an existing select statement
sqlAppend :: SQLSelect6Cols -> Text -> SQLSelect6Cols
sqlAppend (SQLSelect6Cols t) t' = SQLSelect6Cols $ t <> t'

-- | Union of SELECTs, with the result rows ordered by timestamp
sqlOrdered :: [SQLSelect6Cols] -> SQL
sqlOrdered selects = SQL $
  TS.intercalate " UNION " (map unSQLSelect selects)
  `mappend` " ORDER BY at ASC"

runSqlRunnable :: SQLRunnable -> SQLite [[SQLData]]
runSqlRunnable = uncurry runWith

createSchema :: [SQL]
createSchema =
  [ createError
  , createSummary
  , createTraceFreq
  , createResource
  , createSlot
  , createEvent
  , createTxns
  , createLMetricsIfNotExists
  , createForgeIfNotExists
  ]

-- table error

createError, insertError :: SQL
createError = "CREATE TABLE error (msg TEXT NOT NULL, input TEXT)"
insertError = "INSERT INTO error VALUES (?,?)"

errorToSql :: String -> String -> SQLRunnable
errorToSql errorMsg origInput =
  (insertError, toArgs $ Tuple ("", errorMsg) ("", origInput))

-- table summary

createSummary, insertSummary :: SQL
createSummary = "CREATE TABLE summary (name TEXT NOT NULL, lines INTEGER NOT NULL, first_at REAL NOT NULL, last_at REAL NOT NULL, created REAL NOT NULL)"
insertSummary = "INSERT INTO summary VALUES (?,?,?,?,?)"

summaryToSql :: SummaryDB -> SQLRunnable
summaryToSql SummaryDB{sdbName = Host name, ..} =
  ( insertSummary
  , [ toSqlData name, toSqlData sdbLines, toSqlData sdbFirstAt, toSqlData sdbLastAt, toSqlData sdbCreated ]
  )

-- table tracefreq

createTraceFreq, insertTraceFreq :: SQL
createTraceFreq = "CREATE TABLE tracefreq (msg TEXT NOT NULL, count INTEGER NOT NULL)"
insertTraceFreq = "INSERT INTO tracefreq VALUES (?,?)"

traceFreqsToSql :: TraceFreqs -> [SQLRunnable]
traceFreqsToSql ts =
  [ (insertTraceFreq, toSqlDataPair kv) | kv <- ML.toAscList ts ]

-- table resource

createResource, insertResource :: SQL
-- While not strictly necessary for storage (which happens in the BLOB), we expose some key metrics as individual DB columns
-- to use in custom user queries.
-- When exposing additional fields, make sure the BLOB always remains the last column.
createResource = "CREATE TABLE resource (at REAL NOT NULL, centi_cpu INTEGER, rss INTEGER, heap INTEGER, alloc INTEGER, as_blob BLOB)"
insertResource = "INSERT INTO resource VALUES (?,?,?,?,?,?)"

resourceArgs :: UTCTime -> ResourceStats -> [SQLData]
resourceArgs at rs@Resources{rCentiCpu, rRSS, rHeap, rAlloc} =
  [ toSqlData at
  , toSqlData rCentiCpu
  , toSqlData rRSS
  , toSqlData rHeap
  , toSqlData rAlloc
  , toSqlData rs
  ]

-- table slot

-- One row per leadership check. The column names are kept for compatibility, not for meaning:
--  - slot:       the slot checked;
--  - utxo_size:  the check's lead, i.e. the slot checked minus the slot the check happens in
--                (0 when the node checks each slot in itself);
--  - chain_dens: unused, written as 0.
-- DBs whose checks carried a UTxO size here predate the compatibility window; reading one fails.
createSlot, insertSlot :: SQL
createSlot = "CREATE TABLE slot (at REAL NOT NULL, slot INTEGER, utxo_size INTEGER, chain_dens REAL)"
insertSlot = "INSERT INTO slot VALUES (?,?,?,?)"

slotArgs :: UTCTime -> ArgNTuple -> [SQLData]
slotArgs at args@Triple{}   = toSqlData at : toArgs args
slotArgs _  _               = error "slotArgs: three arguments expected"

-- table ledgermetrics

createLMetricsIfNotExists, insertLMetrics :: SQL
createLMetricsIfNotExists = "CREATE TABLE IF NOT EXISTS ledgermetrics (at REAL NOT NULL, slot INTEGER, utxo_size INTEGER, chain_dens REAL)"
insertLMetrics            = "INSERT INTO ledgermetrics VALUES (?,?,?,?)"

lMetricsArgs :: UTCTime -> ArgNTuple -> [SQLData]
lMetricsArgs at args@Triple{}   = toSqlData at : toArgs args
lMetricsArgs _  _               = error "lMetricsArgs: three arguments expected"

-- table forge: one row per forged block or endorser block, every field in its own column;
-- columns that don't apply to a constructor, or weren't traced, are NULL.
-- Reading projects a row onto the 6 columns of `selectAll`, one SELECT per constructor; the
-- TEXT column then carries the fields of `forgedBlockFields` / `forgedEndorserBlockFields`,
-- pipe-separated in that order.

createForgeIfNotExists, insertForge :: SQL
createForgeIfNotExists = SQL $ mconcat
  [ "CREATE TABLE IF NOT EXISTS forge (at REAL NOT NULL, cons TEXT NOT NULL, slot INTEGER"
  , ", hash TEXT"             -- the forged block, or endorser block
  , ", ref TEXT"              -- block: the previous block; endorser block: the block announcing it
  , ", certified TEXT"        -- block: the endorser block it certifies
  , ", block_no INTEGER"      -- block only
  , ", eb_refs INTEGER"       -- endorser block only: transactions referenced
  , ", eb_size INTEGER"       -- endorser block only: bytes
  , ", tx_refs_size INTEGER"  -- endorser block only: bytes of the transaction references
  , ", tx_size INTEGER, ex_mem INTEGER, ex_steps INTEGER, ref_scripts INTEGER" -- the transactions' measure
  , ")"
  ]
insertForge = "INSERT INTO forge VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?)"

forgeArgs :: LogObject -> [SQLData]
forgeArgs LogObject{loAt, loBody} =
  toSqlData loAt : toSqlData loBody : case loBody of
    LOBlockForged s b h p c m ->
      [toSqlData s, toSqlData h, toSqlData p, toSqlData c, toSqlData b, SQLNull, SQLNull, SQLNull]
      <> smaybe (replicate 4 SQLNull) measureArgs m
    LOForgedEndorserBlock s eb rb refs size txRefs m ->
      [toSqlData s, toSqlData eb, toSqlData rb, SQLNull, SQLNull, toSqlData refs, toSqlData size, toSqlData txRefs]
      <> measureArgs m
    other -> error $ "forgeArgs: not a forge event: " ++ showConstr (toConstr other)
  where
    measureArgs (TxMeasure txSize exMem exSteps refScripts) =
      [toSqlData txSize, toSqlData exMem, toSqlData exSteps, toSqlData refScripts]

forgedBlockFields, forgedEndorserBlockFields :: [Column]
forgedBlockFields         = ["hash", "ref", "certified",    "tx_size", "ex_mem", "ex_steps", "ref_scripts"]
forgedEndorserBlockFields = ["hash", "ref", "tx_refs_size", "tx_size", "ex_mem", "ex_steps", "ref_scripts"]

-- | The columns as one TEXT value: pipe-separated, NULL as the empty field.
pipeSeparated :: [Column] -> Text
pipeSeparated = TS.intercalate " || '|' || " . map (\c -> "ifnull(" <> c <> ",'')")

sqlGetForgedBlock, sqlGetForgedEndorserBlock :: SQLSelect6Cols
sqlGetForgedBlock =
  mkSQLSelectFrom "forge" Nothing (Just "slot") (Just "block_no") Nothing (Just $ pipeSeparated forgedBlockFields)
  `sqlAppend` "WHERE cons = 'LOBlockForged'"
sqlGetForgedEndorserBlock =
  mkSQLSelectFrom "forge" Nothing (Just "slot") (Just "(eb_refs << 32) | eb_size") Nothing (Just $ pipeSeparated forgedEndorserBlockFields)
  `sqlAppend` "WHERE cons = 'LOForgedEndorserBlock'"

-- | A forged block from a `selectAll` row: from table forge, or from table event (before table
-- forge existed: block and previous block only).
forgedBlockFromRow :: SlotNo -> BlockNo -> SQLData -> LOBody
forgedBlockFromRow s b = withSqlText $ \t ->
  case TS.splitOn "|" t of
    [h, p] -> LOBlockForged s b (textHash h) (textHash p) SNothing SNothing
    fields@[h, p, c, _, _, _, _] | length fields == length forgedBlockFields ->
      LOBlockForged s b (textHash h) (textHash p) (textHash <$> nonEmptyField c) (measureFromFields $ drop 3 fields)
    _ -> error $ "forgedBlockFromRow: unexpected fields: " ++ show t

forgedEndorserBlockFromRow :: SlotNo -> Word64 -> SQLData -> LOBody
forgedEndorserBlockFromRow s refsSize = withSqlText $ \t ->
  case TS.splitOn "|" t of
    fields@[eb, rb, txRefs, _, _, _, _] | length fields == length forgedEndorserBlockFields ->
      LOForgedEndorserBlock s (textHash eb) (textHash rb)
        (fromIntegral $ refsSize `shiftR` 32) (fromIntegral $ refsSize .&. 0xffffffff)
        (decimalField txRefs)
        (smaybe (error $ "forgedEndorserBlockFromRow: no measure: " ++ show t) id . measureFromFields $ drop 3 fields)
    _ -> error $ "forgedEndorserBlockFromRow: unexpected fields: " ++ show t

-- | All four fields of a measure, or none.
measureFromFields :: [Text] -> SMaybe TxMeasure
measureFromFields fields = case traverse nonEmptyField fields of
  SJust [txSize, exMem, exSteps, refScripts] ->
    SJust $ TxMeasure (decimalField txSize) (decimalField exMem) (decimalField exSteps) (decimalField refScripts)
  _ | all TS.null fields -> SNothing
  _ -> error $ "measureFromFields: incomplete measure: " ++ show fields

nonEmptyField :: Text -> SMaybe Text
nonEmptyField f = if TS.null f then SNothing else SJust f

textHash :: Text -> Hash
textHash = Hash . ShortText.fromText

decimalField :: forall a. (Integral a, Bounded a) => Text -> a
decimalField f = case TS.decimal f of
  Right (n :: Integer, "") | n <= toInteger (maxBound :: a) -> fromInteger n
  _ -> error $ "decimalField: not a value in range: " ++ show f

-- tables event and txns

createEvent, createTxns :: SQL
createEvent = "CREATE TABLE event (at REAL NOT NULL, cons TEXT NOT NULL, slot INTEGER, block INTEGER, hash TEXT)"
createTxns  = "CREATE TABLE txns (at REAL NOT NULL, cons TEXT NOT NULL, count INTEGER, rejected INTEGER, tid TEXT)"


logObjectToSql :: LogObject -> Maybe SQLRunnable
logObjectToSql lo@LogObject{loAt, loBody, loTid} =
  case loBody of

    -- trace not emitted by the node
    LOGeneratorSummary{}          -> Nothing

    -- no suitable interpreter found when parsing log object stream
    LOAny{}                       -> Nothing

    -- not required for analysis
    LOTxsAcked{}                  -> Nothing

    LOResources stats             -> Just (insertResource, resourceArgs loAt stats)

    LOTraceStartLeadershipCheck slot current
                                  -> Just (insertSlot, slotArgs loAt (Triple ("", slot) ("", leadershipCheckLead slot current) ("", 0 :: Double)))
    -- forging
    LOBlockContext slot block     -> newLOEvent $ Tuple     ("slot", slot) ("block", block)
    LOLedgerState s               -> newLOEvent $ Singleton ("slot", s)
    LOLedgerView s                -> newLOEvent $ Singleton ("slot", s)
    LOTraceLeadershipDecided s b  -> newLOEvent $ Tuple     ("slot", s) ("block", b)
    LOTickedLedgerState s         -> newLOEvent $ Singleton ("slot", s)
    LOMempoolSnapshot s           -> newLOEvent $ Singleton ("slot", s)
    LOStartPreparing s tip        -> newLOEvent $ Tuple     ("slot", s) ("hash", tip)
    LOCertOutcome k s detail      -> newLOEvent $ Triple    ("slot", s) ("block", k) ("hash", detail)
    LOPreparedTxs s counts p      -> newLOEvent $ Triple    ("slot", s) ("block", counts) ("hash", p)
    LOStartForge s prepared       -> newLOEvent $ Tuple     ("slot", s) ("block", prepared)
    LOBlockForged{}               -> Just (insertForge, forgeArgs lo)
    LOForgedEndorserBlock{}       -> Just (insertForge, forgeArgs lo)
    LOEbQuorum rb reached         -> newLOEvent $ Tuple     ("block", reached) ("hash", rb)

    -- diffusion
    LOChainSyncClientSeenHeader s b h
                                  -> newLOEvent $ Triple    ("slot", s) ("block", b) ("hash", h)
    LOBlockFetchClientRequested h len
                                  -> newLOEvent $ Tuple     ("block", len) ("hash", h)
    LOBlockFetchClientCompletedFetch h
                                  -> newLOEvent $ Singleton ("hash", h)
    LOChainSyncServerSendHeader h
                                  -> newLOEvent $ Singleton ("hash", h)
    LOBlockFetchServerSending h
                                  -> newLOEvent $ Singleton ("hash", h)
    -- column block: the block number (before 3.1: the chain length delta, always 1)
    LOBlockAddedToCurrentChain h mSz _ bn
                                  -> newLOEvent $ Triple    ("slot", mSz) ("block", bn) ("hash", h)

    LOLedgerTookSnapshot dt       -> newLOEvent $ Singleton ("hash", dt)
    LOLedgerMetrics slot utxoSize chainDensity
                                  -> Just (insertLMetrics, lMetricsArgs loAt (Triple ("", slot) ("", utxoSize) ("", chainDensity)))

    -- txn receive path
    LOTxsCollected c              -> newLOTxns $ Tuple      ("count", c) ("tid", loTid)
    LOTxsProcessed c r            -> newLOTxns $ Triple     ("count", c) ("rejected", r) ("tid", loTid)
    LOMempoolTxs c                -> newLOTxns $ Singleton  ("count", c)
    LOMempoolRejectedTx           -> newLOTxns Empty

    -- that goes to the error table
    LODecodeError rawText err     -> Just (insertError, toArgs $ Tuple ("", err) ("", rawText))

    where
      newLOEvent = Just . insertVariadic "event" lo
      newLOTxns  = Just . insertVariadic "txns"  lo


insertVariadic :: SQL -> LogObject -> ArgNTuple -> SQLRunnable
insertVariadic table LogObject{loAt, loBody} argNTuple = (sql, args)
  where
    args              = toSqlData loAt : toSqlData loBody : toArgs argNTuple
    (columns, templ)  = toFieldList argNTuple
    sql               = "INSERT INTO " <> table <>"(at,cons" <> columns <> ") VALUES (?,?" <> templ <> ")"


-- some minimal guarantees for the variadic INSERTs on tables event and txns

type Column = Text

-- values to store, paired with their column name
data ArgNTuple where
  Empty     :: ArgNTuple
  Singleton :: forall x.     (AsSQLData x) => (Column, x) -> ArgNTuple
  Tuple     :: forall x y.   (AsSQLData x, AsSQLData y) => (Column, x) -> (Column, y) -> ArgNTuple
  Triple    :: forall x y z. (AsSQLData x, AsSQLData y, AsSQLData z) => (Column, x) -> (Column, y) -> (Column, z) -> ArgNTuple

toArgs :: ArgNTuple -> [SQLData]
toArgs = \case
  Empty                           -> []
  Singleton (_, x)                -> [toSqlData x]
  Tuple     (_, x) (_, y)         -> [toSqlData x, toSqlData y]
  Triple    (_, x) (_, y) (_, z)  -> [toSqlData x, toSqlData y, toSqlData z]

-- for simplicity's sake, this yields both the column names
-- and the correct number of additional placeholders to extend the template
toFieldList :: ArgNTuple -> (SQL, SQL)
toFieldList = \case
  Empty                           -> (""           , "")
  Singleton (x, _)                -> (go [x]       , ",?")
  Tuple     (x, _) (y, _)         -> (go [x, y]    , ",?,?")
  Triple    (x, _) (y, _) (z, _)  -> (go [x, y, z] , ",?,?,?")
  where
    go = SQL . TS.intercalate "," . (TS.empty :)


sqlToLogObject :: SummaryDB -> [SQLData] -> LogObject
sqlToLogObject _ [] = error "toLogObject: no columns in result row"
sqlToLogObject SummaryDB{sdbName} (at : rest) =
  let body = fromSqlDataWithArgs rest
  in LogObject
    { loAt    = fromSqlData at
    , loNS    = ""
    , loHost  = sdbName
    , loTid   = logObjectNeedsTIdforAnalysis rest body
    , loBody  = body
    }

-- There's only a couple of log objects that need the TId field for analysis.
-- Hence, it's only stored for those.
-- NB. The assumption here is it is the last column in the schema for table 'txns'
logObjectNeedsTIdforAnalysis :: [SQLData] -> LOBody -> TId
logObjectNeedsTIdforAnalysis args = \case
  LOTxsCollected{}  -> theTId
  LOTxsProcessed{}  -> theTId
  _                 -> TId ShortText.empty
  where
    theTId = fromSqlData $ last args

toLOBodyConverters :: [SQLData] -> ML.Map TL.Text LOBody
toLOBodyConverters args = ML.fromList
  [ ( "LOResources",          LOResources (fromSqlData $ last args))

  , ( "LOTraceStartLeadershipCheck"
    , leadershipCheckFromLead (fromSqlData slot) (fromSqlData utxoSize)
    )

  -- forging
  , ( "LOBlockContext",       LOBlockContext (fromSqlData slot) (fromSqlData block))
  , ( "LOLedgerState",        LOLedgerState (fromSqlData slot))
  , ( "LOLedgerView",         LOLedgerView (fromSqlData slot))
  , ( "LOTraceLeadershipDecided"
    , LOTraceLeadershipDecided (fromSqlData slot) (fromSqlData block)
    )
  , ( "LOTickedLedgerState",  LOTickedLedgerState (fromSqlData slot))
  , ( "LOMempoolSnapshot",    LOMempoolSnapshot (fromSqlData slot))
  , ( "LOStartPreparing",     LOStartPreparing (fromSqlData slot) (fromSqlData hash))
  , ( "LOCertOutcome",        LOCertOutcome (fromSqlData block) (fromSqlData slot) (fromSqlData hash))
  , ( "LOPreparedTxs",        LOPreparedTxs (fromSqlData slot) (fromSqlData block) (fromSqlData hash))
  , ( "LOStartForge",         LOStartForge (fromSqlData slot) (fromSqlData block))
  , ( "LOBlockForged",        forgedBlockFromRow (fromSqlData slot) (fromSqlData block) hash)
  , ( "LOForgedEndorserBlock", forgedEndorserBlockFromRow (fromSqlData slot) (fromSqlData block) hash)
  , ( "LOEbQuorum",           LOEbQuorum (fromSqlData hash) (fromSqlData block))

  -- diffusion
  , ( "LOChainSyncClientSeenHeader"
    , LOChainSyncClientSeenHeader (fromSqlData slot) (fromSqlData block) (fromSqlData hash)
    )
  , ( "LOBlockFetchClientRequested"
    , LOBlockFetchClientRequested (fromSqlData hash) (fromSqlData block)
    )
  , ( "LOBlockFetchClientCompletedFetch"
    , LOBlockFetchClientCompletedFetch (fromSqlData hash)
    )
  , ( "LOChainSyncServerSendHeader"
    , LOChainSyncServerSendHeader (fromSqlData hash)
    )
  , ( "LOBlockFetchServerSending"
    , LOBlockFetchServerSending (fromSqlData hash)
    )
  , ( "LOBlockAddedToCurrentChain"
    , LOBlockAddedToCurrentChain (fromSqlData hash) (fromSqlData slot) 1 (fromSqlData block)
    )

  , ( "LOLedgerTookSnapshot", LOLedgerTookSnapshot (fromSqlData hash))
  , ( "LOLedgerMetrics"
    , LOLedgerMetrics (fromSqlData slot) (fromSqlData utxoSize) (fromSqlData chainDens)
    )  

  -- txn receive path
  , ( "LOTxsCollected",       LOTxsCollected (fromSqlData count))
  , ( "LOTxsProcessed",       LOTxsProcessed (fromSqlData count) (fromSqlData rejected))
  , ( "LOMempoolTxs",         LOMempoolTxs (fromSqlData count))
  , ( "LOMempoolRejectedTx",  LOMempoolRejectedTx)

  -- constructor not expected to appear given the definition of `selectAll`
  , ( "LODecodeError",        errorGiven "LODecodeError")

  -- all constructors not expected to appear given the definition of `logLineToSQL`
  , ( "LOAny",                errorGiven "LOAny")
  , ( "LOGeneratorSummary",   errorGiven "LOGeneratorSummary")
  , ( "LOTxsAcked",           errorGiven "LOTxsAcked")
  ]
  where
    errorGiven cons = LODecodeError (ShortText.pack $ show args) ("toLOBodyConverters: unexpected " <> cons <> " (with args)")

    -- match remaining columns (after 'at' and 'cons') on a result row from `selectAll`,
    -- offering custom matches for each table.

    -- tables: event, forge
    slot : block : _ : hash : _ = args

    -- table: slot, ledgermetrics
    _ : utxoSize : chainDens : _ = args

    -- table: txns
    count : rejected : _ = args

-- | The lead of a leadership check, as the slot table stores it: the slot checked minus the slot
-- the check happens in.
leadershipCheckLead :: SlotNo -> SlotNo -> Word64
leadershipCheckLead (SlotNo slot) (SlotNo current) =
  if current > slot then 0 else slot - current

-- | A leadership check from the slot table's slot and lead. A lead beyond the slot is a UTxO size
-- in a DB from before the compatibility window.
leadershipCheckFromLead :: SlotNo -> Word64 -> LOBody
leadershipCheckFromLead (SlotNo slot) lead
  | lead > slot = error $ mconcat
      [ "slot table: lead ", show lead, " exceeds slot ", show slot
      , ": the DB predates the leadership check lead; rebuild it with prepare-db" ]
  | otherwise = LOTraceStartLeadershipCheck (SlotNo slot) (SlotNo $ slot - lead)

toLOBody :: [SQLData] -> LOBody
toLOBody (SQLText cons : args) = fromMaybe unresolved resolve
  where
    resolve     = TL.fromStrict cons `ML.lookup` toLOBodyConverters args
    unresolved  = LODecodeError (ShortText.fromText cons) "toLOBody: no converter for that constructor; LOBody type definition may have changed in `locli` code"
toLOBody r = error $ "toLOBody: could not pattern match on result row " ++ show r


allLOBodyConstructors, knownLOBodyConstructors :: Set.Set TL.Text
knownLOBodyConstructors = ML.keysSet $ toLOBodyConverters []
allLOBodyConstructors   = Set.fromList $ map (TL.pack . showConstr) (dataTypeConstrs $ dataTypeOf (undefined :: LOBody))


--
-- data marshalling
--

class AsSQLData x where
  toSqlData   :: x -> SQLData

  fromSqlData :: SQLData -> x

  fromSqlDataWithArgs :: [SQLData] -> x
  fromSqlDataWithArgs = \case
    [x] -> fromSqlData x
    _   -> error "fromSqlDataWithArgs(default): arg count must be exactly one"


instance {-# OVERLAPPABLE #-} Integral a => AsSQLData a where
  toSqlData   = SQLInteger . fromIntegral
  fromSqlData = withSqlInteger fromIntegral

instance AsSQLData Bool where
  toSqlData   = bool (SQLInteger 0) (SQLInteger 1)
  fromSqlData = withSqlInteger (== 1)

instance AsSQLData Double where
  toSqlData   = SQLFloat
  fromSqlData = withSqlFloat id

instance AsSQLData String where
  toSqlData   = SQLText . TS.pack
  fromSqlData = withSqlText TS.unpack

instance AsSQLData UTCTime where
  toSqlData   = SQLFloat . realToFrac . utcTimeToPOSIXSeconds
  fromSqlData = withSqlFloat (posixSecondsToUTCTime . realToFrac)

-- Note: Currently, only the LOLedgerTookSnapshot constructor relies on that instance and needs to store its field in a TEXT column.
-- If ever any other constructors add a field of this type which ends up in a REAL column, change this to SQLFloat and provide a newtype wrapper for above case.
instance AsSQLData NominalDiffTime where
  toSqlData dt = 
    let dt' :: Double = realToFrac dt
    in SQLText $ TL.toStrict $ TL.toLazyText $ TL.realFloat dt'
  fromSqlData  = withSqlText $ \t -> case TS.rational t of
    Right (v, _)  -> v
    Left err      -> error $ "fromSqlData(NominalDiffTime): " ++ err

instance AsSQLData LOBody where
  toSqlData           = SQLText . TS.pack . showConstr . toConstr
  fromSqlData         = const $ error "fromSqlData(LOBody): argument list needed"
  fromSqlDataWithArgs = toLOBody

instance AsSQLData SlotNo where
  toSqlData   = toSqlData . unSlotNo
  fromSqlData = SlotNo . fromSqlData

instance AsSQLData BlockNo where
  toSqlData   = toSqlData . unBlockNo
  fromSqlData = BlockNo . fromSqlData

instance AsSQLData ShortText.ShortText where
  toSqlData   = SQLText . ShortText.toText
  fromSqlData = withSqlText ShortText.fromText

instance AsSQLData Hash where
  toSqlData   = toSqlData . unHash
  fromSqlData = Hash . fromSqlData

instance AsSQLData TId where
  toSqlData   = toSqlData . unTId
  fromSqlData = TId . fromSqlData

-- the INTEGER column of table `event`: the outcome's index
instance AsSQLData CertOutcomeKind where
  toSqlData   = SQLInteger . fromIntegral . fromEnum
  fromSqlData = withSqlInteger $ \i ->
    if i < fromIntegral (fromEnum (minBound :: CertOutcomeKind))
       || i > fromIntegral (fromEnum (maxBound :: CertOutcomeKind))
    then error $ "fromSqlData(CertOutcomeKind): unknown index " ++ show i
    else toEnum (fromIntegral i)

-- the INTEGER column of table `event`: the endorser block's count in the high 32 bits
instance AsSQLData PreparedTxCounts where
  toSqlData (PreparedTxCounts rb eb) =
    SQLInteger . fromIntegral $ (fromIntegral eb `shiftL` 32) .|. (fromIntegral rb :: Word64)
  fromSqlData = withSqlInteger $ \i ->
    let w = fromIntegral i :: Word64
    in PreparedTxCounts (fromIntegral $ w .&. 0xffffffff) (fromIntegral $ w `shiftR` 32)

-- the TEXT column of table `event`: 'partial', or NULL
instance AsSQLData PreparedPartial where
  toSqlData (PreparedPartial partial) = if partial then SQLText "partial" else SQLNull
  fromSqlData = \case
    SQLNull           -> PreparedPartial False
    SQLText "partial" -> PreparedPartial True
    x                 -> error $ "fromSqlData(PreparedPartial): unexpected " ++ show x

instance AsSQLData ResourceStats where
  toSqlData   = SQLBlob . BSL.toStrict . Aeson.encode
  fromSqlData = withSqlBlob (fromJust . Aeson.decodeStrict)

-- this must conform to the columns in table `summary` / serialization in `summaryToSql`
instance AsSQLData SummaryDB where
  toSqlData   = const $ error "toSqlData(SummaryDB): can't be represented as a single SQLData; use `summaryToSql`"
  fromSqlData = const $ error "fromSqlData(SummaryDB): argument list needed"
  fromSqlDataWithArgs [c1, c2, c3, c4, c5] =
    SummaryDB
    { sdbName     = Host (fromSqlData c1)
    , sdbLines    = fromSqlData c2
    , sdbFirstAt  = fromSqlData c3
    , sdbLastAt   = fromSqlData c4
    , sdbCreated  = fromSqlData c5
    }
  fromSqlDataWithArgs x = error $ "fromSqlDataWithArgs(SummaryDB): expected 5 columns, got:" ++ show x

instance AsSQLData a => AsSQLData (SMaybe a) where
  toSqlData   = smaybe SQLNull toSqlData
  fromSqlData = \case
    SQLNull -> SNothing
    a       -> SJust (fromSqlData a)


withSqlText :: (Text -> a) -> SQLData -> a
withSqlText f = \case
  SQLText t -> f t
  a         -> error $ "withSqlText: no match on " ++ show a

withSqlInteger :: (Int64 -> a) -> SQLData -> a
withSqlInteger f = \case
  SQLInteger i  -> f i
  a             -> error $ "withSqlInteger: no match on " ++ show a

withSqlFloat :: (Double -> a) -> SQLData -> a
withSqlFloat f = \case
  SQLFloat d  -> f d
  a           -> error $ "withSqlFloat: no match on " ++ show a

withSqlBlob :: (ByteString -> a) -> SQLData -> a
withSqlBlob f = \case
  SQLBlob b   -> f b
  a           -> error $ "withSqlBlob: no match on " ++ show a

toSqlDataPair :: (AsSQLData a, AsSQLData b) => (a, b) -> [SQLData]
toSqlDataPair (a, b) = [toSqlData a, toSqlData b]

-- is lenient on remainder of row
fromSqlDataPair :: (AsSQLData a, AsSQLData b) => [SQLData] -> (a, b)
fromSqlDataPair = \case
  a : b : _ -> (fromSqlData a, fromSqlData b)
  _         -> error "fromSqlDataPair: row has less than 2 columns"
