{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | The per-host metrics 'slotStatsMachPerf' derives from a host's slots: ledger snapshots
--   (incl. the split of major GCs by snapshot write windows), and transaction processing.
module Test.Analysis.MachPerf where

import           Cardano.Prelude

import qualified Data.Aeson as AE
import qualified Data.ByteString.Char8 as BS
import           Data.Time.Calendar (fromGregorian)

import           Cardano.Analysis.API
import           Cardano.Analysis.MachPerf (deltifySlotStats, slotStatsMachPerf, summariseClusterPerf,
                   timelineFromLogObjects)
import           Cardano.Unlog.Resources (Resources (..), extractResAccums, mkResAccums, updateResAccums)
import           Cardano.Unlog.LogObject (LOBody (..), LogObject (..))
import           Cardano.Util

import           Hedgehog


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 1 1) 0

-- | 1s slots from t0; slotStatsMachPerf reads only the genesis ('Run' is strict, hence the rest).
run :: Run
run = Run
  { genesisSpec      = GenesisSpec { delegators = 0, utxo = 0, dreps = 0 }
  , generatorProfile = GeneratorProfile
    { add_tx_size = 0, inputs_per_tx = 0, outputs_per_tx = 0, tps = 0, tx_count = 0
    , plutusMode = Nothing, plutusAutoMode = Nothing, plutus = Nothing }
  , metadata         = Metadata
    { tag = "", batch = "", ident = "", node_ghc_version = "", profile = "", era = ""
    , manifest = Manifest mempty, profile_content = mempty }
  , genesis          = Genesis
    { activeSlotsCoeff  = 0.05
    , protocolParams    = PParams { maxTxSize = 16384, maxBlockBodySize = 90112 }
    , networkMagic      = 42
    , epochLength       = 1000
    , systemStart       = t0
    , slotsPerKESPeriod = 129600
    , slotLength        = 1
    , maxKESEvolutions  = 62
    , securityParam     = 2160
    }
  }

-- | A slot at 50% process CPU (GC 10%, mutator 40%), without a major GC.
slot :: Word64 -> SlotStats NominalDiffTime
slot n = SlotStats
  { slSlot          = SlotNo n
  , slEpoch         = EpochNo 0
  , slEpochSlot     = EpochSlot n
  , slEpochSafeInt  = EpochSafeInt 0
  , slStart         = SlotStart (fromIntegral n `addUTCTime` t0)
  , slCountStarts   = 1
  , slCountBlkCtx   = 0
  , slCountLgrState = 0
  , slCountLgrView  = 0
  , slCountLeads    = 0
  , slCountForges   = 0
  , slChainDBSnap   = 0
  , slSnapshot      = SNothing
  , slRejectedTx    = 0
  , slBlockNo       = 0
  , slBlockGap      = 0
  , slStarted       = SNothing
  , slBlkCtx        = SNothing
  , slLgrState      = SNothing
  , slLgrView       = SNothing
  , slTicked        = SNothing
  , slMemSnap       = SNothing
  , slStartForge    = SNothing
  , slLeading       = SNothing
  , slForged        = SNothing
  , slMempoolTxs    = 0
  , slSpanTxsMem    = SNothing
  , slTxsCollected  = 0
  , slTxsAccepted   = 0
  , slTxsRejected   = 0
  , slUtxoSize      = 0
  , slDensity       = 0
  , slResources     = SJust $ (pure 0 :: Resources Word64) { rCentiCpu = 50, rCentiGC = 10, rCentiMut = 40 }
  , slLogObjects    = []
  }

withMajorGc :: Word64 -> SlotStats NominalDiffTime -> SlotStats NominalDiffTime
withMajorGc live sl = sl { slResources = slResources sl <&> \r -> r { rGcsMajor = 1, rLive = live } }

-- | Slots 0..14. A snapshot completes at 5.5s, taking 2s: its write window is 3.5s .. 10.5s
--   (until 5s after completion). Major GCs: slot 1 (before), 4 (writing), 9 (after completion,
--   within 5s), 12 (after the window). Slots 3 and 11 lack a resource sample. 15 txs processed, 12 accepted.
slots :: [SlotStats NominalDiffTime]
slots = [0 .. 14] <&> \n -> case n of
  1  -> withMajorGc 100 (slot n)
  2  -> (slot n) { slTxsCollected = 10, slTxsAccepted = 7 }
  3  -> (slot n) { slResources = SNothing }
  4  -> withMajorGc 200 (slot n)
  5  -> (slot n) { slChainDBSnap = 1, slSnapshot = SJust (5.5 `addUTCTime` t0, 2) }
  6  -> (slot n) { slTxsCollected = 5, slTxsAccepted = 5 }
  9  -> withMajorGc 300 (slot n)
  11 -> (slot n) { slResources = SNothing }
  12 -> withMajorGc 500 (slot n)
  _  -> slot n

-- | Size and average of a per-host CDF.
sizeAvg :: CDF I a -> (Int, Double)
sizeAvg c = (cdfSize c, unI (cdfAverage c))

prop_machPerf_snapshots_and_txs = withTests 1 $ property $ do
  mp <- evalEither $ snd <$> slotStatsMachPerf run (LogObjectSourceOther "test", slots)
  sizeAvg (cdfHostSlots mp)        === (1, 15)  -- slots analysed, not last - first
  -- Ledger snapshots
  sizeAvg (cdfSnapTaken mp)        === (1, 1)
  sizeAvg (cdfSnapDuration mp)     === (1, 2)
  sizeAvg (cdfLiveMajGcDuring mp)  === (2, 250)   -- slots 4 and 9
  sizeAvg (cdfLiveMajGcOutside mp) === (2, 300)   -- slots 1 and 12
  -- Transaction processing: run totals
  sizeAvg (cdfTxsProcessed mp)     === (1, 15)
  sizeAvg (cdfTxsAccepted mp)      === (1, 12)
  sizeAvg (cdfTxsRejected mp)      === (1, 3)
  sizeAvg (cdfTxsRejectRatio mp)   === (1, 0.2)
  -- CPU over the analysed 15s, per processed tx: 50% (the mean of the 13 samples) of 15s = 7.5s, over 15 txs
  sizeAvg (cdfCpuPerTx mp)         === (1, 500)
  sizeAvg (cdfGcPerTx mp)          === (1, 100)
  sizeAvg (cdfMutPerTx mp)         === (1, 400)

-- | Slots 990..1040 (epoch length 1000), slot 1030 filtered out. The epoch's first block is
--   adopted in slot 1004. Peaks at 95% CPU: 993-994 (other); 999-1002 (ends 2 slots before the
--   first block: the epoch transition, 3 slots of it in the new epoch); 1019-1022 (during a
--   snapshot completing at 1020.5 after 2s: window 1018.5 .. 1025.5); 1029 and 1031 (split by
--   the filtered slot: two peaks); 1035 (other).
peakSlots :: [SlotStats NominalDiffTime]
peakSlots =
  [ (slot n) { slEpoch     = EpochNo (n `div` 1000)
             , slEpochSlot = EpochSlot (n `mod` 1000)
             , slBlockNo   = if n < 1004 then 5 else 6
             , slSnapshot  = if n == 1020 then SJust (1020.5 `addUTCTime` t0, 2) else SNothing
             , slResources = slResources (slot n) <&> \r -> r { rCentiCpu = if peak n then 95 else 50 } }
  | n <- [990 .. 1040], n /= 1030 ]
 where
   peak n = n `elem` ([993, 994] <> [999 .. 1002] <> [1019 .. 1022] <> [1029, 1031, 1035])

prop_machPerf_cpu_peaks_by_cause = withTests 1 $ property $ do
  mp <- evalEither $ snd <$> slotStatsMachPerf run (LogObjectSourceOther "test", peakSlots)
  let sizeSum c = (cdfSize c, round (unI (cdfAverage c) * fromIntegral (cdfSize c)) :: Int)
  sizeSum (cdfSpanLensCpu      mp) === (6, 13)  -- 2 + 4 + 4 + 1 + 1 + 1 slots
  sizeSum (cdfSpanLensCpuEpoch mp) === (1, 3)   -- from the epoch's first slot
  sizeSum (cdfSpanLensCpuSnap  mp) === (1, 4)
  sizeSum (cdfSpanLensCpuOther mp) === (4, 5)   -- 2 + 1 + 1 + 1

-- | Without processed txs, the ratios read 0 (not NaN); more accepted than processed
--   (counted from different events) yields 0 rejected, not a Word64 underflow.
prop_machPerf_tx_edge_cases = withTests 1 $ property $ do
  let host xs = evalEither $ snd <$> slotStatsMachPerf run (LogObjectSourceOther "test", xs)
  idle <- host $ slot <$> [0 .. 14]
  sizeAvg (cdfTxsProcessed idle)   === (1, 0)
  sizeAvg (cdfTxsRejectRatio idle) === (1, 0)
  sizeAvg (cdfCpuPerTx idle)       === (1, 0)
  over <- host $ [0 .. 14] <&> \n -> if n == 2 then (slot n) { slTxsCollected = 3, slTxsAccepted = 5 } else slot n
  sizeAvg (cdfTxsRejected over)    === (1, 0)
  sizeAvg (cdfTxsRejectRatio over) === (1, 0)

-- | Combining hosts: a host without samples for a metric (here: no major GC outside snapshot
--   writes) doesn't pull the cluster average towards 0 ('nonEmptyCDFs').
prop_clusterPerf_skips_empty_hosts = withTests 1 $ property $ do
  let host xs = evalEither $ snd <$> slotStatsMachPerf run (LogObjectSourceOther "test", xs)
      noGcOutside = slots <&> \sl -> if slSlot sl `elem` [1, 12] then slot (unSlotNo $ slSlot sl) else sl
  a  <- host slots
  b  <- host noGcOutside
  cp <- evalEither $ summariseClusterPerf stdCentiles [a, b]
  let sizeAvg2 c = (cdfSize c, cdfAverageVal c)
  sizeAvg2 (cdfLiveMajGcOutside cp) === (2, 300)   -- host a only
  sizeAvg2 (cdfLiveMajGcDuring cp)  === (4, 250)   -- both hosts
  sizeAvg2 (cdfTxsProcessed cp)     === (2, 15)

-- | Resource samples: the first one only sets the baseline. A counter's first value is its
--   total since process start (e.g. a whole node startup), not one sampling interval's
--   increase: counters and CPU shares read 0, gauges their value; later samples, differences.
prop_resources_first_sample_is_baseline = withTests 1 $ property $ do
  let sample cpu gcs alloc rss = (pure 0 :: Resources Word64)
        { rCentiCpu = cpu, rGcsMinor = gcs, rAlloc = alloc, rRSS = rss }
      mib = 1048576
      sample1 = updateResAccums t0                  (sample 50000 6000 (200000 * mib) (7000 * mib)) mkResAccums
      sample2 = updateResAccums (1 `addUTCTime` t0) (sample 50050 6004 (200100 * mib) (7010 * mib)) sample1
      view r = (rCentiCpu r, rGcsMinor r, rAlloc r, rRSS r)
  view (extractResAccums sample1) === (0,  0, 0,   7000)
  view (extractResAccums sample2) === (50, 4, 100, 7010)

-- | Per-slot rows: a forge-loop iteration's counts and timings belong to the slot its leadership
--   check happened in, however late its events come. Real lines of node 11.2.4
--   (test/data/forge-loop-stall-fixture.jsonl; hosts renamed per case): "forge-late" forged
--   slot 16064's block 1.9 s late, in slot 16065; "check-late" ran slot 35696's whole iteration
--   1.01 s late, in slot 35697. Under prepared forging, the iteration for slot N+1 is row N, and
--   forging is measured from its start in the slot, not from the snapshot taken ahead
--   (test/data/forge-loop-fixture.jsonl, host "prepared", slot 173).
prop_timeline_rows_by_iteration = withTests 1 $ property $ do
  stall <- evalIO $ readLines "test/data/forge-loop-stall-fixture.jsonl"
  prep  <- evalIO $ readLines "test/data/forge-loop-fixture.jsonl"
  let rows h start los = do
        (_, (_, timeline)) <- either (panic . show) pure $
          timelineFromLogObjects (runFrom start) False (LogObjectSourceOther h, los)
        pure $ deltifySlotStats (genesis (runFrom start)) <$> timeline
      host h = filter ((== Host h) . loHost)
      -- The prepared host up to its first forged block (slot 173).
      upToForged = (\(a, b) -> a <> take 1 b) . break (\lo -> case loBody lo of LOBlockForged{} -> True; _ -> False)
      at :: Word64 -> [SlotStats NominalDiffTime] -> SlotStats NominalDiffTime
      at s = fromMaybe (panic $ "no row " <> show s) . find ((== SlotNo s) . slSlot)
      ns = fmap (round . (* 1e9) :: NominalDiffTime -> Integer) . lazySMaybe
  forgeLate <- rows "forge-late" (posix 1797270620) (host "forge-late" stall)
  checkLate <- rows "check-late" (posix 1797270620) (host "check-late" stall)
  prepared  <- rows "prepared"   (posix 1797588278) (upToForged $ host "prepared" prep)
  let r16064 = at 16064 forgeLate
  (slCountForges r16064, ns (slTicked r16064), ns (slMemSnap r16064), ns (slForged r16064))
    === (1, Just 1915467389, Just 37477150, Just 663069)
  [ slSlot s | s <- forgeLate, slCountForges s > 0 || isSJust (slTicked s) || isSJust (slForged s) ]
    === [SlotNo 16064]
  let r35696 = at 35696 checkLate
      r35697 = at 35697 checkLate
  (ns (slStarted r35696), slCountLgrState r35696, slCountLgrView r35696, ns (slLeading r35696))
    === (Just 1009987858, 1, 1, Just 1525730)
  (ns (slStarted r35697), slCountLgrState r35697, slCountLgrView r35697, ns (slLeading r35697))
    === (Just 82563597, 1, 1, Just 796902)
  let r172 = at 172 prepared
  (slCountForges r172, ns (slForged r172)) === (1, Just 760448)
 where
   posix :: Integer -> UTCTime
   posix = posixSecondsToUTCTime . fromInteger
   runFrom start = run { genesis = (genesis run) { systemStart = start } }
   readLines :: FilePath -> IO [LogObject]
   readLines f = do
     ls <- filter (not . BS.null) . BS.lines <$> BS.readFile f
     pure $ ls <&> \l -> either (panic . toS) identity (AE.eitherDecodeStrict l)

-- | The chain's block number per slot: for a node without BlockContext (flag set) from its
--   adoptions, by the slot of arrival; otherwise adoptions leave it alone. Lines after real ones
--   of a prepared-forging node: checks open slots 1-4, adoptions of blocks 5 and 6 arrive in
--   slots 2 and 4, the forge loop's own adoption (no block number) in slot 3.
prop_timeline_block_number_from_adoptions = withTests 1 $ property $ do
  los <- forM lines' $ evalEither . AE.eitherDecodeStrict . BS.pack
  let blockNos flag = do
        (_, (_, timeline)) <- either (panic . show) pure $
          timelineFromLogObjects run flag (LogObjectSourceOther "h", los)
        pure [ (unSlotNo (slSlot s), unBlockNo (slBlockNo s)) | s <- timeline ]
  withAdoptions <- blockNos True
  without       <- blockNos False
  withAdoptions === [(1, 0), (2, 5), (3, 5), (4, 6)]
  -- Two checks in one slot (the second for the slot after, as when a stall delays the first):
  -- the row counts both, and its slot entry is the first.
  (_, (_, stalled)) <- either (panic . show) pure $
    timelineFromLogObjects run False (LogObjectSourceOther "h", los <> twoChecks)
  [ (slCountStarts s, lazySMaybe (slStarted s)) | s <- stalled, slSlot s == SlotNo 5 ]
    === [(2, Just (posixSecondsToUTCTime 1767225605.1))]
  without       === [(1, 0), (2, 0), (3, 0), (4, 0)]
 where
   at :: Double -> [Char]
   at s = "2026-01-01T00:00:0" <> show s <> "Z"
   leadCheck :: Int -> [Char]
   leadCheck s = "{\"at\":\"" <> at (fromIntegral s + 0.001) <> "\",\"ns\":\"Forge.Loop.StartLeadershipCheck\",\"data\":{\"currentSlot\":"
             <> show s <> ",\"kind\":\"TraceStartLeadershipCheck\",\"slot\":" <> show (s + 1) <> "},\"sev\":\"Info\",\"thread\":\"76\",\"host\":\"h\"}"
   adopted :: Double -> Int -> [Char]
   adopted t n = "{\"at\":\"" <> at t <> "\",\"ns\":\"ChainDB.AddBlockEvent.AddedToCurrentChain\",\"data\":{\"kind\":\"AddedToCurrentChain\","
                 <> "\"newSuffixSelectView\":{\"blockNo\":" <> show n <> ",\"issueNo\":0,\"kind\":\"PraosTiebreakerView\",\"slotNo\":2,\"weightBoost\":0},"
                 <> "\"newtip\":\"aca25d0ad02e52a80395b4782803758d480db3a2e3c7b3db8c313934f7c912ad@2\"},\"sev\":\"Notice\",\"thread\":\"42\",\"host\":\"h\"}"
   ownAdoption :: Double -> [Char]
   ownAdoption t = "{\"at\":\"" <> at t <> "\",\"ns\":\"Forge.Loop.AdoptedBlock\",\"data\":{\"blockHash\":"
                   <> "\"69eba3e8e082736b7b7670151945f81a8ce85cc8f2e911ae6f0bdbda39f5f6cb\",\"blockSize\":2994,\"kind\":\"TraceAdoptedBlock\",\"slot\":3},\"sev\":\"Info\",\"thread\":\"65\",\"host\":\"h\"}"
   lines' = [leadCheck 1, leadCheck 2, adopted 2.5 5, leadCheck 3, ownAdoption 3.5, leadCheck 4, adopted 4.5 6]
   twoChecks = either (panic . toS) identity . AE.eitherDecodeStrict . BS.pack <$>
     [ "{\"at\":\"2026-01-01T00:00:05.1Z\",\"ns\":\"Forge.Loop.StartLeadershipCheck\",\"data\":{\"currentSlot\":5,\"kind\":\"TraceStartLeadershipCheck\",\"slot\":5},\"sev\":\"Info\",\"thread\":\"76\",\"host\":\"h\"}"
     , "{\"at\":\"2026-01-01T00:00:05.2Z\",\"ns\":\"Forge.Loop.StartLeadershipCheck\",\"data\":{\"currentSlot\":5,\"kind\":\"TraceStartLeadershipCheck\",\"slot\":6},\"sev\":\"Info\",\"thread\":\"76\",\"host\":\"h\"}" ]

tests :: IO Bool
tests =
  checkSequential $$discover
