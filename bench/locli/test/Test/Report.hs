{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | The bundled Typst templates render with the environments the report generators
--   build from real analysis results. Template errors otherwise only show at the end
--   of a workbench analysis run.
module Test.Report where

import           Cardano.Prelude

import           Data.Aeson (FromJSON, Value (..), eitherDecodeFileStrict, parseJSON)
import           Data.Aeson.Types (parseEither)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Text as T
import qualified Data.Text.IO as T
import           System.Directory (createDirectory, createDirectoryIfMissing)
import           System.FilePath ((</>))
import           System.IO.Temp (withSystemTempDirectory)

import           Cardano.Analysis.API
import           Cardano.Analysis.BlockProp (summariseMultiBlockProp)
import           Cardano.Analysis.MachPerf (summariseMultiClusterPerf)
import           Cardano.Analysis.Summary (summariseMultiSummary)
import           Cardano.Render
import           Cardano.Report
import           Cardano.Typst (Coloring (..), renderNumField)
import           Cardano.Unlog.PlutusBudgetSummary (writeScalingCSV)
import           Cardano.Util (I, zeroUTCTime)

import           Test.Analysis.Compat (addedIn3_0, clusterPerfFixture, decodeClusterPerf, withoutKeys)

import           Hedgehog


readFixture :: FromJSON a => FilePath -> PropertyT IO a
readFixture f = evalEither =<< evalIO (eitherDecodeFileStrict ("test/data/analysis" </> f))

-- | A single run's analysis results, as a 3.0 analysis writes them.
fixtureRun :: PropertyT IO (SummaryOne, ClusterPerf, BlockPropOne)
fixtureRun =
  (,,) <$> readFixture "summary.json" <*> readFixture "clusterperf.json" <*> readFixture "blockprop.json"

-- | The fixture run's cluster performance, as an analysis by locli 2.x wrote it.
fixtureClusterPerf2x :: PropertyT IO ClusterPerf
fixtureClusterPerf2x = do
  o <- evalEither =<< evalIO (eitherDecodeFileStrict clusterPerfFixture)
  evalEither $ decodeClusterPerf (withoutKeys addedIn3_0 o)

-- | Fully rendered: no template syntax left over.
assertRendered :: Text -> PropertyT IO ()
assertRendered t = do
  assert . not $ T.null t
  for_ ["{{", "}}", "{%", "%}"] $ \tag -> do
    annotate (toS tag)
    assert . not $ tag `T.isInfixOf` t

assertContains :: Text -> Text -> PropertyT IO ()
assertContains needle t = do
  annotate (toS needle)
  assert $ needle `T.isInfixOf` t

typstCfg :: RenderConfig
typstCfg = mkRenderConfigDef AsTypst

anchor :: Anchor
anchor = tagsAnchor ["fixture-run"] zeroUTCTime ([], []) Nothing Nothing

-- | Template single_table.ede, for each table of the single-run analysis.
prop_single_tables_render = withTests 1 $ property $ do
  (summ, cp, bp) <- fixtureRun
  cp2x <- fixtureClusterPerf2x

  summary <- evalIO (generateTypstSummary typstCfg anchor (iFields sumFieldsReport) summ)
  assertRendered summary
  -- one row per manifest package: "<version> @ <commit>"
  assertContains "[cardano-node]," summary
  assertContains " \\@ " summary
  assert . not $ " git]" `T.isInfixOf` summary
  -- averages: whole numbers without decimals (all hosts agree), fractional ones with 3
  assertContains "[Final UTxO size],                [43225]" summary
  assertContains "[40219.167]" summary
  -- no LedgerMetrics evidence (or an older run's summary): not available
  summaryNoUtxo <- evalIO (generateTypstSummary typstCfg anchor (iFields sumFieldsReport) summ { cdfUtxoFinal = zeroCDF })
  assertContains "[Final UTxO size],                    [—]" summaryNoUtxo
  for_ [mtFieldsReport, mtFieldsSnapshots, mtFieldsTxProcessing] $ \fs ->
    assertRendered =<< evalIO (generateTypstCDFs typstCfg anchor (dFields fs) OfOverallDataset cp)
  for_ [bpFieldsControl, bpFieldsForger, bpFieldsPeers, bpFieldsEndToEnd] $ \fs ->
    assertRendered =<< evalIO (generateTypstCDFs typstCfg anchor (dFields fs) OfOverallDataset bp)

  -- A metric missing from an older run's analysis renders as not available.
  snapshots2x <- evalIO $ generateTypstCDFs typstCfg anchor (dFields mtFieldsSnapshots) OfOverallDataset cp2x
  assertRendered snapshots2x
  assertContains "—" snapshots2x

-- | The first value cell of the table row labelled with the given metric description.
firstValue :: Text -> Text -> Maybe Text
firstValue rowLabel t =
  head [ T.takeWhile (/= ']') (T.drop 1 (T.dropWhile (/= '[') rest))
       | l <- T.lines t
       , let (pre, rest0) = T.breakOn ("[" <> rowLabel <> ",") l
       , not (T.null rest0), T.all (== ' ') pre
       , let rest = T.drop 1 (T.dropWhile (/= ']') rest0) ]

-- | Metrics that can't be zero throughout if measured render as not available when they
--   are: the fixture run's nodes report no network I/O at all ('fieldsZeroIsUnreported').
--   Measured ones keep their values, even with many zero samples (GC time).
prop_unreported_zeros_unavailable = withTests 1 $ property $ do
  (_, cp, _) <- fixtureRun
  table <- evalIO (generateTypstCDFs typstCfg anchor (dFields mtFieldsReport) OfOverallDataset cp)
  firstValue "Network reads" table === Just "—"
  firstValue "Network writes" table === Just "—"
  assert $ firstValue "Filesystem writes" table `notElem` [Nothing, Just "—"]
  assert $ firstValue "RTS GC CPU usage" table `notElem` [Nothing, Just "—"]

-- | Storage reads can be zero throughout (a node with its data in the page cache reads
--   nothing): measured, so shown as 0, unlike network I/O.
prop_zero_storage_reads_shown = withTests 1 $ property $ do
  o <- evalEither =<< evalIO (eitherDecodeFileStrict clusterPerfFixture)
  res <- case KeyMap.lookup "mpResourceCDFs" o of
    Just (Object r) -> pure r
    _               -> failure
  allZero <- maybe failure pure (KeyMap.lookup "NetRd" res)
  cp <- evalEither . decodeClusterPerf $
    KeyMap.insert "mpResourceCDFs" (Object (KeyMap.insert "FsRd" allZero res)) o
  table <- evalIO (generateTypstCDFs typstCfg anchor (dFields mtFieldsReport) OfOverallDataset cp)
  firstValue "Filesystem reads" table === Just "0.0"
  firstValue "Network reads"    table === Just "—"

-- | All value cells of the table row labelled with the given metric description.
rowValues :: Text -> Text -> [Text]
rowValues rowLabel t =
  concat $ take 1
    [ [ T.takeWhile (/= ']') c | c <- drop 2 (T.splitOn "[" rest) ]
    | l <- T.lines t
    , let (pre, rest) = T.breakOn ("[" <> rowLabel <> ",") l
    , not (T.null rest), T.all (== ' ') pre ]

-- | The forger and control tables of a run with prepared forging
--   (test/data/analysis-prepared/blockprop.json, from a local 6-node run of node 11.3):
--   rows in their groups; step durations in ms; the CoV of offsets of one sign relative to the
--   average's magnitude; shares in percent with only average and size. A run whose blocks
--   state no forging path shows no shares.
prop_forger_and_control_tables = withTests 1 $ property $ do
  bp :: BlockPropOne <- evalEither =<< evalIO (eitherDecodeFileStrict "test/data/analysis-prepared/blockprop.json")
  forger <- evalIO (generateTypstCDFs typstCfg anchor (dFields bpFieldsForger) OfOverallDataset bp)
  assertRendered forger
  for_ ["Leadership check", "Ahead of the slot", "In the slot", "Forged and after"] $ \g ->
    assertContains ("..group(9)[" <> g <> "]") forger
  -- in ms: the stored seconds, times 1000
  take 2 (rowValues "Forging" forger)           === ["0.8957", "0.162"]
  take 2 (rowValues "Slot start to check" forger)    === ["-0.99922", "0.000"]
  take 2 (rowValues "Slot start to prepared" forger) === ["-0.97909", "0.010"]
  take 2 (rowValues "Slot start to forged" forger)   === ["0.00255", "1.480"]
  control <- evalIO (generateTypstCDFs typstCfg anchor (dFields bpFieldsControl) OfOverallDataset bp)
  rowValues "Prepared blocks" control        === ["95.0", "—", "—", "—", "—", "—", "1", "100"]
  rowValues "Discarded preparations" control === ["5.0", "—", "—", "—", "—", "—", "1", "100"]
  -- shares computed, but no block states a forging path (a 3.1 analysis of an earlier node):
  -- the path shares all zero, like the certifying blocks' share here
  o <- evalEither =<< evalIO (eitherDecodeFileStrict "test/data/analysis-prepared/blockprop.json")
  zeros <- maybe failure pure (KeyMap.lookup "cdfBlockCertifying" o)
  bpNoPath :: BlockPropOne <- evalEither . parseEither parseJSON . Object $
    foldr (`KeyMap.insert` zeros) o ["cdfBlockPrepared", "cdfBlockStale"]
  controlNoPath <- evalIO (generateTypstCDFs typstCfg anchor (dFields bpFieldsControl) OfOverallDataset bpNoPath)
  firstValue "Prepared blocks"   controlNoPath === Just "—"
  firstValue "Certifying blocks" controlNoPath === Just "—"
  -- an analysis predating the shares
  (_, _, bp30) <- fixtureRun
  control30 <- evalIO (generateTypstCDFs typstCfg anchor (dFields bpFieldsControl) OfOverallDataset bp30)
  firstValue "Prepared blocks" control30 === Just "—"

-- | The CoV is relative to the average's magnitude, and not defined for values of both signs.
prop_cov_signs = withTests 1 $ property $ do
  fld <- maybe failure pure $ find (\Field{fId} -> fId == "cdfForgerStart") (cdfFields @BlockProp @I)
  let covOf xs = fromMaybe 0 . (`atMay` 1) $ (snd (aspectColHeadersAndProjections OfOverallDataset) fld (cdf stdCentiles xs) :: [Double])
  assert . isNaN $ covOf [-1, 2 :: Double]
  covOf [-1, -3 :: Double] === covOf [1, 3]

-- | Template main_single.ede: the single-run report, with and without its table files and
--   chart data files.
prop_single_run_report_renders = withTests 1 $ property $ do
  (summ, cp, bp) <- fixtureRun
  let tableFiles = sTypstFile <$> summaryReportSection summ : analysesReportSections cp bp

  evalIO (withSystemTempDirectory "locli-test-report" $ \tmp -> do
      -- the run's analysis directory, where the chart template looks for cdf/
      let dir        = tmp </> T.unpack (tag (sumMeta summ)) </> "analysis"
          reportFile = dir </> "report-fixture-run.typ"
      createDirectoryIfMissing True (dir </> "cdf")
      missing <- generateTypstReport reportFile Nothing [] summ cp bp
      for_ tableFiles $ \f -> T.writeFile (dir </> f) ""
      T.writeFile (dir </> "cdf" </> "cdfForgerPreparation.cdf") ""
      present <- generateTypstReport reportFile Nothing [] summ cp bp
      pure (missing, present))
    >>= \(missing, present) -> do
      for_ [missing, present] $ \t -> do
        assertRendered t
        assertContains "<export_file_name>" t
        assertContains "LO stands for log object" t
        assert . not $ "Plutus Workload Calibration" `T.isInfixOf` t
        assert . not $ "variance across" `T.isInfixOf` t
      -- a table file is imported if present, otherwise noted as missing
      for_ tableFiles $ \f -> do
        let imported = "import \"" <> T.pack f <> "\""
            noted    = "Table file `" <> T.pack f <> "` was not found"
        assertContains noted    missing
        assertContains imported present
        annotate f
        assert . not $ imported `T.isInfixOf` missing
        assert . not $ noted    `T.isInfixOf` present
      -- a chart is plotted if its data file is present, otherwise noted as missing
      let chartNoted = "Chart data `cdfForgerPreparation.cdf` was not found"
          chartRead  = "cdf/cdfForgerPreparation.cdf\")"
      assertContains chartNoted missing
      assertContains chartRead  present
      assert . not $ chartRead  `T.isInfixOf` missing
      assert . not $ chartNoted `T.isInfixOf` present

-- | A variance analysis (`wb a variance`): the fixture run combined with itself. Its tables
--   (inter-run statistics) and its report, which has the single-run report's structure and
--   lists the input runs.
prop_variance_report_renders = withTests 1 $ property $ do
  (summ, cp, bp) <- fixtureRun
  let centiles = nEquicentiles 7
  msumm <- evalEither . first (show @_ @Text) $ summariseMultiSummary zeroUTCTime centiles [summ, summ]
  mcp   <- evalEither . first (show @_ @Text) $ unMultiClusterPerf <$> summariseMultiClusterPerf centiles [cp, cp]
  mbp   <- evalEither . first (show @_ @Text) $ summariseMultiBlockProp centiles [bp, bp]

  assertRendered =<< evalIO (generateTypstSummary typstCfg anchor (iFields sumFieldsReport) msumm)
  for_ [mtFieldsReport, mtFieldsSnapshots, mtFieldsTxProcessing] $ \fs ->
    assertRendered =<< evalIO (generateTypstCDFs typstCfg anchor (dFields fs) OfInterCDF mcp)
  for_ [bpFieldsControl, bpFieldsForger, bpFieldsPeers, bpFieldsEndToEnd] $ \fs ->
    assertRendered =<< evalIO (generateTypstCDFs typstCfg anchor (dFields fs) OfInterCDF mbp)

  report <- evalIO $ withSystemTempDirectory "locli-test-variance" $ \dir ->
    generateTypstReport (dir </> "report-variance.typ") Nothing [sumMeta summ, sumMeta summ] msumm mcp mbp
  assertRendered report
  assertContains "variance across 2 runs" report
  -- the input runs are listed in a comment of the report source, not in the PDF
  assertContains ("//   " <> tag (sumMeta summ) <> " (" <> ident (sumMeta summ) <> ")") report
  assert . not $ ("`" <> tag (sumMeta summ) <> "`") `T.isInfixOf` report
  assertContains "LO stands for log object" report
  assert . not $ "Plutus Workload Calibration" `T.isInfixOf` report

-- | The Plutus workload calibration: its CSV is written if every run has the generator's
--   budget summary (test/data/generator/, next to the fixture run's analysis directory),
--   and the single-run report renders it as an addendum.
prop_plutus_calibration_renders = withTests 1 $ property $ do
  (summ, cp, bp) <- fixtureRun

  (written, noSummary, partial, csv, report) <- evalIO $
    withSystemTempDirectory "locli-test-plutus" $ \dir -> do
      let noGenerator = dir </> "analysis"
      createDirectory noGenerator
      written   <- writeScalingCSV dir ["test/data/analysis"]
      csv       <- maybe (pure "") (T.readFile . (dir </>)) written
      noSummary <- writeScalingCSV dir [noGenerator]
      partial   <- writeScalingCSV dir ["test/data/analysis", noGenerator]
      report    <- generateTypstReport (dir </> "report-fixture-run.typ") written [] summ cp bp
      pure (written, noSummary, partial, csv, report)

  written   === Just "plutus-workload-scaling.csv"
  noSummary === Nothing
  partial   === Nothing
  -- one column, from the fixture's budget summary
  assertContains "loops per tx,3777" csv
  assertContains "txns per block,4"  csv

  assertRendered report
  assertContains "= Addendum: Plutus Workload Calibration" report
  assertContains "csv(\"plutus-workload-scaling.csv\")" report
  assertContains "columns: 2" report

-- | Template main_comparison.ede: comparing a run with itself as analysed by locli 2.x,
--   with and without a Plutus calibration addendum.
prop_comparison_report_renders = withTests 1 $ property $ do
  (summ, cp, bp) <- fixtureRun
  cp2x <- fixtureClusterPerf2x
  let run   = (SomeSummary summ, cp,   SomeBlockProp bp)
      run2x = (SomeSummary summ, cp2x, SomeBlockProp bp)

  plain <- evalIO $ generateTypst "report.typ" Nothing run [run2x]
  assertRendered plain
  assertContains "LO stands for log object" plain
  -- the compared runs are listed in a comment of the report source
  assertContains ("//   " <> tag (sumMeta summ) <> " (" <> ident (sumMeta summ) <> ")") plain
  assertContains "—" plain

  withScaling <- evalIO $ generateTypst "report.typ" (Just "plutus-workload-scaling.csv") run [run2x]
  assertRendered withScaling
  assertContains "plutus-workload-scaling.csv" withScaling

-- | The absolute delta is formatted like the values it is taken from: no spurious
--   decimals on large counts, no "0.000" for small timings; below the noise threshold it is 0.
--   Any number of runs, also more than the table has rows. Δ% is relative to the base's
--   magnitude, and not defined across a change of sign; a row without a relative change
--   (shares) shows its Δ, but no Δ%.
prop_comparison_delta_precision = withTests 1 $ property $ do
  let field v p = ((v, Just p), NoCol)
      runs      = [ [field 409482.7   8, field 0.00147 5, field 13 5, field (-999.2) 5, field (-979) 5, field 95 5]
                  , [field 434903.238 8, field 0.00121 5, field 13 5, field 0.8      5, field (-950) 5, field 100 5] ]
      rendered  = map (map renderNumField) $ insertDeltaRows [True, True, True, True, True, False] runs
  rendered === [ ["409483", "0.00147", "13.0", "-999.2", "-979.0", "95.0"]
               , ["434903", "0.00121", "13.0", "0.8",    "-950.0", "100.0"]
               , ["25421",  "-0.00026", "0.0", "1000.0", "29.0",   "5.0"]
               , ["6",      "-18",      "0",   "—",      "3",      "—"] ]
  -- more runs than the table has rows: per run its values, Δ and Δ%
  length (insertDeltaRows [True, True] (replicate 6 [field 1 5, field 2 5])) === 1 + 5 * 3

tests :: IO Bool
tests =
  checkSequential $$discover
