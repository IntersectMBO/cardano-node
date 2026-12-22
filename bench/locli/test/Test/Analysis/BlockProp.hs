{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | Chain reconstruction from the nodes' views of their forged blocks.
module Test.Analysis.BlockProp where

import           Cardano.Prelude

import qualified Data.Aeson as AE
import           Data.List (nub, sortOn)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict as Map
import           Data.Text.Short (ShortText)
import qualified Data.Text.Short as ST

import           Cardano.Analysis.API
import           Cardano.Analysis.BlockProp
import           Cardano.Unlog.LogObject
import           Cardano.Util

import           Hedgehog

import           Test.Analysis.MachPerf (run, t0)


-- | A block forged by a host for a slot (1 s slots from 't0'), on top of a parent.
forge :: ShortText -> ShortText -> ShortText -> Word64 -> Word64 -> Int -> ForgerEvents UTCTime
forge host blk prev height slot delta = ForgerEvents
  { bfeHost = Host host, bfeBlock = Hash blk, bfeBlockPrev = Hash prev
  , bfeBlockNo = BlockNo height, bfeSlotNo = SlotNo slot, bfeSlotStart = SlotStart start
  , bfeEpochNo = EpochNo 0, bfeBlockSize = SJust 1000
  , bfeStarted = SJust (at 0.01), bfeBlkCtx = SNothing, bfeLgrState = SNothing, bfeLgrView = SNothing
  , bfeLeading = SJust (at 0.02)
  , bfePrepStart = SNothing, bfePrepTicked = SNothing, bfePrepCert = SNothing, bfePrepMemSnap = SNothing
  , bfePrepTxs = SNothing, bfePreparation = SNothing, bfePrepared = SNothing, bfeStartForge = SNothing
  , bfeTicked = SNothing, bfeMemSnap = SNothing, bfeTxsSelected = SNothing, bfeEbForged = SNothing
  , bfeForged = SJust (at 0.03), bfeForgedCum = SNothing
  , bfeAnnounced = SNothing, bfeAnnouncedCum = SNothing, bfeSending = SNothing, bfeAdopted = SJust (at 0.04)
  , bfeChainDelta = delta
  , bfePath = SNothing, bfePrepAhead = False, bfeCertOutcome = SNothing, bfeCertReason = SNothing, bfeTxCounts = SNothing
  , bfeTxsPartial = SNothing, bfeCertifies = False, bfeAnnouncesEb = False
  , bfeErrs = [] }
 where start = addUTCTime (fromIntegral slot) t0
       at    = (`addUTCTime` start)

-- | The chain is b0 .. b5 (b6 is the tip, which the rebuild leaves out as not yet settled).
--   Rivals: x1 for slot 1; x2, x2' for slot 2; y3 at height 3 for slot 3; z5 at height 3
--   for slot 5 (a node that missed b3 and y3): a height rival of b3 and a slot rival of b4.
--   b3 has chain delta 2 (synthetic: nodes don't trace the delta, which reads as 1).
forges :: [ForgerEvents UTCTime]
forges =
  [ forge "A" "b0" "g"  0 0 1
  , forge "A" "b1" "b0" 1 1 1, forge "B" "x1"  "b0" 1 1 1
  , forge "B" "b2" "b1" 2 2 1, forge "C" "x2"  "b1" 2 2 1, forge "D" "x2'" "b1" 2 2 1
  , forge "A" "b3" "b2" 3 4 2, forge "D" "y3"  "b2" 3 3 1, forge "C" "z5"  "b2" 3 5 1
  , forge "B" "b4" "b3" 4 5 1
  , forge "A" "b5" "b4" 5 6 1
  , forge "B" "b6" "b5" 6 7 1
  ]

machViews :: [(LogObjectSource, MachView)]
machViews =
  [ (LogObjectSourceOther (show host), MachView
      { mvHost = host
      , mvHashBlocks = Map.fromList [ (bfeBlock f, MFE f) | f <- forges, bfeHost f == host ]
      , mvForgeLoop = mempty
      , mvPreparing = SNothing
      , mvEbQuorum = mempty })
  | host <- ["A", "B", "C", "D"] ]

-- | Slot battles count the other blocks for a block's slot (also at other heights), height
--   battles those at its height for other slots. The CDFs cover the chain blocks in the
--   analysed slots (slot conditions apply), regardless of block conditions: b3 fails the unitary
--   chain delta, yet its height battles count.
prop_blockProp_slot_and_height_battles = withTests 1 $ property $ do
  let filters = [CSlot (SlotGEq 2), CBlock BUnitaryChainDelta]
      chain   = rebuildChain run filters [] machViews
  (cMainChain chain <&> \be -> (show (beBlock be) :: [Char], unCount (beSlotBattle be), unCount (beHeightBattle be)))
    === [("b0", 0, 0), ("b1", 1, 0), ("b2", 2, 0), ("b3", 0, 2), ("b4", 1, 0), ("b5", 0, 0)]
  bp <- evalEither . first renderBlockPropError $ blockProp run chain
  (cdfSize (cdfSlotBattle bp),   cdfAverageVal (cdfSlotBattle bp))   === (4, 0.75)
  (cdfSize (cdfHeightBattle bp), cdfAverageVal (cdfHeightBattle bp)) === (4, 0.5)
  -- propagation only covers blocks passing all conditions: b2, b4, b5
  cdfSize (cdfForgerForge bp) === 3

-- | The forger record from real forge-loop lines (test/data/forge-loop-fixture.jsonl): one host
--   per source, renamed so each gets its own view -- node 11.1.1 ("pre113"), 11.3 with prepared
--   forging off ("nopf"), 11.3 prepared and discarded preparation ("prepared"), the same two
--   from node 11.3.0 with prepared forging on by default ("r1130"), and a Leios log in
--   the settled form ("leios"; certifying and not, with endorser blocks, and a discarded
--   certifying preparation). Expected values follow the forger bucket spec (11.3_BP.md), computed
--   from the lines independently of locli; timings in ns.
prop_forger_record_from_real_lines = withTests 1 $ property $ do
  los <- evalIO readForgeLoopFixture
  let hosts  = nub (loHost <$> los)
      hostForges = concat
        [ machViewForges (blockEventMapsFromLogObjects (runFrom (systemStarts Map.! h))
                                                       (LogObjectSourceOther (show h), filter ((== h) . loHost) los))
          <&> (ST.toText (unHost h),)
        | h <- hosts ]
      actual :: [(Text, Word64, [(Text, Maybe Integer)], ForgeAttrs)]
      actual = sortOn (second bfeSlotNo) hostForges <&> \(h, f@ForgerEvents{..}) ->
        ( h, unSlotNo bfeSlotNo
        , [ ("Started", ns bfeStarted), ("BlkCtx", ns bfeBlkCtx), ("LgrState", ns bfeLgrState)
          , ("LgrView", ns bfeLgrView), ("Leading", ns bfeLeading), ("PrepStart", ns bfePrepStart)
          , ("PrepTicked", ns bfePrepTicked), ("PrepCert", ns bfePrepCert), ("PrepMemSnap", ns bfePrepMemSnap)
          , ("PrepTxs", ns bfePrepTxs), ("Preparation", ns bfePreparation), ("Prepared", ns bfePrepared)
          , ("StartForge", ns bfeStartForge), ("Ticked", ns bfeTicked), ("MemSnap", ns bfeMemSnap)
          , ("TxsSelected", ns bfeTxsSelected), ("EbForge", ns bfeEbForged), ("Forged", ns bfeForged)
          , ("ForgedCum", ns bfeForgedCum) ]
        , attrs f )
  actual === sortOn (\(h, s, _, _) -> (h, s)) expectedForges
 where
   ns :: SMaybe NominalDiffTime -> Maybe Integer
   ns = fmap (round . (* 1e9)) . lazySMaybe
   attrs ForgerEvents{..} =
     ForgeAttrs (lazySMaybe bfePath) bfePrepAhead (lazySMaybe bfeCertOutcome) (lazySMaybe bfeCertReason)
                (lazySMaybe bfeTxCounts <&> \PreparedTxCounts{..} -> (ptcRankingBlock, ptcEndorserBlock))
                (lazySMaybe bfeTxsPartial) bfeCertifies bfeAnnouncesEb
   runFrom start = run { genesis = (genesis run) { systemStart = start } }
   systemStarts = Map.fromList
     [ (Host "pre113",   posix 1790598334), (Host "nopf",  posix 1797590820)
     , (Host "prepared", posix 1797588278), (Host "leios", posix 1797499385)
     , (Host "r1130",    posix 1797879498) ]
   posix :: Integer -> UTCTime
   posix = posixSecondsToUTCTime . fromInteger

data ForgeAttrs
  = ForgeAttrs (Maybe ForgePath) Bool (Maybe CertOutcomeKind) (Maybe Text) (Maybe (Word32, Word32)) (Maybe Bool) Bool Bool
  deriving (Eq, Show)

readForgeLoopFixture :: IO [LogObject]
readForgeLoopFixture = do
  ls <- filter (not . BS.null) . BS.lines <$> BS.readFile "test/data/forge-loop-fixture.jsonl"
  pure $ ls <&> \l -> either (panic . toS) identity (AE.eitherDecodeStrict l)

expectedForges =
  [ ( "pre113", 59
    , [ ("Started", Just 1400728), ("BlkCtx", Just 100510), ("LgrState", Just 137691), ("LgrView", Just 32733), ("Leading", Just 501435), ("PrepStart", Nothing), ("PrepTicked", Nothing), ("PrepCert", Nothing), ("PrepMemSnap", Nothing), ("PrepTxs", Nothing), ("Preparation", Nothing), ("Prepared", Nothing), ("StartForge", Nothing), ("Ticked", Just 116367), ("MemSnap", Just 16334435), ("TxsSelected", Nothing), ("EbForge", Nothing), ("Forged", Just 412376), ("ForgedCum", Just 19036275) ]
    , ForgeAttrs Nothing False Nothing Nothing Nothing Nothing False False )
  , ( "nopf", 478
    , [ ("Started", Just 530892), ("BlkCtx", Nothing), ("LgrState", Just 52490), ("LgrView", Nothing), ("Leading", Just 358129), ("PrepStart", Nothing), ("PrepTicked", Nothing), ("PrepCert", Nothing), ("PrepMemSnap", Nothing), ("PrepTxs", Nothing), ("Preparation", Nothing), ("Prepared", Nothing), ("StartForge", Just 921381), ("Ticked", Just 66640), ("MemSnap", Just 12835069), ("TxsSelected", Just 4670), ("EbForge", Nothing), ("Forged", Just 634568), ("ForgedCum", Just 14514818) ]
    , ForgeAttrs (Just ForgeUnprepared) False Nothing Nothing (Just (50, 0)) (Just False) False False )
  , ( "prepared", 173
    , [ ("Started", Just (-998953231)), ("BlkCtx", Nothing), ("LgrState", Nothing), ("LgrView", Nothing), ("Leading", Just 433399), ("PrepStart", Just 72390), ("PrepTicked", Just 84519), ("PrepCert", Just 27720), ("PrepMemSnap", Just 11513672), ("PrepTxs", Just 4720), ("Preparation", Just 11630631), ("Prepared", Just (-986816811)), ("StartForge", Just 1137070), ("Ticked", Nothing), ("MemSnap", Nothing), ("TxsSelected", Nothing), ("EbForge", Nothing), ("Forged", Just 760448), ("ForgedCum", Just 1897518) ]
    , ForgeAttrs (Just ForgePrepared) True (Just NotCertifiable) (Just "NoCertifiableAnnouncement") (Just (50, 0)) (Just False) False False )
  , ( "prepared", 1798
    , [ ("Started", Just (-999604495)), ("BlkCtx", Nothing), ("LgrState", Just 68759), ("LgrView", Nothing), ("Leading", Just 318749), ("PrepStart", Just 60240), ("PrepTicked", Just 60619), ("PrepCert", Just 21200), ("PrepMemSnap", Just 18475794), ("PrepTxs", Just 6100), ("Preparation", Just 18563713), ("Prepared", Just (-980661793)), ("StartForge", Just 457743), ("Ticked", Just 248180), ("MemSnap", Just 16120140), ("TxsSelected", Just 5420), ("EbForge", Nothing), ("Forged", Just 759938), ("ForgedCum", Just 17660180) ]
    , ForgeAttrs (Just ForgeUnprepared) True (Just NotCertifiable) (Just "NoCertifiableAnnouncement") (Just (171, 0)) (Just False) False False )
  , ( "leios", 2283
    , [ ("Started", Just (-999208453)), ("BlkCtx", Nothing), ("LgrState", Nothing), ("LgrView", Nothing), ("Leading", Just 361645), ("PrepStart", Just 71488), ("PrepTicked", Just 61520), ("PrepCert", Just 33672), ("PrepMemSnap", Just 99833433), ("PrepTxs", Just 10590), ("Preparation", Just 99939215), ("Prepared", Just (-898836105)), ("StartForge", Just 346762), ("Ticked", Nothing), ("MemSnap", Nothing), ("TxsSelected", Nothing), ("EbForge", Just 5704216), ("Forged", Just 64679), ("ForgedCum", Just 6115657) ]
    , ForgeAttrs (Just ForgePrepared) True (Just NotCertifiable) (Just "TooYoung") (Just (38, 435)) (Just False) False True )
  , ( "leios", 3666
    , [ ("Started", Just (-999485361)), ("BlkCtx", Nothing), ("LgrState", Nothing), ("LgrView", Nothing), ("Leading", Just 351071), ("PrepStart", Just 66857), ("PrepTicked", Just 197298), ("PrepCert", Just 70643647), ("PrepMemSnap", Just 161834745), ("PrepTxs", Just 8940), ("Preparation", Just 232684630), ("Prepared", Just (-766382803)), ("StartForge", Just 813431), ("Ticked", Nothing), ("MemSnap", Nothing), ("TxsSelected", Nothing), ("EbForge", Just 3006046), ("Forged", Just 75382), ("ForgedCum", Just 3894859) ]
    , ForgeAttrs (Just ForgePrepared) True (Just Certifying) Nothing (Just (0, 435)) (Just False) True True )
  , ( "leios", 13635
    , [ ("Started", Just (-998837289)), ("BlkCtx", Nothing), ("LgrState", Just 99000), ("LgrView", Nothing), ("Leading", Just 403091), ("PrepStart", Just 87099), ("PrepTicked", Just 15226446), ("PrepCert", Just 41660199), ("PrepMemSnap", Just 82084593), ("PrepTxs", Just 10557), ("Preparation", Just 138981795), ("Prepared", Just (-859365304)), ("StartForge", Just 847296), ("Ticked", Just 14112107), ("MemSnap", Just 20526325), ("TxsSelected", Just 7762), ("EbForge", Nothing), ("Forged", Just 702250), ("ForgedCum", Just 36294740) ]
    , ForgeAttrs (Just ForgeUnprepared) True (Just Certifying) Nothing (Just (65, 0)) (Just False) False False )
  , ( "r1130", 21391
    , [ ("Started", Just (-999166687)), ("BlkCtx", Nothing), ("LgrState", Nothing), ("LgrView", Nothing), ("Leading", Just 426387), ("PrepStart", Just 108818), ("PrepTicked", Just 11412037), ("PrepCert", Just 45721), ("PrepMemSnap", Just 38060739), ("PrepTxs", Just 10388), ("Preparation", Just 49528885), ("Prepared", Just (-949102597)), ("StartForge", Just 1018694), ("Ticked", Nothing), ("MemSnap", Nothing), ("TxsSelected", Nothing), ("EbForge", Nothing), ("Forged", Just 1476301), ("ForgedCum", Just 2494995) ]
    , ForgeAttrs (Just ForgePrepared) True (Just NotCertifiable) (Just "NoCertifiableAnnouncement") (Just (236, 0)) (Just False) False False )
  , ( "r1130", 23132
    , [ ("Started", Just (-998440054)), ("BlkCtx", Nothing), ("LgrState", Just 84906), ("LgrView", Nothing), ("Leading", Just 411875), ("PrepStart", Just 96576), ("PrepTicked", Just 91433), ("PrepCert", Just 37143), ("PrepMemSnap", Just 33962494), ("PrepTxs", Just 11904), ("Preparation", Just 34102974), ("Prepared", Just (-963828629)), ("StartForge", Just 1552797), ("Ticked", Just 85128), ("MemSnap", Just 38494386), ("TxsSelected", Just 9803), ("EbForge", Nothing), ("Forged", Just 1256376), ("ForgedCum", Just 41483396) ]
    , ForgeAttrs (Just ForgeUnprepared) True (Just NotCertifiable) (Just "NoCertifiableAnnouncement") (Just (236, 0)) (Just False) False False )
  ]

-- | The Leios conditions on the hand-built chain b0 .. b5. b1, b2, b3 and b5 announce endorser
--   blocks; b2 certifies b1's. Votes: C traced b1's missing the quorum and D reaching it (some node
--   reached it: reached), C traced b2's missing it, nobody traced b3's or b5's. b5 has no
--   successor on the chain (the tip b6 is left out). Outcomes: b2 Certifying, b3 not certifiable
--   as too young, b4 for nothing to certify.
prop_blockProp_leios_conditions = withTests 1 $ property $ do
  let leios f = case unHash (bfeBlock f) of
        "b1" -> f { bfeAnnouncesEb = True }
        "b2" -> f { bfeAnnouncesEb = True, bfeCertifies = True, bfeCertOutcome = SJust Certifying }
        "b3" -> f { bfeAnnouncesEb = True, bfeCertOutcome = SJust NotCertifiable, bfeCertReason = SJust "TooYoung" }
        "b4" -> f { bfeCertOutcome = SJust NotCertifiable, bfeCertReason = SJust "NoCertifiableAnnouncement" }
        "b5" -> f { bfeAnnouncesEb = True }
        _    -> f
      votes = Map.fromList [ (Host "C", Map.fromList [(Hash "b1", False), (Hash "b2", False)])
                           , (Host "D", Map.fromList [(Hash "b1", True)]) ]
      -- D observes b2 (certifying) and b3 (not): fetch 40 / 60 ms, adoption 50 / 100 ms after it.
      observed = Map.fromList [ (Hash "b2", observe "b2" 2 2 0.04 0.05), (Hash "b3", observe "b3" 3 4 0.06 0.10) ]
      views = machViews <&> second \mv ->
        mv { mvHashBlocks = (mvHashBlocks mv <&> \case { MFE f -> MFE (leios f); x -> x })
                            <> (if mvHost mv == Host "D" then MOE <$> observed else mempty)
           , mvEbQuorum   = Map.findWithDefault mempty (mvHost mv) votes }
      conds = CBlock <$>
        [ BCertifies True, BAnnouncesEb True, BCertOutcome NotCertifiable Nothing
        , BCertOutcome NotCertifiable (Just "TooYoung"), BEbQuorum QuorumReached, BSuccessorCertifiesEb False ]
      rows chain = cMainChain chain <&> \be ->
        ( show (beBlock be) :: [Char], lazySMaybe (bfEbQuorum (beForge be))
        , lazySMaybe (bfSuccessorCertifies (beForge be)), snd <$> beAcceptance be )
  rows (rebuildChain run conds [] views) ===
    [ ("b0", Nothing,             Nothing,    [False, False, False, False, False, False])
    , ("b1", Just QuorumReached,  Just True,  [False, True,  False, False, True,  False])
    , ("b2", Just QuorumMissed,   Just False, [True,  True,  False, False, False, True ])
    , ("b3", Just QuorumUntraced, Just False, [False, True,  True,  True,  False, True ])
    , ("b4", Nothing,             Nothing,    [False, False, True,  False, False, False])
    , ("b5", Just QuorumUntraced, Nothing,    [False, True,  False, False, False, False]) ]
  -- Shares over the six blocks; the quorum shares over the four announcing ones.
  bp <- evalEither . first renderBlockPropError $ blockProp run (rebuildChain run [] [] views)
  (cdfSize (cdfBlockAnnouncesEb bp), cdfAverageVal (cdfBlockAnnouncesEb bp)) === (6, 4 / 6)
  [ (cdfSize c, cdfAverageVal c) | c <- [cdfBlockEbQuorum bp, cdfBlockEbQuorumMissed bp, cdfBlockEbQuorumUntraced bp] ]
    === [(4, 0.25), (4, 0.25), (4, 0.5)]
  -- Peer fetch and adoption split by whether the block certifies.
  [ (cdfSize x, ms (cdfAverageVal x))
    | x <- [cdfPeerFetchCertifying bp, cdfPeerFetchOther bp, cdfPeerAdoptionCertifying bp, cdfPeerAdoptionOther bp] ]
    === [(1, 40), (1, 60), (1, 50), (1, 100)]
 where
   ms :: Double -> Integer
   ms = round . (* 1000)
   observe :: ShortText -> Word64 -> Word64 -> NominalDiffTime -> NominalDiffTime -> ObserverEvents UTCTime
   observe blk height slot fetch adopt =
     let start = addUTCTime (fromIntegral slot) t0
         at    = SJust . (`addUTCTime` start)
     in ObserverEvents
        { boeHost = Host "D", boeBlock = Hash blk, boeBlockNo = BlockNo height, boeSlotNo = SlotNo slot
        , boeSlotStart = SlotStart start
        , boeNoticed = at 0.01, boeRequested = at 0.02, boeFetched = at (0.02 + fetch)
        , boeAnnounced = SNothing, boeSending = SNothing, boeAdopted = at (0.02 + fetch + adopt)
        , boeChainDelta = 1, boeErrorsCrit = [], boeErrorsSoft = [] }

-- | A node's tallies from real lines (a w50 Leios log): one reached, one missed.
prop_eb_quorum_from_real_lines = withTests 1 $ property $ do
  ls <- evalIO $ filter (BS.isInfixOf "Leios.VoteState") . BS.lines
                   <$> BS.readFile "test/data/logobject-roundtrip-fixture.jsonl"
  los <- forM ls $ evalEither . AE.eitherDecodeStrict @LogObject
  length los === 2
  mvEbQuorum (blockEventMapsFromLogObjects run (LogObjectSourceOther "fixture", los)) ===
    Map.fromList [ (Hash "8e66206488de66ac58fd023478db5be683be7619f61218c7ebd2a6d5f08a270b", True)
                 , (Hash "6d6312aad08be950ceb06526baf3159ef8d7872a73957cba7ac5d27decefd529", False) ]

-- | The JSON forms of the Leios conditions, as the workbench's named chain filters spell them
--   (nix/workbench/analyse/chain-filters/), decode to their conditions.
prop_chain_filter_leios_json_decodes = withTests 1 $ property $
  (forms <&> \(json, _) -> AE.eitherDecodeStrict @[ChainFilter] json) === (forms <&> Right . (:[]) . CBlock . snd)
 where
   forms :: [(BS.ByteString, BlockCond)]
   forms =
     [ (wrap "\"BCertifies\", \"contents\": true",                              BCertifies True)
     , (wrap "\"BCertifies\", \"contents\": false",                             BCertifies False)
     , (wrap "\"BAnnouncesEb\", \"contents\": true",                            BAnnouncesEb True)
     , (wrap "\"BEbQuorum\", \"contents\": \"QuorumReached\"",                  BEbQuorum QuorumReached)
     , (wrap "\"BEbQuorum\", \"contents\": \"QuorumMissed\"",                   BEbQuorum QuorumMissed)
     , (wrap "\"BEbQuorum\", \"contents\": \"QuorumUntraced\"",                 BEbQuorum QuorumUntraced)
     , (wrap "\"BCertOutcome\", \"contents\": [\"NotCertifiable\", null]",       BCertOutcome NotCertifiable Nothing)
     , (wrap "\"BCertOutcome\", \"contents\": [\"NotCertifiable\", \"TooYoung\"]", BCertOutcome NotCertifiable (Just "TooYoung"))
     , (wrap "\"BSuccessorCertifiesEb\", \"contents\": true",                   BSuccessorCertifiesEb True)
     , (wrap "\"BSuccessorCertifiesEb\", \"contents\": false",                  BSuccessorCertifiesEb False) ]
   wrap c = "[ { \"tag\": \"CBlock\", \"contents\": { \"tag\": " <> c <> " } } ]"

tests :: IO Bool
tests =
  checkSequential $$discover
