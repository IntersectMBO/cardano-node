{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE StrictData #-}

{-# OPTIONS_GHC -Wno-incomplete-patterns -Wno-name-shadowing #-}

{- HLINT ignore "Use mapM" -}
{- HLINT ignore "Redundant <&>" -}
{- HLINT ignore "Use maybe" -}

module Cardano.Analysis.BlockProp
  ( summariseMultiBlockProp
  , MachView(..)
  , MachBlockEvents(..)
  , ObserverEvents(..)
  , buildMachViews
  , blockEventMapsFromLogObjects
  , machViewForges
  , rebuildChain
  , blockProp
  , BlockPropError(..)
  , renderBlockPropError
  )
where

import           Cardano.Analysis.API
import           Cardano.Prelude hiding (head, show)
import           Cardano.Unlog.LogObject
import           Cardano.Util

import           Prelude (id, read, show)

import           Data.List (partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Short as ShortText
import           Data.Tuple.Extra (both, fst3, snd3, thd3)


summariseMultiBlockProp :: [Centile] -> [BlockPropOne] -> Either CDFError MultiBlockProp
summariseMultiBlockProp _ [] = error "Asked to summarise empty list of BlockPropOne"
-- The CDFs added in 3.1 skip runs without them (analyses by an earlier locli decode them empty).
summariseMultiBlockProp centiles bs@(headline:_) = do
  cdfForgerStart            <- cdf2OfCDFs comb $ bs <&> cdfForgerStart
  cdfForgerBlkCtx           <- cdf2OfCDFs comb $ bs <&> cdfForgerBlkCtx
  cdfForgerLgrState         <- cdf2OfCDFs comb $ bs <&> cdfForgerLgrState
  cdfForgerLgrView          <- cdf2OfCDFs comb $ bs <&> cdfForgerLgrView
  cdfForgerLead             <- cdf2OfCDFs comb $ bs <&> cdfForgerLead
  cdfForgerPrepStart        <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepStart
  cdfForgerPrepTicked       <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepTicked
  cdfForgerPrepCert         <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepCert
  cdfForgerPrepMemSnap      <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepMemSnap
  cdfForgerPrepTxs          <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepTxs
  cdfForgerPreparation      <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPreparation
  cdfForgerPrepared         <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerPrepared
  cdfForgerStartForge       <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerStartForge
  cdfForgerTicked           <- cdf2OfCDFs comb $ bs <&> cdfForgerTicked
  cdfForgerMemSnap          <- cdf2OfCDFs comb $ bs <&> cdfForgerMemSnap
  cdfForgerTxsSelected      <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerTxsSelected
  cdfForgerEbForge          <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerEbForge
  cdfForgerForge            <- cdf2OfCDFs comb $ bs <&> cdfForgerForge
  cdfForgerForgedCum        <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfForgerForgedCum
  cdfForgerAnnounce         <- cdf2OfCDFs comb $ bs <&> cdfForgerAnnounce
  cdfForgerSend             <- cdf2OfCDFs comb $ bs <&> cdfForgerSend
  cdfForgerAdoption         <- cdf2OfCDFs comb $ bs <&> cdfForgerAdoption
  cdfForgerAnnounceCum      <- cdf2OfCDFs comb $ bs <&> cdfForgerAnnounceCum
  cdfPeerNoticeFirst        <- cdf2OfCDFs comb $ bs <&> cdfPeerNoticeFirst
  cdfPeerFetchFirst         <- cdf2OfCDFs comb $ bs <&> cdfPeerFetchFirst
  cdfPeerRequest            <- cdf2OfCDFs comb $ bs <&> cdfPeerRequest
  cdfPeerFetch              <- cdf2OfCDFs comb $ bs <&> cdfPeerFetch
  cdfPeerAdoption           <- cdf2OfCDFs comb $ bs <&> cdfPeerAdoption
  cdfPeerAnnounce           <- cdf2OfCDFs comb $ bs <&> cdfPeerAnnounce
  cdfPeerSend               <- cdf2OfCDFs comb $ bs <&> cdfPeerSend
  cdfSlotBattle             <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfSlotBattle
  cdfHeightBattle           <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfHeightBattle
  cdfBlockSize              <- cdf2OfCDFs comb $ bs <&> cdfBlockSize
  cdfBlockPrepared          <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockPrepared
  cdfBlockUnprepared        <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockUnprepared
  cdfBlockStale             <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockStale
  cdfBlockTxsPartial        <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockTxsPartial
  cdfBlockCertifying        <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockCertifying
  cdfBlockAnnouncesEb       <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockAnnouncesEb
  cdfBlockEbQuorum          <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockEbQuorum
  cdfBlockEbQuorumMissed    <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockEbQuorumMissed
  cdfBlockEbQuorumUntraced  <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfBlockEbQuorumUntraced
  cdfPeerFetchCertifying    <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfPeerFetchCertifying
  cdfPeerFetchOther         <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfPeerFetchOther
  cdfPeerAdoptionCertifying <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfPeerAdoptionCertifying
  cdfPeerAdoptionOther      <- cdf2OfCDFs comb $ nonEmptyCDFs $ bs <&> cdfPeerAdoptionOther
  cdfBlocksPerHost          <- cdf2OfCDFs comb $ bs <&> cdfBlocksPerHost
  cdfBlocksFilteredRatio    <- cdf2OfCDFs comb $ bs <&> cdfBlocksFilteredRatio
  cdfBlocksChainedRatio     <- cdf2OfCDFs comb $ bs <&> cdfBlocksChainedRatio
  bpPropagation             <- sequence $ transpose (bs <&> Map.toList . bpPropagation) <&>
    \case
      [] -> Left CDFEmptyDataset
      xs@((d,_):ds) -> do
        unless (all ((d ==) . fst) ds) $
          Left $ CDFIncoherentSamplingCentiles [Centile . read . T.unpack . T.drop 3 . fst <$> xs]
        (d,) <$> cdf2OfCDFs comb (snd <$> xs)
  pure $ BlockProp
    { bpVersion             = bpVersion headline
    , bpDomainSlots         = slotDomains
    , bpDomainBlocks        = blockDomains
    , bpDomainCDFSlots      = slotDomains  &
                                traverseDataDomain (cdf stdCentiles . fmap unI)
    , bpDomainCDFBlocks     = blockDomains &
                                traverseDataDomain (cdf stdCentiles . fmap unI)
    , bpPropagation         = Map.fromList bpPropagation
    , ..
    }
 where
   comb :: forall a. Divisible a => Combine I a
   comb = stdCombine1 centiles

   slotDomains :: [DataDomain I SlotNo]
   slotDomains = bs <&> bpDomainSlots
   blockDomains :: [DataDomain I BlockNo]
   blockDomains = bs <&> bpDomainBlocks

bfePrevBlock :: ForgerEvents a -> Maybe Hash
bfePrevBlock x = case bfeBlockNo x of
  0 -> Nothing
  _ -> Just $ bfeBlockPrev x

-- | Block's events, as seen by an observer.
data ObserverEvents a
  =  ObserverEvents
  { boeHost       :: !Host
  , boeBlock      :: !Hash
  , boeBlockNo    :: !BlockNo
  , boeSlotNo     :: !SlotNo
  , boeSlotStart  :: !SlotStart
  , boeNoticed    :: !(SMaybe a)
  , boeRequested  :: !(SMaybe a)
  , boeFetched    :: !(SMaybe a)
  , boeAnnounced  :: !(SMaybe a)
  , boeSending    :: !(SMaybe a)
  , boeAdopted    :: !(SMaybe a)
  , boeChainDelta :: !Int
  , boeErrorsCrit :: [BPError]
  , boeErrorsSoft :: [BPError]
  }
  deriving (Generic, NFData, FromJSON, ToJSON, Show)

mbePhaseIndex :: Map Phase (MachBlockEvents a -> SMaybe a)
mbePhaseIndex = Map.fromList
  [ (Notice,     mbeNoticed)
  , (Request,    mbeRequested)
  , (Fetch,      mbeAcquired)
  , (Forge,      mbeAcquired)
  , (Acquire,    mbeAcquired)
  , (Announce,   mbeAnnounced)
  , (Send,       mbeSending)
  , (Adopt,      mbeAdopted)
  ]

mbeGetProjection :: Phase -> (MachBlockEvents a -> SMaybe a)
mbeGetProjection k =
  Map.lookup k mbePhaseIndex
  & fromMaybe (error $ "Unknown phase: " <> show k)

-- | Sum of observer and forger events alike.
data MachBlockEvents a
  = MFE (ForgerEvents a)
  | MOE (ObserverEvents a)
  | MBE  BPError
  deriving (Generic, NFData, FromJSON, ToJSON)

mbeForgP, mbeObsvP :: MachBlockEvents a -> Bool
mbeForgP = \case
  MFE{} -> True
  _ -> False
mbeObsvP = \case
  MOE{} -> True
  _ -> False

mapMbe :: (ForgerEvents a -> b) -> (ObserverEvents a -> b) -> (BPError -> b)
       -> MachBlockEvents a -> b
mapMbe f o e = \case
  MFE x -> f x
  MOE x -> o x
  MBE x -> e x

mapMbeMayNE :: (ForgerEvents a -> SMaybe b) -> (ObserverEvents a -> SMaybe b)
       -> MachBlockEvents a -> SMaybe b
mapMbeMayNE f o = \case
  MFE x -> f x
  MOE x -> o x
  MBE{} -> SNothing

mbeForge :: MachBlockEvents a -> Maybe (ForgerEvents a)
mbeForge = mapMbe Just (const Nothing) (const Nothing)

partitionMbes :: [MachBlockEvents a] -> ([ForgerEvents a], [ObserverEvents a], [BPError])
partitionMbes = go [] [] []
  where
    go :: [ForgerEvents a] -> [ObserverEvents a] -> [BPError] -> [MachBlockEvents a] -> ([ForgerEvents a], [ObserverEvents a], [BPError])
    go as bs cs [] = (reverse as, reverse bs, reverse cs)
    go as bs cs (MFE a:xs) = go (a:as) bs cs xs
    go as bs cs (MOE b:xs) = go as (b:bs) cs xs
    go as bs cs (MBE c:xs) = go as bs (c:cs) xs

errorMbes :: [MachBlockEvents a] -> [BPError]
errorMbes = go []
  where
    go :: [BPError] -> [MachBlockEvents a] -> [BPError]
    go cs [] = reverse cs
    go cs (MBE c:xs) = go (c:cs) xs
    go cs (_:xs)     = go    cs  xs

trimapMbe ::
     (ForgerEvents a -> ForgerEvents a)
  -> (ObserverEvents a -> ObserverEvents a)
  -> (BPError -> BPError)
  -> MachBlockEvents a -> MachBlockEvents a
trimapMbe f o e = mapMbe (MFE . f) (MOE . o) (MBE . e)

bimapMbe ::
     (ForgerEvents a -> ForgerEvents a)
  -> (ObserverEvents a -> ObserverEvents a)
  -> MachBlockEvents a -> MachBlockEvents a
bimapMbe f o = trimapMbe f o id

bimapMbe' ::
     (ForgerEvents   a -> Either BPError (ForgerEvents   a))
  -> (ObserverEvents a -> Either BPError (ObserverEvents a))
  -> MachBlockEvents a -> MachBlockEvents a
bimapMbe' f o = \case
  MFE x -> either MBE MFE (f x)
  MOE x -> either MBE MOE (o x)
  x@MBE{} -> x

ordBlockEv :: MachBlockEvents a -> MachBlockEvents a -> Ordering
ordBlockEv l r
  | (on (>) $ mapMbe bfeBlockNo boeBlockNo (const 0)) l r = GT
  | (on (>) $ mapMbe bfeBlockNo boeBlockNo (const 0)) r l = LT
  | mbeForgP l = GT
  | mbeForgP r = LT
  | mbeObsvP l = GT
  | mbeObsvP r = LT
  | otherwise  = EQ

mbeNoticed, mbeRequested, mbeAcquired, mbeAnnounced, mbeSending, mbeAdopted :: MachBlockEvents a -> SMaybe a
mbeNoticed   = mapMbe (const SNothing) boeNoticed   (const SNothing)
mbeRequested = mapMbe (const SNothing) boeRequested (const SNothing)
mbeAcquired  = mapMbe bfeForged        boeFetched   (const SNothing)
mbeAnnounced = mapMbe bfeAnnounced     boeAnnounced (const SNothing)
mbeSending   = mapMbe bfeSending       boeSending   (const SNothing)
mbeAdopted   = mapMbe bfeAdopted       boeAdopted   (const SNothing)

mbeBlockSize :: MachBlockEvents a -> SMaybe Int
mbeBlockSize = mapMbe bfeBlockSize (const SNothing) (const SNothing)

mbeHost :: MachBlockEvents a -> Host
mbeHost = mapMbe bfeHost boeHost eHost

mbeBlock :: MachBlockEvents a -> Hash
mbeBlock = mapMbe bfeBlock boeBlock eBlock

mbeBlockNo :: MachBlockEvents a -> BlockNo
mbeBlockNo = mapMbe bfeBlockNo boeBlockNo (const (-1))

-- | Machine's private view of all the blocks.
type MachHashBlockEvents a
  =  Map.Map Hash (MachBlockEvents a)

-- | The forge-loop events about one slot, collected until its block is forged. Events before
-- StartForgePrepared / StartForgeUnprepared were done ahead of the slot, the ones after it in
-- the slot; without StartForge* (nodes before 11.3) every step is in the slot. Of each kind of
-- event, the first one counts.
data ForgeLoopInstants
  = ForgeLoopInstants
  { fliStarted     :: !(SMaybe UTCTime)
  , fliBlkCtx      :: !(SMaybe UTCTime)
  , fliLgrView     :: !(SMaybe UTCTime)
  , fliLeading     :: !(SMaybe UTCTime)
  , fliPrepStart   :: !(SMaybe UTCTime)
  , fliCert        :: !(SMaybe (UTCTime, CertOutcomeKind, SMaybe Text)) -- ^ With the reason, if not certifiable
  , fliStartForge  :: !(SMaybe (UTCTime, ForgePath))
  , fliAhead       :: !(SMaybe ForgeSteps) -- ^ The steps before StartForge*
  , fliSteps       :: !ForgeSteps          -- ^ The steps after StartForge*, or all without it
  , fliEbForged    :: !(SMaybe (UTCTime, Hash)) -- ^ With the block announcing it
  }
  deriving (FromJSON, Generic, NFData, ToJSON)

-- | The steps a node can take ahead of the slot and again in it.
data ForgeSteps
  = ForgeSteps
  { fsLgrState     :: !(SMaybe UTCTime)
  , fsTicked       :: !(SMaybe UTCTime)
  , fsMemSnap      :: !(SMaybe UTCTime)
  , fsTxs          :: !(SMaybe (UTCTime, PreparedTxCounts, Bool)) -- ^ With the counts, and whether partial
  }
  deriving (FromJSON, Generic, NFData, ToJSON)

noForgeLoopInstants :: ForgeLoopInstants
noForgeLoopInstants =
  ForgeLoopInstants SNothing SNothing SNothing SNothing SNothing SNothing SNothing SNothing noForgeSteps SNothing

noForgeSteps :: ForgeSteps
noForgeSteps = ForgeSteps SNothing SNothing SNothing SNothing

-- An accumulator for: tip-block-events & the set of all blocks events
data MachView
  = MachView
  { mvHost         :: !Host
  , mvHashBlocks   :: !(MachHashBlockEvents UTCTime)
  , mvForgeLoop    :: !(Map.Map Word64 ForgeLoopInstants)
    -- ^ Keyed by the number of the slot the events are about, which a node preparing its block checks and
    --   prepares ahead of the slot.
  , mvPreparing    :: !(SMaybe Word64)
    -- ^ The slot of the preparation under way (StartPreparing until its PreparedTxs): the
    --   certification outcome belongs to it, whatever slot the outcome itself names.
  , mvEbQuorum     :: !(Map.Map Hash Bool)
    -- ^ By the block announcing the endorser block: whether this node's tally reached the quorum.
  }
  deriving (FromJSON, Generic, NFData, ToJSON)

-- | The host's forged blocks, with their timings.
machViewForges :: MachView -> [ForgerEvents NominalDiffTime]
machViewForges = mapMaybe (mbeForge . deltifyEvents . snd) . Map.toList . mvHashBlocks

mvForges :: MachView -> [ForgerEvents UTCTime]
mvForges = mapMaybe (mbeForge . snd) . Map.toList . mvHashBlocks

machViewMaxBlock :: MachView -> MachBlockEvents UTCTime
machViewMaxBlock MachView{..} =
  Map.elems mvHashBlocks
  & \case
       [] -> MBE $ BPError { eHost=mvHost, eBlock=Hash "Genesis", eLO=Nothing, eDesc=BPENoBlocks }
       xs -> maximumBy ordBlockEv xs

beForgedAt :: BlockEvents -> UTCTime
beForgedAt BlockEvents{beForge=BlockForge{..}} =
  bfForgedCum `afterSlot` bfSlotStart

buildMachViews :: Run -> [(LogObjectSource, [LogObject])] -> IO [(LogObjectSource, MachView)]
buildMachViews run = mapConcurrentlyPure (fst &&& blockEventMapsFromLogObjects run)

blockEventsAcceptance :: Genesis -> [ChainFilter] -> BlockEvents -> [(ChainFilter, Bool)]
blockEventsAcceptance genesis flts be = flts <&> (id &&& testBlockEvents genesis be)

rebuildChain :: Run -> [ChainFilter] -> [FilterName] -> [(LogObjectSource, MachView)] -> Chain
rebuildChain Run{genesis} flts _fltNames (fmap snd -> machViews) =
  Chain
  { cDomSlots   = DataDomain
                  (Interval (blk0  & beSlotNo)  (blkL  & beSlotNo) <&> I)
                  (mFltDoms <&> fmap I . fst3)
                  (beSlotNo blkL - beSlotNo blk0 & I . fromIntegral . unSlotNo)
                  (mFltDoms <&> thd3 & maybe (I 0) I)
  , cDomBlocks  = DataDomain
                  (Interval (blk0  & beBlockNo) (blkL  & beBlockNo) <&> I)
                  (mFltDoms <&> fmap I . snd3)
                  (length cMainChain & I)
                  (length accepta & I)
  , cHostBlockStats = Map.fromList $ machViews <&> (mvHost &&& mvBlockStats)
  , ..
  }
 where
   -- Acceptance last: some conditions concern the block's successor on the chain.
   cMainChain = fmap (\be -> be { beAcceptance = blockEventsAcceptance genesis flts be })
                . computeSuccessorCertifies
                . computeChainBlockGaps $
                doRebuildChain (fmap deltifyEvents <$> eventMaps) tipHash
   (accepta, cRejecta) = partition (all snd . beAcceptance) cMainChain

   acceptaBlocks, rejectaBlocks :: Set Hash
   (acceptaBlocks, rejectaBlocks) =
     both (Set.fromList . fmap beBlock) (accepta, cRejecta)
   mvBlockStats :: MachView -> HostBlockStats
   mvBlockStats (fmap bfeBlock . mvForges -> fs) = HostBlockStats {..}
    where hbsUnchained = (countListAll                         fs & unsafeCoerceCount)
                       - hbsFiltered - hbsRejected
          hbsFiltered  = countList (`Set.member` acceptaBlocks) fs & unsafeCoerceCount
          hbsRejected  = countList (`Set.member` rejectaBlocks) fs & unsafeCoerceCount

   (blk0,  blkL)  = (head &&& last) cMainChain
   mFltDoms :: Maybe (Interval SlotNo, Interval BlockNo, Int)
   mFltDoms =
     liftA2 (,) (find (all snd . beAcceptance)          cMainChain)
                (find (all snd . beAcceptance) (reverse cMainChain))
     <&> \firstLastBlk ->
     (,,) (uncurry Interval $ both beSlotNo  firstLastBlk)
          (uncurry Interval $ both beBlockNo firstLastBlk)
          (fromIntegral . unSlotNo . uncurry (on (flip (-)) beSlotNo) $ firstLastBlk)

   eventMaps      = machViews <&> mvHashBlocks

   finalBlockEv   = maximumBy ordBlockEv $ machViewMaxBlock <$> machViews
   finalBlockNo   = mbeBlockNo finalBlockEv

   tipHash        = rewindChain eventMaps finalBlockNo 1 (mbeBlock finalBlockEv)
   _tipBlock      = getBlockForge eventMaps finalBlockNo tipHash

   computeChainBlockGaps :: [BlockEvents] -> [BlockEvents]
   computeChainBlockGaps [] = error "computeChainBlockGaps on an empty chain"
   computeChainBlockGaps lst@(hd:_) =
     snd $ mapAccumL step (unSlotStart . bfSlotStart $ beForge hd) lst
    where
      step :: UTCTime -> BlockEvents -> (UTCTime, BlockEvents)
      step prevForge x@(beForgedAt -> at) =
        (at, x { beForge = (beForge x) { bfBlockGap = at `diffUTCTime` prevForge } })

   -- Whether the next block certifies the endorser block a block announced.
   computeSuccessorCertifies :: [BlockEvents] -> [BlockEvents]
   computeSuccessorCertifies bes =
     zipWith (\be next -> be { beForge = (beForge be)
                                { bfSuccessorCertifies =
                                    if bfAnnouncesEb (beForge be)
                                    then bfCertifies . beForge <$> next else SNothing } })
             bes ((SJust <$> drop 1 bes) <> [SNothing])

   -- The vote on each endorser block, by the block announcing it, over all nodes' tallies.
   quorumMap :: Map Hash EbQuorum
   quorumMap = Map.unionsWith max (mvEbQuorum <$> machViews)
               <&> bool QuorumMissed QuorumReached

   rewindChain :: [MachHashBlockEvents a] -> BlockNo -> Int -> Hash -> Hash
   rewindChain eventMaps nr0 count tip = go tip nr0 count
    where go tip nr = \case
            0 -> tip
            n -> go (bfeBlockPrev $ getBlockForge eventMaps nr tip)
                    (nr - 1) (n - 1)

   getBlockForge :: [MachHashBlockEvents a] -> BlockNo -> Hash -> ForgerEvents a
   getBlockForge xs (BlockNo nr) h =
     mapMaybe (Map.lookup h) xs
     & find mbeForgP
     & fromMaybe
        (error $ mconcat
         [ "Invariant failed: couldn't find a forge for hash ", show h
         , " BlockNo ", show nr
         , "\nErrors:\n", show (intercalate "\n" $ fmap show $ errorMbes $ mapMaybe (Map.lookup h) xs)
         ])
     & mapMbe id (error "Silly invariant failed.") (error "Silly invariant failed.")

   adoptionMap  :: [Map Hash UTCTime]
   adoptionMap  =  Map.mapMaybe (lazySMaybe . mbeAdopted) <$> eventMaps

   heightMap    :: Map BlockNo (Set Hash)
   _hostMap     :: Map Host (Set Hash)
   (heightMap, _hostMap)
     = foldr (\MachView{..} (accHeight, accHost) ->
                 (,)
                 (Map.foldr
                   (\mbe -> Map.alter
                            (maybe (Just $ Set.singleton (mbeBlock mbe))
                                   (Just . Set.insert (mbeBlock mbe)))
                            (mbeBlockNo mbe))
                   accHeight mvHashBlocks)
                 (Map.insert
                   mvHost
                   (Map.elems mvHashBlocks
                    & Set.fromList . fmap bfeBlock . mapMaybe mbeForge)
                   accHost))
       (mempty, mempty) machViews

   -- Blocks by the slot they were forged for: one entry per forge, i.e. per block.
   slotMap      :: Map SlotNo (Set Hash)
   slotMap
     = Map.fromListWith (<>)
       [ (bfeSlotNo, Set.singleton bfeBlock)
       | MachView{mvHashBlocks} <- machViews
       , ForgerEvents{bfeSlotNo, bfeBlock} <- mapMaybe mbeForge (Map.elems mvHashBlocks) ]

   doRebuildChain :: [MachHashBlockEvents NominalDiffTime] -> Hash -> [BlockEvents]
   doRebuildChain machBlockMaps chainTipHash = go (Just chainTipHash) []
    where go Nothing  acc = acc
          go (Just hash) acc =
            case partitionMbes $ mapMaybe (Map.lookup hash) machBlockMaps of
              ([], _, ers) -> error $ mconcat
                [ "No forger for hash ", show hash
                , "\nErrors:\n"
                ] ++ intercalate "\n" (show <$> ers)
              (forgerEv:_, oEvs, ers) ->
                go (bfePrevBlock forgerEv) (liftBlockEvents forgerEv oEvs ers : acc)

   liftBlockEvents :: ForgerEvents NominalDiffTime -> [ObserverEvents NominalDiffTime] -> [BPError] -> BlockEvents
   liftBlockEvents ForgerEvents{bfeHost=host, ..} os errs = blockEvents
    where
      blockEvents =
        BlockEvents
        { beBlock        = bfeBlock
        , beBlockPrev    = bfeBlockPrev
        , beBlockNo      = bfeBlockNo
        , beSlotNo       = bfeSlotNo
        , beEpochNo      = bfeEpochNo
        , beEpochSafeInt = slotEpochSafeInt genesis (snd $ genesis `unsafeParseSlot` bfeSlotNo)
        , beForge =
          BlockForge
          { bfForger     = host
          , bfSlotStart  = bfeSlotStart
          , bfBlockGap   = 0 -- To be filled in after chain is rebuilt.
          , bfBlockSize  = bfeBlockSize & handleMiss "Size"
          , bfStarted    = bfeStarted   & handleMiss "dt Started"
          , bfBlkCtx     = bfeBlkCtx
          , bfLgrState   = bfeLgrState
          , bfLgrView    = bfeLgrView
          , bfLeading    = bfeLeading   & handleMiss "dt Leading"
          , bfPrepStart   = bfePrepStart
          , bfPrepTicked  = bfePrepTicked
          , bfPrepCert    = bfePrepCert
          , bfPrepMemSnap = bfePrepMemSnap
          , bfPrepTxs     = bfePrepTxs
          , bfPreparation = bfePreparation
          , bfPrepared    = bfePrepared
          , bfStartForge  = bfeStartForge
          , bfTicked     = bfeTicked
          , bfMemSnap    = bfeMemSnap
          , bfTxsSelected = bfeTxsSelected
          , bfEbForge    = bfeEbForged
          , bfForged     = bfeForged    & handleMiss "dt Forged"
          , bfForgedCum  = bfeForgedCum & handleMiss "dt ForgedCum"
          -- Missing for a forger without downstream peers (a solo node), or that adopted
          -- the block only later, after a chain switch: not available, not an error.
          , bfAnnounced    = bfeAnnounced
          , bfAnnouncedCum = bfeAnnouncedCum
          , bfSending      = bfeSending
          , bfAdopted      = bfeAdopted
          , bfChainDelta = bfeChainDelta
          , bfPath        = bfePath
          , bfPrepAhead   = bfePrepAhead
          , bfCertOutcome = bfeCertOutcome
          , bfCertReason  = bfeCertReason
          , bfTxCounts    = bfeTxCounts
          , bfTxsPartial  = bfeTxsPartial
          , bfCertifies   = bfeCertifies
          , bfAnnouncesEb = bfeAnnouncesEb
          , bfEbQuorum    = if not bfeAnnouncesEb then SNothing else
                            SJust $ Map.findWithDefault QuorumUntraced bfeBlock quorumMap
          , bfSuccessorCertifies = SNothing -- To be filled in after chain is rebuilt.
          }
        , beSlotBattle   = unsafeCoerceCount $ countListAll slotRivals
        , beHeightBattle = unsafeCoerceCount $ countListAll heightRivals
        , beObservations =
            catSMaybes $
            os <&> \ObserverEvents{..}->
              do
                let boObserver   = boeHost
                    boSlotStart  = bfeSlotStart
                    boAnnounced  = boeAnnounced
                    boSending    = boeSending
                    boAdopted    = boeAdopted
                    boChainDelta = boeChainDelta
                    boErrorsCrit = boeErrorsCrit
                    boErrorsSoft = boeErrorsSoft
                boNoticed   <- boeNoticed
                boRequested <- boeRequested
                boFetched   <- boeFetched
                pure BlockObservation{..}
        , bePropagation  = cdf adoptionCentiles adoptions
        , beOtherBlocks  = otherBlocks <&>
                           \(ForgerEvents{bfeBlock}, _) -> bfeBlock
        , beErrors =
            errs
            <> (otherBlocks <&> snd)
            <> bfeErrs
            <> concatMap boeErrorsCrit os
            <> concatMap boeErrorsSoft os
        , beAcceptance = [] -- To be filled in after chain is rebuilt.
        }

      adoptions =
        (fmap (`sinceSlot` bfeSlotStart) . Map.lookup bfeBlock) `mapMaybe` adoptionMap

      otherBlocks = otherBlockHashes <&>
                    \blk ->
                      let forger = findForger blk in
                      (forger,
                       fail' (bfeHost forger) bfeBlock (BPEFork blk))
      -- Rivals: other blocks forged for the same slot (at any height: a slot battle), or at
      -- the same height for another slot (a height battle).
      (slotRivals, heightRivals) =
        partition (\(ForgerEvents{bfeSlotNo = slot}, _) -> slot == bfeSlotNo) otherBlocks
      otherBlockHashes = (Map.lookup bfeBlockNo heightMap
                          & strictMaybe
                          & handleMiss "height map")
                         <> Map.findWithDefault mempty bfeSlotNo slotMap
                         & Set.delete bfeBlock
                         & Set.toList

      findForger :: Hash -> ForgerEvents UTCTime
      findForger hash =
        maybe
          (error $ "Unknown host for block " <> show hash)
          (mapMbe id (error "Invariant failed") (error "Invariant failed"))
          (mapMaybe (Map.lookup hash) eventMaps
           & find mbeForgP)

      fail' :: Host -> Hash -> BPErrorKind -> BPError
      fail' host hash = BPError host hash Nothing

      handleMiss :: String -> SMaybe a -> a
      handleMiss slotDesc = fromSMaybe $ error $ mconcat
       [ "While processing ", show bfeBlockNo, " hash ", show bfeBlock
       , " forged by ", show (unHost host)
       , " -- missing: ", slotDesc
       ]

data BlockPropError
  = BPEEntireChainFilteredOut
    { bpeChainLen   :: Int
    , bpeAcceptance :: [(BlockNo, [(ChainFilter, Bool)])]
    }

renderBlockPropError :: BlockPropError -> T.Text
renderBlockPropError = \case
  BPEEntireChainFilteredOut chainlen rejs -> mconcat $
    [ "blockProp | analysisChain:  all blocks filtered out of originally "
    , T.pack $ show chainlen, "\n\n"
    , "  Block pass/fail reasons:\n"
    ] ++
    fmap (("\n    " <>)
          . (\(no, rs) -> T.pack $
              show no <> ":  " <> show rs))
         rejs

blockProp :: Run -> Chain -> Either BlockPropError BlockPropOne
blockProp _ Chain{..} = do
  (c :: [BlockEvents]) <-
    case filter (all snd . beAcceptance) cMainChain of
      [] -> Left $
        BPEEntireChainFilteredOut
          (length cMainChain)
          ((beBlockNo &&& beAcceptance) <$> cMainChain)
      xs -> pure xs
  let (certifying, other) = partition (bfCertifies . beForge) c

  pure $ BlockProp
    { bpDomainSlots        = cDomSlots
    , bpDomainBlocks       = cDomBlocks
    , bpDomainCDFSlots     = cDomSlots   -- At unit-arity..
    , bpDomainCDFBlocks    = cDomBlocks  -- .. it's just a replica.
    , cdfForgerStart       = forgerCDF c   (SJust . bfStarted   . beForge)
    , cdfForgerBlkCtx      = forgerCDF c           (bfBlkCtx    . beForge)
    , cdfForgerLgrState    = forgerCDF c           (bfLgrState  . beForge)
    , cdfForgerLgrView     = forgerCDF c           (bfLgrView   . beForge)
    , cdfForgerLead        = forgerCDF c   (SJust . bfLeading   . beForge)
    , cdfForgerPrepStart   = forgerCDF c           (bfPrepStart   . beForge)
    , cdfForgerPrepTicked  = forgerCDF c           (bfPrepTicked  . beForge)
    , cdfForgerPrepCert    = forgerCDF c           (bfPrepCert    . beForge)
    , cdfForgerPrepMemSnap = forgerCDF c           (bfPrepMemSnap . beForge)
    , cdfForgerPrepTxs     = forgerCDF c           (bfPrepTxs     . beForge)
    , cdfForgerPreparation = forgerCDF c           (bfPreparation . beForge)
    , cdfForgerPrepared    = forgerCDF c           (bfPrepared    . beForge)
    , cdfForgerStartForge  = forgerCDF c           (bfStartForge  . beForge)
    , cdfForgerTicked      = forgerCDF c           (bfTicked    . beForge)
    , cdfForgerMemSnap     = forgerCDF c           (bfMemSnap   . beForge)
    , cdfForgerTxsSelected = forgerCDF c           (bfTxsSelected . beForge)
    , cdfForgerEbForge     = forgerCDF c           (bfEbForge   . beForge)
    , cdfForgerForge       = forgerCDF c   (SJust . bfForged    . beForge)
    , cdfForgerForgedCum   = forgerCDF c   (SJust . bfForgedCum . beForge)
    , cdfForgerAnnounce    = forgerCDF c   (bfAnnounced . beForge)
    , cdfForgerAnnounceCum = forgerCDF c   (bfAnnouncedCum . beForge)
    , cdfForgerSend        = forgerCDF c   (bfSending   . beForge)
    , cdfForgerAdoption    = forgerCDF c   (bfAdopted   . beForge)
    , cdfPeerNoticeFirst   = observerCDF c (SJust . boNoticed)    earliest "noticed"
    , cdfPeerFetchFirst    = observerCDF c (SJust . boFetchedCum) earliest "fetched"
    , cdfPeerRequest       = observerCDF c (SJust . boRequested) each "requested"
    , cdfPeerFetch         = observerCDF c (SJust . boFetched)   each "fetched"
    , cdfPeerAnnounce      = observerCDF c boAnnounced           each "announced"
    , cdfPeerSend          = observerCDF c boSending             each "sending"
    , cdfPeerAdoption      = observerCDF c boAdopted             each "adopted"
    , bpPropagation        = Map.fromList
      [ ( T.pack $ printf "cdf%.2f" p'
        , forgerCDF c (SJust . unI . projectCDF' "bePropagation" p . bePropagation))
      | p@(Centile p') <- adoptionCentiles <> [Centile 1.0] ]
    , cdfSlotBattle          = forgerCDF battles (SJust . unCount . beSlotBattle)
    , cdfHeightBattle        = forgerCDF battles (SJust . unCount . beHeightBattle)
    , cdfBlockSize           = forgerCDF c (SJust . bfBlockSize . beForge)
      -- 0 or 1 per block: the average is the share of the analysed blocks.
    , cdfBlockPrepared       = forgerCDF c (share $ (== SJust ForgePrepared) . bfPath)
    , cdfBlockUnprepared     = forgerCDF c (share $ \f -> bfPath f == SJust ForgeUnprepared && not (bfPrepAhead f))
    , cdfBlockStale          = forgerCDF c (share $ \f -> bfPath f == SJust ForgeUnprepared && bfPrepAhead f)
    , cdfBlockTxsPartial     = forgerCDF c (share $ (== SJust True) . bfTxsPartial)
    , cdfBlockCertifying     = forgerCDF c (share bfCertifies)
    , cdfBlockAnnouncesEb    = forgerCDF c (share bfAnnouncesEb)
      -- Of the blocks announcing an endorser block.
    , cdfBlockEbQuorum         = forgerCDF c (quorumShare QuorumReached)
    , cdfBlockEbQuorumMissed   = forgerCDF c (quorumShare QuorumMissed)
    , cdfBlockEbQuorumUntraced = forgerCDF c (quorumShare QuorumUntraced)
      -- The analysed blocks split by whether they certify an endorser block.
    , cdfPeerFetchCertifying    = observerCDF certifying (SJust . boFetched) each "fetched"
    , cdfPeerFetchOther         = observerCDF other      (SJust . boFetched) each "fetched"
    , cdfPeerAdoptionCertifying = observerCDF certifying boAdopted           each "adopted"
    , cdfPeerAdoptionOther      = observerCDF other      boAdopted           each "adopted"
    , bpVersion              = getLocliVersion
    , cdfBlocksPerHost       = cdf stdCentiles (hostBlockStats
                                                <&> unCount . hbsTotal)
    , cdfBlocksFilteredRatio = cdf stdCentiles (hostBlockStats
                                                <&> uncurry ((/) `on`
                                                             fromIntegral . unCount)
                                                 . (hbsFiltered &&& hbsChained)
                                                & filter (not . isNaN))
    , cdfBlocksChainedRatio  = cdf stdCentiles (hostBlockStats
                                                <&> uncurry ((/) `on`
                                                             fromIntegral . unCount)
                                                 . (hbsChained &&& hbsTotal)
                                                & filter (not . isNaN))
    }
 where
   hostBlockStats = Map.elems cHostBlockStats

   -- Battles are counted over the chain blocks in the analysed slots: only slot conditions
   -- (e.g. epoch3+) apply. Block conditions (adoptions, size, unitary chain delta) concern how
   -- a block propagated or what it contains, and would bias the counts: a contested block is
   -- often adopted later, by fewer nodes, or through a fork switch.
   battles = filter (all snd . filter (cfIsSlotCond . fst) . beAcceptance) cMainChain

   share :: (BlockForge -> Bool) -> BlockEvents -> SMaybe Int
   share p = SJust . fromEnum . p . beForge

   quorumShare :: EbQuorum -> BlockEvents -> SMaybe Int
   quorumShare q = fmap (fromEnum . (== q)) . bfEbQuorum . beForge

   boFetchedCum :: BlockObservation -> NominalDiffTime
   boFetchedCum BlockObservation{..} = boNoticed + boRequested + boFetched

   forgerCDF :: Divisible a => [BlockEvents] -> (BlockEvents -> SMaybe a) -> CDF I a
   forgerCDF chain proj =
     cdfZ stdCentiles $ mapSMaybe proj chain

   each, earliest :: [NominalDiffTime] -> [NominalDiffTime]
   each = identity
   earliest [] = []
   earliest xs = [minimum xs]

   observerCDF :: [BlockEvents]
               -> (BlockObservation -> SMaybe NominalDiffTime)
               -> ([NominalDiffTime] -> [NominalDiffTime])
               -> String -> CDF I NominalDiffTime
   observerCDF chain proj subset _ =
     mapChainBlockEventsCDF stdCentiles chain (subset . blockObservations)
    where
      blockObservations :: BlockEvents -> [NominalDiffTime]
      blockObservations be =
        proj `mapSMaybe` filter isValidBlockObservation (beObservations be)

   mapChainBlockEventsCDF ::
     Divisible a
     => [Centile]
     -> [BlockEvents]
     -> (BlockEvents -> [a])
     -> CDF I a
   mapChainBlockEventsCDF percs cbes f =
     cdfZ percs $ concatMap f cbes

-- | Given a single machine's log object stream, recover its block map.
blockEventMapsFromLogObjects :: Run -> (LogObjectSource, [LogObject]) -> MachView
blockEventMapsFromLogObjects _   (f, []) =
  error $ mconcat ["0 LogObjects in ", logObjectSourceFile f]
blockEventMapsFromLogObjects run (f, xs@(x:_)) =
  foldl' (blockPropMachEventsStep run f) initial xs
 where
   initial =
     MachView
     { mvHost         = loHost x
     , mvHashBlocks   = mempty
     , mvForgeLoop    = mempty
     , mvPreparing    = SNothing
     , mvEbQuorum     = mempty
     }

blockPropMachEventsStep :: Run -> LogObjectSource -> MachView -> LogObject -> MachView
blockPropMachEventsStep Run{genesis} _ mv@MachView{..} lo = case lo of
  -- 0. Notice (observer only)
  LogObject{loAt, loHost, loBody=LOChainSyncClientSeenHeader{loBlock,loBlockNo,loSlotNo}} ->
    let mbe0 = getBlock loBlock
    in if isJust mbe0 then mv else
      MOE
       (ObserverEvents
         loHost
         loBlock loBlockNo loSlotNo
         (slotStart genesis loSlotNo) -- t+0:  slot start
         (SJust loAt)                 -- Noticed
         SNothing                     -- Requested
         SNothing                     -- Fetched
         SNothing                     -- Announced
         SNothing                     -- Sending
         SNothing 0                   -- Adopted & chain delta
         [] [])
      & doInsert loBlock
  -- 1. Request (observer only)
  LogObject{loAt, loHost, loBody=LOBlockFetchClientRequested{loBlock,loLength}} ->
    let mbe0 = getBlock loBlock
               & fromMaybe (fail loHost loBlock $ BPEUnexpectedAsFirst Request)
    in if isSJust (mbeRequested mbe0) then mv else
      bimapMbe'
      (const . Left $ fail' loHost loBlock $ BPEUnexpectedForForger Request)
      (\x -> Right x { boeRequested=SJust loAt, boeChainDelta=loLength `max` boeChainDelta x })
      mbe0
      & doInsert loBlock
  -- 2. Acquire:Fetch (observer only)
  LogObject{loAt, loHost, loBody=LOBlockFetchClientCompletedFetch{loBlock}} ->
    let mbe0 = getBlock loBlock
               & fromMaybe (fail loHost loBlock $ BPEUnexpectedAsFirst Fetch)
    in if isSJust (mbeAcquired mbe0) then mv else
      bimapMbe'
      (const . Left $ fail' loHost loBlock (BPEUnexpectedForForger Fetch))
      (\x -> Right x { boeFetched=SJust loAt })
      mbe0
      & doInsert loBlock
  -- 2. Acquire:Forge (forger only)
  LogObject{loAt, loHost, loBody=LOBlockForged{loBlock,loPrev,loBlockNo,loSlotNo,loCertified}} ->
    let ForgeLoopInstants{..} = Map.lookup (unSlotNo loSlotNo) mvForgeLoop & fromMaybe noForgeLoopInstants
        -- Without StartForge* every step was taken in the slot.
        ahead  = if isSJust fliStartForge then fliAhead else SNothing
        aheadStep :: (ForgeSteps -> SMaybe b) -> SMaybe b
        aheadStep f = smaybe SNothing f ahead
        -- The transactions that went into the block: selected in the slot, else ahead.
        feeding = fsTxs fliSteps <|> aheadStep fsTxs
    in
    getBlock loBlock
    <&> bimapMbe'
          (const.Left $
           BPError loHost loBlock (Just lo) BPEDuplicateForge)
          (const.Left $
           BPError loHost loBlock (Just lo) (BPEUnexpectedForObserver Forge))
    & fromMaybe
      (MFE $ ForgerEvents
        { bfeHost         = loHost
        , bfeBlock        = loBlock
        , bfeBlockPrev    = loPrev
        , bfeBlockNo      = loBlockNo
        , bfeSlotNo       = loSlotNo
        , bfeSlotStart    = slotStart genesis loSlotNo
        , bfeEpochNo      = fst $ genesis `unsafeParseSlot` loSlotNo
        , bfeBlockSize    = SNothing
        , bfeStarted      = fliStarted
        , bfeBlkCtx       = fliBlkCtx
        , bfeLgrState     = fsLgrState fliSteps
        , bfeLgrView      = fliLgrView
        , bfeLeading      = fliLeading
        , bfePrepStart    = fliPrepStart
        , bfePrepTicked   = aheadStep fsTicked
        , bfePrepCert     = fst3 <$> fliCert
        , bfePrepMemSnap  = aheadStep fsMemSnap
        , bfePrepTxs      = fst3 <$> aheadStep fsTxs
        , bfePreparation  = SNothing -- computed in deltifyEvents
        , bfePrepared     = SNothing -- computed in deltifyEvents
        , bfeStartForge   = fst <$> fliStartForge
        , bfeTicked       = fsTicked fliSteps
        , bfeMemSnap      = fsMemSnap fliSteps
        , bfeTxsSelected  = fst3 <$> fsTxs fliSteps
        , bfeEbForged     = fst <$> fliEbForged
        , bfeForged       = SJust loAt
        , bfeForgedCum    = SNothing -- computed in deltifyEvents
        , bfeAnnounced    = SNothing
        , bfeAnnouncedCum = SNothing
        , bfeSending      = SNothing
        , bfeAdopted      = SNothing
        , bfeChainDelta   = 0
        , bfePath         = snd <$> fliStartForge
        , bfePrepAhead    = isSJust fliPrepStart
        , bfeCertOutcome  = snd3 <$> fliCert
        , bfeCertReason   = case fliCert of { SJust (_, _, r) -> r; SNothing -> SNothing }
        , bfeTxCounts     = snd3 <$> feeding
        , bfeTxsPartial   = thd3 <$> feeding
        , bfeCertifies    = isSJust loCertified
        , bfeAnnouncesEb  = (snd <$> fliEbForged) == SJust loBlock
        , bfeErrs         = []
        })
    & doInsert loBlock
    & \mv' -> mv' { mvForgeLoop = Map.dropWhileAntitone (< unSlotNo loSlotNo) mvForgeLoop }
  -- 3. Adopt
  LogObject{loAt, loHost,
            loBody=LOBlockAddedToCurrentChain{loBlock,loLength,loSize}} ->
    let mbe0 = getBlock loBlock
               & fromMaybe (fail loHost loBlock $ BPEUnexpectedAsFirst Adopt)
    in
      if isSJust (mbeAdopted mbe0) && isSJust (mbeBlockSize mbe0)
      then mv else
      mbe0
      & (if isSJust (mbeAdopted mbe0) then id else
         bimapMbe
         (\x -> x { bfeAdopted=SJust loAt, bfeChainDelta=loLength })
         (\x -> x { boeAdopted=SJust loAt, boeChainDelta=loLength `max` boeChainDelta x}))
      & (if isSJust (mbeBlockSize mbe0) || isSNothing loSize then id else
         bimapMbe
         (\x -> x { bfeBlockSize=loSize })
         id)
      & doInsert loBlock
  -- 4. Announce
  LogObject{loAt, loHost, loBody=LOChainSyncServerSendHeader{loBlock}} ->
    let mbe0 = getBlock loBlock
               & fromMaybe (fail loHost loBlock $ BPEUnexpectedAsFirst Announce)
    in if isSJust (mapMbeMayNE bfeAnnounced boeAnnounced mbe0) then mv else
      bimapMbe
      (\x -> x { bfeAnnounced=SJust loAt })
      (\x -> x { boeAnnounced=SJust loAt })
      mbe0
      & doInsert loBlock
  -- 5. Sending started
  LogObject{loAt, loHost, loBody=LOBlockFetchServerSending{loBlock}} ->
    let mbe0 = getBlock loBlock
               & fromMaybe (fail loHost loBlock $ BPEUnexpectedAsFirst Send)
    in if isSJust (mbeSending mbe0) then mv else
      bimapMbe
      (\x -> x { bfeSending=SJust loAt })
      (\x -> x { boeSending=SJust loAt })
      mbe0
      & doInsert loBlock
  -- Forge-loop events, by the slot they are about.  A check also drops the slots before it that
  -- the node didn't lead.
  LogObject{loAt, loBody=LOTraceStartLeadershipCheck checked _} ->
    mv
    { mvForgeLoop =
        Map.insertWith (\_ old -> old { fliStarted = fliStarted old <|> SJust loAt }) (unSlotNo checked)
          (noForgeLoopInstants { fliStarted = SJust loAt }) $
        Map.filterWithKey (\s x -> s >= unSlotNo checked || isSJust (fliLeading x)) mvForgeLoop
    }
  LogObject{loAt, loBody=LOBlockContext slot _} ->
    onForgeLoop slot \x -> x { fliBlkCtx = fliBlkCtx x <|> SJust loAt }
  LogObject{loAt, loBody=LOLedgerState slot} ->
    onSteps slot \s -> s { fsLgrState = fsLgrState s <|> SJust loAt }
  LogObject{loAt, loBody=LOLedgerView slot} ->
    onForgeLoop slot \x -> x { fliLgrView = fliLgrView x <|> SJust loAt }
  LogObject{loAt, loBody=LOTraceLeadershipDecided slot leading} ->
    if not leading then mv
    else onForgeLoop slot \x -> x { fliLeading = fliLeading x <|> SJust loAt }
  LogObject{loAt, loBody=LOStartPreparing slot _} ->
    (onForgeLoop slot \x -> x { fliPrepStart = fliPrepStart x <|> SJust loAt })
    { mvPreparing = SJust (unSlotNo slot) }
  -- The outcome names another block's slot for most kinds: it belongs to the preparation under way.
  LogObject{loAt, loBody=LOCertOutcome kind _ detail} ->
    case mvPreparing of
      SJust slot -> onForgeLoop (SlotNo slot) \x -> x { fliCert = fliCert x <|> SJust (loAt, kind, reason) }
      SNothing   -> mv
   where
     -- The reason's first word names it: "TooYoung (SlotNo 732) (SlotNo 746)".
     reason = if kind /= NotCertifiable then SNothing else
              SJust . T.takeWhile (/= ' ') $ ShortText.toText detail
  -- A node's tally of the votes on the endorser block a block announced.
  LogObject{loBody=LOEbQuorum{loRankingBlock, loQuorum}} ->
    mv { mvEbQuorum = Map.insertWith (||) loRankingBlock loQuorum mvEbQuorum }
  LogObject{loAt, loBody=LOTickedLedgerState slot} ->
    onSteps slot \s -> s { fsTicked = fsTicked s <|> SJust loAt }
  LogObject{loAt, loBody=LOMempoolSnapshot slot} ->
    onSteps slot \s -> s { fsMemSnap = fsMemSnap s <|> SJust loAt }
  LogObject{loAt, loBody=LOPreparedTxs slot counts (PreparedPartial partial)} ->
    (onSteps slot \s -> s { fsTxs = fsTxs s <|> SJust (loAt, counts, partial) })
    { mvPreparing = if mvPreparing == SJust (unSlotNo slot) then SNothing else mvPreparing }
  -- The steps so far were taken ahead of the slot; the ones that follow, in it.
  LogObject{loAt, loBody=LOStartForge slot prepared} ->
    onForgeLoop slot \x ->
      if isSJust (fliStartForge x) then x else
      x { fliStartForge = SJust (loAt, if prepared then ForgePrepared else ForgeUnprepared)
        , fliAhead      = SJust (fliSteps x)
        , fliSteps      = noForgeSteps
        }
  LogObject{loAt, loBody=LOForgedEndorserBlock{loSlotNo, loRankingBlock}} ->
    onForgeLoop loSlotNo \x -> x { fliEbForged = fliEbForged x <|> SJust (loAt, loRankingBlock) }
  _ -> mv
 where
   fail' :: Host -> Hash -> BPErrorKind -> BPError
   fail' host hash = BPError host hash (Just lo)

   fail :: Host -> Hash -> BPErrorKind -> MachBlockEvents a
   fail host hash desc = MBE $ fail' host hash desc

   getBlock :: Hash -> Maybe (MachBlockEvents UTCTime)
   getBlock k = Map.lookup k mvHashBlocks

   onForgeLoop :: SlotNo -> (ForgeLoopInstants -> ForgeLoopInstants) -> MachView
   onForgeLoop slot f =
     mv { mvForgeLoop = Map.alter (Just . f . fromMaybe noForgeLoopInstants) (unSlotNo slot) mvForgeLoop }

   onSteps :: SlotNo -> (ForgeSteps -> ForgeSteps) -> MachView
   onSteps slot f = onForgeLoop slot \x -> x { fliSteps = f (fliSteps x) }

   doInsert :: Hash -> MachBlockEvents UTCTime -> MachView
   doInsert k x = mv { mvHashBlocks = Map.insert k x mvHashBlocks }

deltifyEvents :: MachBlockEvents UTCTime -> MachBlockEvents NominalDiffTime
deltifyEvents (MBE e) = MBE e
deltifyEvents (MFE x@ForgerEvents{..}) =
  MFE x
  { bfeStarted   = bfeStarted  <&> (`sinceSlot` bfeSlotStart)
  , bfeBlkCtx    = bfeBlkCtx    `since` bfeStarted
  , bfeLgrState  = case bfePath of
                     SJust _  -> bfeLgrState `since` bfeStartForge
                     SNothing -> bfeLgrState `since` bfeBlkCtx
  , bfeLgrView   = bfeLgrView   `since` bfeLgrState
  , bfeLeading   = (bfeLeading `since` bfeLgrView) <|> (bfeLeading `since` bfeStarted)
  , bfePrepStart   = bfePrepStart   `since` bfeLeading
  , bfePrepTicked  = bfePrepTicked  `since` bfePrepStart
  , bfePrepCert    = bfePrepCert    `since` bfePrepTicked
  , bfePrepMemSnap = bfePrepMemSnap `since` (bfePrepCert <|> bfePrepTicked)
  , bfePrepTxs     = bfePrepTxs     `since` bfePrepMemSnap
  , bfePreparation = bfePrepTxs     `since` bfePrepStart
  , bfePrepared    = bfePrepTxs     <&> (`sinceSlot` bfeSlotStart)
  , bfeStartForge  = bfeStartForge  <&> (`sinceSlot` bfeSlotStart)
  , bfeTicked    = case bfePath of
                     SJust _  -> bfeTicked `since` (bfeLgrState <|> bfeStartForge)
                     SNothing -> bfeTicked `since` bfeLeading
  , bfeMemSnap   = bfeMemSnap     `since` bfeTicked
  , bfeTxsSelected = bfeTxsSelected `since` bfeMemSnap
  , bfeEbForged  = bfeEbForged    `since` bfeStartForge
  , bfeForged    = case bfePath of
                     SJust ForgePrepared   -> bfeForged `since` (bfeEbForged <|> bfeStartForge)
                     SJust ForgeUnprepared -> bfeForged `since` (bfeTxsSelected <|> bfeMemSnap <|> bfeTicked <|> bfeStartForge)
                     SNothing -> (bfeForged `since` bfeMemSnap) <|> (bfeForged `since` bfeLeading)
  , bfeForgedCum = bfeForged      <&> (`sinceSlot` bfeSlotStart)
  , bfeAnnounced = bfeAnnounced `since` bfeForged
  , bfeAnnouncedCum = bfeAnnounced <&> (`sinceSlot` bfeSlotStart)
  , bfeSending   = bfeSending   `since` bfeForged
  , bfeAdopted   = bfeAdopted   `since` bfeForged
  } & \case
  v@(MFE x') -> MFE x' { bfeErrs = collectEventErrors v
                         [Forge, Adopt, Announce, Send] }
  _ -> error "Impossible"
deltifyEvents (MOE x@ObserverEvents{..}) =
  MOE x
  { boeNoticed   = boeNoticed <&> (`sinceSlot` boeSlotStart)
  , boeRequested = diffUTCTime <$> boeRequested <*> boeNoticed
  , boeFetched   = diffUTCTime <$> boeFetched   <*> boeRequested
  , boeAnnounced = diffUTCTime <$> boeAnnounced <*> boeFetched
  , boeSending   = diffUTCTime <$> boeSending   <*> boeFetched
  , boeAdopted   = diffUTCTime <$> boeAdopted   <*> boeFetched
  } & \case
  v@(MOE x') ->
    MOE x' { boeErrorsCrit = collectEventErrors v [Notice, Request, Fetch, Adopt]
           , boeErrorsSoft = collectEventErrors v [Announce, Send]}
  _ -> error "Impossible"

-- | The time from one event to another, when both happened.
since :: SMaybe UTCTime -> SMaybe UTCTime -> SMaybe NominalDiffTime
since later earlier = diffUTCTime <$> later <*> earlier

collectEventErrors :: MachBlockEvents NominalDiffTime -> [Phase] -> [BPError]
collectEventErrors mbe phases =
  [ BPError (mbeHost mbe) (mbeBlock mbe) Nothing $
    case (miss, proj) of
      (,) True _        -> BPEMissingPhase phase
      (,) _ (SJust neg) -> BPENegativePhase phase neg
      _ -> error "Impossible."
  | phase <- phases
  , let proj = mbeGetProjection phase mbe
  , let miss = isSNothing proj
  , let neg  = ((< 0) <$> proj) == SJust True
  , miss || neg
  ]
