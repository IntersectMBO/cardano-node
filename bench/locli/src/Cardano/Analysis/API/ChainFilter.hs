{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE StrictData #-}
module Cardano.Analysis.API.ChainFilter (module Cardano.Analysis.API.ChainFilter) where

import Cardano.Prelude hiding (head)

import Data.Aeson
import Data.ByteString.Lazy.Char8       qualified as LBS
import Data.Text                        qualified as T
import Options.Applicative
import Options.Applicative              qualified as Opt
import System.FilePath.Posix                        (takeBaseName)

import Cardano.Util
import Cardano.Analysis.API.Ground
import Cardano.Unlog.LogObject (CertOutcomeKind)


newtype JsonFilterFile
  = JsonFilterFile { unJsonFilterFile :: FilePath }
  deriving (Show, Eq)

newtype FilterName = FilterName { unFilterName :: Text }
  deriving (Eq, FromJSON, Generic, NFData, Show, ToJSON)

-- | Conditions for chain subsetting
data ChainFilter
  = CBlock BlockCond
  | CSlot  SlotCond
  deriving (Eq, FromJSON, Generic, NFData, Ord, Show, ToJSON)

-- | Block classification -- primary for validity as subjects of analysis.
data BlockCond
    -- | The forger's adoption extended its chain by one block. The node doesn't trace the
    --   chain length delta, which reads as 1, so every block passes.
  = BUnitaryChainDelta
  | BFullnessGEq           Double -- ^ Block fullness is above fraction.
  | BFullnessLEq           Double -- ^ Block fullness is below fraction.
  | BSizeGEq               Word64
  | BSizeLEq               Word64
    -- | At least this many of the block's peer observations carry an adoption; the forger's own
    --   adoption is not one of them, so on a cluster of N nodes, N-1 means every peer. A
    --   completeness condition on the observations: the propagation centiles reach the last node
    --   to adopt the block, which a block only part of the cluster adopted doesn't have. It says
    --   nothing about how long adoption took, and nothing directly about forks. It bears on
    --   forks indirectly: a block
    --   reached through a fork switch has no adoption on that node, so a strict value here thins
    --   out contested blocks.
  | BMinimumAdoptions      Word64
    -- Leios: an endorser block lives along one chain edge. Block N announces it, the cluster
    -- votes on it, and block N+1 may certify it, carrying its transactions instead of its own.
    --
    -- | The block does (True) or does not (False) certify an endorser block. Certifying blocks
    --   carry a certificate instead of transactions, so their size says nothing about their
    --   load: a size condition alongside drops them.
  | BCertifies             Bool
    -- | The block does (True) or does not (False) announce an endorser block of its own.
  | BAnnouncesEb           Bool
    -- | How the forger's preparation settled whether the block certifies, and for
    --   'NotCertifiable', optionally the reason as the node names it (e.g. "TooYoung"). A block
    --   without an outcome (nodes before 11.3) never matches.
  | BCertOutcome           CertOutcomeKind (Maybe Text)
    -- | The vote on the endorser block the block announced. A block announcing none never matches.
  | BEbQuorum              EbQuorum
    -- | The next block on the chain does (True) or does not (False) certify the endorser block
    --   this block announced: whether that endorser block reached the chain. A block announcing
    --   none, or without a successor, never matches.
  | BSuccessorCertifiesEb  Bool
  deriving (Eq, FromJSON, Generic, NFData, Ord, Show, ToJSON)

-- | The vote on an endorser block, as the nodes traced it: some node traced reaching the quorum;
--   nodes traced missing it and none reaching it; no node traced either.
data EbQuorum
  = QuorumReached
  | QuorumMissed
  | QuorumUntraced
  deriving (Eq, FromJSON, Generic, NFData, Ord, Show, ToJSON)

data SlotCond
  = SlotGEq         SlotNo
  | SlotLEq         SlotNo
  | EpochGEq        EpochNo
  | EpochLEq        EpochNo
  | EpochSafeIntGEq EpochSafeInt  -- 10 per epoch for the standard setup of< Ouroboros Praos
  | EpochSafeIntLEq EpochSafeInt
  | EpSlotGEq       EpochSlot
  | EpSlotLEq       EpochSlot
  | SlotHasLeaders
  deriving (Eq, FromJSON, Generic, NFData, Ord, Show, ToJSON)

cfIsSlotCond, cfIsBlockCond :: ChainFilter -> Bool
cfIsSlotCond  = \case { CSlot{}  -> True; _ -> False; }
cfIsBlockCond = \case { CBlock{} -> True; _ -> False; }

catSlotFilters :: [ChainFilter] -> [SlotCond]
catSlotFilters = go [] where
  go :: [SlotCond] -> [ChainFilter] -> [SlotCond]
  go acc = \case
    [] -> reverse acc
    CSlot c:rest -> go (c:acc) rest
    _:rest       -> go    acc  rest

readChainFilter :: JsonFilterFile -> ExceptT String IO ([ChainFilter], FilterName)
readChainFilter (JsonFilterFile f) =
  fmap (, FilterName . T.pack $ takeBaseName f)
    . newExceptT
    $ eitherDecode @[ChainFilter] <$> LBS.readFile f

argChainFilterset :: String -> String -> Parser JsonFilterFile
argChainFilterset optname desc =
  fmap JsonFilterFile $
    Opt.option Opt.str
      $ long optname
      <> metavar "FILTERSET-FILE"
      <> help desc

argChainFilterExpr :: Parser ChainFilter
argChainFilterExpr =
  fmap (\arg ->
          either (error . mconcat . (["Error while parsing JSON filter expression __", arg, "__: "] <>) . (:[])) identity
        . eitherDecode @ChainFilter
        $ LBS.pack arg) $
    Opt.option Opt.str
      $ long "filter-expr"
      <> metavar "JSON"
      <> help "A directly specified filter JSON expression"

readFilters :: [JsonFilterFile] -> ExceptT Text IO ([ChainFilter], [FilterName])
readFilters fltfs = do
  xs <-
    forM fltfs $ \f@(JsonFilterFile fp) ->
      firstExceptT (\x -> T.pack $ "Failed to parse chain filter " <> fp <> ": " <> x)
        (readChainFilter f)
  pure (mconcat $ fst <$> xs, snd <$> xs)
