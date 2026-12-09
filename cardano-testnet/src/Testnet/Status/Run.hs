{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Testnet.Status.Run (
    runCheckStatusOptions,
    checkStatus,
    blocksBehind,
    calcNodeState,
    classifyNetwork,
    newestTip,
    forkReference,
    competingTips,
    onReferenceChain,
    askOnChain,
    renderStatusReportHumanReadable,
) where

import           Cardano.Api (BlockInMode, BlockNo (..), CardanoEra (..), ChainPoint (..),
                   ChainSyncClient (..), ChainTip (..), ConsensusModeParams (..), EpochNo (..),
                   EpochSize (..), LocalChainSyncClient (..), LocalNodeClientProtocols (..),
                   LocalNodeConnectInfo (..), LocalTxMonitoringQuery (..),
                   LocalTxMonitoringResult (..), MempoolSizeAndCapacity (..), NetworkId (..),
                   NetworkMagic (..), ShelleyGenesis, SlotNo (..), SlotsInEpoch (..),
                   SlotsToEpochEnd (..), SocketPath, Target (..), connectToLocalNode,
                   executeLocalStateQueryExpr, getLocalChainTip, mapFile, queryCurrentEra,
                   queryEraHistory, queryTxMonitoringLocal, slotToEpoch)

import qualified Cardano.Ledger.Shelley.API as SL
import           Cardano.Node.Testnet.Paths (defaultGenesisFilepath, defaultManifestFile)
import           Cardano.Prelude (Nat, NonEmpty, Word32, toList, transpose)
import           Ouroboros.Network.Protocol.ChainSync.Client (ClientStIdle (..),
                   ClientStIntersect (..))

import           Prelude

import           Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import           Control.Monad.Trans.Maybe (MaybeT (..), hoistMaybe, runMaybeT)
import           Data.Aeson (FromJSON, eitherDecodeFileStrict')
import           Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as LBS
import           Data.Foldable (maximumBy)
import           Data.List (intercalate, zip4)
import           Data.List.NonEmpty (nonEmpty)
import           Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import           Data.Ord (comparing)
import           Data.Text (Text)
import qualified Data.Text as T
import           Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import           Data.Word (Word64)
import           GHC.Stack (HasCallStack)
import           Prettyprinter (Doc, concatWith, hardline, parens, pretty, softline)
import           Prettyprinter.Render.Text (putDoc)
import           Prettyprinter.Util (reflow)
import           System.Directory (doesDirectoryExist, doesFileExist)
import           System.Exit (exitWith)
import           System.FilePath (normalise, (</>))
import           System.Timeout (timeout)
import           Text.Printf (printf)

import           Testnet.ChainWatchdog (chainForecastHorizon, chainStallTimeoutFromHorizon)
import           Testnet.Manifest (Manifest (..), ManifestGenesisFiles (..), ManifestNetwork (..),
                   ManifestNode (..), ManifestNodeRole (..), ManifestPaths (..))
import           Testnet.Signal (isProcessAlive)
import           Testnet.Start.Types (anyEraToString, defaultTestnetDir)
import           Testnet.Status.Types (ChainInfo (..), CheckStatusOptions (..), MempoolInfo (..),
                   NetworkStatus (..), NoTestnetReason (..), NodeAnswer (..), NodeProbeResult (..),
                   NodeState (..), OutputFormat (..), StatusReport (..), TipInfo (..),
                   exitCodeForStatus)
import           Testnet.Types (sgSlotLength, sgSystemStart, testnetEpochSlots)

import           RIO (MonadIO, displayException, guard, hFlush, handleAny, liftIO, stdout,
                   throwString, tryAny)
import           UnliftIO.Async (forConcurrently, wait, withAsync)

-- | Run the @status@ command: print the report (a table, or JSON) on stdout
-- and exit with 0 (running or degraded), 3 (stalled), 4 (stopped) or 5 (no
-- testnet). When the manifest or the genesis file cannot be read, print the
-- error on stderr and exit with 1.
runCheckStatusOptions :: HasCallStack => CheckStatusOptions -> IO ()
runCheckStatusOptions
  CheckStatusOptions
    { testnetDir = dir
    , statusCheckTimeout = timeoutSeconds
    , outputFormat = format
    } = do
      status <- checkStatus (fromMaybe defaultTestnetDir dir) timeoutSeconds
      case format of
        OutputFormatText -> putDoc $ renderStatusReportHumanReadable status
        OutputFormatJson -> do LBS.putStr $ encodePretty status
                               putStrLn ""
      hFlush stdout
      exitWith . exitCodeForStatus $ reportStatus status

-- | Check the testnet in the given output directory. All nodes are asked for
-- their tips at the same time. Then, also at the same time, each node that
-- answered is asked about its mempool, and the node with the best tip is asked
-- where the chain is, and the node with the most blocks ('forkReference'), if
-- there is one, whether the tips of the others are on its chain. Each query
-- gets the given number of seconds, so the check takes at most twice that
-- long. It throws when the check itself fails: when the manifest, or the
-- shelley genesis it points to, cannot be read.
checkStatus :: HasCallStack => FilePath -> Nat -> IO StatusReport
checkStatus outputDir timeoutSeconds = do
  let manifestFile = outputDir </> defaultManifestFile
  hasManifest <- doesFileExist manifestFile
  if not hasManifest
    then noTestnetReport outputDir
    else do
      manifest@Manifest{manifestPaths = ManifestPaths{mpGenesisFiles = ManifestGenesisFiles{mgfShelley = shelleyGenesisFile}}}
        <- readJsonFile manifestFile
      genesis <- readJsonFile $ outputDir </> shelleyGenesisFile
      checkNodes outputDir timeoutSeconds manifest genesis
 where
   readJsonFile :: (HasCallStack, FromJSON a) => String -> IO a
   readJsonFile file =
     either (\e -> throwString $ "cannot decode " <> file <> ": " <> e) pure
       =<< eitherDecodeFileStrict' file

checkNodes :: FilePath -> Nat -> Manifest -> ShelleyGenesis -> IO StatusReport
checkNodes outputDir timeoutSeconds manifest@(Manifest{manifestNetwork = ManifestNetwork{mnMagic = magic}}) genesis = do
  checkedAt <- getCurrentTime
  nodes <- forConcurrently (manifestNodes manifest) $
              probeNode outputDir timeoutSeconds magic limit slotStart
  let probed = zip (toList $ manifestNodes manifest) (toList nodes)
      tips = map probeNodeTipInfo $ toList nodes
      bestTip = newestTip . mapMaybe probeNodeTipInfo $ toList nodes
      doAskChain = runMaybeT $ do
        (node, tip) <- hoistMaybe $ listToMaybe
          [ (node, tip) | (node, probe) <- probed, Just tip <- [probeNodeTipInfo probe], Just tip == bestTip ]
        askChainInfo timeoutSeconds (connectInfoOf node) (tipSlot tip)
      reference = forkReference [ (node, probeNodeTipInfo probe) | (node, probe) <- probed ]
      doAskFork =
        case reference of
          Just (node, tip) -> askOnChain timeoutSeconds (connectInfoOf node) tip tips
          Nothing -> pure $ map (const Nothing) tips
      doAskMempool (node, probe) = runMaybeT $
        guard (isNothing $ probeError probe) *> askMempool timeoutSeconds (connectInfoOf node)
  (chain, onChain, mempools) <-
    withAsync doAskChain $ \chainQuery ->
      withAsync doAskFork $ \forkQuery -> do
        mempools <- forConcurrently probed doAskMempool
        chain <- wait chainQuery
        onChain <- wait forkQuery
        pure (chain, onChain, mempools)
  pure StatusReport
         { reportOutputDir = outputDir
         , reportCheckedAt = checkedAt
         , reportStatus = classifyNetwork (probeNodeState <$> nodes)
         , reportBestTip = bestTip
         , reportNodes =
             [ probe{probeBlocksBehind = behind, probeMempool = mempool, probeOnLongestChain = onLongest}
             | (probe, behind, mempool, onLongest) <- zip4 (toList nodes) (blocksBehind tips) mempools onChain
             ]
         , reportProblemExplanation = Nothing
         , reportChain = chain
         , reportReferenceNode = mnodeName . fst <$> reference
         }
  where
    -- The chain watchdog's threshold for a dead chain: one number for both.
    limit = chainStallTimeoutFromHorizon (chainForecastHorizon genesis)
    slotLength = SL.fromNominalDiffTimeMicro (sgSlotLength genesis)
    slotStart (SlotNo slot) = addUTCTime (fromIntegral slot * slotLength) (sgSystemStart genesis)
    connectInfoOf ManifestNode{mnodeSocketPath = socketPath} = nodeConnectInfo outputDir magic socketPath

-- | Check the status of one node in the testnet.
probeNode
  :: FilePath -- ^ output directory
  -> Nat -- ^ timeout, in seconds
  -> Word32 -- ^ network magic
  -> NominalDiffTime -- ^ tip age limit
  -> (SlotNo -> UTCTime) -- ^ start time of a slot
  -> ManifestNode
  -> IO NodeProbeResult
probeNode outputDir timeoutSeconds magic limit slotStart
          ManifestNode
            { mnodeName = nodeName
            , mnodeRole = role
            , mnodePid = pid
            , mnodeSocketPath = socketPath
            , mnodeStdoutFile = stdoutFile
            , mnodeStderrFile = stderrFile
            } = do
  answer <- askTip
  pidAlive <- maybe (pure Nothing) isProcessAlive pid
  pure NodeProbeResult
         { probeNodeName = nodeName
         , probeNodeRole = role
         , probePid = pid
         , probePidIsAlive = pidAlive
         , probeNodeState = calcNodeState limit pidAlive answer
         , probeNodeTipInfo = case answer of
                                AnsweredTip tip -> Just tip
                                AnsweredNoBlocks -> Nothing
                                NoAnswer _ -> Nothing
         , probeError = case answer of
                          NoAnswer reason -> Just reason
                          _ -> Nothing
         , probeStdoutFile = stdoutFile
         , probeStderrFile = stderrFile
         , probeBlocksBehind = Nothing -- set by 'checkNodes'
         , probeMempool = Nothing -- set by 'checkNodes'
         , probeOnLongestChain = Nothing -- set by 'checkNodes'
         }
  where
    askTip :: IO NodeAnswer
    askTip = do
      -- Any failure (no socket, refused, handshake error) counts as no answer.
     result <- tryAny $ timeout (fromIntegral (timeoutSeconds * 1_000_000)) (getLocalChainTip connectInfo)
     answeredAt <- getCurrentTime
     pure $ case result of
              Right (Just (ChainTip slot hash blockNo)) ->
                AnsweredTip TipInfo
                              { tipSlot = slot
                              , tipBlockNo = blockNo
                              , tipHash = hash
                              , tipAge = answeredAt `diffUTCTime` slotStart slot
                              }
              Right (Just ChainTipAtGenesis) -> AnsweredNoBlocks
              Right Nothing -> NoAnswer $ "no answer within " <> show timeoutSeconds <> "s"
              Left e -> NoAnswer $ displayException e

    connectInfo :: LocalNodeConnectInfo
    connectInfo = nodeConnectInfo outputDir magic socketPath

-- | How to connect to a node of the testnet in the given output directory.
nodeConnectInfo :: FilePath -> Word32 -> SocketPath -> LocalNodeConnectInfo
nodeConnectInfo outputDir magic socketPath =
  LocalNodeConnectInfo
    { localNodeSocketPath = mapFile (outputDir </>) socketPath
    , localNodeNetworkId = Testnet (NetworkMagic $ fromIntegral magic)
    , localConsensusModeParams = CardanoModeParams testnetEpochSlots
    }

-- | Run an action for at most the given number of seconds. 'Nothing' when it
-- takes longer, or when it fails.
withinSeconds :: MonadIO m => Nat -> IO a -> MaybeT m a
withinSeconds timeoutSeconds =
  MaybeT . liftIO . handleAny (const $ pure Nothing) . timeout (fromIntegral $ timeoutSeconds * 1_000_000)

-- | Ask a node what is in its mempool, on a connection of its own.
-- 'Nothing' when it does not answer in time, or fails.
askMempool :: MonadIO m => Nat -> LocalNodeConnectInfo -> MaybeT m MempoolInfo
askMempool timeoutSeconds connectInfo = do
  -- In 'MaybeT', a pattern that does not match gives 'Nothing'.
  LocalTxMonitoringMempoolSizeAndCapacity sizes _ <-
    withinSeconds timeoutSeconds $ queryTxMonitoringLocal connectInfo LocalTxMonitoringMempoolInformation
  pure MempoolInfo
         { mempoolTxs = numberOfTxs sizes
         , mempoolBytes = sizeInBytes sizes
         , mempoolCapacityBytes = capacityInBytes sizes
         }

-- | Ask a node where the chain is: the era it is in, and the epoch of the
-- given slot. 'Nothing' when it does not answer in time, or cannot tell.
askChainInfo :: MonadIO m => Nat -> LocalNodeConnectInfo -> SlotNo -> MaybeT m ChainInfo
askChainInfo timeoutSeconds connectInfo slot = do
  -- In 'MaybeT', a pattern that does not match gives 'Nothing'.
  Right (Right (era, eraHistory)) <-
    withinSeconds timeoutSeconds . executeLocalStateQueryExpr connectInfo VolatileTip $ do
      era <- queryCurrentEra
      eraHistory <- queryEraHistory
      pure $ (,) <$> era <*> eraHistory
  Right (epoch, SlotsInEpoch inEpoch, SlotsToEpochEnd toEnd) <- pure $ slotToEpoch slot eraHistory
  pure ChainInfo
         { chainEra = era
         , chainEpoch = epoch
         , chainSlotInEpoch = inEpoch
         , chainEpochSize = EpochSize (inEpoch + toEnd)
         }

-- | Ask the reference node, on a connection of its own, whether the tip of
-- each node is on its chain. It uses the chain-sync request to find an
-- intersection: the node finds a point when it is on its current chain,
-- however old the point is. It asks about its own tip first, then about the
-- tip of each node, in order, and 'onReferenceChain' turns the answers into
-- one answer per node.
askOnChain :: MonadIO m => Nat -> LocalNodeConnectInfo -> TipInfo -> [Maybe TipInfo] -> m [Maybe Bool]
askOnChain timeoutSeconds connectInfo reference tips = liftIO $ do
  resultVar <- newEmptyMVar
  answers <- runMaybeT . withinSeconds timeoutSeconds $ do
    connectToLocalNode
      connectInfo
      LocalNodeClientProtocols
        { localChainSyncClient = LocalChainSyncClient $ findEach resultVar [] (Just reference : tips)
        , localTxSubmissionClient = Nothing
        , localStateQueryClient = Nothing
        , localTxMonitoringClient = Nothing
        }
    takeMVar resultVar
  pure $ onReferenceChain tips answers
  where
    findEach
      :: MVar [Maybe Bool] -- ^ where to put the answers
      -> [Maybe Bool] -- ^ the answers so far, the newest first
      -> [Maybe TipInfo] -- ^ the tips left to ask about
      -> ChainSyncClient BlockInMode ChainPoint ChainTip IO ()
    findEach resultVar found [] = ChainSyncClient $ do
      putMVar resultVar (reverse found)
      pure $ SendMsgDone ()
    findEach resultVar found (Nothing : rest) = findEach resultVar (Nothing : found) rest
    findEach resultVar found (Just tip : rest) =
      ChainSyncClient . pure $
        SendMsgFindIntersect
          [tipPoint tip]
          ClientStIntersect
            { recvMsgIntersectFound = \_ _ -> findEach resultVar (Just True : found) rest
            , recvMsgIntersectNotFound = \_ -> findEach resultVar (Just False : found) rest
            }

-- | The rule for the whole network.
classifyNetwork :: NonEmpty NodeState -> NetworkStatus
classifyNetwork states
  | all (== NodeOk) states = NetworkRunning
  | NodeOk `elem` states = NetworkDegraded
  | NodeStalled `elem` states = NetworkStalled
  | otherwise = NetworkStopped

-- | The rule for one node. The answer decides; the pid only tells "down"
-- (the process is gone) from "unreachable" (alive, or unknown).
calcNodeState
  :: NominalDiffTime -- ^ tip age limit
  -> Maybe Bool -- ^ whether the node's process is alive, if known
  -> NodeAnswer
  -> NodeState
calcNodeState limit _pidAlive (AnsweredTip tip)
    | tipAge tip <= limit = NodeOk
    | otherwise = NodeStalled
calcNodeState _limit _pidAlive AnsweredNoBlocks = NodeStalled
calcNodeState _limit pidAlive (NoAnswer _)
    | pidAlive == Just False = NodeDown
    | otherwise = NodeUnreachable

-- | The rule for the best tip: the newest one, which is the one with the
-- highest slot. The ages cannot tell: each age is measured when its node
-- answered, and the nodes answer at different times.
newestTip :: [TipInfo] -> Maybe TipInfo
newestTip = fmap (maximumBy (comparing tipSlot)) . nonEmpty

-- | How many blocks each tip is behind the tip with the most blocks: how many
-- blocks its node is missing. A node without a tip has no number.
blocksBehind :: [Maybe TipInfo] -> [Maybe Word64]
blocksBehind tips = map (fmap behind) tips
  where
    most = maximum (0 : [unBlockNo (tipBlockNo tip) | Just tip <- tips])
    behind tip = most - unBlockNo (tipBlockNo tip)

-- | The rule for the node that the others are compared with, to find forks:
-- the one with the most blocks, or the first of them when several have as
-- many and the same tip. 'Nothing' when no node has a tip, or when the nodes
-- with the most blocks do not have the same tip ('competingTips'): then no
-- chain is longer than the others.
forkReference :: [(a, Maybe TipInfo)] -> Maybe (a, TipInfo)
forkReference nodes
  | null (competingTips nodes) = foldl pick Nothing [ (node, tip) | (node, Just tip) <- nodes ]
  | otherwise = Nothing
  where
    pick (Just best) next
      | tipBlockNo (snd next) <= tipBlockNo (snd best) = Just best
    pick _ next = Just next

-- | The nodes with the most blocks, when they do not all have the same tip:
-- their chains are as long as each other. Empty when the nodes with the most
-- blocks have the same tip.
competingTips :: [(a, Maybe TipInfo)] -> [(a, TipInfo)]
competingTips nodes =
  case [ (node, tip) | (node, Just tip) <- nodes, tipBlockNo tip == most ] of
    top@((_, tip) : others) | any ((/= tipHash tip) . tipHash . snd) others -> top
    _ -> []
  where
    most = maximum (BlockNo 0 : [ tipBlockNo tip | (_, Just tip) <- nodes ])

-- | The rule for forks, from the reference node's answers ('askOnChain'):
-- first about its own tip, then about the tip of each node ('Nothing' for a
-- node without a tip). When its own tip is on its chain, the answers about the
-- nodes are the result: 'Just True' for a node on the reference chain,
-- 'Just False' for a node on a fork. Otherwise every node is unknown
-- ('Nothing'): the reference node did not answer, or it switched to another
-- chain after it told its tip, so its answers are about another chain.
onReferenceChain :: [Maybe TipInfo] -> Maybe [Maybe Bool] -> [Maybe Bool]
onReferenceChain _ (Just (Just True : answers)) = answers
onReferenceChain tips _ = map (const Nothing) tips

-- | The point of the chain that a tip is at.
tipPoint :: TipInfo -> ChainPoint
tipPoint tip = ChainPoint (tipSlot tip) (tipHash tip)

-- | The 'StatusReport' when there is no manifest, with a hint about why.
noTestnetReport :: FilePath -> IO StatusReport
noTestnetReport outputDir = do
  now <- getCurrentTime
  dirExists <- doesDirectoryExist outputDir
  hasGenesis <- doesFileExist $ outputDir </> defaultGenesisFilepath ShelleyEra
  let explanation
        | not dirExists = DirMissing
        | hasGenesis = NotReady
        | otherwise = NotATestnetDir
  pure StatusReport
         { reportOutputDir = outputDir
         , reportCheckedAt = now
         , reportStatus = NoTestnet
         , reportBestTip = Nothing
         , reportNodes = []
         , reportProblemExplanation = Just explanation
         , reportChain = Nothing
         , reportReferenceNode = Nothing
         }

-- | Render a 'StatusReport' in a human readable way.
renderStatusReportHumanReadable :: StatusReport -> Doc ann
renderStatusReportHumanReadable
  StatusReport
    { reportStatus = status
    , reportBestTip = bestTip
    , reportNodes = nodes
    , reportOutputDir = outputDir
    , reportProblemExplanation = problemExplanation
    , reportChain = chain
    , reportReferenceNode = referenceNode
    } =
  pretty ("Network: " <> summary status) <> hardline <> chainLine <> tieLine <> forkLine <> details <> hardline <> errors
  where
    notOk = length $ filter ((/= NodeOk) . probeNodeState) nodes

    seconds :: NominalDiffTime -> String
    seconds s = printf "%.1fs" (realToFrac s :: Double)

    summary :: NetworkStatus -> String
    summary NetworkRunning =
      "RUNNING - chain is producing blocks"
        <> foldMap
             ( \TipInfo
                 { tipSlot = slotNo
                 , tipBlockNo = blockNo
                 , tipAge = age
                 } -> " (tip: slot "
                      <> show (unSlotNo slotNo)
                      <> ", block "
                      <> show (unBlockNo blockNo)
                      <> ", "
                      <> seconds age
                      <> " old)"
                )
                bestTip
    summary NetworkDegraded =
      "DEGRADED - chain is producing blocks, but "
        <> show notOk
        <> " of "
        <> show (length nodes)
        <> (if notOk == 1 then " nodes is" else " nodes are")
        <> " not ok"
    summary NetworkStalled =
      "STALLED - chain is not producing blocks"
        <> case bestTip of
             Just t -> " (tip is " <> seconds (tipAge t) <> " old)"
             _ -> " (no node has a block yet)"
    summary NetworkStopped = "STOPPED - no node answers"
    summary NoTestnet = "NO-TESTNET - no " <> defaultManifestFile <> " in " <> outputDir

    chainLine :: Doc ann
    chainLine =
      foldMap
        ( \ChainInfo
            { chainEra = era
            , chainEpoch = epoch
            , chainSlotInEpoch = inEpoch
            , chainEpochSize = size
            } -> pretty ( "Chain: era " <> anyEraToString era
                            <> ", epoch " <> show (unEpochNo epoch)
                            <> ", slot " <> show inEpoch
                            <> " of " <> show (unEpochSize size)
                        )
                   <> hardline
        )
        chain

    tieLine :: Doc ann
    tieLine =
      case competingTips [ (probeNodeName node, probeNodeTipInfo node) | node <- nodes ] of
        competing@((_, tip) : _) ->
          pretty ( "Fork: " <> nameList (map fst competing)
                     <> " have the most blocks (" <> show (unBlockNo (tipBlockNo tip)) <> ") but not the same tip"
                 )
            <> hardline
        [] -> mempty

    forkLine :: Doc ann
    forkLine =
      case ( referenceNode
           , [ probeNodeName node | node <- nodes, probeOnLongestChain node == Just False ]
           ) of
        (Just reference, offChain@(_ : _)) ->
          pretty ( "Fork: " <> nameList offChain
                     <> (if length offChain == 1 then " is" else " are")
                     <> " not on the chain of " <> reference <> ", which has the most blocks"
                 )
            <> hardline
        _ -> mempty

    -- "node1", "node1 and node2", or "node1, node2, and node3".
    nameList :: [String] -> String
    nameList names =
      case reverse names of
        [] -> ""
        [one] -> one
        [b, a] -> a <> " and " <> b
        lastName : others -> intercalate ", " (reverse others) <> ", and " <> lastName

    details :: Doc ann
    details =
      case status of
        NoTestnet -> "No testnet" <> maybe "" (\x -> softline <> parens (explain x)) problemExplanation
        _ -> renderTable $
               ["NODE", "ROLE", "STATE", "PID", "TIP SLOT", "TIP BLOCK", "TIP AGE", "BEHIND", "MEMPOOL"]
                 : [ [ nodeName
                     , case nodeRole of
                         RoleSpo -> "spo"
                         RoleRelay -> "relay"
                     , case nodeState of
                         NodeOk -> "ok"
                         NodeStalled -> "stalled"
                         NodeUnreachable -> "unreachable"
                         NodeDown -> "down"
                     , maybe "-" show mNodePid
                     ] <> case mNodeTipInfo of
                            Nothing -> ["-", "-", "-"]
                            Just ( TipInfo
                                     { tipSlot = slot
                                     , tipBlockNo = blockNo
                                     , tipAge = age
                                     }
                                 ) -> [ show $ unSlotNo slot
                                      , show $ unBlockNo blockNo
                                      , seconds age
                                      ]
                       <> [maybe "-" show mBlocksBehind, maybe "-" mempoolCell mMempool]
                    | NodeProbeResult
                        { probeNodeName = nodeName
                        , probeNodeRole = nodeRole
                        , probePid = mNodePid
                        , probeNodeState = nodeState
                        , probeNodeTipInfo = mNodeTipInfo
                        , probeBlocksBehind = mBlocksBehind
                        , probeMempool = mMempool
                        }
                      <- nodes
                   ]

    mempoolCell :: MempoolInfo -> String
    mempoolCell
      MempoolInfo
        { mempoolTxs = txs
        , mempoolBytes = bytes
        , mempoolCapacityBytes = capacity
        } = show txs <> " tx, " <> show bytes <> "/" <> show capacity <> " B"

    -- The directory is one word: a line can break around it, never inside it.
    explain :: NoTestnetReason -> Doc ann
    explain DirMissing = reflow "The directory" <> softline <> pretty outputDir <> softline <> reflow "does not exist."
    explain NotReady = reflow "Genesis files exist, but no manifest: the testnet is still starting or it never became ready."
    explain NotATestnetDir = pretty outputDir <> softline <> reflow "is not a testnet output directory."

    -- The log paths are normalised, so that on Windows they use only '\',
    -- also with the default directory "./testnet".
    errors :: Doc ann
    errors = mconcat
      [ pretty ( nodeName <> ": " <> err
                   <> " (logs: " <> normalise (outputDir </> stdoutFile) <> ", " <> normalise (outputDir </> stderrFile) <> ")"
               )
          <> hardline
      | NodeProbeResult
          { probeNodeName = nodeName
          , probeError = Just err
          , probeStdoutFile = stdoutFile
          , probeStderrFile = stderrFile
          }
        <- nodes
      ]

-- | Render rows of cells as a table, with a border around every cell.
renderTable :: [[String]] -> Doc ann
renderTable rows =
  hLine
    <> hardline
    <> concatWith (\x y -> x <> hardline <> y)
         (map (\row ->
                pretty (T.concat ("|" : [ " " <> pad width cell <> " |" | (cell, width) <- zip row widths ]))
                  <> hardline
                  <> hLine
              ) rows)
  where
    hLine :: Doc ann
    hLine = pretty $ T.concat ("+" : [ "-" <> T.replicate w "-" <> "-+" | w <- widths ])

    widths :: [Int]
    widths = map (maximum . map (length . sanitize)) (transpose rows)

    pad :: Int -> String -> Text
    pad w s = let ss = sanitize s in T.pack ss <> T.replicate (w - length ss) " "

    sanitize :: String -> String
    sanitize = unwords . lines . filter (/= '\r')
