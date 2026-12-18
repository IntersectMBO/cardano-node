{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Testnet.Start.Cardano
  ( CardanoTestnetCliOptions(..)
  , NoUserProvidedEnvOptions(..)
  , StartFromEnvOptions(..)
  , TestnetCreationOptions(..)
  , TestnetRuntimeOptions(..)
  , TestnetEnvOptions(..)
  , TestnetNodesWithOptions(..)
  , NodeWithOptions(..)
  , cardanoDefaultTestnetNodesWithOptions

  , TestnetRuntime (..)

  , cardanoTestnet
  , createAndRunTestnet
  , createTestnetEnv
  , getDefaultAlonzoGenesis
  , getDefaultShelleyGenesis
  , readNodesWithOptionsFromEnv
  , retryOnAddressInUseError

  , liftToIntegration
  ) where


import           Cardano.Api
import           Cardano.Api.Byron (GenesisData (..))
import qualified Cardano.Api.Byron as Byron

import           Cardano.Configuration.Edit (configurationDocumentFromValue,
                   configurationDocumentValue, readConfigurationDocument,
                   writeConfigurationDocument)
import           Cardano.Network.Diffusion.Topology (CardanoNetworkTopology)
import           Cardano.Node.Configuration.NodeAddress (PortNumber)
import           Cardano.Node.Configuration.TopologyP2P ()
import           Cardano.Node.Testnet.Paths (defaultConfigFile, defaultNodeEnvFile,
                   defaultNodeTopologyFile, defaultNodesDataDir, defaultPortFile,
                   defaultUtxoAddrPath)
import           Cardano.Prelude (NonEmpty ((:|)), canonicalEncodePretty, readMaybe)
import           Cardano.Tracer.Configuration (LogFormat (..))
import           Ouroboros.Network.PeerSelection.RelayAccessPoint (RelayAccessPoint (..))

import           Prelude hiding (lines)

import           Control.Concurrent (myThreadId, threadDelay)
import           Control.Exception (IOException)
import           Control.Monad (forM, forM_, guard, replicateM, unless, when)
import           Control.Monad.Catch
import           Control.Monad.Trans.Maybe (runMaybeT)
import           Control.Monad.Trans.Resource (MonadResource, getInternalState)
import           Data.Aeson as Aeson
import qualified Data.Aeson.Encode.Pretty as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LBS
import           Data.Default.Class ()
import           Data.Either
import           Data.Functor
import           Data.IP (IP)
import           Data.List (sort, stripPrefix, uncons)
import qualified Data.List.NonEmpty as NEL
import qualified Data.Map as Map
import           Data.Maybe (catMaybes, mapMaybe)
import           Data.MonoTraversable (Element, MonoFunctor, omap)
import qualified Data.Set as Set
import qualified Data.Text as Text
import           Data.Time (diffUTCTime)
import           Data.Time.Clock (NominalDiffTime)
import qualified Data.Time.Clock as DTC
import qualified Data.Yaml as Yaml
import           GHC.Exts (fromList)
import           GHC.Stack
import qualified System.Directory as IO
import           System.FilePath (dropExtension, (</>))
import qualified System.Process as Process

import           Testnet.CardanoTracer (CardanoTracerConf (..), CardanoTracerRuntime (..),
                   startCardanoTracer)
import           Testnet.ChainWatchdog (chainForecastHorizon, chainStallWatchdog, stderrTracer)
import           Testnet.Components.Configuration
import qualified Testnet.Defaults as Defaults
import           Testnet.Filepath
import           Testnet.Manifest (buildManifest, removeStaleManifest, writeManifest)
import           Testnet.Orphans ()
import qualified Testnet.Ping as Ping
import           Testnet.Process.RunIO (execCli', execCli_, liftIOAnnotated, mkExecConfig)
import           Testnet.Property.Assert (assertExpectedSposInLedgerState)
import           Testnet.Runtime as TR
import           Testnet.Signal (interruptNodesOnSigINT)
import           Testnet.Start.Types
import           Testnet.Types as TR hiding (shelleyGenesis)

import qualified Hedgehog.Extras as H
import           Hedgehog.Extras.Stock (sprocketSystemName)
import qualified Hedgehog.Extras.Stock.IO.Network.Port as H
import           Hedgehog.Extras.Stock.IO.Network.Sprocket (sprocketArgumentName)
import           Hedgehog.Internal.Property (failException)

import           RIO (MonadUnliftIO, RIO (..), runRIO, throwString, timeout)
import           RIO.Orphans (ResourceMap)
import           RIO.State (put)
import           UnliftIO.Async
import           UnliftIO.Exception (stringException)


liftToIntegration :: HasCallStack => RIO ResourceMap a -> H.Integration a
liftToIntegration r =  do
   rMap <- lift $ lift getInternalState
   catch @_ @SomeException (runRIO rMap r) (withFrozenCallStack $ failException . toException . stringException . displayException)

createTestnetEnv :: ()
  => HasCallStack
  => MonadIO m
  => MonadThrow m
  => MonadFail m
  => TestnetCreationOptions
  -> Conf
  -> m ()
createTestnetEnv
  creationOptions@TestnetCreationOptions
    { creationEra=asbe
    , creationNodes=TestnetNodesWithOptions{optSpoNodes, optRelayNodes}
    }
  Conf
    { tempAbsPath=TmpAbsolutePath tmpAbsPath
    } = do

  -- Fresh-run rule: delete any manifest a previous run left in this directory,
  -- first thing, so a script waiting for the file can never read stale data —
  -- even if environment creation fails below.  Every entry point that creates
  -- an environment goes through here; 'cardanoTestnet' covers the reuse of an
  -- already-created environment.
  liftIOAnnotated $ removeStaleManifest tmpAbsPath

  AnyShelleyBasedEra sbe <- pure asbe

  _ <- createSPOGenesisAndFiles
    creationOptions
    (TmpAbsolutePath tmpAbsPath)

  -- The node configuration, with the hashes of the genesis files just created
  writeConfiguration (tmpAbsPath </> defaultConfigFile) sbe

  let allNodes = NEL.toList optSpoNodes ++ optRelayNodes
      numberedNodes = zip [1..] allNodes
      nodeIds = map fst numberedNodes

  portNumbers <- forM numberedNodes
    (\(i, _nodeOption) -> (i,) <$> H.randomPort testnetDefaultIpv4Address)

  let portNumbersMap = Map.fromList portNumbers

  -- Create network topology, write port files, and write env files for custom binaries
  forM_ numberedNodes $ \(i, nodeOption) -> do
    let nodeDataDir = tmpAbsPath </> Defaults.defaultNodeDataDir i
    liftIOAnnotated $ IO.createDirectoryIfMissing True nodeDataDir

    -- Write port file
    case Map.lookup i portNumbersMap of
      Just port -> liftIOAnnotated $ writeFile (tmpAbsPath </> defaultPortFile i) (show port)
      Nothing -> throwString $ "Port not found for node " <> show i

    producers <- mapM (idToRemoteAddressP2P portNumbersMap) $ NodeId <$> filter (/= i) nodeIds
    let topology = Defaults.defaultP2PTopology producers
    liftIOAnnotated . LBS.writeFile (tmpAbsPath </> defaultNodeTopologyFile (Defaults.defaultNodeName i)) $ A.encodePretty topology

    -- Write env file for nodes with custom binaries
    forM_ (nodeBin nodeOption) $ \bin -> do
        absBin <- liftIOAnnotated $ IO.makeAbsolute bin
        version <- getNodeVersion absBin
        let envFile = tmpAbsPath </> defaultNodeEnvFile i
            nodeEnv = NodeEnv { nodeBinary = absBin, nodeVersion = version }
        liftIOAnnotated $ Yaml.encodeFile envFile nodeEnv

-- | Starts a number of nodes, as given by the first argument. You can either:
--
-- 1. Pass a value 'UserProvidedNodeOptions filepath' to specify your own node configuration file.
--    In this case, only 1 node will be started (TODO: allow an arbitrary number of nodes to be started)
-- 2. Pass value 'NoUserProvidedData' to leave this function to generate the node configuration file.
--    In this, one SPO node will be started, as well as two relay nodes.
--
-- No matter the scenario above, this function setups a number of credentials and nodes (SPOs and relays), like this:
--
-- > ├── byron-gen-command
-- > │   └── genesis-keys.00{0,1,2}.key
-- > ├── delegate-keys
-- > │   ├── delegate{1,2,3}
-- > │   │   ├── kes.{skey,vkey}
-- > │   │   ├── key.{skey,vkey}
-- > │   │   ├── opcert.{cert,counter}
-- > │   │   └── vrf.{skey,vkey}
-- > │   └── README.md
-- > ├── drep-keys
-- > │   ├── drep{1,2,3}
-- > │   │   └── drep.{skey,vkey}
-- > │   └── README.md
-- > ├── genesis-keys
-- > │   ├── genesis{1,2,3}
-- > │   │   └── key.{skey,vkey}
-- > │   └── README.md
-- > ├── logs
-- > │   ├── node{1,2,3}
-- > │   │   ├── node.pid
-- > |   |   └── {stderr,stdout}.log
-- > │   ├── ledger-epoch-state-diffs.log
-- > │   ├── ledger-epoch-state.log
-- > │   ├── node-20241010121635.log
-- > │   └── node.log -> node-20241010121635.log
-- > ├── node-data
-- > │   ├── node{1,2,3}
-- > │   │   ├── db
-- > │   │   │   └── <node database files>
-- > │   │   ├── port
-- > │   │   └── topology.json
-- > ├── pools-keys
-- > │   ├── pool1
-- > │   │   ├── byron-delegate.key
-- > │   │   ├── byron-delegation.cert
-- > │   │   ├── cold.{skey,vkey}
-- > │   │   ├── kes.{skey,vkey}
-- > │   │   ├── opcert.{cert,counter}
-- > │   │   ├── staking-reward.{skey,vkey}
-- > │   │   └── vrf.{skey,vkey}
-- > │   └── README.md
-- > ├── socket
-- > │   ├── node{1,2,3}
-- > │   │   └── sock
-- > ├── stake-delegators
-- > │   ├── delegator{1,2,3}
-- > │   │   ├── payment.{skey,vkey}
-- > │   │   └── staking.{skey,vkey}
-- > ├── utxo-keys
-- > │   ├── utxo{1,2,3}
-- > │   │   └── utxo.{addr,skey,vkey}
-- > │   └── README.md
-- > ├── {alonzo,byron,conway,shelley}-genesis.json
-- > ├── configuration.json
-- > ├── current-stake-pools.json
-- > └── module
cardanoTestnet
  :: (HasCallStack)
  => MonadUnliftIO m
  => MonadResource m
  => MonadCatch m
  => MonadFail m
  => TestnetNodesWithOptions -- ^ The nodes to start
  -> TestnetRuntimeOptions -- ^ Runtime options
  -> Conf -- ^ Path to the test sandbox
  -> m TestnetRuntime
cardanoTestnet
  TestnetNodesWithOptions{optSpoNodes=cardanoSpoNodes, optRelayNodes=cardanoRelayNodes}
  TestnetRuntimeOptions
    { runtimeEnableNewEpochStateLogging=enableNewEpochStateLogging
    , runtimeEnableRpc=cardanoEnableRpc
    , runtimeEnableTracer=cardanoEnableTracer
    , runtimeKESSource=cardanoKESSource
    , runtimeEnableChainStallWatchdog=enableChainStallWatchdog
    , runtimeEnableReadinessChecks=enableReadinessChecks
    }
  Conf
    { tempAbsPath=TmpAbsolutePath tmpAbsPath
    , updateTimestamps
    } = do
  -- Remove stale manifest from any previous run (fresh-run rule)
  liftIOAnnotated $ removeStaleManifest tmpAbsPath

  let nPools = NumPools $ NEL.length cardanoSpoNodes
      allNodes = map (True,) (NEL.toList cardanoSpoNodes) ++ map (False,) cardanoRelayNodes
      nodeConfigFile = tmpAbsPath </> defaultConfigFile
      byronGenesisFile = tmpAbsPath </> "byron-genesis.json"
      shelleyGenesisFile = tmpAbsPath </> "shelley-genesis.json"

  sBytes <- liftIOAnnotated (LBS.readFile shelleyGenesisFile)
  initialShelleyGenesis@ShelleyGenesis{sgNetworkMagic}
    <- case eitherDecode sBytes of
          Right sg -> return sg
          Left err -> throwString $ "Could not decode shelley genesis file: " <> shelleyGenesisFile <> " Error: " <> err
  let testnetMagic :: Int = fromIntegral sgNetworkMagic

  -- Optionally start a cardano-tracer, and remember the socket that the nodes
  -- should connect to. The tracer's lifetime is tied to the surrounding
  -- 'MonadResource' scope, and it is additionally interrupted on SIGINT
  -- alongside the nodes (see 'interruptNodesOnSigINT' below).
  mTracer <- case cardanoEnableTracer of
    TraceDisabled -> pure Nothing
    TraceEnabled ip mport -> do
      tracerRuntime <- startCardanoTracer $ CardanoTracerConf
        { tempAbsPath = tmpAbsPath
        , prometheusIP = ip
        , prometheusPort = mport
        , testnetMagic = testnetMagic
        , logFormat = ForMachine
        }
      Ping.waitForSprocket 120 0.2 (tracerSprocket tracerRuntime) >>= \case
        Left err -> throwString $ "Sprocket of cardano-tracer did not come up after 120s: " <> show err
        Right _ -> pure ()
      pure $ Just tracerRuntime



  wallets <- forM [1..3] $ \idx -> do
    let utxoKeys@KeyPair{verificationKey} = makePathsAbsolute $ Defaults.defaultUtxoKeys idx
    let paymentAddrFile = tmpAbsPath </> defaultUtxoAddrPath idx

    execCli_
      [ "latest", "address", "build"
      , "--payment-verification-key-file", unFile verificationKey
      , "--testnet-magic", show testnetMagic
      , "--out-file", paymentAddrFile
      ]

    paymentAddr <- liftIOAnnotated $ readFile paymentAddrFile

    pure $ PaymentKeyInfo
      { paymentKeyInfoPair = utxoKeys
      , paymentKeyInfoAddr = Text.pack paymentAddr
      }

  -- Read port numbers from disk (written by createTestnetEnv)
  portNumbers <- forM (zip [1..] allNodes) $ \(i, _) -> do
    let portPath = tmpAbsPath </> defaultPortFile i
    portStr <- liftIOAnnotated $ readFile portPath
    let port = read portStr :: PortNumber
    let topologyPath = tmpAbsPath </> defaultNodeTopologyFile (Defaults.defaultNodeName i)
    tBytes <- liftIOAnnotated $ LBS.readFile topologyPath
    case eitherDecode tBytes of
      Right (abstractTopology :: CardanoNetworkTopology) -> do
        liftIOAnnotated $ LBS.writeFile topologyPath $ encode abstractTopology
      Left e -> do
        -- There can be multiple reasons for why both decodings have failed.
        -- Here we assume, very optimistically, that the user has already
        -- instantiated it with a concrete topology file.
        liftIOAnnotated . putStrLn $ "Could not decode topology file: " <> topologyPath <> ". This may be okay. Reason for decoding failure is:\n" ++ e
    pure (i, port)

  -- If necessary, update the time stamps in Byron and Shelley Genesis files.
  -- This is a QoL feature so that users who edit their configuration files don't
  -- have to manually set up the start times themselves.
  -- The returned genesis is the one actually in effect (updated or not), so
  -- everything below (forecast horizon, watchdog, manifest) uses it directly
  -- instead of re-reading the file.
  shelleyGenesis <-
    if updateTimestamps == UpdateTimestamps
      then do
        currentTime <- liftIOAnnotated DTC.getCurrentTime
        let startTime = DTC.addUTCTime (fromIntegral startTimeOffsetSeconds) currentTime

        -- Update start time in Byron genesis file
        eByron <- runExceptT $ Byron.readGenesisData byronGenesisFile
        (byronGenesis', _byronHash) <-
          case eByron of
            Right bg -> return bg
            Left err -> throwString $ "Could not read byron genesis data from file: " <> byronGenesisFile <> " Error: " <> show err
        let byronGenesis = byronGenesis'{gdStartTime = startTime}
        liftIOAnnotated . LBS.writeFile  byronGenesisFile $ canonicalEncodePretty byronGenesis

        -- Update start time in Shelley genesis file (which has been read already)
        let shelleyGenesis' = initialShelleyGenesis{sgSystemStart = startTime}
        liftIOAnnotated . LBS.writeFile shelleyGenesisFile $ A.encodePretty shelleyGenesis'
        pure shelleyGenesis'
      else pure initialShelleyGenesis

  -- Bring the genesis hashes in the node configuration in line with the genesis
  -- files: the start times may just have been updated, and the files may have
  -- been changed since the environment was created.
  refreshConfigurationHashes nodeConfigFile

  -- With a cardano-tracer, the nodes run on a copy of the configuration that
  -- forwards their traces to it.
  nodeConfigFile' <- case mTracer of
    Nothing -> pure nodeConfigFile
    Just _ -> liftIOAnnotated $ enableTraceForwarding nodeConfigFile

  let portNumbersMap = Map.fromList portNumbers

  rpcPortsMap <- case cardanoEnableRpc of
    RpcEnabledHttp RpcHttpOptions{rpcHttpListenPortBase = Just base}
      -- Compute in Integer and narrow only after the check: PortNumber's Num is Word16 and
      -- silently wraps, so 'base + numNodes - 1' could otherwise overflow undetected.
      | lastPort > 65_535 ->
          throwString $ "gRPC port base " <> show base <> " plus " <> show numNodes <> " testnet node(s) would exceed the maximum port number (65535)"
      | otherwise -> pure . fromList . zip [1..] $ [base .. fromIntegral lastPort]
      where
        numNodes = length allNodes
        lastPort = toInteger base + toInteger numNodes - 1
    RpcEnabledHttp RpcHttpOptions{rpcHttpListenPortBase = Nothing, rpcHttpListenAddress} -> do
      ports <- pickDistinctRandomPorts (fromList $ Map.elems portNumbersMap) rpcHttpListenAddress (length allNodes)
      pure . fromList $ zip [1..] ports
    _ -> pure Map.empty

  (mKesAgents, eTestnetNodes) <- fmap unzip . forConcurrently (zip [1..] allNodes) $ \(i, (isSpo, nodeWithOptions)) -> do
    port <- case Map.lookup i portNumbersMap of
      Just p -> pure p
      Nothing -> throwString $ "Port not found for node " <> show i
    let nodeName = Defaults.defaultNodeName i
        nodeDataDir = tmpAbsPath </> Defaults.defaultNodeDataDir i
    (mKeys, spoNodeCliArgs, mKesAgent) <- if not isSpo then pure (Nothing, [], Nothing) else do
      -- depending on testnet configuration, either start a 'kes-agent' or use a key from disk
      (kesSourceCliArg, mKesAgent) <-
        case cardanoKESSource of
          UseKesKeyFile -> pure (["--shelley-kes-key", tmpAbsPath </> Defaults.defaultSpoKesSKeyFp i], Nothing)
          UseKesSocket -> do
            -- wait startTimeOffsetSeconds so that the startTime from shelly-genesis.json is not in the future,
            -- as otherwise we will trigger an underflow in kes-agent with a negative time difference.
            liftIOAnnotated $ threadDelay (startTimeOffsetSeconds * 1_000_000)
            kesAgent <- runExceptT $
              initAndStartKesAgent (TmpAbsolutePath tmpAbsPath) nodeName
                TestnetKesAgentArgs{ tkaaShelleyGenesisFile = shelleyGenesisFile
                                   , tkaaColdVKeyFile = tmpAbsPath </> Defaults.defaultSpoColdVKeyFp i
                                   , tkaaColdSKeyFile = tmpAbsPath </> Defaults.defaultSpoColdSKeyFp i
                                   , tkaaKesVKeyFile = tmpAbsPath </> Defaults.defaultSpoKesVKeyFp i
                                   , tkaaOpcertCounterFile = tmpAbsPath </> Defaults.defaultSpoOpcertCounterFp i
                                   , tkaaOpcertFile = tmpAbsPath </> Defaults.defaultSpoOpcertCertFp i
                                   }
            case kesAgent of
              Left e -> do
                -- TODO: fail if could not start KES agent
                liftIOAnnotated . putStrLn $ "Could not start KES agent: " <> show e
                pure (["--shelley-kes-key", tmpAbsPath </> Defaults.defaultSpoKesSKeyFp i], Nothing)
              Right (TestnetKesAgent{kesAgentServiceSprocket, kesAgentProcessHandle}) ->
                pure (["--shelley-kes-agent-socket", sprocketSystemName kesAgentServiceSprocket], Just kesAgentProcessHandle)
      let shelleyCliArgs = [ "--shelley-vrf-key", unFile $ signingKey poolNodeKeysVrf
                           , "--shelley-operational-certificate", tmpAbsPath </> Defaults.defaultSpoOpcertCertFp i
                           ]
          byronCliArgs = [ "--byron-delegation-certificate", tmpAbsPath </> Defaults.defaultSpoByronDelegationCertFp i
                         , "--byron-signing-key", tmpAbsPath </> Defaults.defaultSpoByronDelegateKeyFp i
                         ]
          keys@SpoNodeKeys{poolNodeKeysVrf} = mkTestnetNodeKeyPaths i
      pure (Just keys, kesSourceCliArg <> shelleyCliArgs <> byronCliArgs, mKesAgent)

    (mRpcHttpEndpoint, grpcArgs) <- case cardanoEnableRpc of
      RpcDisabled -> pure (Nothing, [])
      RpcEnabledUnixSocket -> pure (Nothing, ["--grpc-enable"])
      RpcEnabledHttp RpcHttpOptions{rpcHttpListenAddress} -> do
        rpcPort <- maybe (throwString $ "gRPC port not found for node " <> show i) pure $ Map.lookup i rpcPortsMap
        let endpoint = NodeRpcHttp rpcHttpListenAddress rpcPort
        pure
          ( Just endpoint
          , ["--grpc-enable", "--grpc-listen-address", show rpcHttpListenAddress, "--grpc-listen-port", show rpcPort]
          )

    eRuntime <- runExceptT . retryOnAddressInUseError $
      startNode (TmpAbsolutePath tmpAbsPath) nodeName testnetDefaultIpv4Address port testnetMagic (nodeBin nodeWithOptions) $
        [ "run"
        , "--config", nodeConfigFile'
        , "--topology", tmpAbsPath </> defaultNodeTopologyFile nodeName
        , "--database-path", nodeDataDir </> "db"
        ]
        <> spoNodeCliArgs
        <> nodeExtraCliArgs nodeWithOptions
        <> grpcArgs
        <> maybe [] (\rt -> ["--tracer-socket-path-connect", sprocketArgumentName (tracerSprocket rt)]) mTracer

    -- cardano-node swallows a gRPC HTTP bind failure silently (no stderr, exit 0), so a
    -- successfully-started node can still have a dead endpoint; probe it before trusting it.
    when (isRight eRuntime) $
      forM_ mRpcHttpEndpoint $ \case
        NodeRpcUnixSocket{} -> pure () -- readiness covered by the sprocket wait
        NodeRpcHttp ip rpcHttpPort ->
          Ping.waitForTcpPort 120 0.2 ip rpcHttpPort >>=
            either
              (const . throwString $ mconcat
                [ "gRPC HTTP endpoint of ", nodeName
                , " did not come up on ", show ip, ":", show rpcHttpPort
                , " - port collision?"
                ])
              pure

    pure . (mKesAgent,) $ eRuntime <&> \rt -> rt
      { poolKeys = mKeys
      , nodeRpcEndpoint = case cardanoEnableRpc of
          RpcDisabled -> Nothing
          RpcEnabledUnixSocket -> Just . NodeRpcUnixSocket $ nodeRpcSocketPath rt
          RpcEnabledHttp _ -> mRpcHttpEndpoint
      }

  let (failedNodes, startedNodes) = partitionEithers eTestnetNodes
  unless (null failedNodes) $ do
    throwString $ "Some nodes failed to start:\n" ++ show (vsep $ prettyError <$> failedNodes)

  testnetNodes' <- maybe (throwString "cardanoTestnet: no testnet nodes were configured") pure $
    NEL.nonEmpty startedNodes

  -- Interrupt cardano nodes (and the cardano-tracer and kes-agents, if any)
  -- when the main process is interrupted
  liftIOAnnotated $ interruptNodesOnSigINT (maybe [] (pure . tracerHandle) mTracer <> catMaybes mKesAgents) testnetNodes'

  -- Make sure that all nodes are healthy by waiting for a chain extension.
  -- The deadline covers the worst case in which the chain can still start: genesis start
  -- time lies at most 'startTimeOffsetSeconds' in the future, and the first block must
  -- appear within the forecast horizon after it (see 'chainForecastHorizon'), plus
  -- 'startupDetectionMarginSeconds'.
  let startupHorizon = chainForecastHorizon shelleyGenesis
      startupBlockTimeout =
        startTimeOffsetSeconds + ceiling startupHorizon + startupDetectionMarginSeconds
  when (enableReadinessChecks == ReadinessChecksEnabled) $
    mapConcurrently_ (waitForBlockThrow startupHorizon startupBlockTimeout (File nodeConfigFile')) testnetNodes'

  let runtime = TestnetRuntime
        { configurationFile = File nodeConfigFile'
        , shelleyGenesisFile = tmpAbsPath </> Defaults.defaultGenesisFilepath ShelleyEra
        , testnetMagic
        , testnetNodes=testnetNodes'
        , wallets
        , delegators = []
        , prometheusPort = fmap (\CardanoTracerRuntime{prometheusPort} -> prometheusPort) mTracer
        }

  -- The chain can also stall irrecoverably later, at any point of the test, if an
  -- overloaded machine starves the nodes of CPU for longer than the forecast horizon.
  -- So watch the chain in the background and fail the test with a diagnosis
  -- as soon as a stall is provable.
  when (enableChainStallWatchdog == ChainStallWatchdogEnabled) $ do
    testThread <- liftIOAnnotated myThreadId
    void . asyncRegister_ $
      chainStallWatchdog stderrTracer shelleyGenesis
        (testnetNodeConnectionInfo testnetMagic (NEL.head testnetNodes'))
        (nodeProcessHandle <$> testnetNodes') testThread

  let tempBaseAbsPath = makeTmpBaseAbsPath $ TmpAbsolutePath tmpAbsPath

  execConfig <- mkExecConfig tempBaseAbsPath (NEL.head $ testnetSprockets runtime) testnetMagic

  when (enableReadinessChecks == ReadinessChecksEnabled) $ forM_ wallets $ \wallet -> do

    execCli' execConfig
      [ "latest", "query", "utxo"
      , "--address", Text.unpack $ paymentKeyInfoAddr wallet
      , "--cardano-mode"
      ]

  let stakePoolsFp = tmpAbsPath </> "current-stake-pools.json"

  when (enableReadinessChecks == ReadinessChecksEnabled) $
    assertExpectedSposInLedgerState stakePoolsFp nPools execConfig

  when (enableNewEpochStateLogging == NewEpochStateLoggingEnabled) $
    TR.startLedgerNewEpochStateLogging runtime tempBaseAbsPath

  -- Build and atomically write the manifest.  The file appearing is the
  -- ready signal — it is written only after all readiness checks pass, as
  -- the very last step: nothing that can fail runs after it.
  when (enableReadinessChecks == ReadinessChecksEnabled) $ do
    manifest <- liftIOAnnotated $
      buildManifest tmpAbsPath runtime (AnyCardanoEra (toCardanoEra Defaults.defaultEra)) (sgSystemStart shelleyGenesis)
    liftIOAnnotated $ writeManifest tmpAbsPath manifest

  pure runtime
  where
    -- TODO: This should come from the configuration!
    makePathsAbsolute :: (Element a ~ FilePath, MonoFunctor a) => a -> a
    makePathsAbsolute = omap (tmpAbsPath </>)
    mkTestnetNodeKeyPaths :: Int -> SpoNodeKeys
    mkTestnetNodeKeyPaths n = makePathsAbsolute $ Defaults.defaultSpoKeys n

    -- wait for new blocks or throw an exception if there are none in the timeout period
    waitForBlockThrow :: MonadUnliftIO m
                      => MonadCatch m
                      => DTC.NominalDiffTime -- ^ the chain's forecast horizon, for diagnostics
                      -> Int -- ^ timeout in seconds
                      -> NodeConfigFile 'In
                      -> TestnetNode
                      -> m ()
    waitForBlockThrow horizon timeoutSeconds nodeConfigFile node@TestnetNode{nodeName} = do
      fs <- liftIO $ mkNodeConfigFs nodeConfigFile
      result <- timeout (timeoutSeconds * 1_000_000) $
        runExceptT . foldEpochState
          fs
          nodeConfigFile
          (nodeSocketPath node)
          QuickValidation
          (EpochNo maxBound)
          minBound
          $ \_ slotNo blockNo' -> do
            put slotNo
            pure $ if blockNo' >= 1
               then ConditionMet -- we got one block
               else ConditionNotMet

      case result of
        Just (Right (ConditionMet, _)) -> pure ()
        Just (Right (ConditionNotMet, slotNo)) ->
          throwString $ nodeName <> " was unable to produce any blocks. Reached slot " <> show slotNo
        Just (Left err) ->
          throwString $ "foldBlocks on " <> nodeName <> " encountered an error while waiting for new blocks: " <> show (prettyError err)
        _ ->
          throwString $ mconcat
            [ nodeName, " was unable to produce any blocks for ", show timeoutSeconds, "s. "
            , "The testnet probably missed its startup window and can never produce a block: nodes can only forge "
            , "while the wall-clock slot is at most 3 * securityParam / activeSlotsCoeff slots past the "
            , "chain tip (", show horizon, " of wall clock for this testnet), and the genesis start "
            , "time is set only ", show startTimeOffsetSeconds, "s after the testnet files are "
            , "created."
            ]

-- | Copy and modify a node configuration file so that its @TraceOptions@
-- enables the @Forwarder@ backend. This is required for nodes to actually
-- forward their traces and metrics to cardano-tracer. Returns a path to the
-- modified config file. Fails if the tracing settings are not an object in the
-- file itself (for example a @HermodTracing@ file path), instead of dropping them.
enableTraceForwarding :: FilePath -> IO FilePath
enableTraceForwarding configFile = do
  (document, _warnings) <- readConfigurationDocument configFile
  value' <-
    either (\err -> throwString $ "enableTraceForwarding: " <> configFile <> ": " <> err) pure
      . addForwarding
      $ configurationDocumentValue document
  (document', _warnings') <- configurationDocumentFromValue value'
  let configFile' = dropExtension configFile <> "-tracer.yaml"
  writeConfigurationDocument configFile' document'
  pure configFile'
  where
    -- The tracing settings are the @HermodTracing@ object of the @Configuration@
    -- section. A missing one is created; any other shape is an error, because
    -- replacing it would silently drop the tracing settings.
    addForwarding :: Aeson.Value -> Either String Aeson.Value
    addForwarding = \case
      Object envelope -> case KeyMap.lookup "Configuration" envelope of
        Just (Object configuration) -> do
          tracing <- case KeyMap.lookup "HermodTracing" configuration of
            Nothing -> Right mempty
            Just (Object inline) -> Right inline
            Just (String path) -> Left $
              "Configuration.HermodTracing is a file path (" <> Text.unpack path
                <> "), but the tracer needs the tracing settings inline"
            Just _ -> Left "Configuration.HermodTracing must be an object or a file path"
          let tracing' = KeyMap.insertWith mergeTraceOptions "TraceOptions" Defaults.traceOptionsForwarding tracing
              configuration' = KeyMap.insert "HermodTracing" (Object tracing') configuration
          Right . Object $ KeyMap.insert "Configuration" (Object configuration') envelope
        _ -> Left "expected a Configuration object"
      _ -> Left "expected a JSON or YAML object"

    mergeTraceOptions :: Yaml.Value -> Yaml.Value -> Yaml.Value
    mergeTraceOptions (Object forwarding) (Object existing) =
      Object $ KeyMap.unionWith mergeNamespace forwarding existing
    mergeTraceOptions forwarding _ = forwarding

    mergeNamespace :: Yaml.Value -> Yaml.Value -> Yaml.Value
    mergeNamespace (Object forwarding) (Object existing) =
      Object
        . KeyMap.insert "backends"
            (mergeBackends
              (KeyMap.lookup "backends" forwarding)
              (KeyMap.lookup "backends" existing))
        . copyIfMissing "detail"
        . copyIfMissing "severity"
        $ existing
      where
        copyIfMissing key =
          maybe id (KeyMap.insertWith (\_new old -> old) key)
            $ KeyMap.lookup key forwarding
    mergeNamespace forwarding _ = forwarding

    mergeBackends :: Maybe Yaml.Value -> Maybe Yaml.Value -> Yaml.Value
    mergeBackends mForwarding mExisting =
      Array
        . fromList
        . fmap (String . Text.unwords . uncurry (:))
        . Map.toList
        $ -- Map's semigroup instance is left-biased, so this prefers existing values.
          fromArray mExisting <> fromArray mForwarding
      where
        -- Given an array of yaml strings, split each on spaces, using the
        -- first word as the key of the map. We can then interpret each assoc
        -- as the string representation of a data constructor application (plus
        -- some improperly-parsed arguments, which just come along for the
        -- ride.)
        fromArray :: Maybe Yaml.Value -> Map.Map Text [Text]
        fromArray (Just (Array xs)) =
          foldMap
            (\case
              String s -> foldMap (uncurry Map.singleton) $ uncons $ Text.words s
              _ -> mempty
            )
            xs
        fromArray _ = mempty

-- | Slack on top of the worst legitimate first-block time ('startTimeOffsetSeconds'
-- plus the forecast horizon) when waiting for testnet startup: covers node process
-- startup (spawning, parsing the configuration and genesis files, creating the
-- socket) and the latency of observing the block once it is forged. Without a
-- margin, a node forging its first block near the end of the window would be
-- declared dead.
startupDetectionMarginSeconds :: Int
startupDetectionMarginSeconds = 15

idToRemoteAddressP2P :: ()
  => MonadIO m
  => HasCallStack
  => Map.Map Int PortNumber -> NodeId -> m RelayAccessPoint
idToRemoteAddressP2P portNumbersMap (NodeId i) = case Map.lookup i portNumbersMap of
  Just port -> pure $ RelayAccessAddress
      (showIpv4Address testnetDefaultIpv4Address)
      port
  Nothing -> do
    throwString $ "Found node id that was unaccounted for: " ++ show i

-- | Draw 'count' free ports on 'address', retrying the whole batch until distinct from each
-- other and from 'reserved' - closed sockets return their port to the pool, so redraws can clash.
pickDistinctRandomPorts :: ()
  => MonadIO m
  => HasCallStack
  => Set.Set PortNumber -- ^ ports that must not be reused
  -> IP
  -> Int -- ^ how many distinct ports to draw
  -> m [PortNumber]
pickDistinctRandomPorts reserved address count = go (100 :: Int)
  where
    go attemptsLeft
      | attemptsLeft <= 0 =
          throwString $ "Could not find " <> show count <> " distinct free gRPC ports on " <> show address <> " after 100 attempts"
      | otherwise = do
          ports <- replicateM count (Ping.randomFreePort address)
          let portsSet = fromList ports
          if Set.size portsSet == count && Set.disjoint portsSet reserved
            then pure ports
            else go (attemptsLeft - 1)

-- | A convenience wrapper around `createTestnetEnv` and `cardanoTestnet`
createAndRunTestnet :: ()
  => HasCallStack
  => TestnetCreationOptions
  -> TestnetRuntimeOptions
  -> Conf -- ^ Path to the test sandbox
  -> H.Integration TestnetRuntime
createAndRunTestnet creationOptions runtimeOptions conf = do
  liftToIntegration $ do
    createTestnetEnv creationOptions conf
    cardanoTestnet (creationNodes creationOptions) runtimeOptions conf

-- | Retry an action when `NodeAddressAlreadyInUseError` gets thrown from an action
retryOnAddressInUseError
  :: forall m a. HasCallStack
  => MonadIO m
  => ExceptT NodeStartFailure m a -- ^ action being retried
  -> ExceptT NodeStartFailure m a
retryOnAddressInUseError act = withFrozenCallStack $ go maximumTimeout retryTimeout
  where
    go :: HasCallStack => NominalDiffTime -> NominalDiffTime -> ExceptT NodeStartFailure m a
    go timeout' interval
      | timeout' <= 0 = withFrozenCallStack $ do
        act
      | otherwise = withFrozenCallStack $ do
        !time <- liftIOAnnotated DTC.getCurrentTime
        catchError act $ \case
          NodeAddressAlreadyInUseError _ -> do
            liftIOAnnotated $ threadDelay (round $ interval * 1_000_000)
            !time' <- liftIOAnnotated DTC.getCurrentTime
            let elapsedTime = time' `diffUTCTime` time
                newTimeout = timeout' - elapsedTime
            go newTimeout interval
          e -> throwError e

    -- Retry timeout in seconds. This should be > 2 * net.inet.tcp.msl on darwin,
    -- net.inet.tcp.msl in RFC 793 determines TIME_WAIT socket timeout.
    -- Usually it's 30 or 60 seconds. We take two times that plus some extra time.
    maximumTimeout = 150
    -- Wait for that many seconds before retrying.
    retryTimeout = 5

-- | Read node options from an existing testnet environment directory.
-- Scans @node-data/@ for node directories numbered @node1, node2, ...@
-- and checks @pools-keys/@ to classify each as SPO or relay.
-- Validates that nodes are consecutively numbered starting from 1,
-- and that all SPO nodes come before relay nodes.
readNodesWithOptionsFromEnv :: HasCallStack => MonadIO m => FilePath -> m TestnetNodesWithOptions
readNodesWithOptionsFromEnv envDir = do
  entries <- liftIO $ IO.listDirectory (envDir </> defaultNodesDataDir)
  let nodeNums = sort $ mapMaybe parseNodeNum entries
  when (null nodeNums) $
    throwString "No node directories found in environment"
  when (nodeNums /= [1 .. length nodeNums]) $
    throwString $ "Node directories are not consecutively numbered from 1: " <> show nodeNums
  isSpoFlags <- forM nodeNums $ \i ->
    liftIO $ IO.doesDirectoryExist (envDir </> Defaults.defaultSpoKeysDir i)
  let (spoFlags, relayFlags) = span id isSpoFlags
  unless (all not relayFlags) $
    throwString "SPO nodes must come before relay nodes in the environment"
  when (null spoFlags) $
    throwString "No SPO node directories found in environment"
  let nSpos = length spoFlags
  spoOpts <- mapM readNodeOpt [1 .. nSpos]
  relayOpts <- mapM readNodeOpt [nSpos + 1 .. length nodeNums]
  case spoOpts of
    (s:ss) -> pure $ TestnetNodesWithOptions { optSpoNodes = s :| ss, optRelayNodes = relayOpts }
    [] -> throwString "No SPO node directories found in environment"
  where
    parseNodeNum s = do
      rest <- stripPrefix "node" s
      readMaybe rest :: Maybe Int
    readNodeOpt i = do
      bin <- readNodeBinFromEnvFile (envDir </> defaultNodeEnvFile i)
      pure $ NodeWithOptions bin []

-- | Environment file contents for a node, serialized as YAML.
-- Written during testnet creation and read back when starting from an existing environment.
data NodeEnv = NodeEnv
  { nodeBinary :: FilePath -- ^ Absolute path to the @cardano-node@ binary
  , nodeVersion :: String -- ^ Version string (e.g. @"10.4.1"@), extracted from @cardano-node --version@ output
  } deriving (Eq, Show)

instance FromJSON NodeEnv where
  parseJSON = withObject "NodeEnv" $ \o ->
    NodeEnv <$> o .: "node_binary"
            <*> o .: "node_version"

instance ToJSON NodeEnv where
  toJSON NodeEnv{nodeBinary, nodeVersion} =
    object [ "node_binary" .= nodeBinary
           , "node_version" .= nodeVersion
           ]

readNodeBinFromEnvFile :: (HasCallStack, MonadIO m) => FilePath -> m (Maybe FilePath)
readNodeBinFromEnvFile envFile = runMaybeT $ do
  guard =<< liftIOAnnotated (IO.doesFileExist envFile)
  NodeEnv{nodeBinary} <- either failParse pure =<< liftIOAnnotated (Yaml.decodeFileEither envFile)
  pure nodeBinary
  where
    failParse err = throwString $ "Failed to parse node env file " <> envFile <> ": " <> show err

getNodeVersion :: HasCallStack => MonadIO m => FilePath -> m String
getNodeVersion bin = liftIOAnnotated $ do
  output <- Process.readProcess bin ["--version"] ""
    `catch` \(e :: IOException) ->
      throwString $ "Failed to run " <> bin <> " --version: " <> displayException e
  case words output of
    ("cardano-node":version:_) -> pure version
    _ -> throwString $ "Unexpected output from " <> bin <> " --version (expected 'cardano-node <version> ...'): " <> output
