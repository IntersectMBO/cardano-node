{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-incomplete-patterns #-}

-- | This module provides convenience functions when dealing
--   with cardano-node's configuration and config files
--   as well as protocol instantiation.
module Cardano.TxGenerator.Setup.NodeConfig
       (module Cardano.TxGenerator.Setup.NodeConfig)
       where

import           Cardano.Api (BlockType (..), ProtocolInfoArgs (..))

import           Cardano.Configuration (ConfigurationParsingError, defaultCliArgs)
import qualified Cardano.Ledger.Api.Transition as Ledger (tcShelleyGenesisL)
import           Cardano.Node.Configuration.CardanoConfigResolve (ConfigurationDialect (..),
                   NodeConfigurationError, ResolvedNodeConfiguration (..),
                   buildFromCardanoConfigWith, classifyConfigurationFile)
import           Cardano.Node.Configuration.POM
import           Cardano.Node.Handlers.Shutdown (ShutdownConfig (..))
import           Cardano.Node.Protocol.Cardano
import           Cardano.Node.Protocol.Types (SomeConsensusProtocol (..))
import           Cardano.Node.Types (ConfigYamlFilePath (..), GenesisFile, KESSource (..),
                   NodeProtocolConfiguration (..), NodeShelleyProtocolConfiguration (..),
                   ProtocolFilepaths (..), unGenesisFile)
import           Cardano.TxGenerator.Types
import qualified Ouroboros.Consensus.Cardano.Node as Consensus

import           Control.Applicative (Const (Const), getConst)
import           Control.Exception (Handler (..), catches)
import           Control.Monad.Trans.Except (runExceptT)
import           Data.Bifunctor (first)
import           Data.Monoid
import           System.FilePath (takeDirectory)


-- | extract the Shelley genesis from a Cardano protocol
-- NB. this helper is *only* for protocols created with this module
-- as this guarantees proper error handling when trying to create a non-Cardano
-- protocol.
getShelleyGenesis :: SomeConsensusProtocol -> ShelleyGenesis
getShelleyGenesis (SomeConsensusProtocol CardanoBlockType proto)
    = getConst $ Ledger.tcShelleyGenesisL Const transCfg
  where
    ProtocolInfoArgsCardano _ Consensus.CardanoProtocolParams
      { Consensus.cardanoLedgerTransitionConfig = transCfg
      } = proto

-- | extract the path to the Shelley genesis file from a NodeConfiguration for
-- Cardano protocol.
getShelleyGenesisPath :: NodeConfiguration -> Maybe GenesisFile
getShelleyGenesisPath nodeConfig =
  case ncProtocolConfig nodeConfig of
    NodeProtocolConfigurationCardano _ shelleyConfig _ _ _ _ _ ->
      Just $ npcShelleyGenesisFile shelleyConfig

-- | extract the directory containing the Shelley genesis file: the root
-- extraConfig FILE injections resolve their "file" segments against (see
-- 'Cardano.Node.Protocol.Cardano.mkSomeConsensusProtocolCardano', which mounts
-- its HasFS at this same directory).
getShelleyGenesisDir :: NodeConfiguration -> Maybe FilePath
getShelleyGenesisDir = fmap (takeDirectory . unGenesisFile) . getShelleyGenesisPath

-- | Kept for downstream consumers; 'getShelleyGenesis' is the same function
-- under its new name.
getGenesis :: SomeConsensusProtocol -> ShelleyGenesis
getGenesis = getShelleyGenesis
{-# DEPRECATED getGenesis "Use getShelleyGenesis instead." #-}

-- | Kept for downstream consumers; 'getShelleyGenesisPath' is the same
-- function under its new name.
getGenesisPath :: NodeConfiguration -> Maybe GenesisFile
getGenesisPath = getShelleyGenesisPath
{-# DEPRECATED getGenesisPath "Use getShelleyGenesisPath instead." #-}

mkConsensusProtocol :: NodeConfiguration -> IO (Either TxGenError SomeConsensusProtocol)
mkConsensusProtocol nodeConfig =
  case ncProtocolConfig nodeConfig of
    NodeProtocolConfigurationCardano byronConfig shelleyConfig alonzoConfig conwayConfig dijkstraConfig hardforkConfig checkpointsConfig ->
      first ProtocolError . fmap fst
        <$> runExceptT (mkSomeConsensusProtocolCardano byronConfig shelleyConfig alonzoConfig conwayConfig dijkstraConfig hardforkConfig checkpointsConfig Nothing)

-- | Creates a NodeConfiguration from a config file;
--   the result is devoid of any keys/credentials.
--   The file is read with the parser its dialect calls for, as the node
--   does: the flat (legacy) format with the node's own parser, the
--   @cardano-config@ envelope with @cardano-config@. The envelope's settings
--   all come from the file: the generator's command line is not the node's.
mkNodeConfig :: FilePath -> IO (Either TxGenError NodeConfiguration)
mkNodeConfig configFp_
  = classifyConfigurationFile configFp_ >>= \case
      LegacyDialect        -> fromLegacy
      CardanoConfigDialect -> fromCardanoConfig
  where
    configFp = ConfigYamlFilePath configFp_

    mkError :: String -> TxGenError
    mkError = TxGenError . ("mkNodeConfig: " ++)

    fromLegacy = do
      configYamlPc <- parseNodeConfigurationFP . Just $ configFp
      return
          $ first mkError
          $! makeNodeConfiguration (configYamlPc <> filesPc)

    -- cardano-config throws: on a file it cannot parse (genesis files and
    -- their hashes included), and wrapped by the node on a configuration it
    -- cannot resolve.
    fromCardanoConfig =
      (Right . rncConfiguration
        <$> buildFromCardanoConfigWith configFp_ (defaultCliArgs configFp_))
      `catches`
        [ Handler $ \(e :: ConfigurationParsingError) -> pure . Left . mkError $ show e
        , Handler $ \(e :: NodeConfigurationError)    -> pure . Left . mkError $ show e
        ]

    filesPc :: PartialNodeConfiguration
    filesPc = defaultPartialNodeConfiguration
               { pncProtocolFiles = Last . Just $
                 ProtocolFilepaths
                 { byronCertFile = Just ""
                 , byronKeyFile = Just ""
                 , shelleyKESSource = Just (KESKeyFilePath "")
                 , shelleyVRFFile = Just ""
                 , shelleyBLSFile = Nothing
                 , shelleyCertFile = Just ""
                 , shelleyBulkCredsFile = Just ""
                 }
               , pncValidateDB = Last $ Just False
               , pncShutdownConfig = Last $ Just $ ShutdownConfig Nothing Nothing
               , pncConfigFile = Last $ Just configFp
               }
