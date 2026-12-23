{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
module Test.Cardano.Node.Json
  ( tests
  ) where

import           Cardano.Logging (DetailLevel (DNormal), LogFormatting (forMachine))
import           Cardano.Network.Diffusion.Topology (CardanoNetworkTopology)
import           Cardano.Network.OrphanInstances ()
import           Cardano.Node.Startup (StartupTrace (LeiosEbCapacityScaleUpdate))
import           Cardano.Node.Tracing.Tracers.Startup ()
import           Ouroboros.Consensus.Byron.ByronHFC (ByronBlockHFC)

import           Data.Aeson (Value (Number), decode, encode, fromJSON, toJSON)
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.Maybe (fromJust, isJust)

import           Test.Cardano.Node.Gen

import           Hedgehog (Property, discover)
import qualified Hedgehog


prop_roundtrip_NodeIPv4Address_JSON :: Property
prop_roundtrip_NodeIPv4Address_JSON =
  Hedgehog.property $ do
    na <- Hedgehog.forAll genNodeIPv4Address
    Hedgehog.tripping na toJSON fromJSON
    Hedgehog.tripping na encode decode

prop_roundtrip_NodeIPv6Address_JSON :: Property
prop_roundtrip_NodeIPv6Address_JSON =
  Hedgehog.property $ do
    na <- Hedgehog.forAll genNodeIPv6Address
    Hedgehog.tripping na toJSON fromJSON
    Hedgehog.tripping na encode decode

prop_roundtrip_NodeIPAddress_JSON :: Property
prop_roundtrip_NodeIPAddress_JSON =
  Hedgehog.property $ do
    na <- Hedgehog.forAll genNodeIPAddress
    Hedgehog.tripping na toJSON fromJSON
    Hedgehog.tripping na encode decode

prop_roundtrip_NodeHostAddress_JSON :: Property
prop_roundtrip_NodeHostAddress_JSON =
  Hedgehog.property $ do
    nha <- Hedgehog.forAll genNodeHostIPAddress
    Hedgehog.tripping nha toJSON fromJSON
    Hedgehog.tripping nha encode decode

prop_roundtrip_NetworkTopology_JSON :: Property
prop_roundtrip_NetworkTopology_JSON =
  Hedgehog.property $ do
    ntop <- Hedgehog.forAll genNetworkTopology
    Hedgehog.tripping ntop toJSON fromJSON
    Hedgehog.tripping ntop encode decode

-- | Verify that we can parse valid encoding of p2p topology files.
--
prop_decode_NetworkTopology_JSON :: Property
prop_decode_NetworkTopology_JSON =
  Hedgehog.property $ do
    enc <- Hedgehog.forAll genNetworkTopologyEncoding
    let tp :: Maybe CardanoNetworkTopology
        tp = decode enc
    Hedgehog.assert $ isJust tp

prop_endorserBlockCapacityScaleTrace_JSON :: Property
prop_endorserBlockCapacityScaleTrace_JSON =
  Hedgehog.withTests 1 . Hedgehog.property $
    KeyMap.lookup "factor" (forMachine DNormal message) Hedgehog.=== Just (Number 0.5)
 where
  message :: StartupTrace ByronBlockHFC
  message = LeiosEbCapacityScaleUpdate (fromJust (decode "0.5"))


-- -----------------------------------------------------------------------------

tests :: IO Bool
tests =
  Hedgehog.checkParallel $$discover
