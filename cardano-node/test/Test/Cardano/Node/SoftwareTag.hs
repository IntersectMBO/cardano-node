{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Test.Cardano.Node.SoftwareTag
  ( tests
  ) where

import           Cardano.Node.Protocol.SoftwareTag

import           Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import           Data.Bits (shiftR, (.&.))
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import           Data.Version (makeVersion, showVersion, versionBranch)
import           Data.Word (Word32)
import           System.Directory (canonicalizePath)
import           System.FilePath ((</>))

import           Hedgehog (Property, discover, (===))
import qualified Hedgehog
import qualified Hedgehog.Extras.Test.Process as H

import           Paths_cardano_node (version)

-- | The test vectors of CIP-0203 that use scheme 0.
prop_cip0203TestVectors :: Property
prop_cip0203TestVectors =
  Hedgehog.withTests 1 . Hedgehog.property $ do
    mkSoftwareTag 67 0 === 67
    mkSoftwareTag 69 1234 === 315973
    mkSoftwareTag 69 4194303 === 1073741637
    mkSoftwareTag 255 4194303 === 1073741823

prop_versionPayload :: Property
prop_versionPayload =
  Hedgehog.withTests 1 . Hedgehog.property $ do
    versionPayload (makeVersion [10, 3, 2]) === 0xA32
    versionPayload (makeVersion [11, 3, 0, 164]) === 0xB30
    versionPayload (makeVersion [256, 0, 0]) === 0
    versionPayload (makeVersion [10, 16, 0]) === 0
    versionPayload (makeVersion [12, 0]) === 0

-- | The published payload definition decodes this node's software tag to its
-- version, so a version that does not fit the payload fails here rather than
-- signal nothing.
prop_payloadDefinitionDecodesVersion :: Property
prop_payloadDefinitionDecodesVersion =
  Hedgehog.withTests 1 . Hedgehog.property $ do
    base <- Hedgehog.evalIO . canonicalizePath =<< H.getProjectBase
    definition <-
      Hedgehog.evalEither
        =<< Hedgehog.evalIO
          (Aeson.eitherDecodeFileStrict (base </> "cardano-node/cip-0203-payload-definition.json"))
    Hedgehog.footnote $
      "Change the payload of cardano-node " <> showVersion version
        <> " as RELEASE.md describes under Block-header Software Tag."
    Aeson.parseEither (decodePayload (softwareTag `shiftR` 8)) definition
      === Right
        ( Map.fromList
            (zip ["releaseMajor", "releaseMinor", "releasePatch"] (map fromIntegral (versionBranch version)))
        )

-- | The fields of a payload, as the layout its layout version selects in a
-- CIP-0203 payload definition reads them.
decodePayload :: Word32 -> Aeson.Value -> Aeson.Parser (Map.Map Text Word32)
decodePayload payload = Aeson.withObject "payload definition" $ \definition -> do
  layoutVersion <- definition .: "layout_version"
  layouts <- layoutVersion .: "layouts"
  selector <- layoutVersion .: "bits"
  layout <-
    maybe (fail "no layout for the layout version") pure $
      Map.lookup (show (field selector)) (layouts :: Map.Map String Aeson.Object)
  fields <- layout .: "fields"
  Map.fromList
    <$> mapM (Aeson.withObject "field" $ \f -> (,) <$> f .: "name" <*> (field <$> f .: "bits")) fields
 where
  field :: (Int, Int) -> Word32
  field (low, high) = payload `shiftR` low .&. (2 ^ (high - low + 1) - 1)

tests :: IO Bool
tests =
  Hedgehog.checkParallel $$discover
