{-# LANGUAGE TemplateHaskell #-}

module Test.Cardano.Node.SoftwareTag
  ( tests
  ) where

import           Cardano.Node.Protocol.SoftwareTag

import           Data.Bits (shiftR)
import           Data.Version (makeVersion)

import           Hedgehog (Property, discover, (/==), (===))
import qualified Hedgehog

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

-- | A version that does not fit the payload fails here rather than signal
-- nothing.
prop_softwareTagCarriesVersion :: Property
prop_softwareTagCarriesVersion =
  Hedgehog.withTests 1 . Hedgehog.property $
    softwareTag `shiftR` 8 /== 0

tests :: IO Bool
tests =
  Hedgehog.checkParallel $$discover
