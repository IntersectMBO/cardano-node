-- | The self-reported software tag of the blocks the node forges, as defined by
-- [CIP-0203](https://cips.cardano.org/cip/CIP-0203). Block headers carry it as
-- the minor protocol version.
module Cardano.Node.Protocol.SoftwareTag
  ( softwareTag
  , cardanoNodeImplementationId
  , mkSoftwareTag
  , versionPayload
  ) where

import           Data.Bits (shiftL, (.&.), (.|.))
import           Data.Version (Version, versionBranch)
import           Data.Word (Word32, Word8)

import           Paths_cardano_node (version)

-- | This node's software tag: its implementation identifier, and its version as
-- the payload.
softwareTag :: Word32
softwareTag = mkSoftwareTag cardanoNodeImplementationId (versionPayload version)

-- | The CIP-0203 implementation identifier of @cardano-node@.
--
-- TODO Register it in the CIP-0203 registry.
cardanoNodeImplementationId :: Word8
cardanoNodeImplementationId = 16

-- | A software tag of scheme 0: the 22-bit payload above the 8-bit
-- implementation identifier.
mkSoftwareTag :: Word8 -> Word32 -> Word32
mkSoftwareTag implementationId payload =
  (payload .&. 0x3FFFFF) `shiftL` 8 .|. fromIntegral implementationId

-- | The version as layout 0 of @cip-0203-payload-definition.json@ lays it out,
-- or 0 if a component does not fit its bits.
versionPayload :: Version -> Word32
versionPayload v =
  case versionBranch v of
    major : minor : patch : _
      | major >= 0 && major < 256 && all (\c -> c >= 0 && c < 16) [minor, patch] ->
          fromIntegral major `shiftL` 8
            .|. fromIntegral minor `shiftL` 4
            .|. fromIntegral patch
    _ -> 0
