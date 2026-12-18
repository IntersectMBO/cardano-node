{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Cardano.Node.Protocol.Shelley
  ( mkSomeConsensusProtocolShelley

    -- * Errors
  , ShelleyProtocolInstantiationError(..)
  , GenesisReadError(..)
  , GenesisValidationError(..)
  , PraosLeaderCredentialsError(..)

    -- * Reusable parts
  , readGenesis
  , readGenesisAny
  , readLeaderCredentials
  , genesisHashToPraosNonce
  , validateGenesis
  , checkExpectedGenesisHash
  ) where

import           Cardano.Api hiding (FileError)
import qualified Cardano.Api as Api
import           Cardano.Api.Experimental.Certificate (OperationalCertificate (..), getHotKey)

import qualified Cardano.Crypto.Hash.Class as Crypto
import           Cardano.Ledger.BaseTypes (ProtVer (..), natVersion)
import           Cardano.Ledger.Keys (coerceKeyRole)
import qualified Cardano.Ledger.Shelley.Genesis as Shelley
import           Cardano.Node.Orphans ()
import           Cardano.Node.Protocol.Types
import           Cardano.Node.Types
import qualified Ouroboros.Consensus.Cardano as Consensus
import           Ouroboros.Consensus.HardFork.Combinator.AcrossEras ()
import           Ouroboros.Consensus.Protocol.Praos.Common (PraosCanBeLeader (..),
                   PraosCredentialsSource (..))
import           Ouroboros.Consensus.Shelley.Node (Nonce (..), ProtocolParamsShelleyBased (..),
                   ShelleyLeaderCredentials (..))

import           Control.Exception (IOException)
import           Control.Monad
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import           Data.Foldable (toList)
import qualified Data.Text as T
import           System.Directory (getFileSize)
import           System.FilePath (takeDirectory)
import           System.FS.API (SomeHasFS (..))
import           System.FS.API.Types (MountPoint (MountPoint))
import           System.FS.IO (ioHasFS)
import qualified System.IO.MMap as MMap


------------------------------------------------------------------------------
-- Shelley protocol
--

-- | Make 'SomeConsensusProtocol' using the Shelley instance.
--
-- This lets us handle multiple protocols in a generic way.
--
-- This also serves a purpose as a sanity check that we have all the necessary
-- type class instances available.
mkSomeConsensusProtocolShelley
  :: NodeShelleyProtocolConfiguration
  -> Maybe ProtocolFilepaths
  -> ExceptT ShelleyProtocolInstantiationError IO SomeConsensusProtocol
mkSomeConsensusProtocolShelley NodeShelleyProtocolConfiguration {
                                  npcShelleyGenesisFile,
                                  npcShelleyGenesisFileHash
                                }
                          files = do
    (genesis, genesisHash) <- firstExceptT GenesisReadError $
                              readGenesis npcShelleyGenesisFile
                                          npcShelleyGenesisFileHash
    firstExceptT GenesisValidationError $ validateGenesis genesis
    leaderCredentials <- firstExceptT PraosLeaderCredentialsError $
                         readLeaderCredentials files

    -- Filesystem rooted at the Shelley genesis directory, used by the ledger to
    -- read initial funds/staking injected from genesis (testnets only).
    let shelleyGenesisFS = SomeHasFS $ ioHasFS $ MountPoint $ takeDirectory $ unGenesisFile npcShelleyGenesisFile

    return $ SomeConsensusProtocol Api.ShelleyBlockType $ Api.ProtocolInfoArgsShelley
      shelleyGenesisFS
      genesis
      Consensus.ProtocolParamsShelleyBased {
        shelleyBasedInitialNonce = genesisHashToPraosNonce genesisHash,
        shelleyBasedLeaderCredentials =
            leaderCredentials
      }
      (ProtVer (natVersion @2) 0)


genesisHashToPraosNonce :: GenesisHash -> Nonce
genesisHashToPraosNonce (GenesisHash h) = Nonce (Crypto.castHash h)

readGenesis :: GenesisFile
            -> Maybe GenesisHash
            -> ExceptT GenesisReadError IO
                       (ShelleyGenesis, GenesisHash)
readGenesis = readGenesisAny

-- | Read a genesis file using a memory-safe strategy.
--
-- Genesis files are used in testing and benchmarking to create testnets with
-- large datasets. To be able to read these files in memory constrained
-- environments we use a conditional loading strategy: if file is below ~10
-- megabytes it is entirely read into memory, otherwise the 'ByteString' is
-- created using `mmap` that uses the virtual memory subsystem to do on-demand
-- loading.
-- With current usage and how benchmakring is done only Shelley and Conway are
-- affected (Shelley's `initialFunds` and Conway's "delegs" and "initialDReps").
readGenesisAny :: FromJSON genesis
               => GenesisFile
               -> Maybe GenesisHash
               -> ExceptT GenesisReadError IO (genesis, GenesisHash)
readGenesisAny (GenesisFile file) mExpectedGenesisHash = do
    content <- handleIOExceptT (GenesisReadFileError file) $ do
        -- Size of the file in 8-bit bytes.
        size <- getFileSize file
        {-- Mainnet files for reference:
              -byron-genesis.json:   1056360 (1.1M)
              -shelley-genesis.json:    2486 (2.5K)
              -alonzo-genesis.json:     9459 (9.3K)
              -conway-genesis.json:     4168 (4.1K)
        --}
        if size >= 10485760 -- 10 megabytes.
        then MMap.mmapFileByteString file Nothing -- MMap version.
        else BS.readFile file                     -- Non-lazy version.
    genesisHash <- checkExpectedGenesisHash content mExpectedGenesisHash
    genesis <- firstExceptT (GenesisDecodeError file) $ hoistEither $
                 Aeson.eitherDecodeStrict' content
    return (genesis, genesisHash)

checkExpectedGenesisHash
  :: BS.ByteString -- ^ genesis bytes
  -> Maybe GenesisHash -- ^ expected hash, check for hash match, if provided
  -> ExceptT GenesisReadError IO GenesisHash
checkExpectedGenesisHash genesisBytes mExpected = do
  let actual = GenesisHash $ Crypto.hashWith id genesisBytes
  forM_ mExpected $ \expected ->
    when (actual /= expected) $
      throwError (GenesisHashMismatch actual expected)
  pure actual

validateGenesis :: ShelleyGenesis
                -> ExceptT GenesisValidationError IO ()
validateGenesis genesis =
    firstExceptT GenesisValidationErrors . hoistEither $
      Shelley.validateGenesis genesis

readLeaderCredentials
  :: Maybe ProtocolFilepaths
  -> ExceptT PraosLeaderCredentialsError IO [ShelleyLeaderCredentials StandardCrypto]
readLeaderCredentials Nothing = return []
readLeaderCredentials (Just pfp) =
  -- The set of credentials is a sum total of what comes from the CLI,
  -- as well as what's in the bulk credentials file.
  (<>) <$> readLeaderCredentialsSingleton pfp
       <*> readLeaderCredentialsBulk      pfp

readLeaderCredentialsSingleton ::
     ProtocolFilepaths ->
     ExceptT PraosLeaderCredentialsError IO
             [ShelleyLeaderCredentials StandardCrypto]
-- It's OK to supply none of the files on the CLI
readLeaderCredentialsSingleton
   ProtocolFilepaths
     { shelleyCertFile      = Nothing,
       shelleyVRFFile       = Nothing,
       shelleyKESSource     = Nothing
     } = pure []
-- Or to supply all of the files
readLeaderCredentialsSingleton
  ProtocolFilepaths { shelleyCertFile = Just opCertFile,
                      shelleyVRFFile = Just vrfFile,
                      shelleyBLSFile = mBlsFile,
                      shelleyKESSource = Just kesSource
                    } = do
    vrfSKey <-
      firstExceptT FileError (newExceptT $ readFileTextEnvelope (File vrfFile))
    -- The BLS (Leios) keys are optional: only block producers participating in
    -- Leios supply any alongside their VRF/KES/opcert credentials.
    blsSKeys <- maybe (pure []) readBlsSigningKeys mBlsFile

    (credentialsSource, vkey) <- case kesSource of
      KESKeyFilePath kesFile -> do
        (OperationalCertificate opCert vkey, KesSigningKey kesKey) <-
          opCertKesKeyCheck (File kesFile) (File opCertFile)
        pure (PraosCredentialsUnsound opCert kesKey, vkey)

      -- TODO: minor yikes: when we're using an agent, we don't check that the
      -- opcert and the key provided by the KES agent match, like we do when
      -- the key is provided in a file on the command line
      KESAgentSocketPath socketFile -> do
        OperationalCertificate _ vkey <- firstExceptT FileError $ newExceptT $ readFileTextEnvelope $ File opCertFile
        pure (PraosCredentialsAgent socketFile, vkey)

    return [mkPraosLeaderCredentials credentialsSource vkey vrfSKey blsSKeys]

-- But not OK to supply some of the files without the others.
readLeaderCredentialsSingleton ProtocolFilepaths {shelleyCertFile = Nothing} =
     left OCertNotSpecified
readLeaderCredentialsSingleton ProtocolFilepaths {shelleyVRFFile = Nothing} =
     left VRFKeyNotSpecified
readLeaderCredentialsSingleton ProtocolFilepaths {shelleyKESSource = Nothing} =
     left KESKeyNotSpecified

opCertKesKeyCheck
  :: File () In
  -- ^ KES key
  -> File () In
  -- ^ Operational certificate
  -> ExceptT PraosLeaderCredentialsError IO (OperationalCertificate, SigningKey KesKey)
opCertKesKeyCheck kesFile certFile = do
  opCert <-
    firstExceptT FileError (newExceptT $ readFileTextEnvelope certFile)
  kesSKey <-
    firstExceptT FileError (newExceptT $ readFileTextEnvelope kesFile)
  let opCertSpecifiedKesKeyhash = verificationKeyHash $ getHotKey opCert
      suppliedKesKeyHash = verificationKeyHash $ getVerificationKey kesSKey
  -- Specified KES key in operational certificate should match the one
  -- supplied to the node.
  if suppliedKesKeyHash /= opCertSpecifiedKesKeyhash
  then left $ MismatchedKesKey (unFile kesFile) (unFile certFile)
  else return (opCert, kesSKey)

data ShelleyCredentials
  = ShelleyCredentials
    { scCert :: (TextEnvelope, FilePath)
    , scVrf  :: (TextEnvelope, FilePath)
    , scKes  :: (TextEnvelope, FilePath)
    , scBls  :: [(TextEnvelope, FilePath)]
    }

readLeaderCredentialsBulk
  :: ProtocolFilepaths
  -> ExceptT PraosLeaderCredentialsError IO [ShelleyLeaderCredentials StandardCrypto]
readLeaderCredentialsBulk ProtocolFilepaths { shelleyBulkCredsFile = mfp } =
  mapM parseShelleyCredentials =<< readBulkFile mfp
 where
   parseShelleyCredentials
     :: ShelleyCredentials
     -> ExceptT PraosLeaderCredentialsError IO (ShelleyLeaderCredentials StandardCrypto)
   parseShelleyCredentials ShelleyCredentials { scCert, scVrf, scKes, scBls } = do
     OperationalCertificate opCert vkey <- parseEnvelope scCert
     KesSigningKey kesKey <- parseEnvelope scKes
     let credentialsSource = PraosCredentialsUnsound opCert kesKey
     vrfSKey <- parseEnvelope scVrf
     blsKeys <- traverse parseEnvelope scBls
     pure $ mkPraosLeaderCredentials credentialsSource vkey vrfSKey blsKeys

   parseBulkEntry
     :: Aeson.Value
     -> AesonTypes.Parser (TextEnvelope, TextEnvelope, TextEnvelope, [TextEnvelope])
   parseBulkEntry = Aeson.withArray "bulk credential entry" $ \entry ->
     case toList entry of
       [cert, vrf, kes] ->
         (,,,) <$> Aeson.parseJSON cert <*> Aeson.parseJSON vrf
               <*> Aeson.parseJSON kes <*> pure []
       [cert, vrf, kes, bls] ->
         (,,,) <$> Aeson.parseJSON cert <*> Aeson.parseJSON vrf
               <*> Aeson.parseJSON kes <*> parseBlsJson bls
       _ -> fail "Expected a bulk credential entry with 3 or 4 elements"

   readBulkFile
     :: Maybe FilePath
     -> ExceptT PraosLeaderCredentialsError IO [ShelleyCredentials]
   readBulkFile Nothing = pure []
   readBulkFile (Just fp) = do
     content <- handleIOExceptT (CredentialsReadError fp) $
                  BS.readFile fp
     values <- firstExceptT (EnvelopeParseError fp) $ hoistEither
                 (Aeson.eitherDecodeStrict' content :: Either String [Aeson.Value])
     envelopes <- firstExceptT (EnvelopeParseError fp) $ hoistEither $
                    AesonTypes.parseEither (traverse parseBulkEntry) values
     pure $ uncurry mkCredentials <$> zip [0..] envelopes
    where
      mkCredentials :: Int -> (TextEnvelope, TextEnvelope, TextEnvelope, [TextEnvelope])
                    -> ShelleyCredentials
      mkCredentials ix (teCert, teVrf, teKes, teBls) =
       let loc ty = fp <> "." <> show ix <> ty
       in ShelleyCredentials (teCert, loc "cert")
                             (teVrf,  loc "vrf")
                             (teKes,  loc "kes")
                             [(te, loc ("bls." <> show keyIndex))
                             | (keyIndex, te) <- zip [0 :: Int ..] teBls]

mkPraosLeaderCredentials ::
     PraosCredentialsSource StandardCrypto
  -> VerificationKey StakePoolKey
  -> SigningKey VrfKey
  -> [SigningKey BlsKey]
  -- ^ The Leios voting keys, none if the pool does not vote.
  -> ShelleyLeaderCredentials StandardCrypto
mkPraosLeaderCredentials
    credentialsSource
    (StakePoolVerificationKey vkey)
    (VrfSigningKey vrfKey)
    blsKeys =
    ShelleyLeaderCredentials
    { shelleyLeaderCredentialsCanBeLeader =
        PraosCanBeLeader {
          praosCanBeLeaderCredentialsSource = credentialsSource,
          praosCanBeLeaderColdVerKey = coerceKeyRole vkey,
          praosCanBeLeaderSignKeyVRF = vrfKey
        },
      shelleyLeaderCredentialsBLSKeys = (\(BlsSigningKey k) -> k) <$> blsKeys,
      shelleyLeaderCredentialsLabel = "Shelley"
    }

-- | Read the BLS (Leios) signing keys from a file holding either a single text
-- envelope or a JSON array of them. A pair of keys keeps a rotated key voting
-- across the epoch boundary; a larger bundle casts one vote per committee seat
-- held.
readBlsSigningKeys ::
     FilePath
  -> ExceptT PraosLeaderCredentialsError IO [SigningKey BlsKey]
readBlsSigningKeys fp = do
  content <- handleIOExceptT (CredentialsReadError fp) $ BS.readFile fp
  envelopes <-
    firstExceptT (EnvelopeParseError fp) . hoistEither $
      AesonTypes.parseEither parseBlsJson =<< Aeson.eitherDecodeStrict' content
  traverse (\te -> parseEnvelope (te, fp)) envelopes

-- | One BLS text envelope or an array of them.
parseBlsJson :: Aeson.Value -> AesonTypes.Parser [TextEnvelope]
parseBlsJson value = case value of
  Aeson.Array values -> traverse Aeson.parseJSON (toList values)
  Aeson.Object _ -> (:[]) <$> Aeson.parseJSON value
  _ -> fail "Expected a BLS text envelope or an array of envelopes"

parseEnvelope ::
     HasTextEnvelope a
  => (TextEnvelope, String)
  -> ExceptT PraosLeaderCredentialsError IO a
parseEnvelope (te, loc) =
  firstExceptT (FileError . Api.FileError loc) . hoistEither $
    deserialiseFromTextEnvelope te


------------------------------------------------------------------------------
-- Errors
--

data ShelleyProtocolInstantiationError =
       GenesisReadError GenesisReadError
     | GenesisValidationError GenesisValidationError
     | PraosLeaderCredentialsError PraosLeaderCredentialsError
  deriving Show

instance Error ShelleyProtocolInstantiationError where
  prettyError (GenesisReadError err) = prettyError err
  prettyError (GenesisValidationError err) = prettyError err
  prettyError (PraosLeaderCredentialsError err) = prettyError err


data GenesisReadError =
       GenesisReadFileError !FilePath !IOException
     | GenesisHashMismatch !GenesisHash !GenesisHash -- actual, expected
     | GenesisDecodeError !FilePath !String
  deriving Show

instance Error GenesisReadError where
  prettyError (GenesisReadFileError fp err) =
        "There was an error reading the genesis file: "
     <> pshow fp <> " Error: " <> pshow err

  prettyError (GenesisHashMismatch actual expected) =
        "Wrong genesis file: the actual hash is " <> pshow actual
     <> ", but the expected genesis hash given in the node "
     <> "configuration file is " <> pshow expected

  prettyError (GenesisDecodeError fp err) =
        "There was an error parsing the genesis file: "
     <> pshow fp <> " Error: " <> pshow err

newtype GenesisValidationError = GenesisValidationErrors [Shelley.ValidationErr]
  deriving Show

instance Error GenesisValidationError where
  prettyError (GenesisValidationErrors vErrs) =
    pshow (T.unlines (map Shelley.describeValidationErr vErrs))


data PraosLeaderCredentialsError =
       CredentialsReadError !FilePath !IOException
     | EnvelopeParseError !FilePath !String
     | FileError !(Api.FileError TextEnvelopeError)
--TODO: pick a less generic constructor than FileError

     | OCertNotSpecified
     | VRFKeyNotSpecified
     | KESKeyNotSpecified
     | MismatchedKesKey
         FilePath
         -- KES signing key
         FilePath
         -- Operational certificate
  deriving Show

instance Error PraosLeaderCredentialsError where
  prettyError (CredentialsReadError fp err) =
        "There was an error reading a credentials file: "
     <> pshow fp <> " Error: " <> pshow err

  prettyError (EnvelopeParseError fp err) =
        "There was an error parsing a credentials envelope: "
     <> pshow fp <> " Error: " <> pshow err

  prettyError (FileError fileErr) = prettyError fileErr
  prettyError (MismatchedKesKey kesFp certFp) =
       "The KES key provided at: " <> pshow kesFp
    <> " does not match the KES key specified in the operational certificate at: " <> pshow certFp
  prettyError OCertNotSpecified  = pshow $ missingFlagMessage "shelley-operational-certificate"
  prettyError VRFKeyNotSpecified = pshow $ missingFlagMessage "shelley-vrf-key"
  prettyError KESKeyNotSpecified = pshow $ missingFlagMessage "shelley-kes-key"

missingFlagMessage :: String -> String
missingFlagMessage flag =
  "To create blocks, the --" <> flag <> " must also be specified"
