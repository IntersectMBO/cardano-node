{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Minimal bearer-token authentication for the alarm HTTP surface. There is
-- no existing auth pattern anywhere in @cardano-tracer@ to follow (none of
-- the existing Prometheus\/EKG\/Timeseries servers check any credential at
-- all), so this is deliberately simple: static token tables, read once from
-- config-supplied files. No hashing, no constant-time comparison, no
-- rotation, no rate limiting.
module Cardano.Tracer.Handlers.Alarms.Auth
  ( ProducerCredential (..)
  , ReaderCredential (..)
  , AuthTables (..)
  , loadCredentials
  , bearerToken
  , lookupProducer
  , lookupReader
  , openProducer
  , readTokenFile
  ) where

import           Cardano.Tracer.Configuration (AlarmsAuthConfig (..), ProducerCredentialConfig (..),
                   ReaderCredentialConfig (..))
import           Cardano.Tracer.Handlers.Alarms.Types

import           Control.Monad (when)
import qualified Data.ByteString.Char8 as BSC
import           Data.Either (partitionEithers)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Maybe (fromMaybe, listToMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import           Network.HTTP.Types (hAuthorization)
import           Network.Wai (Request, requestHeaders)

newtype ProducerCredential = ProducerCredential
  { pcrSource :: AlarmSource
  }
  deriving stock (Eq, Show)

data ReaderCredential = ReaderCredential
  { rcrName         :: !Text
  , rcrAllowHistory :: !Bool
  , rcrFilter       :: !AlarmFilter
  }
  deriving stock (Eq, Show)

data AuthTables = AuthTables
  { atProducers    :: !(Map Text ProducerCredential)
  , atOpenProducer :: !(Maybe ProducerCredential)
    -- ^ At most one, per 'Cardano.Tracer.Configuration.wellFormed': the
    --   producer configured with no @tokenFile@ at all, matched against
    --   ingress requests that carry no @Authorization@ header (see
    --   'Cardano.Tracer.Handlers.Alarms.Server.handleIngress'). 'Nothing'
    --   (the common case) preserves the original deny-by-default behaviour.
  , atReaders      :: !(Map Text ReaderCredential)
  }

-- | Reads every configured token file once, at registry-construction time
--   (per the design doc's Security section: "Secrets should be read from
--   protected files"). Not part of 'wellFormed', since that's pure and this
--   needs 'IO'.
loadCredentials :: AlarmsAuthConfig -> IO AuthTables
loadCredentials AlarmsAuthConfig{aacProducers, aacReaders} = do
  producerEntries <- traverse loadProducer aacProducers
  readers         <- traverse loadReader aacReaders
  let (openProducers, tokenProducers) = partitionEithers producerEntries
  rejectDuplicateTokens "producer" (map fst tokenProducers)
  rejectDuplicateTokens "reader"   (map fst readers)
  pure AuthTables
    { atProducers    = Map.fromList tokenProducers
    , atOpenProducer = listToMaybe openProducers
      -- ^ 'Cardano.Tracer.Configuration.wellFormed' guarantees at most one.
    , atReaders      = Map.fromList readers
    }
 where
  -- A producer with no 'pcTokenFile' is the open producer ('Left'); one with
  -- a token file is added to the token-keyed map as before ('Right').
  loadProducer ProducerCredentialConfig{pcTokenFile, pcSource} = case pcTokenFile of
    Nothing -> pure (Left (ProducerCredential (AlarmSource pcSource)))
    Just tokenFile -> do
      token <- readTokenFile tokenFile
      pure (Right (token, ProducerCredential (AlarmSource pcSource)))

  loadReader ReaderCredentialConfig{rcName, rcTokenFile, rcAllowHistory, rcFilter} = do
    token <- readTokenFile rcTokenFile
    pure ( token
         , ReaderCredential
             { rcrName         = rcName
             , rcrAllowHistory = fromMaybe False rcAllowHistory
             , rcrFilter       = maybe emptyAlarmFilter filterFromConfig rcFilter
             }
         )

-- | Silently collapsing duplicates in 'Map.fromList' would let one operator impersonate another.
rejectDuplicateTokens :: Text -> [Text] -> IO ()
rejectDuplicateTokens kind tokens = do
  let counts = Map.fromListWith (+) [(t, 1 :: Int) | t <- tokens]
  when (any (> 1) counts) $
    fail ("duplicate " <> Text.unpack kind <> " token(s) across credentials")

-- | Read a credential (bearer token, PagerDuty routing key) from a file,
--   stripped of surrounding whitespace. An empty file stops startup: its
--   token would be the empty string, which an empty bearer value matches.
readTokenFile :: FilePath -> IO Text
readTokenFile path = do
  token <- Text.strip . Text.pack <$> readFile path
  when (Text.null token) $
    ioError (userError ("alarms: credential file is empty: " <> path))
  pure token

-- | Extract the bearer token from a request's @Authorization@ header, if
--   present, well-formed and not empty.
bearerToken :: Request -> Maybe Text
bearerToken req = lookup hAuthorization (requestHeaders req) >>= extractBearer
 where
  extractBearer bs
    | BSC.isPrefixOf "Bearer " bs
    , let token = Text.strip (TE.decodeUtf8With TE.lenientDecode (BSC.drop 7 bs))
    , not (Text.null token) = Just token
    | otherwise = Nothing

lookupProducer :: AuthTables -> Text -> Maybe ProducerCredential
lookupProducer tables token = Map.lookup token (atProducers tables)

lookupReader :: AuthTables -> Text -> Maybe ReaderCredential
lookupReader tables token = Map.lookup token (atReaders tables)

-- | The open (tokenless) producer, if one is configured. Callers must only
--   use this to attribute a request that carries no @Authorization@ header
--   at all -- an unrecognised token must still be rejected, never fall back
--   here (see 'Cardano.Tracer.Handlers.Alarms.Server.handleIngress').
openProducer :: AuthTables -> Maybe ProducerCredential
openProducer = atOpenProducer
