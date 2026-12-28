{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- 'AlarmsConsumerConfig' is a sum type whose constructors define disjoint
-- record fields (acl* for 'AlarmsConsumerLog', acw* for 'AlarmsConsumerWebhook',
-- acp* for 'AlarmsConsumerPagerDuty', acf* for 'AlarmsConsumerFile', acs* for
-- 'AlarmsConsumerStdout').
-- Every use in this module is via 'RecordWildCards'\/'NamedFieldPuns' pattern
-- binding, never as a selector function, so the generated partial selectors
-- are harmless here.
{-# OPTIONS_GHC -Wno-partial-fields #-}

{- HLINT ignore "Use any" -}

module Cardano.Tracer.Configuration
  ( Address
  , AlarmFilterConfig (..)
  , AlarmSeverity (..)
  , AlarmsAuthConfig (..)
  , AlarmsConfig (..)
  , AlarmsConsumerConfig (..)
  , AlarmsEscalationConfig (..)
  , AlarmsLimitsConfig (..)
  , AlarmsRetryConfig (..)
  , AlarmsRetentionConfig (..)
  , defaultRetention
  , AlarmsTimeseriesRuleConfig (..)
  , AlarmsTraceRuleConfig (..)
  , Certificate (..)
  , Net.HowToConnect (..)
  , Endpoint (..)
  , setEndpoint
  , FileOrMap (..)
  , LogFormat (..)
  , LogMode (..)
  , LoggingParams (..)
  , Network (..)
  , ProducerCredentialConfig (..)
  , ReaderCredentialConfig (..)
  , RotationParams (..)
  , TracerConfig (..)
  , Verbosity (..)
  , alarmSeverityToText
  , parseAlarmSeverityText
  , readTracerConfig
  , wellFormed
  ) where

import           Cardano.Logging.Types (HowToConnect, SeverityS (..))
import qualified Cardano.Logging.Types as Log
import qualified Cardano.Logging.Types as Net

import           Control.Applicative ((<|>))
import           Data.Aeson (FromJSON (..), ToJSON (..), withObject, withText, (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import           Data.Aeson.Types (Options, Parser, SumEncoding (..), constructorTagModifier,
                   defaultOptions, explicitParseFieldMaybe, fieldLabelModifier,
                   genericParseJSON, genericToJSON, omitNothingFields, rejectUnknownFields,
                   sumEncoding)
import           Data.Char (toLower)
import           Data.Fixed (Pico)
import           Data.Function ((&))
import           Data.Functor ((<&>))
import           Data.Kind (Type)
import           Data.List (intercalate, nub)
import           Data.List.Extra (notNull)
import           Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import           Data.Map.Strict (Map)
import           Data.Maybe (catMaybes, fromMaybe, isNothing)
import           Data.String (fromString)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Word (Word16, Word32, Word64)
import           Data.Yaml (decodeFileEither)
import           GHC.Generics (Generic)
import           Network.Wai.Handler.Warp (HostPreference, Port, Settings, setHost, setPort)
import           System.Exit (die)

type Address :: Type
type Address = HowToConnect

-- | Endpoint for internal services.
data Endpoint = Endpoint
  { epHost     :: !String
  , epPort     :: !Port
  , epForceSSL :: !(Maybe Bool)
  -- ^ `Nothing' (absent field) and `Just False' (`False' field) both
  -- disable SSL.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data Certificate = Certificate
  { certificateFile    :: !FilePath
  , certificateKeyFile :: !FilePath
  , certificateChain   :: !(Maybe [FilePath])
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Endpoint {host, port} acting on Settings: setting host and port.
setEndpoint :: Endpoint -> (Settings -> Settings)
setEndpoint Endpoint{epHost, epPort} settings = settings
  & setPort            (epPort :: Port)
  & setHost (fromString epHost :: HostPreference)

-- | Parameters of rotation mechanism for logs.
data RotationParams = RotationParams
  { rpFrequencySecs :: !Word32  -- ^ Rotation period, in seconds.
  , rpLogLimitBytes :: !Word64  -- ^ Max size of log file in bytes.
  , rpMaxAgeMinutes :: !Word64  -- ^ Max age of log file in minutes.
  , rpKeepFilesNum  :: !Word32  -- ^ Number of log files to keep in any case.
  }
  deriving stock (Eq, Generic, Show)
  deriving anyclass ToJSON

-- | Some fields are defaulted:
--
-- `rpFrequencySecs` defaults to 1 minute.
--
-- Max age for `RotationParams` can be specified in `rpMaxAgeMinutes`
-- or `rpMaxAgeHours`: otherwise defaulting to 24 hours.
instance FromJSON RotationParams where
  parseJSON = withObject "RotationParams" \o -> do
    rpFrequencySecs <- o .: "rpFrequencySecs"
                   <|> pure 60
    rpLogLimitBytes <- o .: "rpLogLimitBytes"
    rpMaxAgeMinutes <- o .: "rpMaxAgeMinutes"
                   <|> (o .: "rpMaxAgeHours" <&> (* 60))
                   <|> pure (24 * 60)
    rpKeepFilesNum  <- o .: "rpKeepFilesNum"
    pure RotationParams{..}

-- | A conjunctive selection over alarm events, used both for a static
--   consumer's configuration and for a reader credential's allowed
--   (ceiling) or requested filter.
data AlarmFilterConfig = AlarmFilterConfig
  { afcSource      :: !(Maybe Text)
  , afcRuleId      :: !(Maybe Text)
  , afcMinSeverity :: !(Maybe AlarmSeverity)
  , afcScope       :: !(Maybe (Map Text Text))
  , afcLabels      :: !(Maybe (Map Text Text))
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmFilterConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmFilterConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | A statically configured alarm dispatch target: @log@, @webhook@,
--   @pagerduty@, @file@ or @stdout@ (see @Cardano.Tracer.Handlers.Alarms.Consumers@ and
--   @cardano-tracer/docs/alarm-pagerduty-sync.md@). All but @log@ are
--   delivery paths: an alarm is escalated to each of them by
--   @Cardano.Tracer.Handlers.Alarms.Escalation@, which retries a failed
--   delivery according to the path's @retry@ policy.
data AlarmsConsumerConfig
  = AlarmsConsumerLog
      { aclName    :: !Text
      , aclEnabled :: !(Maybe Bool)
      , aclFilter  :: !(Maybe AlarmFilterConfig)
      }
  | AlarmsConsumerWebhook
      { acwName            :: !Text
      , acwEnabled         :: !(Maybe Bool)
      , acwFilter          :: !(Maybe AlarmFilterConfig)
      , acwUrl             :: !Text                  -- ^ POST target
      , acwBearerTokenFile :: !(Maybe FilePath)      -- ^ optional; its token is sent as "Authorization: Bearer …"
      , acwQueueCapacity   :: !(Maybe Int)           -- ^ unfinished alarms held at most (default 1000)
      , acwRetry           :: !(Maybe AlarmsRetryConfig)
      }
  | AlarmsConsumerPagerDuty
      { acpName           :: !Text
      , acpEnabled        :: !(Maybe Bool)
      , acpFilter         :: !(Maybe AlarmFilterConfig)
      , acpRoutingKeyFile :: !FilePath               -- ^ file holding the Events API v2 integration key
      , acpUrl            :: !(Maybe Text)           -- ^ Events API endpoint (default: PagerDuty's)
      , acpQueueCapacity  :: !(Maybe Int)            -- ^ unfinished alarms held at most (default 1000)
      , acpRetry          :: !(Maybe AlarmsRetryConfig)
      }
  | AlarmsConsumerFile
      { acfName          :: !Text
      , acfEnabled       :: !(Maybe Bool)
      , acfFilter        :: !(Maybe AlarmFilterConfig)
      , acfPath          :: !FilePath                -- ^ file the consumer appends alarms to
      , acfQueueCapacity :: !(Maybe Int)             -- ^ unfinished alarms held at most (default 1000)
      , acfRetry         :: !(Maybe AlarmsRetryConfig)
      }
    -- For tests and trials: prints each alarm as one JSON line on standard
    -- output, and can be made to fail on purpose.
  | AlarmsConsumerStdout
      { acsName          :: !Text
      , acsEnabled       :: !(Maybe Bool)
      , acsFilter        :: !(Maybe AlarmFilterConfig)
      , acsQueueCapacity :: !(Maybe Int)             -- ^ unfinished alarms held at most (default 1000)
      , acsRetry         :: !(Maybe AlarmsRetryConfig)
      , acsFailTransient :: !(Maybe Int)             -- ^ the path's first n attempts fail, retryably
      , acsFailPermanent :: !(Maybe Bool)            -- ^ every attempt fails, not retryably
      }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsConsumerConfig where
  parseJSON v = do
    -- Config is traced at startup; a webhook bearer token must not be inlined.
    case v of
      Aeson.Object o
        | KeyMap.lookup "type" o == Just (Aeson.String "webhook")
        , KeyMap.member "bearerToken" o ->
            fail "webhook consumer: bearerToken is not supported, put the token in a file and use bearerTokenFile"
      _ -> pure ()
    genericParseJSON consumerOptions v
instance ToJSON AlarmsConsumerConfig where
  toJSON = genericToJSON consumerOptions

-- | How often, and how patiently, a delivery path retries an alarm whose
--   delivery failed with a retryable error (@429@, @5xx@, a network error).
--   Every field is optional; the defaults depend on the consumer type (see
--   @Cardano.Tracer.Handlers.Alarms.Consumers@). The wait after the n-th
--   failed attempt is @min maxBackoffSecs (initialBackoffSecs * 2^(n-1))@.
data AlarmsRetryConfig = AlarmsRetryConfig
  { arpMaxAttempts        :: !(Maybe Int)     -- ^ attempts in all, including the first
  , arpInitialBackoffSecs :: !(Maybe Word64)  -- ^ the wait after the first failed attempt
  , arpMaxBackoffSecs     :: !(Maybe Word64)  -- ^ the longest wait
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsRetryConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsRetryConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | The escalation state of an alarm on a path is kept for
--   @keepFinishedSecs@ (default 3600) after it was delivered, failed
--   permanently or was cancelled.
newtype AlarmsEscalationConfig = AlarmsEscalationConfig
  { aecKeepFinishedSecs :: Maybe Word64
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsEscalationConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsEscalationConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | A producer credential: a bearer token (read once from @pcTokenFile@) that
--   authenticates alarm ingress requests as coming from @pcSource@. The
--   source is never taken from the request body itself.
--
--   @pcTokenFile = Nothing@ (the YAML field omitted, or explicit @null@)
--   designates the "open producer": ingress requests carrying no
--   @Authorization@ header at all are attributed to it, with no token check.
--   This is opt-in and deliberately narrow -- see 'wellFormed', which allows
--   at most one open producer, and only with @allowOpenProducer: true@.
data ProducerCredentialConfig = ProducerCredentialConfig
  { pcName      :: !Text
  , pcTokenFile :: !(Maybe FilePath)
  , pcSource    :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ProducerCredentialConfig where
  parseJSON = genericParseJSON (alarmOptions 2)
instance ToJSON ProducerCredentialConfig where
  toJSON = genericToJSON (alarmOptions 2)

-- | A reader credential: a bearer token that grants history access, capped
--   by an allowed (ceiling) filter that a caller's requested filter may
--   only narrow.
data ReaderCredentialConfig = ReaderCredentialConfig
  { rcName         :: !Text
  , rcTokenFile    :: !FilePath
  , rcAllowHistory :: !(Maybe Bool)
  , rcFilter       :: !(Maybe AlarmFilterConfig)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ReaderCredentialConfig where
  parseJSON = genericParseJSON (alarmOptions 2)
instance ToJSON ReaderCredentialConfig where
  toJSON = genericToJSON (alarmOptions 2)

data AlarmsAuthConfig = AlarmsAuthConfig
  { aacProducers :: ![ProducerCredentialConfig]
  , aacReaders   :: ![ReaderCredentialConfig]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsAuthConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsAuthConfig where
  toJSON = genericToJSON (alarmOptions 3)

data AlarmsRetentionConfig = AlarmsRetentionConfig
  { arcMaxAgeSecs :: !(Maybe Word64)
  , arcMaxEvents     :: !(Maybe Word64)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsRetentionConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsRetentionConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | Operator-facing limits for the alarm subsystem. 'alcMaxEventBytes' caps
--   the body of a submitted alarm (default 256 KiB). 'alcTimeseriesQueryTimeoutSecs'
--   bounds how long one timeseries rule's query may run, 1 to 86400 s
--   (default 10 s); an overrunning query is abandoned and traced as an
--   evaluation failure.
data AlarmsLimitsConfig = AlarmsLimitsConfig
  { alcMaxEventBytes                 :: Maybe Word64
  , alcTimeseriesQueryTimeoutSecs    :: Maybe Word64
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsLimitsConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsLimitsConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | A rule that raises an alarm for every received trace message whose
--   severity is at or above @threshold@. @suppressForSecs@ (default 300)
--   bounds the alarm frequency: within one window, repeated matches from the
--   same node and namespace collapse into a single alarm via the store's
--   idempotency key (see @Cardano.Tracer.Handlers.Alarms.TraceRules@).
data AlarmsTraceRuleConfig = AlarmsTraceRuleConfig
  { atrRuleId          :: !Text
  , atrSummary         :: !(Maybe Text)
  , atrThreshold       :: !AlarmSeverity
  , atrSuppressForSecs :: !(Maybe Word64)
  , atrLabels          :: !(Maybe (Map Text Text))
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsTraceRuleConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsTraceRuleConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | A rule that periodically evaluates a @cardano-timeseries-io@ query and
--   raises an alarm when the query returns 'Truth' (or a truthy
--   'InstantVector' entry) for at least @for@ seconds. The @sourceEventId@
--   embeds the rule id and a canonical series key from the sample's labels
--   so per-series edges are deduplicated by the store.
data AlarmsTimeseriesRuleConfig = AlarmsTimeseriesRuleConfig
  { atsRuleId        :: !Text
  , atsSummary       :: !(Maybe Text)
  , atsSeverity      :: !AlarmSeverity
  , atsQuery         :: !Text
  , atsEvaluateEverySecs :: !Word64             -- ^ seconds between evaluations
  , atsForSecs           :: !(Maybe Word64)     -- ^ seconds the sample must stay truthy before publishing
  , atsRepeatEverySecs   :: !(Maybe Word64)     -- ^ seconds between reminder alarms while still true
  , atsLabels        :: !(Maybe (Map Text Text))
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsTimeseriesRuleConfig where
  parseJSON = genericParseJSON (alarmOptions 3)
instance ToJSON AlarmsTimeseriesRuleConfig where
  toJSON = genericToJSON (alarmOptions 3)

-- | Configuration for the alarm subsystem (see
--   @cardano-tracer/docs/alarm-system-concept.md@). @Nothing@ for the
--   enclosing 'Maybe' in 'TracerConfig' is the on/off switch for the whole
--   subsystem; every field below is only meaningful once it's turned on.
data AlarmsConfig = AlarmsConfig
  { alEndpoint           :: !Endpoint
  , alAllowOpenProducer  :: !(Maybe Bool)        -- ^ allow a tokenless producer
  , alAllowHttp          :: !(Maybe Bool)        -- ^ allow plain HTTP without a cert
  , alRetention          :: !AlarmsRetentionConfig  -- ^ 'defaultRetention' if omitted
  , alLimits          :: !(Maybe AlarmsLimitsConfig)
  , alEscalation      :: !(Maybe AlarmsEscalationConfig)
  , alAuthentication  :: !AlarmsAuthConfig
  , alConsumers       :: ![AlarmsConsumerConfig]
  , alTraceRules          :: !(Maybe [AlarmsTraceRuleConfig])
  , alTimeseriesRules     :: !(Maybe [AlarmsTimeseriesRuleConfig])
  , alTimeseriesStatePath :: !(Maybe FilePath)
    -- ^ JSON file where per-rule series state is persisted across
    --   restarts. 'Nothing' disables persistence.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AlarmsConfig where
  parseJSON v = do
    -- 'Endpoint' is shared with the rest of the configuration, which stays
    -- lenient; inside @alarms@ its keys are checked here.
    _ <- withObject "AlarmsConfig"
           (\o -> explicitParseFieldMaybe
                    (withObject "Endpoint" (onlyKeys ["epHost", "epPort", "epForceSSL"]))
                    o "endpoint")
           v
    -- Inject 'defaultRetention' when the YAML omits @retention@.
    let v' = case v of
          Aeson.Object o
            | not (KeyMap.member "retention" o) ->
                Aeson.Object (KeyMap.insert "retention"
                                (toJSON defaultRetention) o)
          _ -> v
    genericParseJSON (alarmOptions 2) v'
instance ToJSON AlarmsConfig where
  toJSON = genericToJSON (alarmOptions 2)

-- | 7 days by age, 100,000 events by count.
defaultRetention :: AlarmsRetentionConfig
defaultRetention = AlarmsRetentionConfig (Just 604800) (Just 100000)

-- | Options for the generic instances of the @alarms@ section. The keys an
--   operator writes are plain camelCase: the record field without its
--   prefix of @N@ characters (@alRetention@ is @retention@, @pcTokenFile@
--   is @tokenFile@). Unknown keys are an error. aeson ignores them by
--   default, so a misspelled optional key (@retention@, @traceRules@, …)
--   would be dropped without notice. @Nothing@ is omitted when encoding.
alarmOptions :: Int -> Options
alarmOptions prefixLen = defaultOptions
  { fieldLabelModifier  = lowerFirst . drop prefixLen
  , rejectUnknownFields = True
  , omitNothingFields   = True
  }

-- | 'alarmOptions' 3 with a @TaggedObject "type"@ consumer discriminator.
consumerOptions :: Options
consumerOptions = (alarmOptions 3)
  { sumEncoding            = TaggedObject "type" "contents"
  , constructorTagModifier = map toLower . drop (length ("AlarmsConsumer" :: String))
  }

lowerFirst :: String -> String
lowerFirst (c : cs) = toLower c : cs
lowerFirst []       = []

-- | The same check for an object that is not parsed by the generic
--   instances above (the shared 'Endpoint'): fail on any key outside the
--   given list.
onlyKeys :: [Aeson.Key] -> Aeson.Object -> Parser ()
onlyKeys known o = case filter (`notElem` known) (KeyMap.keys o) of
  []      -> pure ()
  unknown -> fail $ "unknown key(s) " <> keyList unknown <> "; expected one of " <> keyList known
 where
  keyList = intercalate ", " . map (show . Key.toString)

-- | The alarm envelope's wire form uses lowercase severity names (e.g.
--   @"critical"@), unlike 'SeverityS'\'s own derived 'FromJSON'\/'ToJSON'
--   instances (from @trace-dispatcher@), which serialise the capitalised
--   constructor name (@"Critical"@). Every place a severity crosses the
--   alarm system's wire boundary -- the 'AlarmEvent' envelope, YAML
--   'AlarmFilterConfig', and the @minSeverity=@ query parameter -- must go
--   through these two functions instead of 'SeverityS'\'s own instances, or
--   producers/consumers will silently disagree on casing.
alarmSeverityToText :: SeverityS -> Text
alarmSeverityToText = Text.toLower . Text.pack . show

parseAlarmSeverityText :: Text -> Maybe SeverityS
parseAlarmSeverityText t =
  lookup (Text.toLower t) [(alarmSeverityToText s, s) | s <- [minBound .. maxBound]]

-- | 'SeverityS' as it appears on the alarm wire: lowercase names.
newtype AlarmSeverity = AlarmSeverity { unAlarmSeverity :: SeverityS }
  deriving stock (Eq, Show)

instance FromJSON AlarmSeverity where
  parseJSON = withText "AlarmSeverity" \t ->
    maybe (fail ("unknown severity: " <> Text.unpack t)) (pure . AlarmSeverity)
          (parseAlarmSeverityText t)

instance ToJSON AlarmSeverity where
  toJSON = toJSON . alarmSeverityToText . unAlarmSeverity

-- | Logging mode.
data LogMode
  = FileMode    -- ^ Store items in log file.
  | JournalMode -- ^ Store items in Linux journal service.
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

-- | Format of log files.
data LogFormat
  = ForHuman   -- ^ For human (text)
  | ForMachine -- ^ For machine (JSON)
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

-- | Logging parameters.
data LoggingParams = LoggingParams
  { logRoot   :: !FilePath  -- ^ Root directory where all subdirs with logs are created.
  , logMode   :: !LogMode   -- ^ Log mode.
  , logFormat :: !LogFormat -- ^ Log format.
  }
  deriving stock (Eq, Ord, Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

-- | Connection mode.
data Network
  = AcceptAt  !Address            -- ^ Server mode: accepts connections.
  | ConnectTo !(NonEmpty Address) -- ^ Client mode: initiates connections.
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

-- | Tracer's verbosity.
data Verbosity
  = Minimum    -- ^ Display minimum of messages.
  | ErrorsOnly -- ^ Display errors only.
  | Maximum    -- ^ Display all the messages (protocols tracing, errors).
  deriving stock (Eq, Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

newtype FileOrMap = FOM (Either FilePath (Map Text Text))
  deriving stock (Eq, Show)

instance ToJSON FileOrMap where
  toJSON      (FOM fom) = either toJSON toJSON fom
  toEncoding  (FOM fom) = either toEncoding toEncoding fom

instance FromJSON FileOrMap where
  parseJSON v =
    (FOM . Left <$> parseJSON v) <|> (FOM . Right <$> parseJSON v)

-- | Tracer configuration.
data TracerConfig = TracerConfig
  { networkMagic     :: !Word32                       -- ^ Network magic from genesis the node is launched with.
  , network          :: !Network                      -- ^ How cardano-tracer will be connected to node(s).
  , loRequestNum     :: !(Maybe Word16)               -- ^ How many 'TraceObject's will be asked in each request.
  , ekgRequestFreq   :: !(Maybe Pico)                 -- ^ How often to request for EKG-metrics, in seconds.
  , hasEKG           :: !(Maybe Endpoint)             -- ^ Endpoint for EKG web-page.
  , hasPrometheus    :: !(Maybe Endpoint)             -- ^ Endpoint for Prometheus web-page.
  , hasTimeseries    :: !(Maybe Endpoint)
  , alarms           :: !(Maybe AlarmsConfig)      -- ^ Alarm subsystem configuration; 'Nothing' disables it.
  , tlsCertificate   :: !(Maybe Certificate)
    -- | Socket for tracer's to reforward on. Second member of the triplet is the list of prefixes to reforward.
    -- Third member of the triplet is the forwarder config.
  , hasForwarding  :: !(Maybe ( Network
                              , Maybe [[Text]]
                              , Log.TraceOptionForwarder
                              ))
  , logging           :: !(NonEmpty LoggingParams)  -- ^ Logging parameters.
  , rotation          :: !(Maybe RotationParams)    -- ^ Rotation parameters.
  , verbosity         :: !(Maybe Verbosity)         -- ^ Verbosity of the tracer itself.
  , metricsNoSuffix   :: !(Maybe Bool)              -- ^ Prometheus ONLY: Dropping metrics name suffixes (like "_int") increases similarity with old system names - if desired; default: False
  , metricsHelp       :: !(Maybe FileOrMap)         -- ^ Prometheus ONLY: JSON file or object containing a key-value map "metric name -> help text" for "# HELP " annotations
  , resourceFreq      :: !(Maybe Int)               -- ^ Frequency (1/millisecond) for gathering resource data.
  , ekgRequestFull    :: !(Maybe Bool)              -- ^ Request full set of metrics always, vs. deltas only (safer, but more overhead); default: False
  , prometheusLabels  :: !(Maybe (Map Text Text))   -- ^ A common label set for all Prometheus scrape targets (only used in Prometheus HTTP service discovery)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Read the tracer's configuration file.
readTracerConfig :: FilePath -> IO TracerConfig
readTracerConfig pathToConfig =
  decodeFileEither @TracerConfig pathToConfig >>= \case
    Left e -> die $ "Invalid tracer's configuration: " <> show e
    Right (config :: TracerConfig) ->
      case wellFormed config of
        Left problems -> die $ "Tracer's configuration is ill-formed: " <> problems
        Right{} -> return (nubLogging config)

  where
  -- Remove duplicate logging parameters.
  nubLogging :: TracerConfig -> TracerConfig
  nubLogging tracerConfig@TracerConfig{logging} = tracerConfig
    { logging = NE.nub logging
    }

wellFormed :: TracerConfig -> Either String ()
wellFormed TracerConfig
  { network
  , hasEKG
  , hasPrometheus
  , hasTimeseries
  , alarms
  , tlsCertificate
  , logging
  } =
  if null problems
    then Right ()
    else Left $ intercalate ", " problems
 where
  problems :: [String]
  problems = catMaybes
    [ case network of
        AcceptAt addr -> check "AcceptAt is empty" $ nullAddress addr
        ConnectTo addrs -> check "ConnectTo are empty" $ null (NE.filter (not . nullAddress) addrs)
    , check "empty logRoot(s)" $ notNull (NE.filter invalidFileMode logging)
    , check "duplicate ports in config" $ hasDuplicates ports
    , check "no host(s) in hasEKG"     . nullEndpoint =<< hasEKG
    , check "no host in hasPrometheus" . nullEndpoint =<< hasPrometheus
    , check "no host in hasTimeseries" . nullEndpoint =<< hasTimeseries
    , check "no host in alarms endpoint" . nullEndpoint . alEndpoint =<< alarms
    , check "alarms: no producer or reader credentials configured" . noCredentials =<< alarms
    , check "alarms: duplicate consumer names" . hasDuplicateConsumerNames =<< alarms
    , check "alarms: more than one open (tokenless) producer configured" . hasMultipleOpenProducers =<< alarms
    , check "alarms: open (tokenless) producer requires allowOpenProducer: true" . openProducerWithoutAllowOpenProducer =<< alarms
    , check "alarms: limits.timeseriesQueryTimeoutSecs must be between 1 and 86400" . badQueryTimeout =<< alarms
    , check "alarms: timeseriesRules require hasTimeseries to be configured" $
        maybe False (timeseriesRulesWithoutTimeseries hasTimeseries) alarms
    , check "alarms: a consumer's retry needs maxAttempts 1..100, initialBackoffSecs >= 1 and maxBackoffSecs >= initialBackoffSecs" . badRetry =<< alarms
    , check "alarms: a stdout consumer's failTransient must not be negative" . negativeFailTransient =<< alarms
    , check "alarms: a consumer's queueCapacity must be at least 1" . badQueueCapacity =<< alarms
    , check "alarms: retention needs maxAgeSecs or maxEvents, and neither may be 0" . badRetention =<< alarms
    , check "alarms: the endpoint asks for TLS (epForceSSL) but there is no tlsCertificate; configure one, or set allowHttp: true" $
        maybe False (tlsWithoutCertificate (isNothing tlsCertificate)) alarms
    , check "alarms: a reader's filter must not contain scope or labels, a history request cannot select them" . readerFilterWithScopeOrLabels =<< alarms
    , check "alarms: a producer's source must not be trace or timeseries, the sources of the built-in rules" . reservedProducerSource =<< alarms
    , check "alarms: duplicate ruleId in traceRules" . duplicateTraceRuleIds =<< alarms
    , check "alarms: duplicate ruleId in timeseriesRules" . duplicateTimeseriesRuleIds =<< alarms
    , check "alarms: a trace rule's suppressForSecs must be at least 1" . zeroSuppressFor =<< alarms
    , check "alarms: a timeseries rule's evaluateEverySecs must be between 1 and 86400" . badEvaluateEvery =<< alarms
    ]

  -- NB. every internal service's endpoint port is included here, including
  -- 'hasTimeseries' and 'alarms' (the former was previously missing from
  -- this check).
  ports :: [Port]
  ports = epPort <$> catMaybes
    [hasEKG, hasPrometheus, hasTimeseries, alEndpoint <$> alarms]

  check :: String -> Bool -> Maybe String
  check msg True  = Just msg
  check _   False = Nothing

  noCredentials :: AlarmsConfig -> Bool
  noCredentials AlarmsConfig{alAuthentication = AlarmsAuthConfig{aacProducers, aacReaders}} =
    null aacProducers && null aacReaders

  -- | At most one producer may omit @tokenFile@: with more than one, an
  --   unauthenticated request would be ambiguous as to which producer's
  --   source it should be attributed to.
  hasMultipleOpenProducers :: AlarmsConfig -> Bool
  hasMultipleOpenProducers AlarmsConfig{alAuthentication = AlarmsAuthConfig{aacProducers}} =
    length (filter isOpenProducer aacProducers) > 1

  -- | An open (tokenless) producer relaxes the alarm ingress endpoint's
  --   default deny-by-default authentication, so it is only accepted once an
  --   operator has explicitly acknowledged that with
  --   @allowOpenProducer: true@.
  openProducerWithoutAllowOpenProducer :: AlarmsConfig -> Bool
  openProducerWithoutAllowOpenProducer AlarmsConfig{alAuthentication = AlarmsAuthConfig{aacProducers}, alAllowOpenProducer} =
    any isOpenProducer aacProducers && alAllowOpenProducer /= Just True

  isOpenProducer :: ProducerCredentialConfig -> Bool
  isOpenProducer ProducerCredentialConfig{pcTokenFile} = isNothing pcTokenFile

  -- | 0 would time out every query; the upper bound keeps the value in
  --   microseconds well inside 'Int'.
  badQueryTimeout :: AlarmsConfig -> Bool
  badQueryTimeout AlarmsConfig{alLimits} =
    case alLimits >>= alcTimeseriesQueryTimeoutSecs of
      Just secs -> secs < 1 || secs > 86400
      Nothing   -> False

  hasDuplicateConsumerNames :: AlarmsConfig -> Bool
  hasDuplicateConsumerNames AlarmsConfig{alConsumers} =
    hasDuplicates (map consumerName alConsumers)

  -- | 'alTimeseriesRules' with no 'hasTimeseries' endpoint is almost certainly a mistake.
  timeseriesRulesWithoutTimeseries :: Maybe Endpoint -> AlarmsConfig -> Bool
  timeseriesRulesWithoutTimeseries hasTs AlarmsConfig{alTimeseriesRules} =
    not (null (fromMaybe [] alTimeseriesRules)) && isNothing hasTs

  badRetry :: AlarmsConfig -> Bool
  badRetry AlarmsConfig{alConsumers} = any (maybe False invalidRetry . consumerRetry) alConsumers

  invalidRetry :: AlarmsRetryConfig -> Bool
  invalidRetry AlarmsRetryConfig{arpMaxAttempts, arpInitialBackoffSecs, arpMaxBackoffSecs} =
       maybe False (\n -> n < 1 || n > 100) arpMaxAttempts
    || maybe False (< 1) arpInitialBackoffSecs
    || case (arpInitialBackoffSecs, arpMaxBackoffSecs) of
         (Just i, Just m) -> m < i
         (Nothing, Just m) -> m < 1
         _ -> False

  consumerRetry :: AlarmsConsumerConfig -> Maybe AlarmsRetryConfig
  consumerRetry AlarmsConsumerLog{}               = Nothing
  consumerRetry AlarmsConsumerWebhook{acwRetry}   = acwRetry
  consumerRetry AlarmsConsumerPagerDuty{acpRetry} = acpRetry
  consumerRetry AlarmsConsumerFile{acfRetry}      = acfRetry
  consumerRetry AlarmsConsumerStdout{acsRetry}    = acsRetry

  negativeFailTransient :: AlarmsConfig -> Bool
  negativeFailTransient AlarmsConfig{alConsumers} =
    or [ n < 0 | AlarmsConsumerStdout{acsFailTransient = Just n} <- alConsumers ]

  badQueueCapacity :: AlarmsConfig -> Bool
  badQueueCapacity AlarmsConfig{alConsumers} = any (maybe False (< 1) . consumerQueueCapacity) alConsumers

  consumerQueueCapacity :: AlarmsConsumerConfig -> Maybe Int
  consumerQueueCapacity AlarmsConsumerLog{}                       = Nothing
  consumerQueueCapacity AlarmsConsumerWebhook{acwQueueCapacity}   = acwQueueCapacity
  consumerQueueCapacity AlarmsConsumerPagerDuty{acpQueueCapacity} = acpQueueCapacity
  consumerQueueCapacity AlarmsConsumerFile{acfQueueCapacity}      = acfQueueCapacity
  consumerQueueCapacity AlarmsConsumerStdout{acsQueueCapacity}    = acsQueueCapacity

  -- | Without any limit the history and its idempotency index grow for as
  --   long as the tracer runs; a limit of 0 would empty them at every prune.
  badRetention :: AlarmsConfig -> Bool
  badRetention AlarmsConfig{alRetention = AlarmsRetentionConfig{arcMaxAgeSecs, arcMaxEvents}} =
       (isNothing arcMaxAgeSecs && isNothing arcMaxEvents)
    || arcMaxAgeSecs == Just 0
    || arcMaxEvents  == Just 0

  -- | The alarm requests carry bearer tokens, so the endpoint does not fall
  --   back to plain HTTP by itself, as the other endpoints do.
  tlsWithoutCertificate :: Bool -> AlarmsConfig -> Bool
  tlsWithoutCertificate noCertificate AlarmsConfig{alEndpoint, alAllowHttp} =
    epForceSSL alEndpoint == Just True && noCertificate && alAllowHttp /= Just True

  -- | Such a reader would get @403@ for every request: a requested filter
  --   may only narrow the reader's own, and cannot name a scope or a label.
  readerFilterWithScopeOrLabels :: AlarmsConfig -> Bool
  readerFilterWithScopeOrLabels AlarmsConfig{alAuthentication = AlarmsAuthConfig{aacReaders}} =
    or [ not (null (fromMaybe mempty afcScope)) || not (null (fromMaybe mempty afcLabels))
       | ReaderCredentialConfig{rcFilter = Just AlarmFilterConfig{afcScope, afcLabels}} <- aacReaders ]

  -- | A producer with one of these sources could post alarms as a built-in
  --   rule, and take the idempotency keys of the rule's own alarms.
  reservedProducerSource :: AlarmsConfig -> Bool
  reservedProducerSource AlarmsConfig{alAuthentication = AlarmsAuthConfig{aacProducers}} =
    any ((`elem` ["trace", "timeseries"]) . pcSource) aacProducers

  -- | The rule id is part of an alarm's idempotency key and the key of a
  --   timeseries rule's saved state.
  duplicateTraceRuleIds, duplicateTimeseriesRuleIds :: AlarmsConfig -> Bool
  duplicateTraceRuleIds AlarmsConfig{alTraceRules} =
    hasDuplicates (map atrRuleId (fromMaybe [] alTraceRules))
  duplicateTimeseriesRuleIds AlarmsConfig{alTimeseriesRules} =
    hasDuplicates (map atsRuleId (fromMaybe [] alTimeseriesRules))

  zeroSuppressFor :: AlarmsConfig -> Bool
  zeroSuppressFor AlarmsConfig{alTraceRules} =
    any ((== Just 0) . atrSuppressForSecs) (fromMaybe [] alTraceRules)

  -- | The upper bound keeps the interval in microseconds well inside 'Int'.
  badEvaluateEvery :: AlarmsConfig -> Bool
  badEvaluateEvery AlarmsConfig{alTimeseriesRules} =
    any ((\secs -> secs < 1 || secs > 86400) . atsEvaluateEverySecs) (fromMaybe [] alTimeseriesRules)

  consumerName :: AlarmsConsumerConfig -> Text
  consumerName AlarmsConsumerLog{aclName}       = aclName
  consumerName AlarmsConsumerWebhook{acwName}   = acwName
  consumerName AlarmsConsumerPagerDuty{acpName} = acpName
  consumerName AlarmsConsumerFile{acfName}      = acfName
  consumerName AlarmsConsumerStdout{acsName}    = acsName

  nullAddress :: Address -> Bool
  nullAddress (Net.LocalPipe address)       = null address
  nullAddress (Net.RemoteSocket host _port) = Text.null host

  nullEndpoint :: Endpoint -> Bool
  nullEndpoint (Endpoint host _port _) = null host

  invalidFileMode :: LoggingParams -> Bool
  invalidFileMode (LoggingParams root FileMode    _) = null root
  invalidFileMode (LoggingParams _    JournalMode _) = False

-- | Checks if a list contains duplicate elements.
hasDuplicates :: Ord a => [a] -> Bool
hasDuplicates xs = nub xs /= xs
