{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Pure mapping of an 'AlarmEvent' to a PagerDuty Events API v2 @trigger@
-- event (see @cardano-tracer/docs/alarm-pagerduty-sync.md@). Delivery is the
-- shared HTTP worker in "Cardano.Tracer.Handlers.Alarms.Consumers".
module Cardano.Tracer.Handlers.Alarms.PagerDuty
  ( defaultPagerDutyUrl
  , dedupKey
  , pagerDutyEvent
  , pagerDutySeverity
  ) where

import           Cardano.Logging.Types (SeverityS (..))
import           Cardano.Tracer.Handlers.Alarms.Types

import           Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import           Data.Bits (xor)
import qualified Data.ByteString as BS
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Text (Text)
import qualified Data.Text as Text
import           Data.Text.Encoding (encodeUtf8)
import           Data.Word (Word64, Word8)
import           Text.Printf (printf)

-- | The Events API v2 endpoint of PagerDuty's default service region.
defaultPagerDutyUrl :: Text
defaultPagerDutyUrl = "https://events.pagerduty.com/v2/enqueue"

-- | PagerDuty knows four severities.
pagerDutySeverity :: SeverityS -> Text
pagerDutySeverity = \case
  Debug     -> "info"
  Info      -> "info"
  Notice    -> "info"
  Warning   -> "warning"
  Error     -> "error"
  Critical  -> "critical"
  Alert     -> "critical"
  Emergency -> "critical"

-- | The alert event for one alarm. 'details' is not sent: it can hold Hermod
--   evidence and complete trace messages, which should not leave the system
--   by default. 'eventId' is included, so the full event can be fetched from
--   the history API.
pagerDutyEvent :: Text -> AlarmEvent -> Aeson.Value
pagerDutyEvent routingKey ev@AlarmEvent{..} = object
  [ "routing_key"  .= routingKey
  , "event_action" .= ("trigger" :: Text)
  , "dedup_key"    .= dedupKey ev
  , "client"       .= ("cardano-tracer" :: Text)
  , "payload"      .= object (
      [ "summary"        .= Text.take 1024 summary
      , "source"         .= pdSource
      , "severity"       .= pagerDutySeverity severity
      , "timestamp"      .= raisedAt
      , "component"      .= unAlarmSource source
      , "class"          .= unRuleId ruleId
      , "custom_details" .= object
          [ "eventId"       .= eventId
          , "sourceEventId" .= sourceEventId
          , "receivedAt"    .= receivedAt
          , "scope"         .= scope
          , "labels"        .= labels
          ]
      ] <> [ "group" .= network | Just network <- [Map.lookup "network" scope] ])
  ]
 where
  pdSource = case Map.lookup "nodeId" scope of
    Just nodeId | not (Text.null nodeId) -> nodeId
    _                                    -> unAlarmSource source

-- | One key per alarm condition, so that a repeat is merged into the open
--   PagerDuty alert instead of paging again. 'eventId' and 'sourceEventId'
--   change with every occurrence, so the key is built from the fields that
--   identify the condition instead.
dedupKey :: AlarmEvent -> Text
dedupKey AlarmEvent{source, ruleId, scope, labels} =
  limit $ Text.intercalate "/"
    [unAlarmSource source, unRuleId ruleId, keyValues scope, keyValues labels]
 where
  keyValues :: Map Text Text -> Text
  keyValues m = Text.intercalate "," [k <> "=" <> v | (k, v) <- Map.toAscList m]

  -- PagerDuty accepts at most 255 characters.
  limit k
    | Text.length k <= 255 = k
    | otherwise            = Text.take 238 k <> "#" <> fnv1a64Hex k

-- | 64-bit FNV-1a of the UTF-8 bytes as 16 hex digits. Unlike 'hash' from
--   @hashable@, it is the same on every build and platform.
fnv1a64Hex :: Text -> Text
fnv1a64Hex = Text.pack . printf "%016x" . BS.foldl' step 0xcbf29ce484222325 . encodeUtf8
 where
  step :: Word64 -> Word8 -> Word64
  step h b = (h `xor` fromIntegral b) * 0x100000001b3
