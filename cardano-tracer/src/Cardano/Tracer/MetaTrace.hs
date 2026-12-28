{-# OPTIONS_GHC -Wno-partial-fields #-}

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE BangPatterns #-}

module Cardano.Tracer.MetaTrace
  ( module Cardano.Tracer.MetaTrace
  , Trace, SeverityF (..), SeverityS (..)
  , traceWith
  ) where

import           Cardano.Logging
import           Cardano.Logging.Resources
import           Cardano.Timeseries.Component.Trace (TimeseriesTrace)
import           Cardano.Tracer.Configuration
import           Cardano.Tracer.Types (NodeId (..), NodeName)

import           Data.Aeson hiding (Error)
import qualified Data.Aeson as AE
import           Data.Functor (($>), (<&>))
import qualified Data.Map.Strict as Map
import           Data.Text as T (Text, pack)
import qualified System.IO as Sys



data TracerTrace
  = TracerBuildInfo
  | TracerParamsAre
    { ttConfigPath           :: FilePath
    , ttStateDir             :: Maybe FilePath
    , ttMinLogSeverity       :: Maybe SeverityS }
  | TracerConfigIs
    { ttConfig               :: TracerConfig
    }
  | TracerInitStarted
  | TracerInitDone
  | TracerAddNewNodeIdMapping
    { ttBimapping :: !(NodeId, NodeName)
    }
  | TracerStartedLogRotator
  | TracerStartedPrometheus
    { ttPrometheusEndpoint   :: Endpoint
    }
  | TracerStartedTimeseries
    { ttTimeseriesEndpoint   :: Endpoint
    }
  | TracerStartedMonitoring
    { ttMonitoringEndpoint   :: Endpoint
    , ttMonitoringType       :: Text
    }
  | TracerStartedAcceptors
    { ttAcceptorsAddr        :: Network }
  | TracerStartedReforwarder
  | TracerSockListen
    { ttListenAt             :: FilePath }
  | TracerSockIncoming
    { ttConnectionIncomingAt :: FilePath
    , ttAddr                 :: Text }
  | TracerSockConnecting
    { ttConnectingTo         :: FilePath }
  | TracerSockConnected
    { ttConnectedTo          :: FilePath }
  | TracerShutdownInitiated
  | TracerShutdownComplete
  | TracerError
    { ttError                :: Text }
  | TracerMissingCertificate
    { ttMissingCertificateEndpoint :: !Endpoint }
  | TracerResource
    { ttResource             :: ResourceStats }
  | TracerForwardingInterrupted
    { ttConnection           :: HowToConnect
    , ttMessage              :: String
    }
  | TracerStartedAlarms
    { ttAlarmsEndpoint       :: Endpoint
    }
  | TracerAlarmAccepted
    { ttAlarmAcceptedSource   :: Text
    , ttAlarmAcceptedRuleId   :: Text
    , ttAlarmAcceptedSeverity :: SeverityS
    }
  | TracerAlarmDuplicate
    { ttAlarmDuplicateSource        :: Text
    , ttAlarmDuplicateSourceEventId :: Text
    }
  | TracerAlarmRejected
    { ttAlarmRejectedReason  :: Text
    }
  | TracerAlarmDispatched
    { ttAlarmDispatchedConsumer :: Text
    , ttAlarmDispatchedSource   :: Text
    , ttAlarmDispatchedRuleId   :: Text
    , ttAlarmDispatchedSeverity :: SeverityS
    , ttAlarmDispatchedSummary  :: Text
    }
  -- The escalation of an alarm on one delivery path
  -- ("Cardano.Tracer.Handlers.Alarms.Escalation"): one trace per change of
  -- its state.
  | TracerAlarmEscalating
    { ttAlarmEscalatingConsumer :: Text
    , ttAlarmEscalatingEventId  :: Text
    , ttAlarmEscalatingRuleId   :: Text
    , ttAlarmEscalatingSeverity :: SeverityS
    }
  | TracerAlarmDelivered
    { ttAlarmDeliveredConsumer :: Text
    , ttAlarmDeliveredEventId  :: Text
    , ttAlarmDeliveredAttempts :: Int
    }
  | TracerAlarmRetrying
    { ttAlarmRetryingConsumer    :: Text
    , ttAlarmRetryingEventId     :: Text
    , ttAlarmRetryingAttempt     :: Int     -- ^ the attempt that failed
    , ttAlarmRetryingMaxAttempts :: Int
    , ttAlarmRetryingBackoffSecs :: Double  -- ^ the wait before the next attempt
    , ttAlarmRetryingReason      :: Text
    }
  | TracerAlarmPermanentlyFailed
    { ttAlarmPermanentlyFailedConsumer :: Text
    , ttAlarmPermanentlyFailedEventId  :: Text
    , ttAlarmPermanentlyFailedAttempts :: Int  -- ^ 0: refused before an attempt (queue full)
    , ttAlarmPermanentlyFailedReason   :: Text
    }
  | TracerAlarmCancelled
    { ttAlarmCancelledConsumer :: Text
    , ttAlarmCancelledEventId  :: Text
    , ttAlarmCancelledAttempts :: Int
    }
  | TracerAlarmHistoryRead
    { ttAlarmHistoryReader      :: Text
    , ttAlarmHistoryResultCount :: Int
    }
  | TracerAlarmTimeseriesEvalFailed
    { ttAlarmTimeseriesEvalFailedRule   :: Text
    , ttAlarmTimeseriesEvalFailedReason :: Text
    }
  deriving Show

-- | A bundle of domain-split tracers used in the application.
data TraceBundle = TraceBundle{
  -- | A tracer used to trace all kinds of things happening in the application.
  assorted :: !(Trace IO TracerTrace),
  -- | A tracer that has to do only with timeseries storing/querying/pruning etc.
  timeseries :: !(Trace IO TimeseriesTrace)
}

instance LogFormatting TracerTrace where
  forHuman (TracerForwardingInterrupted howToConnect msg) =
      T.pack $ "connection with " <> show howToConnect <> " failed: " <> msg
  forHuman _ = ""

  forMachine _dtal = \case
    TracerBuildInfo -> mconcat
      [ "kind" .= AE.String "TracerBuildInfo"
      ]
    TracerParamsAre{..} -> mconcat
      [ "configPath"     .= ttConfigPath
      , "stateDir"       .= ttStateDir
      , "minLogSeverity" .= ttMinLogSeverity
      , "kind"           .= AE.String "TracerParamsAre"
      ]
    TracerConfigIs{..} -> mconcat
      [ "config" .= ttConfig
      , "kind"   .= AE.String "TracerConfigIs"
      ]
    TracerInitStarted -> mconcat
      [ "kind" .= AE.String "TracerInitStarted"
      ]
    TracerInitDone -> mconcat
      [ "kind" .= AE.String "TracerInitDone"
      ]
    TracerAddNewNodeIdMapping (NodeId nodeId, nodeName) -> mconcat
      [ "kind"     .= AE.String "TracerAddNewNodeIdMapping"
      , "nodeId"   .= AE.String nodeId
      , "nodeName" .= AE.String nodeName
      ]
    TracerStartedLogRotator -> mconcat
      [ "kind" .= AE.String "TracerStartedLogRotator"
      ]
    TracerStartedPrometheus{..} -> mconcat
      [ "kind"     .= AE.String "TracerStartedPrometheus"
      , "endpoint" .= ttPrometheusEndpoint
      ]
    TracerStartedTimeseries{..} -> mconcat
      [ "kind"     .= AE.String "TracerStartedTimeseries"
      , "endpoint" .= ttTimeseriesEndpoint
      ]
    TracerStartedMonitoring{..} -> mconcat
      [ "kind"     .= AE.String "TracerStartedMonitoring"
      , "endpoint" .= ttMonitoringEndpoint
      , "type"     .= ttMonitoringType
      ]
    TracerStartedAcceptors{..} -> mconcat
      [ "kind"          .= AE.String "TracerStartedAcceptors"
      , "AcceptorsAddr" .= ttAcceptorsAddr
      ]
    TracerStartedReforwarder -> mconcat
      [ "kind" .= AE.String "TracerStartedReforwarder"
      ]
    TracerSockListen{..} -> mconcat
      [ "kind"     .= AE.String "TracerSockListen"
      , "listenAt" .= ttListenAt
      ]
    TracerSockIncoming{..} -> mconcat
      [ "kind"                 .= AE.String "TracerSockIncoming"
      , "connectionIncomingAt" .= ttConnectionIncomingAt
      , "addr"                 .= ttAddr
      ]
    TracerSockConnecting{..} -> mconcat
      [ "kind"                 .= AE.String "TracerSockConnecting"
      , "connectionIncomingAt" .= ttConnectingTo
      ]
    TracerSockConnected{..} -> mconcat
      [ "kind"        .= AE.String "TracerSockConnected"
      , "connectedTo" .= ttConnectedTo
      ]
    TracerShutdownInitiated -> mconcat
      [ "kind" .= AE.String "TracerShutdownInitiated"
      ]
    TracerShutdownComplete -> mconcat
      [ "kind" .= AE.String "TracerShutdownComplete"
      ]
    TracerMissingCertificate{..} -> mconcat
      [ "kind"     .= AE.String "TracerMissingCertificate"
      , "endpoint" .= ttMissingCertificateEndpoint
      ]
    TracerError{..} -> mconcat
      [ "kind"  .= AE.String "TracerError"
      , "error" .= ttError
      ]
    TracerResource{..} -> forMachine _dtal ttResource
    TracerForwardingInterrupted{..} -> mconcat
      [ "kind"    .= AE.String "TracerForwardingInterrupted"
      , "conn"    .= ttConnection
      , "message" .= ttMessage
      ]
    TracerStartedAlarms{..} -> mconcat
      [ "kind"     .= AE.String "TracerStartedAlarms"
      , "endpoint" .= ttAlarmsEndpoint
      ]
    TracerAlarmAccepted{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmAccepted"
      , "source"   .= ttAlarmAcceptedSource
      , "ruleId"   .= ttAlarmAcceptedRuleId
      , "severity" .= ttAlarmAcceptedSeverity
      ]
    TracerAlarmDuplicate{..} -> mconcat
      [ "kind"          .= AE.String "TracerAlarmDuplicate"
      , "source"        .= ttAlarmDuplicateSource
      , "sourceEventId" .= ttAlarmDuplicateSourceEventId
      ]
    TracerAlarmRejected{..} -> mconcat
      [ "kind"   .= AE.String "TracerAlarmRejected"
      , "reason" .= ttAlarmRejectedReason
      ]
    TracerAlarmDispatched{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmDispatched"
      , "consumer" .= ttAlarmDispatchedConsumer
      , "source"   .= ttAlarmDispatchedSource
      , "ruleId"   .= ttAlarmDispatchedRuleId
      , "severity" .= ttAlarmDispatchedSeverity
      , "summary"  .= ttAlarmDispatchedSummary
      ]
    TracerAlarmEscalating{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmEscalating"
      , "consumer" .= ttAlarmEscalatingConsumer
      , "eventId"  .= ttAlarmEscalatingEventId
      , "ruleId"   .= ttAlarmEscalatingRuleId
      , "severity" .= ttAlarmEscalatingSeverity
      ]
    TracerAlarmDelivered{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmDelivered"
      , "consumer" .= ttAlarmDeliveredConsumer
      , "eventId"  .= ttAlarmDeliveredEventId
      , "attempts" .= ttAlarmDeliveredAttempts
      ]
    TracerAlarmRetrying{..} -> mconcat
      [ "kind"        .= AE.String "TracerAlarmRetrying"
      , "consumer"    .= ttAlarmRetryingConsumer
      , "eventId"     .= ttAlarmRetryingEventId
      , "attempt"     .= ttAlarmRetryingAttempt
      , "maxAttempts" .= ttAlarmRetryingMaxAttempts
      , "backoffSecs" .= ttAlarmRetryingBackoffSecs
      , "reason"      .= ttAlarmRetryingReason
      ]
    TracerAlarmPermanentlyFailed{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmPermanentlyFailed"
      , "consumer" .= ttAlarmPermanentlyFailedConsumer
      , "eventId"  .= ttAlarmPermanentlyFailedEventId
      , "attempts" .= ttAlarmPermanentlyFailedAttempts
      , "reason"   .= ttAlarmPermanentlyFailedReason
      ]
    TracerAlarmCancelled{..} -> mconcat
      [ "kind"     .= AE.String "TracerAlarmCancelled"
      , "consumer" .= ttAlarmCancelledConsumer
      , "eventId"  .= ttAlarmCancelledEventId
      , "attempts" .= ttAlarmCancelledAttempts
      ]
    TracerAlarmHistoryRead{..} -> mconcat
      [ "kind"        .= AE.String "TracerAlarmHistoryRead"
      , "reader"      .= ttAlarmHistoryReader
      , "resultCount" .= ttAlarmHistoryResultCount
      ]
    TracerAlarmTimeseriesEvalFailed{..} -> mconcat
      [ "kind"   .= AE.String "TracerAlarmTimeseriesEvalFailed"
      , "rule"   .= ttAlarmTimeseriesEvalFailedRule
      , "reason" .= ttAlarmTimeseriesEvalFailedReason
      ]

instance MetaTrace TracerTrace where
    namespaceFor TracerBuildInfo {} = Namespace [] ["BuildInfo"]
    namespaceFor TracerParamsAre {} = Namespace [] ["ParamsAre"]
    namespaceFor TracerConfigIs {} = Namespace [] ["ConfigIs"]
    namespaceFor TracerInitStarted = Namespace [] ["InitStart"]
    namespaceFor TracerInitDone = Namespace [] ["InitDone"]
    namespaceFor TracerAddNewNodeIdMapping {} = Namespace [] ["AddNewNodeIdMapping"]
    namespaceFor TracerStartedLogRotator = Namespace [] ["StartedLogRotator"]
    namespaceFor TracerStartedPrometheus{} = Namespace [] ["StartedPrometheus"]
    namespaceFor TracerStartedTimeseries{} = Namespace [] ["StartedTimeseriers"]
    namespaceFor TracerStartedMonitoring{} = Namespace [] ["StartedMonitoring"]
    namespaceFor TracerStartedAcceptors {} = Namespace [] ["StartedAcceptors"]
    namespaceFor TracerStartedReforwarder = Namespace [] ["StartedReforwarder"]
    namespaceFor TracerSockListen {} = Namespace [] ["SockListen"]
    namespaceFor TracerSockIncoming {} = Namespace [] ["SockIncoming"]
    namespaceFor TracerSockConnecting {} = Namespace [] ["SockConnecting"]
    namespaceFor TracerSockConnected {} = Namespace [] ["SockConnected"]
    namespaceFor TracerShutdownInitiated = Namespace [] ["ShutdownInitiated"]
    namespaceFor TracerShutdownComplete = Namespace [] ["ShutdownComplete"]
    namespaceFor TracerMissingCertificate {} = Namespace [] ["MissingCertificate"]
    namespaceFor TracerError {} = Namespace [] ["Error"]
    namespaceFor TracerResource {} = Namespace [] ["Resources"]
    namespaceFor TracerForwardingInterrupted {} = Namespace [] ["ForwardingInterrupted"]
    namespaceFor TracerStartedAlarms {} = Namespace [] ["StartedAlarms"]
    namespaceFor TracerAlarmAccepted {} = Namespace [] ["AlarmAccepted"]
    namespaceFor TracerAlarmDuplicate {} = Namespace [] ["AlarmDuplicate"]
    namespaceFor TracerAlarmRejected {} = Namespace [] ["AlarmRejected"]
    namespaceFor TracerAlarmDispatched {} = Namespace [] ["AlarmDispatched"]
    namespaceFor TracerAlarmEscalating {} = Namespace [] ["AlarmEscalating"]
    namespaceFor TracerAlarmDelivered {} = Namespace [] ["AlarmDelivered"]
    namespaceFor TracerAlarmRetrying {} = Namespace [] ["AlarmRetrying"]
    namespaceFor TracerAlarmPermanentlyFailed {} = Namespace [] ["AlarmPermanentlyFailed"]
    namespaceFor TracerAlarmCancelled {} = Namespace [] ["AlarmCancelled"]
    namespaceFor TracerAlarmHistoryRead {} = Namespace [] ["AlarmHistoryRead"]
    namespaceFor TracerAlarmTimeseriesEvalFailed {} = Namespace [] ["AlarmTimeseriesEvalFailed"]

    severityFor (Namespace _ ["BuildInfo"]) _ = Just Info
    severityFor (Namespace _ ["ParamsAre"]) _ = Just Warning
    severityFor (Namespace _ ["ConfigIs"]) _ = Just Warning
    severityFor (Namespace _ ["InitStart"]) _ = Just Info
    severityFor (Namespace _ ["InitDone"]) _ = Just Info
    severityFor (Namespace _ ["AddNewNodeIdMapping"]) _ = Just Info
    severityFor (Namespace _ ["StartedLogRotator"]) _ = Just Info
    severityFor (Namespace _ ["StartedPrometheus"]) _ = Just Info
    severityFor (Namespace _ ["StartedTimeseries"]) _ = Just Info
    severityFor (Namespace _ ["StartedMonitoring"]) _ = Just Info
    severityFor (Namespace _ ["StartedAcceptors"]) _ = Just Info
    severityFor (Namespace _ ["StartedReforwarder"]) _ = Just Info
    severityFor (Namespace _ ["SockListen"]) _ = Just Info
    severityFor (Namespace _ ["SockIncoming"]) _ = Just Info
    severityFor (Namespace _ ["SockConnecting"]) _ = Just Info
    severityFor (Namespace _ ["SockConnected"]) _ = Just Info
    severityFor (Namespace _ ["MissingCertificate"]) _ = Just Warning
    severityFor (Namespace _ ["ShutdownInitiated"]) _ = Just Warning
    severityFor (Namespace _ ["ShutdownComplete"]) _ = Just Warning
    severityFor (Namespace _ ["Error"]) _ = Just Error
    severityFor (Namespace _ ["Resources"]) _ = Just Info
    severityFor (Namespace _ ["ForwardingInterrupted"]) _ = Just Warning
    severityFor (Namespace _ ["StartedAlarms"]) _ = Just Info
    severityFor (Namespace _ ["AlarmAccepted"]) _ = Just Info
    severityFor (Namespace _ ["AlarmDuplicate"]) _ = Just Debug
    severityFor (Namespace _ ["AlarmRejected"]) _ = Just Warning
    severityFor (Namespace _ ["AlarmDispatched"]) _ = Just Info
    severityFor (Namespace _ ["AlarmEscalating"]) _ = Just Info
    severityFor (Namespace _ ["AlarmDelivered"]) _ = Just Info
    severityFor (Namespace _ ["AlarmRetrying"]) _ = Just Warning
    severityFor (Namespace _ ["AlarmPermanentlyFailed"]) _ = Just Error
    severityFor (Namespace _ ["AlarmCancelled"]) _ = Just Warning
    severityFor (Namespace _ ["AlarmHistoryRead"]) _ = Just Info
    severityFor (Namespace _ ["AlarmTimeseriesEvalFailed"]) _ = Just Warning
    severityFor _ _ = Nothing

    documentFor _ = Just ""

    allNamespaces = [
        Namespace [] ["BuildInfo"]
      , Namespace [] ["ParamsAre"]
      , Namespace [] ["ConfigIs"]
      , Namespace [] ["InitStart"]
      , Namespace [] ["InitDone"]
      , Namespace [] ["AddNewNodeIdMapping"]
      , Namespace [] ["StartedLogRotator"]
      , Namespace [] ["StartedPrometheus"]
      , Namespace [] ["StartedTimeseries"]
      , Namespace [] ["StartedMonitoring"]
      , Namespace [] ["StartedAcceptors"]
      , Namespace [] ["StartedReforwarder"]
      , Namespace [] ["SockListen"]
      , Namespace [] ["SockIncoming"]
      , Namespace [] ["SockConnecting"]
      , Namespace [] ["SockConnected"]
      , Namespace [] ["MissingCertificate"]
      , Namespace [] ["ShutdownInitiated"]
      , Namespace [] ["ShutdownComplete"]
      , Namespace [] ["Error"]
      , Namespace [] ["Resources"]
      , Namespace [] ["ForwardingInterrupted"]
      , Namespace [] ["StartedAlarms"]
      , Namespace [] ["AlarmAccepted"]
      , Namespace [] ["AlarmDuplicate"]
      , Namespace [] ["AlarmRejected"]
      , Namespace [] ["AlarmDispatched"]
      , Namespace [] ["AlarmEscalating"]
      , Namespace [] ["AlarmDelivered"]
      , Namespace [] ["AlarmRetrying"]
      , Namespace [] ["AlarmPermanentlyFailed"]
      , Namespace [] ["AlarmCancelled"]
      , Namespace [] ["AlarmHistoryRead"]
      , Namespace [] ["AlarmTimeseriesEvalFailed"]
      ]

stderrShowTracer :: Show a => Trace IO a
stderrShowTracer =  contramapM'
    (either (const $ pure ()) (Sys.hPrint Sys.stderr) . snd)

mkTracerTracer :: Trace IO FormattedMessage -> SeverityF -> IO (Trace IO TracerTrace)
mkTracerTracer std defSeverity =
    machineFormatter std
    >>= filterSeverityFromConfig
    >>= \t ->
          let finalTracer = withNames ["Tracer"] (withSeverity t)
          in configTracerTracer finalTracer $> finalTracer
  where
    configTracerTracer :: Trace IO TracerTrace -> IO ()
    configTracerTracer tr = do
      configReflection <- emptyConfigReflection
      configureTracers configReflection initialTraceConfig [tr]
     where
       initialTraceConfig :: TraceConfig
       initialTraceConfig = emptyTraceConfig {
         tcOptions = Map.fromList [([], [ConfSeverity defSeverity]), (["Tracer"], [ConfDetail DMaximum])]
       }

mkTimeseriesTracer :: Trace IO FormattedMessage -> IO (Trace IO TimeseriesTrace)
mkTimeseriesTracer std = do
 !tr <- machineFormatter std >>= filterSeverityFromConfig <&> withNames ["Tracer"] . withSeverity
 configReflection <- emptyConfigReflection
 configureTracers configReflection cfg [tr]
 pure tr
 where
   cfg :: TraceConfig
   cfg = emptyTraceConfig {tcOptions = Map.fromList [([], [ConfSeverity (SeverityF (Just Info))])]}

mkTraceBundle :: SeverityF -> IO TraceBundle
mkTraceBundle sev = do
  !std <- standardTracer
  TraceBundle <$> mkTracerTracer std sev <*> mkTimeseriesTracer std
