{ lib
, nodeSpec
, tracer
, tracing_backend
## Whether the node keeps its trace metrics in the in-memory store that trace
## forwarding sends to the tracer: without it, the Forwarder has no metrics.
, ekg_backend ? true
## The profile's trace options by namespace, laid over the ones below.
, trace_options ? {}
}:
cfg:

with lib;
let

  trace-dispatcher =
    recursiveUpdate
    (removeAttrs cfg ["TraceOptionForwarder"])
  {
    TraceOptionResourceFrequency = 1000;
    TraceOptionNodeName = nodeSpec.name;

  ## Set this value to cover our log line rate (~70Hz) on typical bench machines (not the apex hardware).
  ## It should avoid seeing "TraceObject queue overflowed. Dropped xxx messages ..." on a bench node's stderr.
    TraceOptionForwarder = {
      queueSize = 192;
    };

  ## Please see the generated tracing configuration reference at:
  ##
  ## https://github.com/intersectmbo/cardano-node/blob/master/doc/new-tracing/tracers_doc_generated.md#trace-messages
  ##
    TraceOptions  = recursiveUpdate {
      "" =
        { severity = "Notice";
          backends = [
            "Stdout MachineFormat"
            ] ++ optional ekg_backend
                 "EKGBackend"
              ++ optional tracer
                 "Forwarder";
        };

      ## This is a list with all tracers, adopted to the on and off state
      ## in old tracing
      "BlockFetch.Client".severity = "Debug";
      "BlockFetch.Decision".severity = "Notice";
      "BlockFetch.Remote".severity = "Notice";
      "BlockFetch.Remote.Serialised".severity = "Notice";
      "BlockFetch.Server".severity = "Debug";
      "BlockchainTime".severity = "Notice";
      "ChainDB".severity = "Debug";
      "ChainDB.LedgerEvent.Flavor.V1".severity = "Silence";
      "ChainDB.LedgerEvent.Flavor.V2".severity = "Silence";
      "ChainDB.PerasCertDbEvent".severity = "Silence";
      "ChainDB.ReplayBlock.LedgerReplay".severity = "Notice";
      "ChainSync.Client".severity = "Debug";
      "ChainSync.Local".severity = "Notice";
      "ChainSync.Remote".severity = "Notice";
      "ChainSync.Remote.Serialised".severity = "Notice";
      "ChainSync.ServerBlock".severity = "Notice";
      "ChainSync.ServerHeader".severity = "Debug";
      "Consensus.GSM".severity = "Info";
      "Forge.Loop".severity = "Debug";
      "Forge.StateInfo".severity = "Debug";
      "Mempool".severity = "Debug";
      "Mempool.Synced".severity = "Silence";
      "Net".severity = "Notice";
      "Net.AcceptPolicy".severity = "Debug";
      "Net.ConnectionManager.Local".severity = "Debug";
      "Net.ConnectionManager.Remote".severity = "Debug";
      "Net.DNSResolver".severity = "Notice";
      "Net.ErrorPolicy".severity = "Debug";
      "Net.Handshake.Local".severity = "Debug";
      "Net.Handshake.Remote".severity = "Debug";
      "Net.InboundGovernor.Local".severity = "Debug";
      "Net.InboundGovernor.Local.RemoteState".severity = "Info";
      "Net.InboundGovernor.Remote".severity = "Debug";
      "Net.InboundGovernor.Transition".severity = "Debug";
      "Net.Mux.Local".severity = "Notice";
      "Net.Mux.Remote".severity = "Notice";
      "Net.PeerSelection.Actions".severity = "Debug";
      "Net.PeerSelection.Counters".detail = "DMinimal";
      "Net.PeerSelection.Counters".severity = "Debug";
      "Net.PeerSelection.Initiator".severity = "Notice";
      "Net.PeerSelection.Responder".severity = "Notice";
      "Net.PeerSelection.Selection".severity = "Debug";
      "Net.Peers.Ledger".severity = "Debug";
      "Net.Peers.LocalRoot".severity = "Debug";
      "Net.Peers.PublicRoot".severity = "Debug";
      "Net.Server.Local".severity = "Debug";
      "Net.Server.Remote".severity = "Debug";
      "NodeState".severity = "Notice";
      "LedgerMetrics".severity = "Info";
      "Resources".severity = "Debug";
      "Shutdown".severity = "Notice";
      "Startup".severity = "Notice";
      "Startup.DiffusionInit".severity = "Debug";
      "StateQueryServer".severity = "Notice";
      "TxSubmission.Local".severity = "Notice";
      "TxSubmission.LocalServer".severity = "Notice";
      "TxSubmission.MonitorClient".severity = "Notice";
      "TxSubmission.Remote".severity = "Notice";
      "TxSubmission.TxInbound".severity = "Debug";
      "TxSubmission.TxOutbound".severity = "Notice";
      "Version.NodeVersion".severity = "Info";

      ## These messages are UTxO-HD specific. On a regular node, the tracing system might warn at startup about config incosistencies (as those tracers do not exist).
      ## This warning is expected, and can be safely ignored.
      ## Silencing the tracers below aims at having a comparable log line rates (msgs per second) on UTxO-HD and regular nodes.
      "ChainDB.LedgerEvent.Forker".severity = "Silence";
      "Mempool.AttemptAdd".severity = "Silence";
      "Mempool.LedgerFound".severity = "Silence";
      "Mempool.LedgerNotFound".severity = "Silence";
      "Mempool.SyncNotNeeded".severity = "Silence";

      ## enable this to investigate tx validation errors, e.g. fee to small for Plutus script txns
      ## comes with too much overhead to be the default for benchmarks
      # "Mempool.RejectedTx".detail = "DDetailed";
      } trace_options;
  };

in
{
  inherit trace-dispatcher;
}.${tracing_backend}
