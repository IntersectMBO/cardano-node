-- "locli_blockprop_forger(...)": locli's forger-side block propagation, the
-- cdfForger* CDFs of analysis/blockprop.json, one row per CDF. Needs
-- blockprop.sql; filters as described there.
--
--   SELECT * FROM locli_blockprop_forger(filters := locli_filter(unitary := true, min_adoptions := 5));
--
-- PURPOSE: cross-checking locli (see blockprop.sql). User content
-- (user_sql/README.md): not reviewed like sql/.
--
-- ONE SAMPLE PER ACCEPTED MAIN-CHAIN BLOCK, from its forger's events (locli's
-- BlockForge), seconds; a step whose traces are missing gives no sample:
-- The forge-loop instants are the block's slot's (THE FORGE LOOP in
-- blockprop.sql): "ahead" steps came before StartForge*, the others after it
-- (all of them, without StartForge*). "With a path" means a StartForge* was
-- traced.
--   cdfForgerStart        slot start -> StartLeadershipCheck
--   cdfForgerBlkCtx       StartLeadershipCheck -> BlockContext
--   cdfForgerLgrState     with a path: StartForge* -> LedgerState;
--                         else BlockContext -> LedgerState
--   cdfForgerLgrView      LedgerState -> LedgerView
--   cdfForgerLead         LedgerView (else StartLeadershipCheck) -> NodeIsLeader
--   cdfForgerPrepStart    NodeIsLeader -> StartPreparing
--   cdfForgerPrepTicked   StartPreparing -> ForgeTickedLedgerState, ahead
--   cdfForgerPrepCert     ForgeTickedLedgerState, ahead -> certification outcome
--   cdfForgerPrepMemSnap  the outcome (else ForgeTickedLedgerState, ahead) ->
--                         ForgingMempoolSnapshot, ahead
--   cdfForgerPrepTxs      ForgingMempoolSnapshot, ahead -> PreparedTxs, ahead
--   cdfForgerPreparation  StartPreparing -> PreparedTxs, ahead
--   cdfForgerPrepared     slot start -> PreparedTxs, ahead
--   cdfForgerStartForge   slot start -> StartForge*
--   cdfForgerTicked       with a path: LedgerState (else StartForge*) ->
--                         ForgeTickedLedgerState; else NodeIsLeader -> ForgeTickedLedgerState
--   cdfForgerMemSnap      ForgeTickedLedgerState -> ForgingMempoolSnapshot
--   cdfForgerTxsSelected  ForgingMempoolSnapshot -> PreparedTxs
--   cdfForgerForge        prepared: StartForgePrepared -> ForgedBlock (from
--                         ForgedEndorserBlock when traced); unprepared: the latest
--                         of PreparedTxs, ForgingMempoolSnapshot,
--                         ForgeTickedLedgerState, StartForgeUnprepared -> ForgedBlock;
--                         no path: ForgingMempoolSnapshot (else NodeIsLeader) -> ForgedBlock
--   cdfForgerForgedCum    slot start -> ForgedBlock
--   cdfForgerAnnounce     ForgedBlock -> first announcement (ServerHeader.Update)
--   cdfForgerAnnounceCum  slot start -> first announcement
--   cdfForgerSend         ForgedBlock -> first BlockFetch.Server.SendBlock
--   cdfForgerAdoption     ForgedBlock -> first adoption (AddedToCurrentChain or AdoptedBlock)
--
-- Fields:
-- --------
-- * metric    The blockprop.json field.
-- * size, average, median, stddev, min, max   As locli's CDF (cdfSize,
--             cdfAverage, cdfMedian, cdfStddev, cdfRange).
-- * centiles  The standard centiles: list of {centile, value} (cdfSamples).
CREATE OR REPLACE MACRO locli_blockprop_forger(filters := NULL) AS TABLE
WITH c AS MATERIALIZED (SELECT * FROM locli_bp_chain(filters := filters) WHERE accepted)
SELECT r.metric AS metric, r.cdf.size AS size, r.cdf.average AS average, r.cdf.median AS median, r.cdf.stddev AS stddev, r.cdf.min AS min, r.cdf.max AS max, r.cdf.centiles AS centiles
FROM (
  SELECT unnest([
      {'metric': 'cdfForgerStart',       'cdf': locli_cdf(list(forger_start)        FILTER (WHERE forger_start        IS NOT NULL))},
      {'metric': 'cdfForgerBlkCtx',      'cdf': locli_cdf(list(forger_blkctx)       FILTER (WHERE forger_blkctx       IS NOT NULL))},
      {'metric': 'cdfForgerLgrState',    'cdf': locli_cdf(list(forger_lgrstate)     FILTER (WHERE forger_lgrstate     IS NOT NULL))},
      {'metric': 'cdfForgerLgrView',     'cdf': locli_cdf(list(forger_lgrview)      FILTER (WHERE forger_lgrview      IS NOT NULL))},
      {'metric': 'cdfForgerLead',        'cdf': locli_cdf(list(forger_lead)         FILTER (WHERE forger_lead         IS NOT NULL))},
      {'metric': 'cdfForgerPrepStart',   'cdf': locli_cdf(list(forger_prep_start)   FILTER (WHERE forger_prep_start   IS NOT NULL))},
      {'metric': 'cdfForgerPrepTicked',  'cdf': locli_cdf(list(forger_prep_ticked)  FILTER (WHERE forger_prep_ticked  IS NOT NULL))},
      {'metric': 'cdfForgerPrepCert',    'cdf': locli_cdf(list(forger_prep_cert)    FILTER (WHERE forger_prep_cert    IS NOT NULL))},
      {'metric': 'cdfForgerPrepMemSnap', 'cdf': locli_cdf(list(forger_prep_memsnap) FILTER (WHERE forger_prep_memsnap IS NOT NULL))},
      {'metric': 'cdfForgerPrepTxs',     'cdf': locli_cdf(list(forger_prep_txs)     FILTER (WHERE forger_prep_txs     IS NOT NULL))},
      {'metric': 'cdfForgerPreparation', 'cdf': locli_cdf(list(forger_preparation)  FILTER (WHERE forger_preparation  IS NOT NULL))},
      {'metric': 'cdfForgerPrepared',    'cdf': locli_cdf(list(forger_prepared)     FILTER (WHERE forger_prepared     IS NOT NULL))},
      {'metric': 'cdfForgerStartForge',  'cdf': locli_cdf(list(forger_start_forge)  FILTER (WHERE forger_start_forge  IS NOT NULL))},
      {'metric': 'cdfForgerTicked',      'cdf': locli_cdf(list(forger_ticked)       FILTER (WHERE forger_ticked       IS NOT NULL))},
      {'metric': 'cdfForgerMemSnap',     'cdf': locli_cdf(list(forger_memsnap)      FILTER (WHERE forger_memsnap      IS NOT NULL))},
      {'metric': 'cdfForgerTxsSelected', 'cdf': locli_cdf(list(forger_txs_selected) FILTER (WHERE forger_txs_selected IS NOT NULL))},
      {'metric': 'cdfForgerForge',       'cdf': locli_cdf(list(forger_forge)        FILTER (WHERE forger_forge        IS NOT NULL))},
      {'metric': 'cdfForgerForgedCum',   'cdf': locli_cdf(list(forger_forged_cum)   FILTER (WHERE forger_forged_cum   IS NOT NULL))},
      {'metric': 'cdfForgerAnnounce',    'cdf': locli_cdf(list(forger_announce)     FILTER (WHERE forger_announce     IS NOT NULL))},
      {'metric': 'cdfForgerAnnounceCum', 'cdf': locli_cdf(list(forger_announce_cum) FILTER (WHERE forger_announce_cum IS NOT NULL))},
      {'metric': 'cdfForgerSend',        'cdf': locli_cdf(list(forger_send)         FILTER (WHERE forger_send         IS NOT NULL))},
      {'metric': 'cdfForgerAdoption',    'cdf': locli_cdf(list(forger_adoption)     FILTER (WHERE forger_adoption     IS NOT NULL))}
    ]) AS r
  FROM c);
