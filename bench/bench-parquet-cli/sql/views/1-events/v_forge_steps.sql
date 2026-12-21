-- "v_forge_steps": one row per slot a node LED, with the instant of each of the
-- forge loop's steps and the attributes the node states about the block.
-- Tier 1 (reads raw only; one node's forge loop).
--
-- Rows:    (process, slot) for every Forge.Loop.NodeIsLeader. A dense pool can
--          lead a slot more than once; this view assumes one leadership per
--          process and slot and stops the query with an error otherwise.
-- Phases:  a node may prepare a block ahead of its slot. Steps before the
--          row's start of forging (StartForgePrepared / StartForgeUnprepared)
--          are the preparation (prep_*); steps after it, or all of them where
--          the node states no start of forging, are taken in the slot. Of each
--          step, the first event in its phase counts. A preparation that was
--          discarded has steps in both phases.
-- Columns: instants (TIMESTAMP_NS); NULL where the node didn't get that far or
--          doesn't take that step (e.g. no AdoptedBlock when the forged block
--          wasn't adopted).
--   started           first leadership check for the slot (StartLeadershipCheck)
--   leader            the positive leadership decision (NodeIsLeader)
--   prep_start        start of preparation (StartPreparing)
--   prep_ticked, prep_snapshot, prep_txs
--                     ledger ticked, mempool snapshot, transactions selected: preparation
--   cert, cert_outcome
--                     certification outcome and its kind (the namespace's last
--                     component); it belongs to the preparation under way on the
--                     node, as most kinds name another block's slot
--   start_forge, path start of forging; 'prepared' / 'unprepared' as the node
--                     states it, NULL where it states neither
--   ticked, mempool_snapshot, txs
--                     ledger ticked, mempool snapshot, transactions selected: in the slot
--   rb_txs, eb_txs, txs_partial
--                     the transaction selection the block was forged from (in the
--                     slot, else the preparation's): counts for the ranking and the
--                     endorser block, and whether the selection was cut short
--   forged, adopted   ForgedBlock, AdoptedBlock (the forge loop's AdoptedBlock, after the
--                     ChainDB adopted the block: ChainDB.AddBlockEvent.AddedToCurrentChain)
--   block, block_no, block_bytes
-- Drift absorbed here:
--   * namespace renames (Forge.Loop.TickedLedgerState -> ForgeTickedLedgerState,
--     Forge.Loop.MempoolSnapshot -> ForgingMempoolSnapshot): both spellings read.
--   * Forge.Loop.StartLeadershipCheckPlus (older nodes; same slot field, plus
--     ledger figures) reads as StartLeadershipCheck.
--   * nothing relies on the deprecated "kind" field.
-- Reads the raw layer, not the per-namespace views, so absent namespaces are fine.
CREATE OR REPLACE VIEW v_forge_steps AS
WITH ev AS (
  SELECT process, ns, ts, data, slot_no(data) AS slot
  FROM raw
  WHERE ns IN ( 'Forge.Loop.StartLeadershipCheck', 'Forge.Loop.StartLeadershipCheckPlus'
              , 'Forge.Loop.NodeIsLeader'
              , 'Forge.Loop.StartPreparing'
              , 'Forge.Loop.NotCertifiable', 'Forge.Loop.Certifying', 'Forge.Loop.NoLeiosCert'
              , 'Forge.Loop.NoEndorserBlock', 'Forge.Loop.EndorserBlockNotApplicable'
              , 'Forge.Loop.EndorserBlockCutShort'
              , 'Forge.Loop.StartForgePrepared', 'Forge.Loop.StartForgeUnprepared'
              , 'Forge.Loop.TickedLedgerState',  'Forge.Loop.ForgeTickedLedgerState'
              , 'Forge.Loop.MempoolSnapshot',    'Forge.Loop.ForgingMempoolSnapshot'
              , 'Forge.Loop.PreparedTxs'
              , 'Forge.Loop.ForgedBlock'
              , 'Forge.Loop.AdoptedBlock' )
)
, leader AS (
  SELECT process, slot, ts
       , CASE WHEN count(*) OVER (PARTITION BY process, slot) > 1
              THEN error('forge_steps: ' || process || ' led slot ' || slot || ' more than once')
         END AS _unique
  FROM ev WHERE ns = 'Forge.Loop.NodeIsLeader'
)
, start_forge AS (
  SELECT process, slot
       , arg_min(ts, ts) AS ts
       , arg_min(CASE ns WHEN 'Forge.Loop.StartForgePrepared' THEN 'prepared' ELSE 'unprepared' END, ts) AS path
  FROM ev WHERE ns IN ('Forge.Loop.StartForgePrepared', 'Forge.Loop.StartForgeUnprepared')
  GROUP BY ALL
)
-- The steps that occur in both phases, each tagged with its phase.
, step AS (
  SELECT e.process, e.slot, e.ts, e.data
       , CASE WHEN e.ns IN ('Forge.Loop.TickedLedgerState', 'Forge.Loop.ForgeTickedLedgerState') THEN 'ticked'
              WHEN e.ns IN ('Forge.Loop.MempoolSnapshot', 'Forge.Loop.ForgingMempoolSnapshot') THEN 'snapshot'
              ELSE 'txs'
         END AS step
       , (sf.ts IS NOT NULL AND e.ts < sf.ts) AS ahead
  FROM ev e LEFT JOIN start_forge sf USING (process, slot)
  WHERE e.ns IN ( 'Forge.Loop.TickedLedgerState', 'Forge.Loop.ForgeTickedLedgerState'
                , 'Forge.Loop.MempoolSnapshot', 'Forge.Loop.ForgingMempoolSnapshot'
                , 'Forge.Loop.PreparedTxs' )
)
, steps AS (
  SELECT process, slot
       , min(ts) FILTER (WHERE ahead     AND step = 'ticked')   AS prep_ticked
       , min(ts) FILTER (WHERE ahead     AND step = 'snapshot') AS prep_snapshot
       , min(ts) FILTER (WHERE ahead     AND step = 'txs')      AS prep_txs
       , min(ts) FILTER (WHERE NOT ahead AND step = 'ticked')   AS ticked
       , min(ts) FILTER (WHERE NOT ahead AND step = 'snapshot') AS mempool_snapshot
       , min(ts) FILTER (WHERE NOT ahead AND step = 'txs')      AS txs
       -- the selection the block was forged from: the slot's, else the preparation's
       , arg_min(data, (ahead, ts)) FILTER (WHERE step = 'txs') AS txs_data
  FROM step GROUP BY ALL
)
, prep_start AS (
  SELECT process, slot, ts FROM ev WHERE ns = 'Forge.Loop.StartPreparing'
)
-- A certification outcome belongs to the latest preparation started on the node
-- before it, unless that preparation's selection had already finished.
, cert AS (
  SELECT p.process, p.slot
       , arg_min(c.ts, c.ts) AS ts
       , arg_min(regexp_extract(c.ns, '[^.]*$'), c.ts) AS outcome
  FROM ev c
  ASOF JOIN prep_start p ON c.process = p.process AND c.ts >= p.ts
  WHERE c.ns IN ( 'Forge.Loop.NotCertifiable', 'Forge.Loop.Certifying', 'Forge.Loop.NoLeiosCert'
                , 'Forge.Loop.NoEndorserBlock', 'Forge.Loop.EndorserBlockNotApplicable'
                , 'Forge.Loop.EndorserBlockCutShort' )
    AND NOT EXISTS (SELECT 1 FROM ev x
                    WHERE x.ns = 'Forge.Loop.PreparedTxs' AND x.process = p.process
                      AND x.slot = p.slot AND x.ts > p.ts AND x.ts <= c.ts)
  GROUP BY ALL
)
SELECT
    l.process
  , l.slot
  , s.ts                 AS started
  , l.ts                 AS leader
  , ps.ts                AS prep_start
  , st.prep_ticked
  , st.prep_snapshot
  , st.prep_txs
  , c.ts                 AS cert
  , c.outcome            AS cert_outcome
  , sf.ts                AS start_forge
  , sf.path
  , st.ticked
  , st.mempool_snapshot
  , st.txs
  , CAST(st.txs_data->>'$.rankingBlockTxs'  AS UINTEGER) AS rb_txs
  , CAST(st.txs_data->>'$.endorserBlockTxs' AS UINTEGER) AS eb_txs
  , CAST(st.txs_data->>'$.partial'          AS BOOLEAN)  AS txs_partial
  , f.ts                 AS forged
  , a.ts                 AS adopted
  , f.data->>'$.block'                       AS block
  , CAST(f.data->>'$.blockNo'   AS UBIGINT)  AS block_no
  , CAST(a.data->>'$.blockSize' AS UBIGINT)  AS block_bytes
FROM      leader l
LEFT JOIN (SELECT process, slot, min(ts) AS ts FROM ev
           WHERE ns IN ('Forge.Loop.StartLeadershipCheck', 'Forge.Loop.StartLeadershipCheckPlus') GROUP BY ALL) s USING (process, slot)
LEFT JOIN (SELECT process, slot, min(ts) AS ts FROM prep_start GROUP BY ALL) ps USING (process, slot)
LEFT JOIN steps st USING (process, slot)
LEFT JOIN cert c USING (process, slot)
LEFT JOIN start_forge sf USING (process, slot)
LEFT JOIN (SELECT process, slot, ts, data FROM ev WHERE ns = 'Forge.Loop.ForgedBlock') f USING (process, slot)
LEFT JOIN (SELECT process, slot, ts, data FROM ev WHERE ns = 'Forge.Loop.AdoptedBlock') a USING (process, slot);

COMMENT ON VIEW v_forge_steps IS 'tier 1: one row per (process, slot) a node led, with the instant of each forge-loop step, ahead of the slot (prep_*) and in it, and the forging path, certification outcome and transaction selection as the node states them (NULL where it didn''t get that far)';
