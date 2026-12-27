-- "chk_empty_block": every block forged without transactions while the
-- forger's mempool held some, one row per forging. A check: no row means
-- passed.
--
-- Forged without transactions: Forge.Loop.ForgedBlock with
-- measure.txSizeBytes 0. Not counted as empty: a block certifying an endorser
-- block (certifiedEndorserBlock; it carries no transactions by design) and a
-- block announcing one (a Forge.Loop.ForgedEndorserBlock naming it as
-- rankingBlock; its transactions can all be in the endorser block).
-- The mempool: the forger's last mempool size trace (v_mempool_sizes) at or
-- before the block's mempool snapshot, i.e. the forger's latest
-- Forge.Loop.ForgingMempoolSnapshot for the block's slot before the forging
-- (ahead of the slot for a prepared block, in it otherwise).
-- With it, as reported by the node: how that snapshot was computed, the
-- latest Mempool.GetSnapshotFor for the slot at or before it (EndReached: all
-- transactions reapplied; TimeoutReached: the time limit cut it short).
--
-- RELIES ON ForgedBlock's measure (nodes from 11.3 on). Without it no block
-- counts as empty and this check passes vacuously.
--
-- Check columns (the same for every check):
-- * check_name   'empty_block'.
-- * process      The forger.
-- * ts           When it forged the block.
-- * observed     The block, its slot, the mempool's transactions at the last
--                size trace before the snapshot (with that trace's time), and,
--                where traced, the snapshot computation's outcome, steps,
--                duration and time limit.
-- * expected     "transactions in a block forged while the mempool held some".
CREATE OR REPLACE VIEW chk_empty_block AS
WITH
  empty AS (
    SELECT process, ts, (data->>'$.block') AS hash, slot_no(data) AS slot
    FROM raw
    WHERE ns = 'Forge.Loop.ForgedBlock'
      AND CAST((data->>'$.measure.txSizeBytes') AS UBIGINT) = 0
      AND (data->>'$.certifiedEndorserBlock') IS NULL),
  announcing AS (
    SELECT DISTINCT process, (data->>'$.rankingBlock') AS hash
    FROM raw WHERE ns = 'Forge.Loop.ForgedEndorserBlock'),
  snapshots AS (
    SELECT process, ts, slot_no(data) AS slot
    FROM raw WHERE ns = 'Forge.Loop.ForgingMempoolSnapshot'),
  computed AS (
    SELECT process, ts, slot_no(data) AS slot, (data->>'$.done') AS done,
           (data->>'$.steps') AS steps, CAST((data->>'$.duration') AS DOUBLE) AS duration_s,
           CAST((data->>'$.timeLimit') AS DOUBLE) AS limit_s
    FROM raw WHERE ns = 'Mempool.GetSnapshotFor'),
  fed AS (
    SELECT e.process, e.ts, e.hash, e.slot, max(s.ts) AS snapshot_ts
    FROM empty e
    JOIN snapshots s ON s.process = e.process AND s.slot = e.slot AND s.ts <= e.ts
    ANTI JOIN announcing a ON a.process = e.process AND a.hash = e.hash
    GROUP BY e.process, e.ts, e.hash, e.slot)
SELECT
    'empty_block'                                                             AS check_name
  , f.process
  , f.ts
  , printf('block %s (slot %d) forged without transactions; the mempool held %d at %s, the last size trace before the block''s mempool snapshot',
           f.hash, f.slot, m.txs, strftime(m.ts, '%Y-%m-%d %H:%M:%S.%f'))
    || coalesce(printf('; snapshot computation: %s after %s steps in %.6f s, time limit %.6f s',
                       c.done, c.steps, c.duration_s, c.limit_s), '')         AS observed
  , 'transactions in a block forged while the mempool held some'              AS expected
FROM fed f
ASOF JOIN v_mempool_sizes m ON m.process = f.process AND m.ts <= f.snapshot_ts
ASOF LEFT JOIN computed c ON c.process = f.process AND c.slot = f.slot AND c.ts <= f.snapshot_ts
WHERE m.txs > 0;

COMMENT ON VIEW chk_empty_block IS 'check: one row per block forged without transactions (not certifying or announcing an endorser block) while the forger''s mempool held some at its snapshot; none = passed';
