-- "chk_invalid_block": every block a node judged invalid, one row per trace. A
-- check: no row means passed.
--
-- Three traces state it:
-- * ChainDB.AddBlockEvent.AddBlockValidation.InvalidBlock: validating a block
--   (its own or a peer's) failed; data.block is the point, data.error the
--   ledger's or protocol's error;
-- * ChainDB.AddBlockEvent.IgnoreInvalidBlock: a block already known to be
--   invalid was offered again and ignored; data.reason;
-- * Forge.Loop.ForgedInvalidBlock: the node forged a block its own ChainDB
--   rejects (mempool and ledger validation disagree, or a bad header);
--   data.slot, data.reason.
-- In a healthy benchmark every node accepts every block.
--
-- RELIES ON the tracing configuration: AddBlockValidation.InvalidBlock is
-- traced only where the run's configuration lets it through (the workbench
-- enables it); without it, only the other two can show a violation.
--
-- Check columns (the same for every check):
-- * check_name   'invalid_block'.
-- * process      The node that judged the block.
-- * ts           When.
-- * observed     The block (hash@slot, or the slot for a forged one) and the
--                error, cut to 300 characters.
-- * expected     "every block valid".
CREATE OR REPLACE VIEW chk_invalid_block AS
SELECT
    'invalid_block'                                                           AS check_name
  , process
  , ts
  , CASE ns
      WHEN 'ChainDB.AddBlockEvent.AddBlockValidation.InvalidBlock'
        THEN printf('block %s@%s invalid: %s', (data->>'$.block.hash'), (data->>'$.block.slot'),
                    left((data->>'$.error'), 300))
      WHEN 'ChainDB.AddBlockEvent.IgnoreInvalidBlock'
        THEN printf('block %s@%s ignored as invalid: %s', (data->>'$.block.hash'), (data->>'$.block.slot'),
                    left((data->>'$.reason'), 300))
      ELSE printf('forged an invalid block for slot %s: %s', (data->>'$.slot'),
                  left((data->>'$.reason'), 300))
    END                                                                       AS observed
  , 'every block valid'                                                       AS expected
FROM raw
WHERE ns IN ( 'ChainDB.AddBlockEvent.AddBlockValidation.InvalidBlock'
            , 'ChainDB.AddBlockEvent.IgnoreInvalidBlock'
            , 'Forge.Loop.ForgedInvalidBlock');

COMMENT ON VIEW chk_invalid_block IS 'check: one row per block a node judged invalid (InvalidBlock, IgnoreInvalidBlock, ForgedInvalidBlock); none = passed';
