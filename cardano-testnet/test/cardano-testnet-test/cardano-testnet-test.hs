{-# LANGUAGE FlexibleInstances #-}

module Main
  ( main
  ) where

import qualified Cardano.Crypto.Init as Crypto
import qualified Cardano.Testnet.Test.Api.TxReferenceInputDatum
import qualified Cardano.Testnet.Test.Cli.KesPeriodInfo
import qualified Cardano.Testnet.Test.Cli.Plutus.BuildRaw
import qualified Cardano.Testnet.Test.Cli.Plutus.CostCalculation
import qualified Cardano.Testnet.Test.Cli.Plutus.MultiAssetReturnCollateral
import qualified Cardano.Testnet.Test.Cli.Plutus.Scripts
import qualified Cardano.Testnet.Test.Cli.Query
import qualified Cardano.Testnet.Test.Cli.QuerySlotNumber
import qualified Cardano.Testnet.Test.Cli.Scripts.Simple.CostCalculation
import qualified Cardano.Testnet.Test.Cli.Scripts.Simple.Mint
import qualified Cardano.Testnet.Test.Cli.StakeSnapshot
import qualified Cardano.Testnet.Test.Cli.Transaction
import qualified Cardano.Testnet.Test.Cli.Transaction.BuildEstimate
import qualified Cardano.Testnet.Test.Cli.Transaction.RegisterDeregisterStakeAddress
import qualified Cardano.Testnet.Test.Cli.Transaction.WithdrawalReward
import qualified Cardano.Testnet.Test.Dijkstra.DirectDeposits as Dijkstra
import qualified Cardano.Testnet.Test.Dijkstra.Governance as Dijkstra
import qualified Cardano.Testnet.Test.Dijkstra.NestedTransaction
import qualified Cardano.Testnet.Test.Dijkstra.OnlineBalancing as Dijkstra
import qualified Cardano.Testnet.Test.Dijkstra.Scripts as Dijkstra
import qualified Cardano.Testnet.Test.Dijkstra.Staking as Dijkstra
import qualified Cardano.Testnet.Test.Dijkstra.TopLevelGuards as Dijkstra
import qualified Cardano.Testnet.Test.DumpConfig
import qualified Cardano.Testnet.Test.EnableTracer
import qualified Cardano.Testnet.Test.FoldEpochState
import qualified Cardano.Testnet.Test.Gov.CommitteeAddNew as Gov
import qualified Cardano.Testnet.Test.Gov.DRepDeposit as Gov
import qualified Cardano.Testnet.Test.Gov.DRepRetirement as Gov
import qualified Cardano.Testnet.Test.Gov.GovActionTimeout as Gov
import qualified Cardano.Testnet.Test.Gov.InfoAction as LedgerEvents
import qualified Cardano.Testnet.Test.Gov.PParamChangeFailsSPO as Gov
import qualified Cardano.Testnet.Test.Gov.ProposeNewConstitution as Gov
import qualified Cardano.Testnet.Test.Gov.Transaction.HashMismatch as WrongHash
import qualified Cardano.Testnet.Test.Gov.TreasuryDonation as Gov
import qualified Cardano.Testnet.Test.Gov.TreasuryWithdrawal as Gov
import qualified Cardano.Testnet.Test.MainnetParams
import qualified Cardano.Testnet.Test.Manifest
import qualified Cardano.Testnet.Test.Node.DijkstraEra
import qualified Cardano.Testnet.Test.Node.Shutdown
import qualified Cardano.Testnet.Test.Parser
import qualified Cardano.Testnet.Test.Rpc.EraSummary
import qualified Cardano.Testnet.Test.Rpc.Eval
import qualified Cardano.Testnet.Test.Rpc.FetchBlock
import qualified Cardano.Testnet.Test.Rpc.FollowTip
import qualified Cardano.Testnet.Test.Rpc.Genesis
import qualified Cardano.Testnet.Test.Rpc.Query
import qualified Cardano.Testnet.Test.Rpc.ReadMempool
import qualified Cardano.Testnet.Test.Rpc.SearchUtxos
import qualified Cardano.Testnet.Test.Rpc.Transaction
import qualified Cardano.Testnet.Test.Rpc.WaitForTx
import qualified Cardano.Testnet.Test.Rpc.WaitForTxInvalidRef
import qualified Cardano.Testnet.Test.Rpc.WatchMempool
import qualified Cardano.Testnet.Test.RunTestnet
import qualified Cardano.Testnet.Test.SanityCheck
import qualified Cardano.Testnet.Test.SanityCheck as LedgerEvents
import qualified Cardano.Testnet.Test.Status
import qualified Cardano.Testnet.Test.StatusRules
import qualified Cardano.Testnet.Test.SubmitApi.Transaction
import qualified Cardano.Testnet.Test.UpdateTimeStamps

import           Prelude

import           Data.String (fromString)
import qualified System.Environment as E
import           System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stdout, utf8)

import           Testnet.Property.Run (ignoreOnMacAndWindows, ignoreOnWindows)

import qualified Test.Tasty as T
import           Test.Tasty (TestTree)
import qualified Test.Tasty.Hedgehog as H

-- import qualified Cardano.Testnet.Test.Cli.LeadershipSchedule
-- import qualified Cardano.Testnet.Test.Gov.NoConfidence as Gov
-- import qualified Cardano.Testnet.Test.Gov.ProposeNewConstitutionSPO as Gov
-- import qualified Cardano.Testnet.Test.Cli.LeadershipSchedule
-- import qualified Cardano.Testnet.Test.Gov.TreasuryGrowth as Gov

tests :: IO TestTree
tests = do
  pure $ T.testGroup "test/Spec.hs"
    [ T.testGroup "Spec"
        [ T.testGroup "Ledger Events"
           [ ignoreOnWindows "Sanity Check" LedgerEvents.hprop_ledger_events_sanity_check
           , ignoreOnWindows "Async Register" Cardano.Testnet.Test.SanityCheck.hprop_asyncRegister_sanity_check
           -- FIXME this tests gets stuck - investigate why
           -- , ignoreOnWindows "Treasury Growth" Gov.prop_check_if_treasury_is_growing
            -- TODO: Replace foldBlocks with checkConditionResult
            , T.testGroup "Governance"
               [ ignoreOnMacAndWindows "Committee Add New" Gov.hprop_constitutional_committee_add_new
               -- FIXME No Confidence has SPO voting, requires multiple SPOs
               -- , ignoreOnMacAndWindows "Committee Motion Of No Confidence"  Gov.hprop_gov_no_confidence
               -- TODO: Disabled because proposals for parameter changes are not working
               -- , ignoreOnWindows "DRep Activity" Gov.hprop_check_drep_activity
               -- , ignoreOnWindows "Predefined Abstain DRep" Gov.hprop_check_predefined_abstain_drep
               , ignoreOnWindows "DRep Deposits" Gov.hprop_ledger_events_drep_deposits
               , ignoreOnWindows "DRep Retirement" Gov.hprop_drep_retirement
               , ignoreOnMacAndWindows "Propose And Ratify New Constitution" Gov.hprop_ledger_events_propose_new_constitution
               -- FIXME: this test is flaky when there are >1 SPOs in testnet
               -- , ignoreOnWindows "Propose New Constitution SPO" Gov.hprop_ledger_events_propose_new_constitution_spo
               , ignoreOnWindows "Gov Action Timeout" Gov.hprop_check_gov_action_timeout
               , ignoreOnWindows "Treasury Donation" Gov.hprop_ledger_events_treasury_donation
               , ignoreOnMacAndWindows "Treasury Withdrawal" Gov.hprop_ledger_events_treasury_withdrawal
               , ignoreOnWindows "PParam change fails for SPO" Gov.hprop_check_pparam_fails_spo
               , ignoreOnWindows "InfoAction" LedgerEvents.hprop_ledger_events_info_action
               , ignoreOnWindows "Transaction Build Wrong Hash" WrongHash.hprop_transaction_build_wrong_hash
               ]
            , T.testGroup "Simple Script"
                [ ignoreOnWindows "Simple Script Mint" Cardano.Testnet.Test.Cli.Scripts.Simple.Mint.hprop_simple_script_mint
                , ignoreOnWindows "Simple Reference Script Mint" Cardano.Testnet.Test.Cli.Scripts.Simple.CostCalculation.hprop_ref_simple_script_mint

                ]
            , T.testGroup "Plutus"
                [ ignoreOnWindows "PlutusV3 purposes" Cardano.Testnet.Test.Cli.Plutus.Scripts.hprop_plutus_purposes_v3
                , ignoreOnWindows "PlutusV2 transaction with two script certs" Cardano.Testnet.Test.Cli.Plutus.Scripts.hprop_tx_two_script_certs_v2
                , ignoreOnWindows "Collateral With Multiassets" Cardano.Testnet.Test.Cli.Plutus.MultiAssetReturnCollateral.hprop_collateral_with_tokens
                , ignoreOnWindows "Build Raw Ref Script" Cardano.Testnet.Test.Cli.Plutus.BuildRaw.hprop_build_raw_ref_script_spend
                , T.testGroup "Cost Calc"
                  [ ignoreOnWindows "Ref Script" Cardano.Testnet.Test.Cli.Plutus.CostCalculation.hprop_ref_plutus_cost_calculation
                  , ignoreOnWindows "Normal Script" Cardano.Testnet.Test.Cli.Plutus.CostCalculation.hprop_included_plutus_cost_calculation
                  , ignoreOnWindows "Simple Script" Cardano.Testnet.Test.Cli.Plutus.CostCalculation.hprop_included_simple_script_cost_calculation
                  ]
                ]
           ]
        , T.testGroup "API"
        [ignoreOnWindows "actual datum for transaction datum hashes in ref inputs" Cardano.Testnet.Test.Api.TxReferenceInputDatum.hprop_tx_refin_datum]
        , T.testGroup "CLI"
          [ ignoreOnWindows "Shutdown" Cardano.Testnet.Test.Node.Shutdown.hprop_shutdown
          -- ShutdownOnSigint fails on Mac with
          -- "Log file: /private/tmp/tmp.JqcjW7sLKS/kes-period-info-2-test-30c2d0d8eb042a37/logs/test-spo.stdout.log had no logs indicating the relevant node has minted blocks."
          , ignoreOnMacAndWindows "Shutdown On Sigint" Cardano.Testnet.Test.Node.Shutdown.hprop_shutdownOnSigint
          , ignoreOnWindows "Shutdown On SlotSynced" Cardano.Testnet.Test.Node.Shutdown.hprop_shutdownOnSlotSynced
          , ignoreOnWindows "stake snapshot" Cardano.Testnet.Test.Cli.StakeSnapshot.hprop_stakeSnapshot
          , ignoreOnWindows "simple transaction build" Cardano.Testnet.Test.Cli.Transaction.hprop_transaction
          , ignoreOnWindows "Transaction Build Estimate" Cardano.Testnet.Test.Cli.Transaction.BuildEstimate.hprop_tx_build_estimate
          , ignoreOnWindows "register deregister stake address in transaction build"  Cardano.Testnet.Test.Cli.Transaction.RegisterDeregisterStakeAddress.hprop_tx_register_deregister_stake_address
          , ignoreOnWindows "transaction build with withdrawal" Cardano.Testnet.Test.Cli.Transaction.WithdrawalReward.hprop_tx_withdrawal_reward
          , ignoreOnWindows "transaction build with plutus withdrawal" Cardano.Testnet.Test.Cli.Transaction.WithdrawalReward.hprop_tx_withdrawal_reward_plutus_v3
          -- FIXME
          -- , ignoreOnMacAndWindows "leadership-schedule" Cardano.Testnet.Test.Cli.LeadershipSchedule.hprop_leadershipSchedule

          -- TODO: Conway -  Re-enable when create-staked is working in conway again
          --, T.testGroup "Conway"
          --  [ ignoreOnWindows "stake-snapshot" Cardano.Testnet.Test.Cli.Conway.StakeSnapshot.hprop_stakeSnapshot
          --  ]
            -- Ignored on Windows due to <stdout>: commitBuffer: invalid argument (invalid character)
            -- as a result of the kes-period-info output to stdout.
          , ignoreOnWindows "kes-period-info" Cardano.Testnet.Test.Cli.KesPeriodInfo.hprop_kes_period_info
          , ignoreOnWindows "query-slot-number" Cardano.Testnet.Test.Cli.QuerySlotNumber.hprop_querySlotNumber
          , ignoreOnWindows "foldEpochState receives ledger state" Cardano.Testnet.Test.FoldEpochState.prop_foldEpochState
          , ignoreOnMacAndWindows "CliQueries" Cardano.Testnet.Test.Cli.Query.hprop_cli_queries
          ]
        ]
        , T.testGroup "Cardano-testnet"
          [ ignoreOnWindows "Produces blocks" Cardano.Testnet.Test.RunTestnet.hprop_run_testnet
          , ignoreOnMacAndWindows "Enable Tracer" Cardano.Testnet.Test.EnableTracer.hprop_enable_tracer
          , ignoreOnWindows "Hard fork to Dijkstra" Cardano.Testnet.Test.Node.DijkstraEra.hprop_hardfork_to_dijkstra
          , ignoreOnWindows "Nested transaction swap" Cardano.Testnet.Test.Dijkstra.NestedTransaction.hprop_nested_transaction_swap
          , ignoreOnWindows "Dijkstra online sub-transaction balances" Dijkstra.hprop_online_sub_transaction_balances
          , ignoreOnWindows "Dijkstra online sub-transaction certificates" Dijkstra.hprop_online_sub_transaction_certificates
          , ignoreOnWindows "Dijkstra online sub-transaction script (direct)" (Dijkstra.hprop_online_sub_transaction_script False)
          , ignoreOnWindows "Dijkstra online sub-transaction script (reference)" (Dijkstra.hprop_online_sub_transaction_script True)
          , ignoreOnWindows "Dijkstra sub-transaction guards" Dijkstra.hprop_sub_transaction_guards
          , ignoreOnWindows "Dijkstra sub-transaction Plutus V4" Dijkstra.hprop_sub_transaction_plutus_v4
          , ignoreOnWindows "Dijkstra top-level Plutus V4 mint and spend (direct)" Dijkstra.hprop_top_level_plutus_v4
          , ignoreOnWindows "Dijkstra top-level Plutus V4 mint and spend (reference)" Dijkstra.hprop_top_level_plutus_v4_reference
          , ignoreOnWindows "Dijkstra sub-transaction staking" Dijkstra.hprop_sub_transaction_staking
          , ignoreOnWindows "Dijkstra direct deposits build-raw" (Dijkstra.hprop_direct_deposits_top_level Dijkstra.Raw)
          , ignoreOnWindows "Dijkstra direct deposits build" (Dijkstra.hprop_direct_deposits_top_level Dijkstra.Online)
          , ignoreOnWindows "Dijkstra direct deposits build-estimate" (Dijkstra.hprop_direct_deposits_top_level Dijkstra.Estimate)
          , ignoreOnWindows "Dijkstra direct deposits nested" Dijkstra.hprop_direct_deposits_nested
          , ignoreOnWindows "Dijkstra direct deposits withdrawal (direct)" (Dijkstra.hprop_direct_deposits_withdraw False)
          , ignoreOnWindows "Dijkstra direct deposits withdrawal (reference)" (Dijkstra.hprop_direct_deposits_withdraw True)
          , ignoreOnWindows "Dijkstra direct deposits rejected (top-level)" (Dijkstra.hprop_direct_deposits_rejected False)
          , ignoreOnWindows "Dijkstra direct deposits rejected (nested)" (Dijkstra.hprop_direct_deposits_rejected True)
          , ignoreOnWindows "Dijkstra sub-transaction governance" Dijkstra.hprop_sub_transaction_governance
          , ignoreOnWindows "Dijkstra top-level key guards" Dijkstra.hprop_top_level_key_guards
          , ignoreOnWindows "Dijkstra top-level native guards" Dijkstra.hprop_top_level_native_guards
          , ignoreOnWindows "Dijkstra top-level Plutus V4 guards" Dijkstra.hprop_top_level_plutus_v4_guards
          , ignoreOnWindows "Dijkstra required top-level V4 guard Spending" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Spending)
          , ignoreOnWindows "Dijkstra required top-level V4 guard Minting" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Minting)
          , ignoreOnWindows "Dijkstra required top-level V4 guard Certifying" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Certifying)
          , ignoreOnWindows "Dijkstra required top-level V4 guard Rewarding" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Rewarding)
          , ignoreOnWindows "Dijkstra required top-level V4 guard Proposing" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Proposing)
          , ignoreOnWindows "Dijkstra required top-level V4 guard Voting" (Dijkstra.hprop_top_level_guard_purpose Dijkstra.Voting)
          , ignoreOnWindows "Dijkstra required top-level V4 guard missing datum" Dijkstra.hprop_top_level_guard_missing_datum
          , ignoreOnMacAndWindows "Supports dumping/loading config files" Cardano.Testnet.Test.DumpConfig.hprop_dump_config
          , ignoreOnMacAndWindows "Can have its start time modified" Cardano.Testnet.Test.UpdateTimeStamps.hprop_update_time_stamps
          , ignoreOnMacAndWindows "Can get on-chain parameters from blockfrost files" Cardano.Testnet.Test.MainnetParams.hprop_mainnet_params
          , ignoreOnWindows "Writes a machine-readable manifest on startup" Cardano.Testnet.Test.Manifest.hprop_manifest
          , ignoreOnWindows "Stale manifest is removed by createTestnetEnv" Cardano.Testnet.Test.Manifest.hprop_manifest_stale
          , H.testPropertyNamed "Manifest Windows pipe path" (fromString "hprop_manifest_windows_pipe_path")
              Cardano.Testnet.Test.Manifest.hprop_manifest_windows_pipe_path
          , ignoreOnWindows "Status reports network health" Cardano.Testnet.Test.Status.hprop_status
          , H.testPropertyNamed "Status without a testnet" (fromString "hprop_status_no_testnet")
              Cardano.Testnet.Test.Status.hprop_status_no_testnet
          ]
    , T.testGroup "SubmitApi"
        [ ignoreOnMacAndWindows "transaction" Cardano.Testnet.Test.SubmitApi.Transaction.hprop_transaction
        ]
    , T.testGroup "RPC"
        [ ignoreOnWindows "RPC FetchBlock" Cardano.Testnet.Test.Rpc.FetchBlock.hprop_rpc_fetch_block
        , ignoreOnWindows "RPC FollowTip" Cardano.Testnet.Test.Rpc.FollowTip.hprop_rpc_follow_tip
        , ignoreOnWindows "RPC ReadGenesis" Cardano.Testnet.Test.Rpc.Genesis.hprop_rpc_read_genesis
        , ignoreOnWindows "RPC ReadEraSummary" Cardano.Testnet.Test.Rpc.EraSummary.hprop_rpc_read_era_summary
        , ignoreOnWindows "RPC Query Protocol Params" Cardano.Testnet.Test.Rpc.Query.hprop_rpc_query_pparams
        , ignoreOnWindows "RPC ReadMempool" Cardano.Testnet.Test.Rpc.ReadMempool.hprop_rpc_read_mempool
        , ignoreOnWindows "RPC SearchUtxos" Cardano.Testnet.Test.Rpc.SearchUtxos.hprop_rpc_search_utxos
        , ignoreOnWindows "RPC Transaction Submit" Cardano.Testnet.Test.Rpc.Transaction.hprop_rpc_transaction
        , ignoreOnWindows "RPC Eval Tx" Cardano.Testnet.Test.Rpc.Eval.hprop_rpc_eval_tx
        , ignoreOnWindows "RPC WatchMempool" Cardano.Testnet.Test.Rpc.WatchMempool.hprop_rpc_watch_mempool
        , ignoreOnWindows "RPC WaitForTx" Cardano.Testnet.Test.Rpc.WaitForTx.hprop_rpc_wait_for_tx
        , ignoreOnWindows "RPC WaitForTx Invalid Ref" Cardano.Testnet.Test.Rpc.WaitForTxInvalidRef.hprop_rpc_wait_for_tx_invalid_ref
        ]
    , T.testGroup "Status rules"
        [ H.testPropertyNamed "Node state" (fromString "unit_node_state")
            Cardano.Testnet.Test.StatusRules.unit_node_state
        , H.testPropertyNamed "Network status" (fromString "unit_classify_network")
            Cardano.Testnet.Test.StatusRules.unit_classify_network
        , H.testPropertyNamed "Status exit codes" (fromString "unit_exit_codes")
            Cardano.Testnet.Test.StatusRules.unit_exit_codes
        , H.testPropertyNamed "Best tip" (fromString "unit_best_tip")
            Cardano.Testnet.Test.StatusRules.unit_best_tip
        , H.testPropertyNamed "Blocks behind" (fromString "unit_blocks_behind")
            Cardano.Testnet.Test.StatusRules.unit_blocks_behind
        , H.testPropertyNamed "Fork reference" (fromString "unit_fork_reference")
            Cardano.Testnet.Test.StatusRules.unit_fork_reference
        , H.testPropertyNamed "On the reference chain" (fromString "unit_on_reference_chain")
            Cardano.Testnet.Test.StatusRules.unit_on_reference_chain
        ]
    , T.testGroup "NodesWithOptions parser"
        [ H.testPropertyNamed "Roundtrip" (fromString "prop_parseNodeSpecs_roundtrip")
            Cardano.Testnet.Test.Parser.prop_parseNodeSpecs_roundtrip
        , H.testPropertyNamed "Counts" (fromString "prop_parseNodeSpecs_counts")
            Cardano.Testnet.Test.Parser.prop_parseNodeSpecs_counts
        , H.testPropertyNamed "Relay before SPO rejected" (fromString "prop_relay_before_spo_rejected")
            Cardano.Testnet.Test.Parser.prop_relay_before_spo_rejected
        , H.testPropertyNamed "Valid mixed specs" (fromString "unit_valid_mixed_specs")
            Cardano.Testnet.Test.Parser.unit_valid_mixed_specs
        , H.testPropertyNamed "Quoted paths" (fromString "unit_quoted_paths")
            Cardano.Testnet.Test.Parser.unit_quoted_paths
        ]
    ]

main :: IO ()
main = do
  Crypto.cryptoInit

  hSetBuffering stdout LineBuffering
  hSetEncoding stdout utf8
  args <- E.getArgs

  E.withArgs args $ tests >>= T.defaultMainWithIngredients T.defaultIngredients
