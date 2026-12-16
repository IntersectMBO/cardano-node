# shellcheck shell=bash
#
# Dataset-cached genesis backend.
# Used when WB_GENESIS_RIPPER=1.
#
# Implements the backend interface:
#   profile-cache-key-input-ripper, profile-cache-key-ripper,
#   genesis-cache-hit-ripper, genesis-create-cache-ripper, derive-from-cache-ripper
#
# Three-level cache:
#
# - Level 1: dataset cache ($cache_dir/genesis/dataset/)
#     Keyed by dataset params (pools, delegators, supply, etc.) + hash.
#     Each entry is unique and independent of any profile: any profile
#     needing this exact dataset combination reuses the entry as-is.
#     Can be expensive to create, which is the main reason the cache exists.
#     Stores:
#     - dataset.byron.json   {bootStakeholders, heavyDelegation, nonAvvmBalances}
#     - dataset.shelley.genDelegs.json          .genDelegs
#     - dataset.shelley.initialFunds.json       .initialFunds  (can be 500MB+)
#     - dataset.shelley.maxLovelaceSupply.json  .maxLovelaceSupply
#     - dataset.shelley.stakePools.json         .staking.pools
#     - dataset.shelley.stakeCredentials.json   .staking.stake
#     - dataset.conway.delegs.json              .delegs        (can be 200MB+)
#     - dataset.conway.initialDReps.json        .initialDReps
#                            One file per shelley/conway dataset field, each
#                            holding just the field's value with no wrapper
#                            around it. The five payload files (initialFunds,
#                            stakePools, stakeCredentials, delegs and
#                            initialDReps) each contain a plain JSON object of
#                            key value pairs, and those bytes are valid in every
#                            genesis loading strategy: as the top level
#                            field's value, as the "data" of an inline
#                            extraConfig injection and as the content of an
#                            injection file ({"file": ..}). The strategy is
#                            picked at assembly time (derive-from-cache).
#     - spec.{shelley,alonzo,conway}.json
#                            the exact specs fed to create-testnet-data (zero
#                            specs + injected minUTxOValue / dRepDeposit), kept
#                            for reproducibility.
#     - cache.key.input      the dataset-cache-key-input JSON (debugging).
#     - byron-gen-command/genesis-keys.000.key
#     - delegate-keys/delegateN/
#         { kes.skey, kes.vkey, key.skey, key.vkey
#         , opcert.cert, opcert.counter
#         , vrf.skey, vrf.vkey
#         }
#     - drep-keys/
#     - genesis-keys/genesisN/{key.skey,key.vkey}
#     - pools-keys/poolN/
#         { byron-delegate.key, byron-delegation.cert
#         , cold.skey, cold.vkey
#         , kes.skey, kes.vkey
#         , opcert.cert, opcert.counter
#         , staking-reward.skey, staking-reward.vkey
#         , vrf.skey, vrf.vkey
#         }
#     - stake-delegators/delegatorN/
#         { payment.skey, payment.vkey
#         , staking.skey, staking.vkey
#         }
#     - utxo-keys/utxoN/{utxo.skey, utxo.vkey}
#
# - Level 2: protocol cache ($cache_dir/genesis/protocol/)
#     Keyed by hash of genesis.byron + genesis.shelley + genesis.alonzo +
#     genesis.conway + genesis.dijkstra (minus dataset and timing fields) from
#     the profile.
#     Each entry is unique and independent of any profile: any profile with
#     this exact protocol params combination reuses the entry as-is.
#     Cheap to create, the cache exists mostly to make protocol-param
#     sharing across profiles visible.
#     Stores the spec-derived parts WITHOUT dataset fields and WITHOUT
#     startTime / systemStart (which are per-run):
#     - protocol.byron.json    (spec minus dataset fields and startTime)
#     - protocol.shelley.json  (spec minus dataset fields and systemStart)
#     - protocol.alonzo.json   (complete spec)
#     - protocol.conway.json   (spec minus dataset fields)
#     - protocol.dijkstra.json (complete spec)
#     - cache.key.input        the protocol-cache-key-input JSON (debugging).
#
# - Level 3: genesis cache ($cache_dir/genesis/)
#     Keyed by: profile name + protocol hash + dataset hash.
#     Placeholder for easy finding of the dataset and protocol entries used.
#
# - Final level: the genesis dir in the run directory ($run_dir/genesis).
#     Assembled from level 1 + level 2 + startTime / systemStart using only
#     simple and fast cat/sed/printf.
#     Byron, Shelley and Conway are assembled here (not symlinked):
#       - Byron   because it contains startTime.
#       - Shelley because of the dataset payload and contains systemStart.
#       - Conway  because of the dataset payload.
#     No `jq` on any large file. No pretty-printing.
#     NOT cached anywhere: the assembled byron/shelley/conway files live only
#     in the run directory and are not promoted back to the level 3 cache.
#     This applies to Conway too, even though it has no per-run timing field.
#     The user owns the assembled output and decides what to do with it.

# ==============================================================================
# -- Backend interface ---------------------------------------------------------
# ==============================================================================

# The ripper has no "layout.version" file (that is a jq-backend concept). Its
# cache layout/format version is folded into every cache key below, so a layout
# change (renamed files, new split, ...) bumps this and orphans the old entries
# automatically.
# Bump on any change to what/how the ripper caches.
genesis_ripper_layout_version="v1.0"

# Whether to assemble the Shelley/Conway genesis using the "extraConfig" object
# ("FIELD": {"file": ..., "hash": ...}) with references to external files having
# Shelley's "initialFunds", "stakePools" and "stakeCredentials" and Conway's
# "delegs" and "initialDReps" instead of only one file with everything.
# Off by default.
# Only affects assembly in `derive-from-cache-ripper`: the dataset and protocol
# caches are unchanged since they already store files that are exactly what a
# "file" injection needs to reference.
genesis_ripper_file_injection=${WB_GENESIS_FILE_INJECTION:-0}

# The cache-key input combines protocol hash, dataset hash and layout version.
# (The profile name is prepended by profile-cache-key-ripper below.)
profile-cache-key-input-ripper() {
  local profile_json=${1:-$WB_SHELL_PROFILE_DATA/profile.json}
  local proto_hash dataset_hash
  proto_hash=$(protocol-cache-key-input-hash  "$profile_json")
  dataset_hash=$(dataset-cache-key-input-hash "$profile_json")
  echo "${proto_hash}-${dataset_hash}-${genesis_ripper_layout_version}"
}

profile-cache-key-ripper() {
  local profile_json=${1:-$WB_SHELL_PROFILE_DATA/profile.json}
  local name
  name=$(jq -r '.name' "$profile_json")
  echo "${name}-$(profile-cache-key-input-ripper "$profile_json")"
}

# Cache hit iff the versioned entry exists AND its dataset/protocol sub-caches
# still resolve. The entry is committed atomically (top-level mv), but its
# dataset/ and protocol/ are symlinks to separate sub-cache entries that may be
# pruned independently, so in that cases we report a miss to let it regenerate.
# The format version is folded into the cache key (see
# genesis_ripper_layout_version), so an old-format entry has a different path
# and won't match. Resolves its own cache key from the profile (via the
# dispatcher).
genesis-cache-hit-ripper() {
  local profile_json=${1:?}
  local genesis_cache_dir=${2:?}
  local entry
  entry="$genesis_cache_dir/$(genesis profile-cache-key "$profile_json")"
  test -d "$entry/dataset" && test -d "$entry/protocol"
}

# Build the level-3 entry in $outdir (a fresh dir; the top-level caller commits
# it with an atomic mv). Ensures the dataset and protocol sub-caches under
# $genesis_cache_dir (each atomic on its own) and links them. No layout.version
# (the ripper's format version is in the cache keys). The shared cache.key /
# cache.key.input are written by `genesis create-cache`. $3 is the genesis cache root.
genesis-create-cache-ripper() {
  local profile_json=$1
  local outdir=$2
  local genesis_cache_dir=${3:-$(envjqr 'cacheDir')/genesis}

  mkdir -p "$outdir"

  # Ensure the dataset and protocol sub-caches exist and link them in.
  local dataset_entry protocol_entry
  dataset_entry=$(dataset-cache-ensure   "$profile_json" "$genesis_cache_dir")
  ln -sf "$dataset_entry"  "$outdir/dataset"
  protocol_entry=$(protocol-cache-ensure "$profile_json" "$genesis_cache_dir")
  ln -sf "$protocol_entry" "$outdir/protocol"

  # - Byron: changes per run (startTime). Assembled in derive-from-cache-ripper.
  # - Shelley: changes per run (systemStart). Assembled in derive-from-cache-ripper.
  # - Alonzo: protocol parameters only, no dataset fields. Can simply link.
  ln -s "protocol/protocol.alonzo.json"   "$outdir/genesis.alonzo.json"
  # - Conway: protocol parameters + dataset. Assembled in derive-from-cache-ripper.
  # - Dijkstra: protocol parameters only, no dataset fields. Can simply link.
  ln -s "protocol/protocol.dijkstra.json" "$outdir/genesis.dijkstra.json"
}

# Populate the run directory from the genesis cache entry.
# Everything is symlinked except genesis.byron.json, genesis.shelley.json and
# genesis.conway.json, which are assembled fresh per run:
#   - Byron   because it contains startTime.
#   - Shelley because of the dataset payload and contains systemStart.
#   - Conway  because of the dataset payload.
# Keep it simple: cat/sed/printf.
derive-from-cache-ripper() {
  local usage="USAGE: wb genesis derive-from-cache PROFILE-JSON CACHE-ENTRY-DIR OUTDIR TIMING-JSON-EXPR"
  local profile_json=${1:?$usage}
  local cache_entry=${2:?$usage}
  local outdir=${3:?$usage} # output directory (run dir's genesis/, e.g. run/current/genesis).
  local timing=${4:?$usage}

  # Preset profiles are handled by the genesis.sh top-level `derive-from-cache`
  # dispatcher and never reach this backend.
  mkdir -p "$outdir"

  progress "genesis" "deriving from cache:  $cache_entry -> $outdir"

  ln -s "$profile_json"                "$outdir"/profile.json
  ln -s "$cache_entry"                 "$outdir"/cache-entry
  ln -s "$cache_entry"/cache.key       "$outdir"
  ln -s "$cache_entry"/cache.key.input "$outdir"
  # No layout.version: the ripper versions its cache via the keys, not a marker.

  # Key directories as symlinks from cache (create-testnet-data output names).
  for keydir in byron-gen-command delegate-keys drep-keys genesis-keys pools-keys stake-delegators utxo-keys
  do
    ln -s "$cache_entry/dataset/$keydir" "$outdir/$keydir"
  done

  # Genesis JSON files that don't change per run as symlinks from cache.
  ln -s "$cache_entry"/genesis.alonzo.json   "$outdir"/genesis.alonzo.json
  ln -s "$cache_entry"/genesis.dijkstra.json "$outdir"/genesis.dijkstra.json

  # Byron and Shelley change per run (startTime / systemStart).
  # Assembled from protocol + dataset + per-run timing using cat/sed/printf.
  # Each protocol.*.json and dataset.byron.json is a NON-EMPTY compact JSON
  # object: their splices insert a comma between the two objects' fields,
  # which an empty {} on either side would break. The per-field
  # dataset.shelley.* / dataset.conway.* files are complete single-line JSON
  # values pasted after a '"field":' and may be empty maps.
  local system_start_epoch system_start
  system_start_epoch=$(jq -r '.start' <<<"$timing")
  system_start=$(jq -r '.systemStart' <<<"$timing")
  # Byron (always small).
  {
    sed 's/}$//' "$cache_entry/protocol/protocol.byron.json"
    printf ',"startTime":%s' "$system_start_epoch"
    printf ','
    tail -c +2 "$cache_entry/dataset/dataset.byron.json"
  } > "$outdir/genesis.byron.json"
  # Shelley (can be 500MB+).
  if [[ "$genesis_ripper_file_injection" -eq 1 ]]; then
    # extraConfig FILE form: link the payload files into the run dir itself
    # (the node's HasFS for extraConfig file injections is mounted at the
    # Shelley genesis file's own directory, Cardano.Node.Protocol.Cardano),
    # so a same-directory filename is all an injection's "file" needs. Hash
    # via `cardano-cli hash genesis-file`, the same Blake2b-256-of-raw-bytes
    # the ledger checks, instead of depending on a specific `b2sum`/`openssl`
    # blake2b flavour being present.
    ln -sf "$cache_entry/dataset/dataset.shelley.initialFunds.json"     "$outdir/genesis.shelley.initialFunds.json"
    ln -sf "$cache_entry/dataset/dataset.shelley.stakePools.json"       "$outdir/genesis.shelley.stakePools.json"
    ln -sf "$cache_entry/dataset/dataset.shelley.stakeCredentials.json" "$outdir/genesis.shelley.stakeCredentials.json"
    local initial_funds_hash stake_pools_hash stake_credentials_hash
    initial_funds_hash=$(cardano-cli hash genesis-file --genesis "$outdir/genesis.shelley.initialFunds.json")
    stake_pools_hash=$(cardano-cli hash genesis-file --genesis "$outdir/genesis.shelley.stakePools.json")
    stake_credentials_hash=$(cardano-cli hash genesis-file --genesis "$outdir/genesis.shelley.stakeCredentials.json")
    {
      sed 's/}$//' "$cache_entry/protocol/protocol.shelley.json"
      printf ',"systemStart":"%s"' "$system_start"
      printf ',"genDelegs":'
      cat "$cache_entry/dataset/dataset.shelley.genDelegs.json"
      printf ',"initialFunds":{}'
      printf ',"maxLovelaceSupply":'
      cat "$cache_entry/dataset/dataset.shelley.maxLovelaceSupply.json"
      printf ',"staking":{"pools":{},"stake":{}}'
      printf ',"extraConfig":{'
      printf   '"initialFunds":{"file":["genesis.shelley.initialFunds.json"],"hash":"%s"}'         "$initial_funds_hash"
      printf ',"stakePools":{"file":["genesis.shelley.stakePools.json"],"hash":"%s"}'              "$stake_pools_hash"
      printf ',"stakeCredentials":{"file":["genesis.shelley.stakeCredentials.json"],"hash":"%s"}'  "$stake_credentials_hash"
      printf '}}\n'
    } > "$outdir/genesis.shelley.json"
  else
    # Legacy top level form (the node's current, eager loading mechanism):
    # each per-field dataset file is spliced into its historical top level
    # position.
    {
      sed 's/}$//' "$cache_entry/protocol/protocol.shelley.json"
      printf ',"systemStart":"%s"' "$system_start"
      printf ',"genDelegs":'
      cat "$cache_entry/dataset/dataset.shelley.genDelegs.json"
      printf ',"initialFunds":'
      cat "$cache_entry/dataset/dataset.shelley.initialFunds.json"
      printf ',"maxLovelaceSupply":'
      cat "$cache_entry/dataset/dataset.shelley.maxLovelaceSupply.json"
      printf ',"staking":{"pools":'
      cat "$cache_entry/dataset/dataset.shelley.stakePools.json"
      printf ',"stake":'
      cat "$cache_entry/dataset/dataset.shelley.stakeCredentials.json"
      printf '}}\n'
    } > "$outdir/genesis.shelley.json"
  fi

  # Conway (can be 200MB+).
  # Only tied to a dataset + protocol. No timing.
  # When the profile leaves .genesis.conway null, protocol/protocol.conway.json
  # is the zero stub but we still need to merge the dataset side (delegs and
  # initialDReps) to produce a parseable file for the node config.
  if [[ "$genesis_ripper_file_injection" -eq 1 ]]; then
    ln -sf "$cache_entry/dataset/dataset.conway.delegs.json"       "$outdir/genesis.conway.delegs.json"
    ln -sf "$cache_entry/dataset/dataset.conway.initialDReps.json" "$outdir/genesis.conway.initialDReps.json"
    local delegs_hash initial_dreps_hash
    delegs_hash=$(cardano-cli hash genesis-file --genesis "$outdir/genesis.conway.delegs.json")
    initial_dreps_hash=$(cardano-cli hash genesis-file --genesis "$outdir/genesis.conway.initialDReps.json")
    {
      sed 's/}$//' "$cache_entry/protocol/protocol.conway.json"
      printf ',"delegs":{}'
      printf ',"initialDReps":{}'
      printf ',"extraConfig":{'
      printf   '"delegs":{"file":["genesis.conway.delegs.json"],"hash":"%s"}'             "$delegs_hash"
      printf ',"initialDReps":{"file":["genesis.conway.initialDReps.json"],"hash":"%s"}' "$initial_dreps_hash"
      printf '}}\n'
    } > "$outdir/genesis.conway.json"
  else
    {
      sed 's/}$//' "$cache_entry/protocol/protocol.conway.json"
      printf ',"delegs":'
      cat "$cache_entry/dataset/dataset.conway.delegs.json"
      printf ',"initialDReps":'
      cat "$cache_entry/dataset/dataset.conway.initialDReps.json"
      printf '}\n'
    } > "$outdir/genesis.conway.json"
  fi

  # Last: every genesis file of the run has its final bytes now, so the
  # node configurations of the run can state their hashes.
  genesis_write_config_hashes "$outdir"
}

# ==============================================================================
# Dataset cache (level 1)
# ==============================================================================

# A unique directory name for a dataset cache entry.
dataset-cache-key() {
  local profile_json=$1
  # The human readable prefix.
  local key_text
  key_text=$(dataset-cache-key-text "$profile_json")
  # The hash of the dataset cache-key input (the params that determine the dataset).
  local key_hash
  key_hash=$(dataset-cache-key-input-hash "$profile_json")
  # Append the hash at the end, makes it easier to filter if needed.
  echo "${key_text}-${key_hash}"
}

# Human-readable non-unique string representing a dataset combination.
dataset-cache-key-text() {
  local profile_json=$1
  # A string with some of the most relevant parameters we use.
  # Each of the letters represent one parameter:
  # --pools:            "p"
  # --stake-delegators: "sd"
  # --drep-keys:        "dk"
  # --stuffed-utxo:     "su"
  # --utxo-keys:        "uk"
  # --total-supply:     "ts"
  jq -r                                                   \
    ' "p-"   + (.composition.n_pools          | tostring)
    + "-sd-" + (.derived.delegators_effective | tostring)
    + "-dk-" + (.genesis.dreps                | tostring)
    + "-su-" + (.derived.utxo_stuffed         | tostring)
    + "-uk-" + (.genesis.utxo_keys            | tostring)
    + "-ts-" + (.derived.supply_total         | tostring)
    '                                                     \
    "$profile_json"
}

# The cache-key input: canonical JSON of ALL dataset parameters (fixed literal
# key order, so already deterministic without `-S`). The trailing layout-version
# orphans old entries when the cache format changes (see
# genesis_ripper_layout_version).
# Written verbatim into each dataset cache entry as cache.key.input (debugging).
dataset-cache-key-input() {
  local profile_json=$1
  jq -c                                      \
    --arg v "$genesis_ripper_layout_version" \
    '{ "committee-keys":     0
     , "genesis-keys":       .composition.n_bft_hosts
     , "pools":              .composition.n_pools
     , "stake-delegators":   .derived.delegators_effective
     , "drep-keys":          .genesis.dreps
     , "stuffed-utxo":       .derived.utxo_stuffed
     , "utxo-keys":          .genesis.utxo_keys
     , "total-supply":       .derived.supply_total
     , "delegated-supply":   .derived.supply_delegated
     , "testnet-magic":      .genesis.network_magic
     , "stuffed-utxo-value": (.genesis.shelley.protocolParams.minUTxOValue // 0)
     , "drep-deposit":       (.genesis.conway.dRepDeposit // 0)
     , "layout-version":     $v
     }'                                      \
    "$profile_json"
}

# The hash of the dataset cache-key input (48 bits).
dataset-cache-key-input-hash() {
  local profile_json=$1
  dataset-cache-key-input "$profile_json" | sha1sum | cut -c-12
}

# Ensure a dataset cache entry exists. If not, create it.
# Returns the cache entry path on stdout.
dataset-cache-ensure() {
  local profile_json=$1
  local genesis_cache_dir=${2:-$(envjqr 'cacheDir')/genesis}

  local cache_entry outdir
  cache_entry=$(dataset-cache-key "$profile_json")
  outdir="$genesis_cache_dir"/dataset/"$cache_entry"

  if test -d "$outdir"
  then
    info genesis "dataset cache hit: $outdir"
  else
    info genesis "dataset cache miss: $outdir"
    # Create in a temporary directory and move if no errors.
    local tmpdir
    tmpdir=$(mktemp -d)
    trap 'rm -rf "$tmpdir"' EXIT
    # Keep the cache-key input for debugging (like the level-3 genesis cache).
    dataset-cache-key-input "$profile_json" > "$tmpdir/cache.key.input"
    # Extract dataset parameters from canonical profile fields
    local bfts pools delegators dreps stuffed utxo_keys supply_t supply_d magic
    bfts=$(jq       --raw-output '.composition.n_bft_hosts'      "$profile_json")
    pools=$(jq      --raw-output '.composition.n_pools'          "$profile_json")
    delegators=$(jq --raw-output '.derived.delegators_effective' "$profile_json")
    dreps=$(jq      --raw-output '.genesis.dreps'                "$profile_json")
    stuffed=$(jq    --raw-output '.derived.utxo_stuffed'         "$profile_json")
    utxo_keys=$(jq  --raw-output '.genesis.utxo_keys'            "$profile_json")
    supply_t=$(jq   --raw-output '.derived.supply_total'         "$profile_json")
    supply_d=$(jq   --raw-output '.derived.supply_delegated'     "$profile_json")
    magic=$(jq      --raw-output '.genesis.network_magic'        "$profile_json")
    # Feed create-testnet-data the per-era zero specs (genesis zero-spec-ERA):
    # neutral specs that satisfy `--spec-{shelley,alonzo,conway}` without
    # carrying meaningful protocol params, so the output is just the DATASET
    # fields.
    # Exception: create-testnet-data bakes two protocol params into dataset
    # fields, so inject them into the specs:
    # - shelley minUTxOValue -> the lovelace value of each stuffed UTxO.
    # - conway dRepDeposit   -> the deposit recorded on each initialDReps entry.
    # Both are part of dataset-cache-key-input so the entry stays uniquely keyed.
    local min_utxo_value drep_deposit
    min_utxo_value=$(jq -r '.genesis.shelley.protocolParams.minUTxOValue // 0' "$profile_json")
    drep_deposit=$(jq   -r '.genesis.conway.dRepDeposit                  // 0' "$profile_json")
    # Shelley.
      genesis zero-spec-shelley             \
    | jq                                    \
        --argjson v "$min_utxo_value"       \
        '.protocolParams.minUTxOValue = $v' \
    > "$tmpdir/spec.shelley.json"
    # Alonzo.
      genesis zero-spec-alonzo              \
    > "$tmpdir/spec.alonzo.json"
    # Conway.
      genesis zero-spec-conway              \
    | jq                                    \
        --argjson v "$drep_deposit"         \
        '.dRepDeposit = $v'                 \
    > "$tmpdir/spec.conway.json"
    progress genesis "creating dataset cache: $outdir ($tmpdir)"
    # Use `cardano-cli latest` rather than workbench's `eraName`:
    # - The era passed to `cardano-cli genesis create-testnet-data` only selects
    #   which CLI flavour is invoked and the output is the same.
    # - The workbench's `eraName` controls which Test<Era>HardForkAtEpoch flags
    #   the node config sets (see service/nodes.nix), independently from the
    #   spec generation step here.
    cardano-cli latest genesis create-testnet-data \
      --out-dir "$tmpdir"                          \
      --spec-shelley "$tmpdir/spec.shelley.json"   \
      --spec-alonzo  "$tmpdir/spec.alonzo.json"    \
      --spec-conway  "$tmpdir/spec.conway.json"    \
      --committee-keys   0                         \
      --start-time       "1970-01-01T00:00:00Z"    \
      --genesis-keys     "$bfts"                   \
      --pools            "$pools"                  \
      --stake-delegators "$delegators"             \
      --drep-keys        "$dreps"                  \
      --stuffed-utxo     "$stuffed"                \
      --utxo-keys        "$utxo_keys"              \
      --total-supply     "$supply_t"               \
      --delegated-supply "$supply_d"               \
      --testnet-magic    "$magic"
    # Extract dataset fields as compact JSON.
    # MUST be compact JSON (-c): the byron merge step uses `tail -c +2` and
    # the shelley/conway assembly splices single-line values with cat/printf.
    # - Byron:
      jq -c                                                     \
        '{bootStakeholders, heavyDelegation, nonAvvmBalances}'  \
        "$tmpdir/byron-genesis.json"                            \
    > "$tmpdir/dataset.byron.json"
    # - Shelley: one file per dataset field, so the assembly step can choose a
    #   loading strategy (top level fields vs extraConfig injections) without
    #   regenerating the cache. The genesis' optional "extraConfig" object can
    #   relocate the big dataset payloads as "injections", either inline
    #   ({"data": {..}}) or in an external file ({"file": .., "hash": ..}).
    #   Each payload file below holds just the field's value, a JSON object of
    #   key value pairs with no wrapper around it, so the same bytes are valid
    #   as the top level field's value, as an inline injection's "data" and as
    #   the whole content of an injection file.
    #   The three injection payloads (initialFunds, stakePools and
    #   stakeCredentials) are INDEPENDENT: each one is taken from extraConfig
    #   when its injection embeds data and from its top level field otherwise,
    #   NOT all or nothing (cardano-cli could relocate only the biggest
    #   payload). A payload populated on both sides fails, the node itself
    #   rejects such a genesis for having conflicting injection sources. File
    #   injections fail: carrying the referenced blob into the run directory
    #   is not implemented yet.
    #   TODO: normalizing assumes inline injections and top level fields
    #   produce identical ledger state (the mechanism is a relocation).
    #   Re-verify when cardano-node implements injection resolution.
    local shelley_genesis="$tmpdir/shelley-genesis.json"
    # genDelegs: no injection counterpart, must be top level (-e fails on null).
      jq -ce '.genDelegs'                      \
        "$shelley_genesis"                     \
    > "$tmpdir/dataset.shelley.genDelegs.json" \
    || fatal "shelley-genesis.json: missing genDelegs"
    # initialFunds: top level field or extraConfig.initialFunds injection.
    if   test "$(jq '(.extraConfig.initialFunds // {}) | has("file")' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: initialFunds is a file injection, not supported yet"
    elif test "$(jq '(.extraConfig.initialFunds.data != null)
                     and ((.initialFunds // {}) != {})' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: initialFunds both top level and in extraConfig"
    elif test "$(jq '.extraConfig.initialFunds.data != null' \
                    "$shelley_genesis")" = "true"
    then
        jq -c '.extraConfig.initialFunds.data' \
          "$shelley_genesis"                   \
      > "$tmpdir/dataset.shelley.initialFunds.json"
    elif test "$(jq '.initialFunds != null' "$shelley_genesis")" = "true"
    then
        jq -c '.initialFunds' \
          "$shelley_genesis"  \
      > "$tmpdir/dataset.shelley.initialFunds.json"
    else
      fatal "shelley-genesis.json: missing initialFunds"
    fi
    # maxLovelaceSupply: no injection counterpart, must be top level.
      jq -ce '.maxLovelaceSupply'                       \
        "$shelley_genesis"                              \
    > "$tmpdir/dataset.shelley.maxLovelaceSupply.json"  \
    || fatal "shelley-genesis.json: missing maxLovelaceSupply"
    # stakePools: top level staking.pools or extraConfig.stakePools injection.
    if   test "$(jq '(.extraConfig.stakePools // {}) | has("file")' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: stakePools is a file injection, not supported yet"
    elif test "$(jq '(.extraConfig.stakePools.data != null)
                     and ((.staking.pools // {}) != {})' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: stakePools both top level and in extraConfig"
    elif test "$(jq '.extraConfig.stakePools.data != null' \
                    "$shelley_genesis")" = "true"
    then
        jq -c '.extraConfig.stakePools.data' \
          "$shelley_genesis"                 \
      > "$tmpdir/dataset.shelley.stakePools.json"
    elif test "$(jq '.staking.pools != null' "$shelley_genesis")" = "true"
    then
        jq -c '.staking.pools' \
          "$shelley_genesis"   \
      > "$tmpdir/dataset.shelley.stakePools.json"
    else
      fatal "shelley-genesis.json: missing staking.pools"
    fi
    # stakeCredentials: top level staking.stake or extraConfig.stakeCredentials
    # injection.
    if   test "$(jq '(.extraConfig.stakeCredentials // {}) | has("file")' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: stakeCredentials is a file injection, not supported yet"
    elif test "$(jq '(.extraConfig.stakeCredentials.data != null)
                     and ((.staking.stake // {}) != {})' \
                    "$shelley_genesis")" = "true"
    then
      fatal "shelley-genesis.json: stakeCredentials both top level and in extraConfig"
    elif test "$(jq '.extraConfig.stakeCredentials.data != null' \
                    "$shelley_genesis")" = "true"
    then
        jq -c '.extraConfig.stakeCredentials.data' \
          "$shelley_genesis"                       \
      > "$tmpdir/dataset.shelley.stakeCredentials.json"
    elif test "$(jq '.staking.stake != null' "$shelley_genesis")" = "true"
    then
        jq -c '.staking.stake' \
          "$shelley_genesis"   \
      > "$tmpdir/dataset.shelley.stakeCredentials.json"
    else
      fatal "shelley-genesis.json: missing staking.stake"
    fi
    # - Conway: same per-field treatment and extraConfig rules as shelley
    #   above (the conway genesis' extraConfig can carry delegs and initialDReps
    #   as injections, same JSON names as the top level fields).
    #   Default to "{}" when cardano-cli omits a payload or the whole file:
    #   cardano-node's parser accepts {} but rejects null.
    local conway_genesis="$tmpdir/conway-genesis.json"
    if ! test -f "$conway_genesis"
    then
      printf '{}' > "$tmpdir/dataset.conway.initialDReps.json"
      printf '{}' > "$tmpdir/dataset.conway.delegs.json"
    else
      # delegs: top level field or extraConfig.delegs injection.
      if   test "$(jq '(.extraConfig.delegs // {}) | has("file")' \
                      "$conway_genesis")" = "true"
      then
        fatal "conway-genesis.json: delegs is a file injection, not supported yet"
      elif test "$(jq '(.extraConfig.delegs.data != null)
                       and ((.delegs // {}) != {})' \
                      "$conway_genesis")" = "true"
      then
        fatal "conway-genesis.json: delegs both top level and in extraConfig"
      elif test "$(jq '.extraConfig.delegs.data != null' \
                      "$conway_genesis")" = "true"
      then
          jq -c '.extraConfig.delegs.data' \
            "$conway_genesis"              \
        > "$tmpdir/dataset.conway.delegs.json"
      else
          jq -c '.delegs // {}' \
            "$conway_genesis"   \
        > "$tmpdir/dataset.conway.delegs.json"
      fi
      # initialDReps: top level field or extraConfig.initialDReps injection.
      if   test "$(jq '(.extraConfig.initialDReps // {}) | has("file")' \
                      "$conway_genesis")" = "true"
      then
        fatal "conway-genesis.json: initialDReps is a file injection, not supported yet"
      elif test "$(jq '(.extraConfig.initialDReps.data != null)
                       and ((.initialDReps // {}) != {})' \
                      "$conway_genesis")" = "true"
      then
        fatal "conway-genesis.json: initialDReps both top level and in extraConfig"
      elif test "$(jq '.extraConfig.initialDReps.data != null' \
                      "$conway_genesis")" = "true"
      then
          jq -c '.extraConfig.initialDReps.data' \
            "$conway_genesis"                    \
        > "$tmpdir/dataset.conway.initialDReps.json"
      else
          jq -c '.initialDReps // {}' \
            "$conway_genesis"         \
        > "$tmpdir/dataset.conway.initialDReps.json"
      fi
    fi
    # Remove the not needed files produced by create-testnet-data.
    rm "$tmpdir/byron-genesis.json"
    rm "$tmpdir/byron.genesis.spec.json"
    rm "$tmpdir/shelley-genesis.json"
    rm "$tmpdir/alonzo-genesis.json"
    rm "$tmpdir/conway-genesis.json"   || true
    rm "$tmpdir/dijkstra-genesis.json" || true
    # Ensure all possible directories we may get always exist.
    # (in case `create-testnet-data` didn't create them).
    for keydir in byron-gen-command delegate-keys drep-keys genesis-keys pools-keys stake-delegators utxo-keys
    do
      mkdir -p "$tmpdir/$keydir"
    done
    # Move the whole tmpdir to the cache entry. No fake data is left behind!
    mkdir -p "$(dirname "$outdir")"
    mv "$tmpdir" "$outdir"
    trap - EXIT
    info genesis "dataset cached: $outdir"
  fi

  echo "$outdir"
}

# ==============================================================================
# Protocol cache (level 2)
# ==============================================================================

# A unique directory name for a protocol cache entry.
protocol-cache-key() {
  local profile_json=$1
  # The human-readable prefix.
  local key_text
  key_text=$(protocol-cache-key-text "$profile_json")
  # The hash of the full resulting protocol parameters.
  local key_hash
  key_hash=$(protocol-cache-key-input-hash "$profile_json")
  # Append the hash at the end, makes it easier to filter if needed.
  echo "${key_text}-${key_hash}"
}

# Human-readable non-unique string representing a protocol parameters combination.
protocol-cache-key-text() {
  local profile_json=$1
  # A string with some of the most relevant protocol parameters.
  jq -r \
    ' .genesis as $g
    | $g.shelley as $s
    | "sl-\($s.slotLength)"
    + "-el-\($s.epochLength)"
    + "-f-\($s.activeSlotsCoeff)"
    + "-k-\($s.securityParam)"
    + "-bs-\($s.protocolParams.maxBlockBodySize)"
    + "-pv-\($s.protocolParams.protocolVersion.major)"
    + "-pe-\($g.pparamsEpoch)"
    + "-po-\( $g.pparamsOverlays
            | join("+")
            | gsub("/"; "_")
            | if . == "" then "none" else . end
            )"
    ' \
    "$profile_json"
}

# The cache-key input: the protocol spec per era MINUS the dataset and timing
# fields (the same deletions protocol-cache-ensure applies to the stored content),
# so the key identifies exactly what is cached and is shared across profiles
# that differ only in dataset/timing. Written into each entry as
# cache.key.input.
# Keep these del lists in sync with protocol-cache-ensure.
protocol-cache-key-input() {
  local profile_json=$1
  # -S sorts keys for a canonical hash, so layout-version's source position is
  # cosmetic; kept last to match dataset-cache-key-input.
  jq -c -S                                   \
    --arg v "$genesis_ripper_layout_version" \
    '{ byron:    ( .genesis.byron    // {}
                 | del(.bootStakeholders, .heavyDelegation, .nonAvvmBalances,   .startTime  )
                 )
     , shelley:  ( .genesis.shelley  // {}
                 | del(.genDelegs, .initialFunds, .staking, .maxLovelaceSupply, .systemStart, .extraConfig)
                 )
     , alonzo:   ( .genesis.alonzo   // {} )
     , conway:   ( .genesis.conway   // {}
                 | del(.initialDReps, .delegs)
                 )
     , dijkstra: ( .genesis.dijkstra // {} )
     , "layout-version": $v
     }'                                      \
    "$profile_json"
}

# The hash of the protocol cache-key input (48 bits).
protocol-cache-key-input-hash() {
  local profile_json=$1
  protocol-cache-key-input "$profile_json" | sha1sum | cut -c-12
}

# Ensure a protocol cache entry exists. If not, create it.
# Returns the cache entry path on stdout.
protocol-cache-ensure() {
  local profile_json=$1
  local genesis_cache_dir=${2:-$(envjqr 'cacheDir')/genesis}

  local cache_entry outdir
  cache_entry=$(protocol-cache-key "$profile_json")
  outdir="$genesis_cache_dir"/protocol/"$cache_entry"

  if test -d "$outdir"
  then
    info genesis "protocol parameters cache hit: $outdir"
  else
    info genesis "protocol parameters cache miss: $outdir"
    # Create in a temporary directory and move if no errors.
    local tmpdir
    tmpdir=$(mktemp -d)
    trap 'rm -rf "$tmpdir"' EXIT
    # Keep the cache-key input for debugging (like the level-3 genesis cache).
    protocol-cache-key-input "$profile_json" > "$tmpdir/cache.key.input"
    # Generate specs from profile and strip dataset fields and time fields.
    # All specs are small (<10KB), using `jq` is fine here but MUST be compact
    # JSON (-c) because the merge step uses sed 's/}$//' which only works on
    # single-line JSON.
    # - Byron: remove dataset fields and timing.
    if test "$(jq -r '.genesis.byron // "null"' "$profile_json")" != "null"
    then
        jq -c                            \
          ' .genesis.byron
          | del( .bootStakeholders
               , .heavyDelegation
               , .nonAvvmBalances
               , .startTime
               )'                        \
         "$profile_json"                 \
      > "$tmpdir/protocol.byron.json"
    else
      fatal "empty .genesis.byron in profile"
    fi
    # - Shelley: remove dataset fields and timing.
    if test "$(jq -r '.genesis.shelley // "null"' "$profile_json")" != "null"
    then
        jq -c                            \
          ' .genesis.shelley
          | del( .genDelegs
               , .initialFunds
               , .staking
               , .maxLovelaceSupply
               , .systemStart
               , .extraConfig)'          \
          "$profile_json"                \
      > "$tmpdir/protocol.shelley.json"
    else
      fatal "empty .genesis.shelley in profile"
    fi
    # - Alonzo: nothing to do, only compact it.
    if test "$(jq -r '.genesis.alonzo // "null"' "$profile_json")" != "null"
    then
        jq -c                            \
          '.genesis.alonzo'              \
          "$profile_json"                \
      > "$tmpdir/protocol.alonzo.json"
    else
      fatal "empty .genesis.alonzo in profile"
    fi
    # - Conway: always emit a file because cardano-node's config parser requires
    #   ConwayGenesisFile unconditionally. When the profile has a null or empty
    #   ".genesis.conway" (e.g. pre-Chang profiles with "pparamsEpoch" < 507) we
    #   emit a "zero" stub that passes the validation.
    if test "$(jq -r '.genesis.conway // "null"' "$profile_json")" != "null"
    then
        jq -c                            \
          '.genesis.conway
          | del( .initialDReps
               , .delegs)'               \
          "$profile_json"                \
      > "$tmpdir/protocol.conway.json"
    else
        # Stub that is parseable but it should never be activated.
        # Activation check in service/nodes.nix (TestConwayHardForkAtEpoch).
        genesis zero-spec-conway > "$tmpdir/protocol.conway.json"
    fi
    # - Dijkstra: always emit a file because cardano-node's config parser requires
    #   DijkstraGenesisFile unconditionally. When the profile has a null or empty
    #   ".genesis.dijkstra" we emit a "zero" stub that passes the validation.
    if test "$(jq -r '.genesis.dijkstra // "null"' "$profile_json")" != "null"
    then
        jq -c                            \
          '.genesis.dijkstra'            \
          "$profile_json"                \
      > "$tmpdir/protocol.dijkstra.json"
    else
        # Stub that is parseable but it should never be activated.
        # Activation check in service/nodes.nix (TestDijkstraHardForkAtEpoch).
        genesis zero-spec-dijkstra > "$tmpdir/protocol.dijkstra.json"
    fi
    # Move the whole tmpdir to the cache entry. No fake data is left behind!
    mkdir -p "$(dirname "$outdir")"
    mv "$tmpdir" "$outdir"
    trap - EXIT
    info genesis "protocol parameters cached: $outdir"
  fi

  echo "$outdir"
}

