# D9c P0 slice 4: full daemon-owned process-tree disappearance (non-live)

Operator **P0-03** (daemon-owned builder *tree* disappearance; maps to immutable 003500Z P0-02 wording).

Parent integration: `cb7a48c` (Slice 3 fifth package + progress note).

## Interface map (smallest falsifiable)

| Surface | Obligation |
|---|---|
| Proof set | Associated daemon ∪ all historical daemon descendants ∪ escaped/reparented daemon-owned PIDs across complete observation history (via prior union) |
| Priors | Immutable first-seen `(pid, lstart, uid, canonical comm)` for every tree member |
| Liveness | Reuse Slice 3 `PidLiveness` tri-state; missing prior / alive match / reuse / unverifiable → never `gone=True` |
| Distinction | Slice 3 `daemon_owned_builder_set_gone` proves recorded builders only; this slice's `daemon_owned_process_tree_gone` is a strict tree obligation and must not equate the two |
| Success status | `all_daemon_owned_process_tree_absent` (never the builder-set status string) |
| Contract | v4 `p0_03_daemon_disappearance_status` remains **open** until live clearance separately permits closure |

## Production paths

- `scripts/d9c_daemon_tree_disappearance.py` (new)
- `scripts/d9c_live_attribution_probe.py` (tree union + binding; builder-set path unchanged)
- `scripts/owned_process_group_lease.py` (tree record/prove/telemetry; builder-set prove unchanged)
- `scripts/agent_supervisor.py` (`bind_daemon_tree_from_observer` before finalize)

## Evidence checksum self-reference exclusions

- `SHA256SUMS` excludes itself and `artifact-hashes.json`.
- `artifact-hashes.json` excludes itself; includes digest of `SHA256SUMS`.

## Status

First adversarial review **accepted** exact package SHA `6d8942bd…9c01`. Integrated/history-corrected to `b175bd0`. v4 `p0_03_daemon_disappearance_status` remains **open**. **claims_p0_03_fixed false**. live/execution remain false.

## Hard false

live probe / nix / execution clearance / push / claim P0-03 closed / weaken Slice 3 or Slice1 / LLM authorship / delete unrelated untracked evidence

Directory label `100000Z` is an opaque evidence identifier, not a UTC timestamp.
