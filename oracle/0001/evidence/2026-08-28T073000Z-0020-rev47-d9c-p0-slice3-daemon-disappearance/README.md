# D9c P0 slice 3: daemon disappearance (non-live)

Operator **P0-03** (daemon-owned builder tree disappearance; maps to immutable 003500Z P0-02 wording).

Parent integration: corrected Slice 2 `e72787da6cf8fadf4ae2ab505845bb625f5475b3`.

## Fifth remediation (after fourth rejection)

| Fix | Behavior |
|---|---|
| Proof set | Immutable union of bound cancel-plan identities **and** complete polling-history PIDs |
| History gaps | Missing trustworthy identity for any history PID → never `gone=True` |
| Reuse | Identity mismatch blocks gone (not treated as verified absence) |
| Liveness | `os.kill(0)` ProcessLookupError → ABSENT; `CalledProcessError` never auto-ABSENT (ps path requires positive no-such-process stderr) |
| Telemetry | `daemon_owned_builder_set_gone` / `prove_daemon_owned_builder_set_gone` — claims recorded builder-set only; full daemon-tree P0-03 stays open |

## Evidence checksum self-reference exclusions

- `SHA256SUMS` excludes itself and `artifact-hashes.json`.
- `artifact-hashes.json` excludes itself; includes digest of `SHA256SUMS`.

## Status

First–fourth rejections recorded (historical packages only). Fifth remediation gated for **fifth** fresh review. v4 `p0_03_daemon_disappearance_status` remains **open**. **commit_permitted false** until exact-package review.

## Hard false

live probe / nix / execution clearance / push / claim P0-03 closed / LLM authorship / delete unrelated untracked evidence

Directory label `073000Z` is an opaque evidence identifier, not a UTC timestamp.
