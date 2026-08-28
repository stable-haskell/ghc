# D9c one-shot execution clearance — binary-SHA sequencing correction

## Status
Prior 150000Z clearance citing staged SHA `6d9293da0bc744fcba28256a90830ef2325826424755d62909cac14993372664` is **invalidated** (post-compute mutation + launch before exact binary-safe review of the frozen package).

## Authoritative digest
- Command (exact): `git diff --cached --binary`
- Plain `git diff --cached` is never authoritative.
- Recompute only after all files and hashes are frozen; verify unchanged across timeout-600 `make ready`; review only that package; **do not launch before that exact clearance verdict**.

## Defaults
`probe_execution_permitted=false`, `live_probe_permitted=false`. No AUTHORIZED.

## Outcome obligations
P0-03 and D9C-IMPL-P1-06 remain `open_outcome_based_until_capture`.

## Authoritative staged digest

Computed externally with `git diff --cached --binary` after freeze; never self-embedded in this tree. Attempt is consumed/invalid for launch reuse.
