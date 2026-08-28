# D9c one-shot execution clearance (schema 6 over exact v5 bytes)

Append-only execution-review package. Does **not** edit immutable v5, v4, or 003500Z.

## Bindings
- Integration commits: `3e6105d`, `b175bd0`, `90fac9d`, `9bcb765`
- Exact parent v5 contract SHA-256: `c7d3d0dada9158bdcab69e228b4ca4787545bf161ba79ba6a7357e9bccca7422`
- 003500Z denial SHA-256: `cdb4749af7bf952d92738bde6210b8576781fac7c9e9cec2fd7f8f4448549013`
- Standing Goal 0020 AGENTS.md rule-14 envelope: wall 14400 / no-output 3600 / max-jobs 1 / cores 4 / offline / no rebuild / one attempt

## Outcome obligations (open until supervised capture)
- Operator P0-03: `open_outcome_based_until_capture` (not pre-closed)
- D9C-IMPL-P1-06: `open_outcome_based_until_capture` (not pre-closed)

## Defaults
`probe_execution_permitted=false`, `live_probe_permitted=false`. No AUTHORIZED marker until exact-package adversarial clearance permits one attempt.

Directory label `130000Z` is opaque.

## Clearance status

Prior clearance bound non-binary digest `bbd6b3e71a6c865e9f2ee20966b27897c0412663a0307583339ee354d90e67b6` via plain `git diff --cached` and is **invalidated**.

Authoritative command: `git diff --cached --binary`.

Defaults restored: `probe_execution_permitted=false`, `live_probe_permitted=false`. No AUTHORIZED until a fresh binary-safe adversarial clearance verdict.
