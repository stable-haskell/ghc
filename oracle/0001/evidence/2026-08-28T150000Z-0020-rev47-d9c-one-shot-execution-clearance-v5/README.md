# D9c one-shot execution clearance (150000Z; binary-safe staged SHA)

Append-only package superseding premature 130000Z clearance that used plain `git diff --cached`.

## Bindings
- Commits: `3e6105d`, `b175bd0`, `90fac9d`, `9bcb765`
- Exact parent v5 SHA-256: `c7d3d0dada9158bdcab69e228b4ca4787545bf161ba79ba6a7357e9bccca7422`
- 003500Z denial SHA-256: `cdb4749af7bf952d92738bde6210b8576781fac7c9e9cec2fd7f8f4448549013`
- Authoritative staged digest command: `git diff --cached --binary`
- Invalidated non-binary digest: `bbd6b3e71a6c865e9f2ee20966b27897c0412663a0307583339ee354d90e67b6`
- Standing Goal 0020: wall 14400 / no-output 3600 / max-jobs 1 / cores 4 / offline / no rebuild / one attempt

## Outcome obligations (open until supervised capture)
- P0-03: `open_outcome_based_until_capture`
- D9C-IMPL-P1-06: `open_outcome_based_until_capture`

## Defaults
`probe_execution_permitted=false`, `live_probe_permitted=false`. No AUTHORIZED until fresh binary-safe adversarial clearance.

Directory label `150000Z` is opaque.
