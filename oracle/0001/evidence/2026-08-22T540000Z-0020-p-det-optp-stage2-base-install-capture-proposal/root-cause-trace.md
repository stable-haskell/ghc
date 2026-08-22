<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE-INSTALL — root-cause trace (pgcg3a3n)

Read-only trace from incomplete out `pgcg3a3n…` (`530000Z` base semantic wire),
live helper `8c4fb4f1`, and preserved logs.

## FACT (530000Z first realization)

| Package | Result |
|---------|--------|
| hp2ps / unlit | Completed |
| base-4.22.0.0 | 241/241 modules compiled; **Installing** → bare `OptPOutStableError` |

Package log (`pgcg3a3/.../base-4.22.0.0.log`) ends at:

```
Installing library in .../lib/base-4.22.0.0
```

No `OptPArgvCapture` (capture env off). Nix log: failure during **final install
step**.

## FACT (prior captures — distinct site)

| Evidence | Site | OptPArgvCapture `err` |
|----------|------|------------------------|
| fn83yaj (500000Z) | base **configure** | `missing-source` |
| fn83yaj | modes=`--make leftover=241` | |
| 440000Z hp2ps/unlit | exe **configure** `--make` | `no-primary-source` |

Install-step argv is **unknown**. Must not reuse configure capture shapes for
semantic fix.

## INFERENCE

Library `--make` probe (`510000Z`) fixed configure-time `missing-source`. A
**different** wrapped `ghc` invocation during base **install** still hits
`OptPOutStableError`. Bounded re-enablement (`420000Z` class) on helper
`8c4fb4f1…` is required to export `OptPArgvCapture v1` for the install failure
only.

## Rejected basis

- Reuse fn83yaj `missing-source` shape for install semantic fix
- Broaden library or exe MAKE probes without install capture
- Unconditional helper capture on every `.#native-ghc` build
- Host/supervisor `--impure` env (420000Z FACT: insufficient)
