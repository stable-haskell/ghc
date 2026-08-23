<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi shadow-rel OptP capture — diagnosis (100000Z)

## Verdict (FACT)

**Capture succeeded.** Supervised NEW-drv `nk04r3lq…` (~1000.3s; nix exit 1). Live recipe
restored `de900dd4…` / `33b3e1f4…` / `da4f6fc3…`.

## OptPShadowRelTrace falsifier (FACT)

Stage2 host libffi package log (`9366dc63…`, 12 lines) records:

| Line | Content |
|------|---------|
| shadow-rsp | `site=ghc_argv_after_transform_rsp gate=dest_not_under_approved_shadow source_dirs_n=0 branch=no_out_optp` |
| shadow-optp | `site=approved_shadow_relative_optp gate=dest_not_under_approved_shadow source_dirs_n=0 branch=-` |
| v2 | `modes=-c leftover=1 rsp=1 n=27 err=other` |
| exc | `err=other msg=shadow relative path escapes cwd` |
| branch | `name=no_out_optp order=0 n=27` |

**990000Z falsifier met:** missing 970000Z discriminators (site, gate, `source_dirs_n`) now
present in capture.

## Package ordering (FACT)

Same abort ordering as 970000Z: stage2 host libffi **OptPOutStableError** + exit 2; stage2
host Cabal-syntax **not reached**.

## H2010 falsifier (FACT)

Stage2 host Cabal-syntax log path **absent** in incomplete out `4jzinf6…`. Falsifier remains
**explicitly unevaluated**.

## Remaining uncertainty

- Root cause of `dest_not_under_approved_shadow` on `no_out_optp` with empty `source_dirs`
  (diagnostic only; no semantic fix in this slice)
- Whether duplicate `OptPShadowRelTrace` emit (rsp site + optp site) is sufficient for all
  future failure classes
- Semantic wire authorization still required before any `d1cc1226…` or helper behavior change
