<!-- SPDX-License-Identifier: Apache-2.0 -->
# package-env sentinel absolutization — diagnosis (081200Z)

Bounded offline diagnosis of 073400Z stage2-host Cabal-syntax failure.
No native GHC build.

## Preserved production facts (073400Z)

| Field | Value |
|-------|--------|
| GHC error | `Package environment "…/capwlpx…-source/Cabal-syntax/=-" not found` |
| Cabal-syntax log | **4 lines**, SHA `856f513f…` — no OptP stderr |
| Helper | `e7282a3d…` (070800Z rts fix + 060700Z cross-store) |
| rts threaded-debug | **Completed** (070800Z fix verified) |

## Verified mechanism (not speculation)

1. **FACT:** GHC error path is `{cabal-src-cwd}/=-` where cwd is
   `…/capwlpx…-source/Cabal-syntax` (store path from preserved log).

2. **FACT:** `absolutize_non_optp_path_args` runs when `transform` sets
   `exec_cwd` (060700Z cross-store fallback).

3. **VERIFIED offline:** On base helper `e7282a3d…`, attached flag
   `-package-env=-` is rewritten as prefix `-package-env` + `abs_val("=-")`.
   `abs_val` joins `=-` to cwd → `{cwd}/=-`, matching the production error
   suffix.

4. **VERIFIED offline:** Separate `-package-env` `-` is also broken to
   `{cwd}/-` on base helper.

5. **BOUNDARY:** Relative package-env paths that are real files still
   absolutize on live helper.

## Fix (Revision 27 — live `b8c58f6f…`)

In `abs_val`, preserve GHC empty package-environment sentinels `-` and `=-`
without joining to exec_cwd.

Narrow tests verify base breaks sentinels; live preserves them under cross-store
`exec_cwd`. No heavy build; H2010 production falsifier still unevaluated until
next standing-auth wire.
