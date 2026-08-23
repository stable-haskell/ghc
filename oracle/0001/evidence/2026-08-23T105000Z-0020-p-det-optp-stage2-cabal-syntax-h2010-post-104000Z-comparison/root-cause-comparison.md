<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 stage2-host Cabal-syntax — post-104000Z root-cause comparison (105000Z)

## Authoritative 104000Z facts

| Item | Value |
|------|-------|
| Wired helper | `594d9b6358aeae377e7502246c4494dae8ab2bd57c61cd70dab1f93f204b070d` (retained) |
| Incomplete out | `pxnbg7z82qmwviy70avjsql65yfyh8jn-ghc-jvm-native-oracle-9.14` |
| stage2 host Cabal-syntax log SHA | `9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb` |
| Package log line 2 | `OptPOutStableError` (capture off; message scrubbed) |
| libffi rsp falsifier | **met** (`dc09b5ef…`, no OptP error) |
| H2010 falsifier | **evaluated, not met** |
| Shadow header in incomplete out | **yes** (nested under `build/.p-det-optp-out-stable/…/cabal_macros.h`) |
| `ghc.*.rsp` in incomplete out | **no** |

## Invocation class (FACT, 860000Z capture; 104000Z INFERENCE same class)

| Token | 790000Z | 860000Z | 104000Z |
|-------|---------|---------|---------|
| modes | `--make` | `--make` | `--make` (inferred) |
| leftover modules | 140 | 140 | 140 (inferred) |
| rsp | 1 | 1 | 1 (inferred) |
| expanded n | 215 | 215 | 165+ offline pxnb replay |
| `-XHaskell2010` | yes | yes | yes |
| `-fbuilding-cabal-package` | yes | yes | yes |
| `-optP-include` + `-optP<macros>` | yes | yes | yes |
| capture | path trace | H2010 probe trace | **off** |

## Transform branch and source_dirs (FACT where captured)

| Slice | Helper | Branch | source_dirs | Shadow root / destination |
|-------|--------|--------|-------------|---------------------------|
| **790000Z** | `de900dd4` + PATH_TRACE | `identify_source_dirs` (inferred) | source tree | `dest_root_not_writable` on read-only `stage2/src/…/Distribution` |
| **830000Z** | `a95fd399` wired | H2010 probe present | unknown (capture off) | unknown |
| **860000Z** | `5a7469c9` + H2010_TRACE | **`h2010_library_make` order=4** | **`[shadow_root]`** | writable `library_make_shadow` `topo_h=8be8800b85359909` |
| **890000Z** | `47d14740` wired | H2010 (inferred) | `[shadow_root]` | shadow header materialized; **no** `ghc.*.rsp` |
| **900000Z** | proposal `838c2902` | offline | — | `unique_rsp_path(cwd)` PermissionError on read-only cwd (offline repro) |
| **920000Z** | proposal `d1cc1226` | offline | — | foreign `@` forward if `@` not bound to created rsp |
| **940000Z** | `d1cc1226` wired | not reached | — | libffi abort before Cabal-syntax ord |
| **104000Z** | **`594d9b63` wired** | **`h2010_library_make` (inferred)** | **`[shadow_root]` (inferred)** | shadow header **yes**; rsp file **no** |

## Failure gate (FACT / INFERENCE)

| Slice | Captured or inferred gate | vs 104000Z |
|-------|-------------------------|------------|
| 790000Z | `dest_root_not_writable` | **Distinct** (identify branch; pre-H2010 shadow) |
| 860000Z | `shadow relative path escapes cwd` at **`-optP` rewrite** (pre-870000Z helper) | **Distinct** — 104000Z shadow header proves `-optP` materialize **succeeded** under `594d9b63` |
| 890000Z | unknown (capture off); same log hash | **Observably identical** package log; artifact: header without rsp |
| 900000Z | offline `PermissionError` on `unique_rsp_path(cwd)` | **Mitigated in live** by `writable_rsp_root(source_dirs)` (Revision 20 in `594d9b63`) |
| 920000Z | offline `rewritten response file would be forwarded` | **Mitigated in live** by `approved_shadow_relative_at_token` + `assert_no_foreign_rsp_forward` |
| 104000Z | **unknown** (capture off) | **INFERENCE:** failure at or after rsp rewrite (`ghc_argv_after_transform` / `@` bind); not libffi `cwd_local` class |

## rsp binding (FACT)

| Slice | User `@` token | Rewritten `@` | `created` rsp |
|-------|----------------|---------------|---------------|
| 860000Z | original cabal rsp | not reached (OptP error first) | n/a |
| 900000Z proposal | `@mods.rsp` | under `shadow_root/.p-det-optp-out-stable/ghc.*.rsp` | yes |
| 920000Z proposal | sibling `../../build/.p-det-optp-out-stable/ghc.*.rsp` | exact bind required | yes |
| 104000Z offline pxnb replay on `594d9b63` | `@mods.rsp` | `@.p-det-optp-out-stable/ghc.*.rsp` when cwd=`build/` | **yes** (temp replay) |
| 104000Z production incomplete out | unknown | unknown | **no** persisted file |

## Control-flow note (`594d9b63` live)

- H2010: `h2010_library_make` → `library_make_shadow_root` → `rewrite_optp_argv` → `approved_shadow_relative_optp` (non-empty `source_dirs`).
- rsp: `writable_rsp_root` → `unique_rsp_path` → `rsp_relative_optp` → `approved_shadow_relative_at_token`.
- libffi Revision 24 dispatch (`cwd_local_rsp_relative_optp`) applies only when `source_dirs` empty — **orthogonal** to H2010 class.

## Smallest honest conclusion

**FACT:** 104000Z moved the H2010 failure past the 860000Z `-optP` escape (shadow header present) while preserving the **byte-identical** scrubbed host log hash `9bf3ccec…`.

**FACT:** Offline pxnb forensic replay (`cwd=build/`, real store `$out`, production-like argv) **passes** `ghc_argv_after_transform` on wired `594d9b63…`.

**INFERENCE:** Remaining production gate is **not named** without capture; identical log hash is not sufficient to claim the same gate as 860000Z or 890000Z.

**Unknown:** Why production leaves no `ghc.*.rsp` while offline replay succeeds (cleanup on error, argv delta, or ord>1 invocation).
