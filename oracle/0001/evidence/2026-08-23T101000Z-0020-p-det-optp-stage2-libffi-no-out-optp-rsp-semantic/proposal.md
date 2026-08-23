<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp rsp semantic proposal (101000Z, not wired)

## Problem (FACT, 100000Z)

`ef999da9…` (`d1cc1226` + diagnostics) fails stage2 host libffi `-c`/rsp=1 on
`no_out_optp` with `dest_not_under_approved_shadow` and `source_dirs_n=0`. See
`root-cause.md`.

## Smallest semantic (Revision 24)

Base: `ef999da9…` (unchanged for non-empty `source_dirs` and capture flags off).

| Piece | Role |
|-------|------|
| `dest_under_cwd_local_shadow()` | Dest under `cwd/.p-det-optp-out-stable/` |
| `cwd_local_rsp_relative_fail_gate()` | Gate classifier for empty-`source_dirs` rsp |
| `cwd_local_rsp_relative_optp()` | Emit cwd-relative `@` for no_out_optp rsp only |
| `rsp_relative_optp()` | Dispatch: approved shadow if `source_dirs` else cwd-local |
| `ghc_argv_after_transform` | Use `rsp_relative_optp` + matching gate trace |
| `approved_shadow_relative_at_token` | Uses `rsp_relative_optp` (via dispatch) |

Proposed helper SHA-256: `594d9b6358aeae377e7502246c4494dae8ab2bd57c61cd70dab1f93f204b070d`.

## Offline falsifier (no build)

`tests/provenance/test_optp_stage2_libffi_no_out_optp_rsp_semantic.py`:

- **Fail-first:** `ef999da9` raises on captured libffi `-c`/rsp class
- **Positive:** proposed returns `@.p-det-optp-out-stable/ghc.*.rsp` under cwd
- **Boundary:** non-empty `source_dirs` still requires approved shadow (H2010 sibling topology offline)
- **Negative:** symlink rsp, dest outside roots, foreign `@` forward, store-hash rel
- **Preserved:** query passthrough, live `de900dd4` unchanged

## Wire falsifier (future MAY only)

One supervised NEW-drv with `594d9b63…` on `.#native-ghc` (not capture drv) must:

- pass stage2 host libffi `-c`/rsp ord (no `OptPOutStableError` at rsp gate)
- reach stage2 host Cabal-syntax falsifier point (H2010 class; separate evaluation)

## MUST NOT

Wire in this commit; enable capture on semantic wire; `--rebuild` incomplete outs;
claim H2010 falsifier from libffi-only build; broaden to non-rsp or non-empty
`source_dirs` without approved shadow; push.
