<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp shadow-rel trace proposal (980000Z, not wired)

## Problem (FACT, 970000Z capture)

Stage2 host libffi-clib `-c` invocation with `had_response_file=True` reached
`OptPOutStableError: shadow relative path escapes cwd` on branch `no_out_optp`
order=0. Capture records argv/rsp/exception but **not** failure site, gate id, or
`source_dirs_n`. Static review of `0b4fe54e…` + capture pins control flow to
`ghc_argv_after_transform_rsp` → `dest_not_under_approved_shadow` with
`source_dirs=[]` (see `control-flow.md`). No semantic fix in this slice.

## Smallest diagnostic (Revision 23)

Base: `0b4fe54e…` libffi capture helper (unchanged when flags off).

| Piece | Role |
|-------|------|
| `approved_shadow_relative_fail_gate()` | Pure gate classifier (no behavior change) |
| `GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE=1` | Requires CAPTURE=1 + V2=1; gate only |
| `OptPShadowRelTrace v1` | `site`, `gate`, `source_dirs_n`, `branch` on rsp path |
| Emit sites | `ghc_argv_after_transform_rsp` (pre-raise); `approved_shadow_relative_optp` on failure |
| `proposed_native_ghc_libffi_trace.fragment` | Adds `SHADOW_REL_TRACE=1` to capture env |

Proposed helper SHA-256: `ef999da9f0f43357a543c422ebb0ccb8416e6556a6bd31931e59295ccaa40d8c`.

## Offline falsifier (no build)

`tests/provenance/test_optp_stage2_cabal_syntax_libffi_no_out_optp_shadow_rel_trace_proposal.py`
reproduces the captured `-c`/rsp/`no_out_optp` class with writable cwd and asserts:

- live lacks shadow-rel trace;
- proposed extends `0b4fe54e` without semantic change when trace off;
- `approved_shadow_relative_fail_gate` → `dest_not_under_approved_shadow` for `source_dirs=[]`;
- offline repro raises same exception;
- with `SHADOW_REL_TRACE=1`, stderr contains expected `OptPShadowRelTrace v1` line.

## Capture wire falsifier (future MAY only)

One supervised NEW-drv with `ef999da9…` + existing libffi capture drv must emit for
the failing libffi ord:

- existing `OptPLibffiTrace` / v2 / exc lines (970000Z class)
- `OptPShadowRelTrace v1 site=ghc_argv_after_transform_rsp gate=dest_not_under_approved_shadow source_dirs_n=0 branch=no_out_optp`

## MUST NOT

Wire on `.#native-ghc`; semantic wire `d1cc1226` without separate authorization;
capture wire without `990000Z` review MAY; `--rebuild` incomplete outs; Goal completion;
push; evaluate H2010 Cabal-syntax falsifier from libffi evidence.
