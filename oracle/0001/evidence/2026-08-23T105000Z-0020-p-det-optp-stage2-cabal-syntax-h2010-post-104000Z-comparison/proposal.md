<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 post-104000Z diagnostic capture proposal (105000Z, not wired)

## Problem (FACT)

104000Z wired `594d9b63…` passes libffi rsp falsifier and reaches stage2-host
Cabal-syntax with log `9bf3ccec…` — **byte-identical** to pre-Revision-24 H2010
abort class — while incomplete out `pxnbg7z82…` shows shadow header materialized
and **no** `ghc.*.rsp`. Offline pxnb forensic replay passes `ghc_argv_after_transform`
on the same helper. Exact failure gate remains **unknown** (capture off).

## Smallest next slice (diagnostic only)

One supervised capture build on **existing** wired helper `594d9b63…` (no semantic
diff), using capture fragment already present in helper:

| Env | Purpose |
|-----|---------|
| `GHC_JVM_OPTP_CAPTURE=1` | OptPArgvCapture / OptPCaptureExc |
| `GHC_JVM_OPTP_CAPTURE_V2=1` | full rsp=215 shape |
| `GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1` | branch/predicate lines |
| `GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE=1` | `approved_shadow_relative_*` gate site |

**Target:** `.#native-ghc-capture-cabal-syntax-h2010` (or equivalent capture drv;
**not** routine `.#native-ghc` semantic wire). Resume from incomplete out
`pxnbg7z82…`; **no** `--rebuild`.

## Falsifier (diagnostic)

Capture ord=1 stage2-host Cabal-syntax emits:

1. `h2010_probe=1`, `branch=h2010_library_make`, `source_dirs_n=1`
2. `OptPShadowRelTrace` with `site=` and `gate=` naming the rejecting gate
3. `OptPCaptureExc` message (if raised)

**Success criterion for follow-on semantic proposal:** gate is **named and
reproduced offline**; not another identical `9bf3ccec…` scrubbed log.

## MUST NOT

- Change `nix/optp_out_stable.py` semantics in this slice
- Wire capture on routine `.#native-ghc` semantic path
- Treat diagnostic capture as H2010 falsifier success
- `--rebuild` incomplete outs; E6/E7; Goal completion; push

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_h2010_post_104000Z_comparison.py`
