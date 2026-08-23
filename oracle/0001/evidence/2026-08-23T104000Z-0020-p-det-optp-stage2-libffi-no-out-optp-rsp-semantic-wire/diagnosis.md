<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp rsp semantic wire — partial success (104000Z)

## Verdict (FACT)

**Libffi rsp falsifier met; H2010 stage2-host falsifier evaluated and failed.**
Supervised NEW-drv `5r4d6j6v…` (~3592s; nix exit 1). Wired helper `594d9b63…`
**retained** in `nix/optp_out_stable.py` (libffi gate passed). Build reached
stage2 host Cabal-syntax; package log records `OptPOutStableError` (exit 2).

## Package progression

| Phase | Package | Result |
|-------|---------|--------|
| stage1 host | libffi-clib | **Completed** (configure + build) |
| stage1 host | Cabal-syntax | **Completed** (140/144 lines; zero OptP lines; `95bf30ac…`) |
| stage2 host | libffi-clib | **Completed** (37 lines; zero OptPOutStableError; `dc09b5ef…`) |
| stage2 **host** | Cabal-syntax | **Failed** (`OptPOutStableError` line 2; `9bf3ccec…`; exit 2) |

## Falsifier assessment (FACT)

1. **Libffi rsp gate** (`-c`/rsp=1/`no_out_optp`, `source_dirs_n=0`): **evaluated, met**.
   Stage2 host libffi log shows normal GHC compile warnings only; no OptP wrapper error.
2. **H2010 stage2-host Cabal-syntax**: **evaluated, not met**. Package log line 2:
   `OptPOutStableError`; Cabal-7125; build exit 2. Same log digest as prior
   890000Z/940000Z H2010 abort class (`9bf3ccec…`).

## vs 940000Z combined wire (FACT)

| Item | 940000Z (`d1cc1226`) | 104000Z (`594d9b63`) |
|------|---------------------|----------------------|
| Wall | ~809s | **~3592s** |
| stage2 host libffi OptP | **failed** | **passed** |
| stage2 host Cabal-syntax reached | no | **yes** |
| stage2 host Cabal-syntax OptP | n/a | **failed** (`9bf3ccec…`) |

## Hygiene

Helper `594d9b63…` **not reverted** (libffi falsifier met). No capture env.
Incomplete out `pxnbg7z82…` preserved (not rebuilt). Prior incomplete outs
(`4jzinf6…`, `xcgj3blf…`, `p5nn5pjx…`, etc.) unchanged.

## Unknowns

- Exact OptP decision path for stage2 host Cabal-syntax under `594d9b63` (capture off)
- Whether H2010 class needs further semantic work beyond Revision 24 libffi dispatch
- Whether Cabal-syntax failure is independent of libffi fix or ordering-only
