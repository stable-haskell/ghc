<!-- SPDX-License-Identifier: Apache-2.0 -->
# Standing-auth semantic wire 17 (174600Z) — Revision 40 result + OptP analysis

Valid-supervised semantic wire 17 under helper `88f79035…` (Revision 40 /
parent `d104038`). Exit 1. Wall ≈1453.6s.

| Field | Value |
|-------|--------|
| Incomplete out | `i1dm2znyr29jpsdz9yldp8a6x0v1lrk6-ghc-jvm-native-oracle-9.14` |
| Drv | `35dffsaddzw4h32hb8gq2bp1xb1kqnz1-ghc-jvm-native-oracle-9.14.drv` |
| Supervision | Valid (`launch-verification.json` ok; heartbeats; `done exit=1`) |
| Label | **semantic** (not diagnostic) |
| GHC-82272 | **Cleared** — all 12 modules compiled (`ATTParser`…`Main`) |
| New gate | `OptPOutStableError` after Main, before Linking |
| Cabal | Cabal-7125 / exit code 2 on `host:hsc2hs` |
| Analysis | `OPTPOUT-ANALYSIS.md` |

## Decision (no fix / no wire 18)

| Claim | Status |
|-------|--------|
| Rev40 bare-`-i` reset | **Met** production GHC-82272 falsifier |
| Exact production `str(exc)` | Not captured (capture off; class name only) |
| Phase | Cabal C-compile of `cbits/utils.c` (`utils.o` absent) |
| Verified helper message | `response file shadow root not writable` |
| Helper site | `writable_rsp_root` (`no_out_optp`, empty `source_dirs`, read-only package cwd) |
| Next | Fix proposal + fail-first tests recorded; **do not** start wire 18 until decision lands |

Profile: stable-ghc-9.14 / offline / `--max-jobs 1` / `--cores 4` / no
`--rebuild`. `AUTHORIZED` local only.
