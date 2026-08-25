<!-- SPDX-License-Identifier: Apache-2.0 -->
# 162700Z — hsc2hs opt-in diagnostic capture + diagnostic wire 16

Authorized fallback after 161600Z adversarial review: package-only Cabal
replay unavailable. Implement **diagnostic-only** OptP hsc2hs trace mode.

## Decision

| Item | Value |
|------|--------|
| Mode | Diagnostic only (not semantic validation) |
| Env | `GHC_JVM_OPTP_HSC2HS_DIAG=1` (off by default) |
| Dir | `GHC_JVM_OPTP_HSC2HS_DIAG_DIR` (wire: `$out/hsc2hs-diag`) |
| Gate | `is_hsc2hs_invocation` (cwd/argv/`hsc2hs.cabal`) |
| Semantic edits | **None** (no discover, no bare-`-i` fix) |
| Wire 16 | Exactly one foreground-supervised **diagnostic** build |

## Captured fields (`OptPHsc2hsDiag v1`)

initial_cwd, expanded_input_argv, branch/order, source_dirs,
transformed_output_argv, exec_cwd, orig/rewritten rsp SHA-256,
ordered `-i` classification (bare_reset / attached / separate_value),
ghc_returncode, rewritten_rsp_preserved (copy on failure).

Collision-safe exclusive create; bounded argv/record size; secret substrings
redacted.

## Wire 16

Standing-auth supervised `nix build .#native-ghc` with
`optpHsc2hsDiagBuild = true` in flake. Label: **diagnostic**, not a Rev39
semantic claim. Heartbeat ≥60s + `scripts/verify_supervisor_launch.py`.

## Result (post-run)

| Item | Value |
|------|--------|
| Supervision | `done exit=1` wall≈2254s (`supervise.stdout`) |
| Incomplete out | `vf3s0kqnmcq5gq8wyhx5n40bivz274w8-ghc-jvm-native-oracle-9.14` |
| Capture | `captured/` — JSON + `.rsp.fail` (hashes in `CAPTURE-ANALYSIS.md`) |
| Analysis | `CAPTURE-ANALYSIS.md` + `capture-analysis-decision.json` |
| GHC | GHC-82272 on bare modules (`hsc2hs-ghc-82272-excerpt.txt`) |

**Verified cause (smallest):** bare `-i` consumes following `-isrc/`; relative
`-isrc/` survives under `h2010_library_make` `exec_cwd=hsc2hs-tmp` → missing
`src/`. Not a discover revision. Characterization tests:
`tests/provenance/test_optp_stage2_hsc2hs_wire16_bare_i_isrc_slash_170000Z.py`.
No wire 17 / no bare-`-i` fix in this analysis slice.
