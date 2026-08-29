<!-- SPDX-License-Identifier: Apache-2.0 -->
# D11 — Decoded .hi mismatch characterization (rrrvffhf vs mbc1anad)

Goal 0020 AC6. Cleared-context review of the D11 read-only characterization on
committed `170000Z` evidence. No heavy build. No recipe edit.

## Verdict

**Accepted.** Leading falsifiable observable: `.hi` Self-Recomp/ABI fingerprint
hash drift with equal printed Core after stripping hash lines.

| Class | Representative | Observable |
|-------|----------------|------------|
| Stage1 flags | `ComponentsGraph.hi` | flag hash only; body equal |
| Stage2/lib ABI | `ComponentsGraph.hi` | ABI/interface/orphan-like + usage FP cascade; src/flags equal; no store-path string diffs |
| Paths special | `Paths_Cabal.hi` | ABI/interface/src; body equal; check src ≠ preserved MD5 (D6/D7) |

**Not supported as leading:** embedding of check-out `mbc1anad` in representative
dumps; sandbox-nonce OptP; Cabal post-iface Paths rewrite.

## Gates

`fix_permitted` / `retry_permitted` / `wire20_permitted` / `heavy_build_permitted` /
AC6: **false**.

## Artifacts

- `review.json`
- D11 diagnostics under the `170000Z` evidence tree
- Test: `tests/provenance/test_optp_stage2_rev47_d11_hi_decoded_mismatch_052700Z.py`
