<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fp causal isolation — sufficiency adversarial review

Cleared-context read-only review of whether
`2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation/` is sufficient
to set `fix_permitted=true`. Base HEAD `cdf32b7` (isolation commit
`7605d01`). Recipe/semantics untouched. No wire 20. No retry. No live
fix proposed.

## Verdict

**No. Algorithm mapping, candidate falsification, and micro capability
proofs advance diagnosis but do not isolate the exact build input that
produced the observed wire-19 Dummy/Prelude flags fingerprints.
`causal_isolation_status` remains UNKNOWN. `fix_permitted` must stay
false.**

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| `census_done` | **true** (unchanged from 231000Z) |
| `algorithm_traced` | **true** |
| `cause_claimed` | **false** |
| `causal_isolation_status` | **unknown** |

Setting `fix_permitted=true` would only unlock a separate, reviewable
fix *proposal*; even that gate stays closed while the wire-19 causal
input is unisolated. No Goal/ADR exception was found that weakens this
rule.

## 220000Z `must_be_true_before_fix_proposal` disposition

| # | Requirement | Now |
|---|-------------|-----|
| 1 | Population `.hi` semantic-class census with rates (incl. Paths_*, stage1 cabal-store) | **true** (231000Z) |
| 2 | Falsifiable isolation of the build input that changes flags fingerprint across two `4wma2186…` realizations | **false** (UNKNOWN; wire-19 FPs not reproduced) |
| 3 | Explicit rejection that UUID/codesig-only or sandbox-nonce OptP alone would satisfy AC6 | **true** (unchanged) |
| 4 | No version-error / parse-failure show-iface treated as equality (W19-ADV-P0-01) | **true** (unchanged) |
| 5 | Coordinator sets `fix_permitted` only after 1–4 | **false** (blocked by #2) |

## Confirmed (FACT)

1. HEAD `cdf32b713dc1ff297116b48cd1bb356769c39125` (“Update hashes after
   234500Z flags-fp causal isolation evidence.”); parent isolation
   commit `7605d01492ef551c6c8e60968cfcf9be949a751e`. `git merge-base
   --is-ancestor 7605d01 HEAD` holds. SHA256SUMS under 234500Z verify.
2. 234500Z `conclusion.json`: `cause_claimed=false`,
   `causal_isolation_status=unknown`, `fix_permitted=false`,
   `ac6=false`, `retry_permitted=false`, `wire20_permitted=false`,
   `live_recipe_edited=false`.
3. Algorithm: pinned 9.14 `fingerprintDynFlags` / `IfaceDynFlags` and
   9.8.4 counterpart are present under `sources/`; README field order
   matches the 9.14 source excerpt (`includes` / `opt_P_signature` /
   codegen members hashed; `-i` omitted from `ifacePaths`).
4. Wire-19 samples: Dummy/Prelude (and stage2 Dummy) ABI/src/opt equal;
   flags FP + interface hash differ; `detailed_flags=false`. Micro
   `wire19_targets` match `forensics/sample-fingerprints.json`.
5. Setup-config: only three sandbox-nonce strings differ; after nonce
   normalization identical; both embed registered out `1jsdhs6s…`.
   Micro falsifies those nonce paths (`-ghcversion-file`,
   `-optc-ffile-prefix-map`) and `-i` as hashed into the flags FP.
6. Micro (shared `-outputdir`): A1==A2 repeatable; `-I`, `-optP-D`,
   distinct absolute `-outputdir`, and `-fobject-determinism` change FP;
   **zero** micro FP equals any wire-19 Dummy/Prelude target
   (`matched_wire19_*=false`). Analysis notes `-optP-include` path
   sensitivity inconclusive (F1==F2 but both differ from control).
7. `docs/progress/index.html` current gate: 234500Z isolation hold;
   journey step “Review causal-isolation sufficiency” is current;
   `fix_permitted` false; no recipe edit.

## Not authorized (INFERENCE)

- Narrowing the *capability set* of hashed DynFlags members is not the
  same as naming the *wire-19* mutable input between `1jsdhs6s…` and
  `vpfkzw57…`.
- Hypothesis that absolute stub/`-outputdir` (or another hashed
  include/`opt_P` member) differed at compile time remains **unproven**;
  234500Z correctly labels it hypothesis, not cause.
- W19-ADV-P0-02 / W19-HOLD-ADV-P0-01 therefore remain open. Any recipe
  change would still be speculative relative to AC6.
- `retry_permitted` and `wire20_permitted` stay false; standing-auth
  retry is not unlocked by this review.

## Labels

- **FACT:** HEAD hashes; 234500Z self-report UNKNOWN; SHA256SUMS OK;
  algorithm sources present; setup-config nonce-only diffs; micro
  falsifiers/capability proofs; wire-19 FPs not reproduced; progress
  gate; no Goal/ADR exception for unknown-cause fix proposals.
- **INFERENCE:** UNKNOWN cause still blocks `fix_permitted`;
  characterization ≠ fix authorization.
- **HYPOTHESIS:** none newly adopted; 234500Z stub/`-outputdir`
  hypothesis remains unproven.
