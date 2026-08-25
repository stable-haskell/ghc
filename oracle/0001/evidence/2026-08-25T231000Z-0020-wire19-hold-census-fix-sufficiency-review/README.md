<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 hold census — fix-sufficiency adversarial review

Cleared-context read-only review of whether
`forensics/census-hold/` under wire-19 is sufficient to set
`fix_permitted=true`. Base HEAD `3e0badf` (parent census commit
`9f2e480`). Recipe/semantics untouched. No wire 20. No retry. No live
fix proposed.

## Verdict

**No. Census and Mach-O expansion are necessary characterization, not
authorization for a fix proposal. Causal flags-fingerprint input remains
UNKNOWN. `fix_permitted` must stay false.**

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| `census_done` | **true** |
| `causal_isolation_status` | **unknown** |

Census alone does **not** authorize a recipe edit. Setting
`fix_permitted=true` would only unlock a separate, reviewable fix
*proposal*; even that gate stays closed while the causal input is
unisolated. No Goal/ADR exception was found that weakens this rule.

## 220000Z `must_be_true_before_fix_proposal` disposition

| # | Requirement | Now |
|---|-------------|-----|
| 1 | Population `.hi` semantic-class census with rates (incl. Paths_*, stage1 cabal-store) | **true** |
| 2 | Falsifiable isolation of the build input that changes flags fingerprint across two `4wma2186…` realizations | **false** (UNKNOWN) |
| 3 | Explicit rejection that UUID/codesig-only or sandbox-nonce OptP alone would satisfy AC6 | **true** |
| 4 | No version-error / parse-failure show-iface treated as equality (W19-ADV-P0-01) | **true** |
| 5 | Coordinator sets `fix_permitted` only after 1–4 | **false** (blocked by #2) |

## Confirmed (FACT)

1. HEAD `3e0badf4900593fb337ad3710b6f4906bd0a2e10` (“Update hashes after
   wire-19 hold census evidence.”); parent `9f2e480…` records the hold
   census. SHA256SUMS under `census-hold/` verify.
2. Independent `gzip -dc hi-census.ndjson.gz` recount: n=11367,
   parse_fail=0, primary flags_fingerprint_class=7790,
   abi_or_src_changed=3577, interface_hash_only=0, raw_only_layout=0,
   Paths_*=23/23 abi_or_src; zero `semantic_equality_claimable` on
   parse failure. Cabal-store Backpack sample parses with matching
   9.8.4 and nonempty fields (P0-01 corrected).
3. `causal-isolation.md` / `conclusion.json`: status **unknown**;
   sandbox-nonce OptP falsified as present; `lib/settings` identical;
   no single stable input isolated.
4. Mach-O: 35 execs → 17 uuid/codesig-only (incl. `bin/ghc`), 14 size,
   4 payload. `.o`: 1665 → 1631 payload, 34 size, 0 uuid-only.
   Addresses 220000Z P1-03.
5. AC6 rejections recorded in census README, causal-isolation.md,
   macho rejection block, conclusion.json, decision.json hold_census,
   and Goal remaining uncertainty: UUID/codesig-only and sandbox-nonce
   OptP are **not** AC6-sufficient.
6. `label-reconcile.json`: drv `4wma2186`, launch `901ae02`, helper
   `84af39af`; `baaf0ba` and `bedccea` both ancestors of launch;
   `raw_logs_not_rewritten=true`. Addresses P1-04. Ancestry re-checked
   with `git merge-base --is-ancestor`.
7. `docs/progress/index.html`: Historical class card tagged
   **Historical class** and states absolute `-optP` / cabal_macros is
   **not** the wire-19 class (zero sandbox nonces). Addresses P1-02
   class conflation. Current gate correctly keeps cause unknown /
   fix_permitted false.

## Not authorized (INFERENCE)

- Symptom rates (68.53% flags-fp class; 31.47% ABI/src) scope diagnosis;
  they do not name the mutable input between two same-drv builds.
- W19-ADV-P0-02 therefore remains open. Until falsifiable isolation
  exists, any recipe change would be speculative relative to AC6.
- `retry_permitted` and `wire20_permitted` stay false; standing-auth
  retry is not unlocked by this review.

## Labels

- **FACT:** rates, parse_ok correction, Mach-O/.o counts, AC6 rejections,
  label reconcile, progress Historical card, HEAD hashes, UNKNOWN cause.
- **INFERENCE:** UNKNOWN cause blocks `fix_permitted`; census ≠ fix
  authorization.
- **HYPOTHESIS:** none newly adopted; prior H1 (flags-fp lineage) remains
  a symptom class only.
