<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fp — 001500Z cause-identification adversarial review

Cleared-context read-only review of whether
`2026-08-26T001500Z-0020-wire19-flags-fp-optp-include-and-candidate-argv/`
identifies the wire-19 flags-fingerprint causal input and permits
`fix_permitted` / `retry_permitted` / wire 20. Base HEAD `4df5ab8`
(includes evidence commit `4bcbf7d`). Recipe/semantics untouched. No
wire 20. No standing-auth retry. No live fix proposed.

## Verdict

**No. Closing W19-ISO-ADV-P1-01 proves Cabal `-optP-include`/`-optP<path>`
path-string hashing (characterization). It does not name the exact build
input that produced the observed Dummy/Prelude wire-19 fingerprints.
`causal_isolation_status` remains UNKNOWN. `cause_claimed` remains false.
`fix_permitted`, `retry_permitted`, and `wire20_permitted` stay false.**

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| `cause_claimed` | **false** |
| `causal_isolation_status` | **unknown** |
| `p1_closed` | **true** (characterization only; ≠ isolation) |
| `census_done` | **true** (unchanged) |
| `algorithm_traced` | **true** (unchanged) |

P1 closure ≠ causal identification. Path sensitivity of the Cabal argv
form is proven; observed wire-19 FPs are still unreproduced; exact argv
is unrecovered. No Goal/ADR exception allows a fix while the cause is
unknown.

## 220000Z `must_be_true_before_fix_proposal` disposition

| # | Requirement | Now |
|---|-------------|-----|
| 1 | Population `.hi` semantic-class census with rates | **true** (231000Z) |
| 2 | Falsifiable isolation of the build input that changes flags FP across two `4wma2186…` realizations | **false** (UNKNOWN; wire-19 FPs not reproduced) |
| 3 | Explicit rejection that UUID/codesig-only or sandbox-nonce OptP alone would satisfy AC6 | **true** (unchanged) |
| 4 | No version-error / parse-failure show-iface treated as equality | **true** (unchanged) |
| 5 | Coordinator sets `fix_permitted` only after 1–4 | **false** (blocked by #2) |

## Confirmed (FACT)

1. HEAD `4df5ab8b0e7cb4574454d54ea9440d3a92a89553`; `4bcbf7d` (001500Z
   evidence) is an ancestor. SHA256SUMS under 001500Z all verify.
2. 001500Z `conclusion.json`: `cause_claimed=false`,
   `causal_isolation_status=unknown`, `wire19_fps_reproduced=false`,
   `exact_argv_recovered=false`, `p1_closed=true`, `fix_permitted=false`,
   `retry_permitted=false`, `wire20_permitted=false`, `ac6=false`.
3. `micro/results.json` analysis:
   `p1_cabal_form_path_only_same_content_differs=true`;
   `any_wire19_match=false`; all `matched_wire19` lists empty.
   Independent check: zero micro `flags_fingerprint` equals Dummy/Prelude
   base or check targets.
4. P1a≠P1b (same content, path A vs B); P1d==P1e (bare-path form);
   candidate sandbox/out micros change FP but do not match wire-19.
5. `docs/progress/index.html` current gate: 001500Z P1 closed, cause
   unknown; journey current step is this cause-identification review;
   badges include `fix_permitted false` / no retry.
6. Goal 0020 remaining uncertainty and `docs/adr/` search: no exception
   authorizing `fix_permitted` while causal isolation is unknown.
   Standing-auth retry (AGENTS.md §14) remains gated on a tested bounded
   fix — not unlocked here.

## Distinguishing P1 closure from causal identification

| Concept | Status after 001500Z |
|---------|----------------------|
| Path sensitivity of Cabal `-optP-include`/`-optP<path>` | **Proven** (P1 closed) |
| Exact wire-19 Dummy/Prelude compile argv | **Not recovered** |
| Observed wire-19 flags FPs reproduced in micro | **False** |
| Named causal input between `1jsdhs6s…` and `vpfkzw57…` | **UNKNOWN** |

## Not authorized (INFERENCE)

- Treating P1 closure as isolation would conflate a capability/boundary
  proof with naming the mutable input on the two `4wma2186…` realizations.
- The sandbox-root absolute `-optP` / `-outputdir` hypothesis remains
  unproven as the wire-19 cause (candidates change FP; none match).
- W19-ISO-ADV-P0-01 / W19-ADV-P0-02 / W19-HOLD-ADV-P0-01 remain open for
  fix authorization.
- `retry_permitted` and `wire20_permitted` stay false.

## Labels

- **FACT:** HEAD/ancestry; 001500Z self-report UNKNOWN; SHA256SUMS OK;
  P1 path-sensitivity proof; no wire-19 FP match; exact argv missing;
  progress gate; no Goal/ADR exception.
- **INFERENCE:** UNKNOWN cause still blocks `fix_permitted`; P1 closed
  is characterization progress, not isolation.
- **HYPOTHESIS:** none newly adopted; 001500Z sandbox-path hypothesis
  remains unproven as wire-19 cause.
