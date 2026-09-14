<!-- SPDX-License-Identifier: Apache-2.0 -->
# Round 2 of the review of the Goal 0005 freeze drafts, 2026-09-14

A second fresh read-only reviewer reviewed the revised drafts and the round 1
record, and probed the frontend (probes outside the repository). Verdict: not
ready; 0 critical, 5 high, 10 medium, 8 low. Round 1 findings it judged
closed: H2 (sums), M1, M4, M7, L2–L4. Partly closed: H3, H6, H7, M5, M6, M9.
Not closed: H1, H4, H5, M2, M3, M8, L1, L5. Every round 2 finding and its
disposition:

| Finding | Summary | Disposition |
|---|---|---|
| H-A | §5 clause 1 could never be met: any source commit reset round one while round two needed one | §5 rewritten: rounds A then B, B may review A's pin, a later source commit needs one more round that pairs with B |
| H-B | the local-known-function rule failed on real documents: a recursive local function is in its own `free` list (P1A, Q14, Q15); a thunk `lvl` qualified (Q1); frames on tail calls contradicted ADR 0012 §3 | §7.6 rewritten with the reviewer's rule: uses as `free` entries of join points or other local known functions allowed, lifted free variables, ADR 0012 §3 calls, register capacity |
| H-C | commit-order predicate unenforceable (categories had no ids; silence evaded it; only `jvm/` watched) | §7.2/§7.3 ids P01–P12, N01–N11; `Goal-0005-Category:` trailers; foundation order test with controls |
| H-D | the mixed-commit CRITICAL would be tripped by ordinary work and could not be resolved | removed from §1; a mixed commit makes its programs uncounted (§7.4) |
| H-E | `OPTIONS_GHC -O1` makes a program pass both levels at one level (Q7); feature vector undefined; distinctness only within a category | §7.1 forbids pragmas; §7.5 checks `opt`/`opt_flags`, fixes the feature vector, global distinctness |
| M-1 | vector representations cannot be built by the oracle (Q8) | §6: not graded |
| M-2 | local SCCs collapse without `NOINLINE`; `-O1` lifts local functions | P10 allows local `NOINLINE`; §7.6 states GHC's behaviour; classifier gate |
| M-3 | determinism subset skipped multi-module categories; perturbation vs HIGH | §10 subset rule; §1 perturbation exception is MEDIUM |
| M-4 | yield rule did not show stack use; arithmetic failed | §9 uses `frames=` and ⌊N / fuel⌋ with N = 10,000,000 |
| M-5 | process limit unenforceable per run; probe argv; cleanup discarded evidence | §8 bounds, probe definition, `hs_err` kept before cleanup |
| M-6 | audit could not record each form; missed function values as arguments and thunk externals | §7.8 rewritten |
| M-7 | document mutations had no tool path; F2 phase left open; timeout status | §7.3 tools and phases, documented before freeze; F2 fixed at compiler exit 3 |
| M-8 | well-formedness not mechanical | §7.1 checks over documents |
| M-9 | goal not pinned despite Goal 0004 precedent; freeze not in `NORMATIVE_FILES` | §13: both pinned; re-pins state criteria byte-identical |
| M-10 | classifier path undecided; heavy tests would run twice in `check` | map §3: `scripts/goal0005_classify.py`, `tests/goal0005/`, `goal0005-heavy` outside `check` |
| L-1 | ARGS range | §7.1 signed 64-bit range |
| L-2 | `fork#`, `mkWeak#`, `atomically#` are in STG | §6 and N05 |
| L-3 | `StackOverflowError` HIGH vs the compiler's declared depth limit | §1 scoped to the launcher and generated code |
| L-4 | other-unit calls inlined at `-O1`; `isTrue#` external at `-O0` | N04 and P06 wording |
| L-5 | placeholders | filled in the committed documents |
| L-6 | "minimized" and the CI target dropped; normalizer wording | §12, §7.1 |
| L-7 | map: authorship departure unstated; no `jstg2/`/`schemas/` row | map §3 |
| L-8 | "runs under the oracle" undefined for `raise#` | §7.3: `EXPECT` records the oracle run's exit status |

**Stopping rule for these draft reviews, fixed before round 3.** Round 3
reviews the text answering round 2. If it returns no CRITICAL or HIGH, the
documents are committed with every MEDIUM closed or declared. If it returns a
HIGH again, drafting stops and the trade-off goes to the operator.
