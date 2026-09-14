<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review of the Goal 0005 freeze and interface map drafts, 2026-09-14

A fresh read-only reviewer, with no prior context, reviewed the first drafts of
`docs/testing/GOAL-0005-FREEZE.md` and
`docs/architecture/GOAL-0005-INTERFACE-MAP.md` at `f0ddbb3a`, and probed the
frontend on small modules at `-O0` and `-O1` (probes outside the repository).
It did not run the compiler or the launcher. Verdict: not ready; 0 critical, 7
high, 9 medium, 5 low. Each finding and its disposition in the committed
documents:

| Finding | Summary | Disposition |
|---|---|---|
| H1 | non-tail local recursion is a let-bound closure at both levels (probes P1A, P1C); the draft could not deliver local SCCs | freeze §7.6: *local known function*, lowered as a block with free variables as arguments, within ADR 0012 §7; new positive row |
| H2 | unboxed sums unarise into tuples (P4S, P4W); only pointer-slot sums are refusable (P7L) | positive row includes sums with non-pointer slots; negative row names pointer-slot sums |
| H3 | wrong exit statuses; register capacity is a compile-time refusal; refused flags unreachable from source; `OPTIONS_GHC -fhpc` bypasses the frontend (P6H); driver timeout exits 1 and leaves a partial JAR; no both-level rule | freeze §7.3: case = (program, mutation, argv), both levels, corrected phases, timeout phase; freeze §11 closes the two defects |
| H4 | category minimums trivially met; no classifier | freeze §7.5: primary `CATEGORY`, committed classifier with control, feature-vector distinctness |
| H5 | git cannot show oracle order; corpus can be chosen after lowering | freeze §7.4: commit-order predicate, runner refuses dirty oracle files, CRITICAL for mixed commits, declared residual bound |
| H6 | undefined primop domains (division by zero); libm not correctly rounded | freeze §7.1 well-formed input; FP row limited to correctly rounded operations; libm primops negative |
| H7 | inherited profile weakness (MEDIUM-R), vacuous controls, undefined bounds, unsandboxed harness | freeze §8 rewritten |
| M1 | stdout-only comparison | freeze §7.1 pass rule |
| M2 | determinism N and subset | freeze §10: named selection rule, varied conditions, per-artifact controls |
| M3 | stopping rule allows back-to-back rounds; source paths incomplete | freeze §5 |
| M4 | MEDIUM, LOW, typed refusal, driver bypass undefined | freeze §1 |
| M5 | no instrument for "no lazy semantics approximated" | freeze §7.8 audit with mutation control |
| M6 | inherited findings incomplete; F2 disposition chose its own bar; F4 untestable | freeze §11 table with observable tests |
| M7 | reproduction bundles, unsupported-list rule, ABI-mismatch negative, cross-unit constructors, §6 wording | freeze §12, §7.7, §7.3, §7.2, §6 |
| M8 | freeze and goal not pinned | freeze pinned; goal file not pinned, reason in freeze §13 |
| M9 | map paths missing | map §3 |
| L1–L4 | map placeholders, section title, gate target, surfaces | map §2, §3, §6, §7 |
| L5 | tail recursion depth proves nothing about stack | freeze §9 uses the yield count |

The revised drafts were reviewed again before commit; that round's record is
beside this file.
