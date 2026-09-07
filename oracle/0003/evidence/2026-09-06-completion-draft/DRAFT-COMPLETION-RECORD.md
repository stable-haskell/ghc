<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0003 completion record — JSTG v1 specification and validator (DRAFT)

**NOT A COMPLETION RECORD. Goal 0003 stays `active`.** This is the record it
will become, drafted so that closing the goal is an edit to one row rather than a document
written under time pressure. **AC10 is now decided** (PARTIAL on R1.6, option B,
2026-09-07); AC1 and AC5 remain open on §9 and §7. The same
disclaimer AC-EVIDENCE v2 carries, for the same reason: a value under a moving
target must not be ratified stale.

Measured at **HEAD**. No SHA is written here, and that is the point.

An independent audit found this line reading "Measured at `575ac4f2` … 324
tests" — a commit **33 behind HEAD**, beside counts that
`test_documented_suite_counts` forces to equal the tree. That is periodic
review 928's H1 exactly, reintroduced in the one file that becomes the
completion record, while `AC-STATUS.md` three directories away already carried
the sentence explaining why a SHA beside guard-enforced numbers can only ever
be wrong. This document was that sentence's counterexample.

The numbers below are HEAD values by construction: the guard goes red until
they are. Nothing forces a SHA to follow them, so none is written. Use
`git log` for the commit; the gate output is the measurement.

## The criteria, and what each rests on

| AC | State | Rests on |
|---|---|---|
| 1 | **PARTIAL — 4 of 7 categories described** | Every rule cites an artifact; the rule set is pinned; each rule's TEXT frozen by digest, the text outside every rule frozen too, and the section arrangement pinned so a heading move cannot relocate a rule. But AC1 names SEVEN categories, and graded: ID, edge, error condition and feature are described; **representation is PARTIAL** (`Addr#` occurs 19× across the seven adapter dumps, and the spec's one mention is a §6 reserved feature name about *casts*); safe-point is a reserved name, not a description; and **node is a scope decision** ADR 0009 took deliberately — its inventory counted `case`/`let` and its decision paragraph did not take them. Neither the representation nor the node row reaches a v1 document at all: `stg` records carry a digest, so `validate.py` has 0 hits for `Addr` while the adapter has 7. Same criteria question as AC5, §9 of the operator handoff |
| 2 | DEMONSTRATED | `test_canonical`, 8 tests; parse→write byte-stable and idempotent, with a live control |
| 3 | DEMONSTRATED | golden bundle validates rc 0; no GHC-identity special case (`test_validate`, `test_boundary`) |
| 4 | DEMONSTRATED | one negative fixture per rule; `_assert_only` asserts each trips EXACTLY its own rule |
| 5 | **PARTIAL — 1 of 8, and the 1 is reading-dependent** | The eight classes split four ways, evidenced against the seven corpus dumps: **1** already rejected (referential, R2.2/R3.3/R5.2); **4** absent from the validator but VISIBLE TO THE ADAPTER, which reads a dump printing `Arity=` 16×, `case` 13×, `let` 20×; **2** impossible under any reading (safe-point/live-root, trace-descriptor — zero hits for every token either concept would leave, in the dumps and in `validate.py` alike); **1** rejected by the adapter but not the validator (FFI-profile, labels only). Which count is correct depends on a document: AC5 says "rejected before codegen" and does not say WHERE, while `GOAL-0003-FREEZE.md` item 3 says it means the validator refuses. The freeze is frozen, so the strict reading binds and the answer is 1 of 8 — but on AC5's own words it is 2 of 8 today and, per §7, "6 of 8 after work in `refuse.py`" — **a figure MEASURED on 2026-09-07 and found to be an uncosted estimate**: presence-based rules give **6 false positives** (every construct appears in modules that must be ACCEPTED, and C7Reject, the one that must be REFUSED, has the fewest), and the obvious well-formedness rule is **unsound** — `C5Unar.swapTup` carries `Arity=1` with two parameters because an unboxed tuple unarises, so a sound arity check needs unarised widths. A freeze sentence is making a scope decision nobody took. §7 of the operator handoff |
| 6 | DEMONSTRATED | `LEAKY`/`LEAK` asserted byte-identical, four scanned surfaces, ten negative fixtures; the arm count checked by a depth-aware parser beside the naive split; `ABSPATH` pinned against widening |
| 7 | DEMONSTRATED | bounded fuzz with a stated 3/N bound; `--cases < 1` now refused |
| 8 | DEMONSTRATED | `x-` accepted, named in the verdict, never interpreted (both directions + control) |
| 9 | DEMONSTRATED | one thing carries the document, caught by SHAPE not spelling — annotations, `__slots__`, plain attributes, `__init__` binding, `type()`, `make_dataclass`/`namedtuple`/`TypedDict`; one entry point however the name is bound; and the binary-encoder scan now shares that scope instead of globbing one package |
| 10 | **PARTIAL — 23 of 24 rules; R1.6 bounded** | **Decided 2026-09-07 by the operator's option B, under Invalidating revision 1.** 22 of 24 rules have a runtime reject branch and an observed kill; R5.1a is an explicit tested absence; **R1.6 alone is PARTIAL**, and its enforcement is bounded by a written list rather than claimed complete. Twenty-one rounds. Rounds 11–18 were the syntactic era: each extended an enumeration and the next wrote around it. A′ replaced that with three instruments that ask different questions — exact bytes on stdout AND stderr across every pinned option; every repo module recorded AS IT IS IMPORTED, via `sys.addaudithook` and `spec.origin`; the argument surface read from the parser with argparse asserted the sole dispatcher. Rounds 19, 20 and 21 then attacked those: **19** found the file instrument watching a directory the process did not run in and the dispatcher check reading only `main()`'s subtree; **20** found the write audit reading one `open` PRIMITIVE (`os.open` invisible) and the argv ban covering one SPELLING (`sys.orig_argv`, `getattr`); **21** was terminated by a platform safeguard mid-attack — UNRESOLVED, not a pass — but its candidate was verified independently: `os.symlink` raises no `open` event at all, and a document splits across symlink targets recoverable by `os.readlink`. Each of 19/20/21 found a dimension the declaration did not cover, at a finer scope than the last. A **stopping rule fixed before round 21 ran** therefore fired: A′ has not converged, option B is invoked, **no round 22**. The symlink family is added to the STATED BOUND rather than chased — repairing it would make the next round's finding the one after it. **Provenance gap:** rounds 8, 9, 12, 13, 14 and 15 left no tracked evidence directory

**What these numbers assume, stated because a reproduce line that omits it is
a claim about one machine.** `make adapter-tests` exits 2 on a clean clone —
verified — because `test_real_evidence_passes` needs untracked sentinel build
products carrying their original mtimes (H8). Every row above therefore
reflects a machine that has those products. To reproduce: seed them with
`cp -Rp` from a tree that has built the sentinel, or accept the one failure and
read the other three suites.

Reproduce: `make adapter-tests` — EXIT 0, **325 tests** across adapter /
identity / sentinel / jstg (76+31+18+222 = 347). This figure moves whenever a
test is added and MUST be re-measured at the moment of completion, not carried
forward from this draft. `make ready` runs the full gate but is
intermittently red on unrelated nix subprocess timeouts; see below.

## What is NOT closed, and is not an acceptance criterion

  * **H8 — `make check` is red on a clean clone.** Exactly one test fails
    there, `test_real_evidence_passes`, which needs untracked sentinel build
    products carrying their original mtimes. The property is held on a clean
    clone by `test_a_fresh_disabled_run_passes_on_a_clean_checkout`, verified.
    It blocks **Goal 0004's gate item 3** and hides 13 of `check`'s 16
    prerequisites. Retargeting or dropping that row is favoured; it is a test
    change and awaits the operator.
  * **Four tests that cannot fail for the property they name**, each confirmed
    twice independently: `test_hash_and_canonicalize_do_not_leak_paths`;
    `test_non_corpus_qualified_name_is_not_an_edge`; the handoff-claim walk,
    green over zero non-exempt observations; and `pretty`/`feature-inventory`
    rendering a refused document silently for non-R3.5 rules. All four are
    changes to existing tests.
  * **The handoff-claim gate is also false-positive-prone**, comparing an
    English adjective to a state enum. Its only observed effect was one true
    sentence being reworded to dodge it.
  * **Two flaky gate tests needing OPPOSITE fixes — half of this is now
    closed by measurement.** `usagefile_drvpath`'s 120.2s maximum was the
    ENVIRONMENT: ten orphaned busy-loops were saturating all ten cores when it
    was recorded. Re-measured idle, the median is **1.11s** with ~100x
    headroom, so no remedy is needed. `mkdir_race` and the supervisor race
    remain; the latter is 0 in 170 draws across four conditions, which does
    not contradict its three sightings. Current state and the remaining ask —
    instrument the test rather than choose a remedy — are in
    `handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md` §8, not restated here.
  * **R4.2's corpus dimension.** Nothing would catch a new unboxed TYPE added
    to `C5Unar.hs`; a third unboxed APPLICATION is an R4.1 event and is
    refused. This is ADR 0009's corpus-bounded scope working as designed, and
    is recorded rather than assumed.
  * **What no syntactic check settles.** AC9's detectors catch twelve
    demonstrated carrier forms; renaming the document's fields evades them, and
    a second model inside a `test_*` module is excluded deliberately so tests
    can construct bundles. Both bounds are stated in the tests themselves.
  * **The class repaired at one instance.** Every review round from 11 to 14
    found this, and a proactive sweep then found four more fail-open constants
    before round 15 could. The pattern is not that any one repair was careless;
    it is that a repair aimed at a reported instance leaves the class open, and
    the only reliable counter has been someone else choosing their own
    mutations.

## What this draft must not become

A record that says COMPLETE because the criteria were written down and the
tests were green. Goal 0002's AC10 took thirteen rounds and one of its verdicts
was issued against a tree where the credited repair had never applied. AC10's
row above stays NOT SATISFIED until a fresh review says otherwise and that
verdict is checked against the working tree.

## Artifacts

**53 directories under `oracle/0003/evidence/`.** Twelve are cited by this
record, `AC-STATUS.md` or the operator handoff; the rest are the working
record. The load-bearing ones:

* **AC10 review rounds**, `../2026-09-06-ac10-review-<n>/` — rounds
  1, 2, 3, 4, 5, 6, 7, 10, 11, 13, 14, 15, 16, 17, 18 present.
  **Rounds 8, 9, 12 left no directory** and survive
  only in commit messages; that gap is stated in AC10's row rather than
  papered over.
* **Periodic whole-tree review**, `../2026-09-06-periodic-review-928/` — 5
  HIGH, 10 MEDIUM, 10 LOW from a cleared context, and the source of the ratio
  finding: 128 of 6666 lines inserted in its range were production Python.
* **Criteria analyses** — `../2026-09-06-ac5-possible-vs-absent/`,
  `../2026-09-06-ac1-seven-categories/`, `../2026-09-07-h5-two-problems/`.
  Each splits a criterion that had been recorded as a single verdict.
* **H8 and the clean-clone floor** — `../2026-09-06-h8-clean-checkout/`,
  `../2026-09-06-h8-reproducible/`,
  `../2026-09-06-cache-retarget-feasibility/`.
* **Measurement corrections** — `../2026-09-07-cpu-saturation-confound/`,
  which records that ten orphaned busy-loops saturated all ten cores for
  eighteen hours and that every wall-clock number of 2026-09-06 was taken
  under them, with the idle re-measurement beside it.

**The operator handoff, `handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md`, is
an artifact of this goal and not a loose end.** It carries the decisions this
record cannot make, each priced by measurement.
