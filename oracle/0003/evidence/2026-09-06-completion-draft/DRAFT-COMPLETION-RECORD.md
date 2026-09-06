<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0003 completion record — JSTG v1 specification and validator (DRAFT)

**NOT A COMPLETION RECORD. Goal 0003 stays `active`.** This is the record it
will become, drafted while AC10 is still undecided so that closing the goal is
an edit to one row rather than a document written under time pressure. The same
disclaimer AC-EVIDENCE v2 carries, for the same reason: a value under a moving
target must not be ratified stale.

Measured at `4103e6b2`.

## The criteria, and what each rests on

| AC | State | Rests on |
|---|---|---|
| 1 | DEMONSTRATED | every rule cites an artifact; the rule set is pinned; each rule's TEXT frozen by digest, the text outside every rule frozen too, and the section arrangement pinned so a heading move cannot relocate a rule |
| 2 | DEMONSTRATED | `test_canonical`, 8 tests; parse→write byte-stable and idempotent, with a live control |
| 3 | DEMONSTRATED | golden bundle validates rc 0; no GHC-identity special case (`test_validate`, `test_boundary`) |
| 4 | DEMONSTRATED | one negative fixture per rule; `_assert_only` asserts each trips EXACTLY its own rule |
| 5 | **PARTIAL — 1 of 8** | AC5 names eight error classes; referential is rejected (R2.2/R3.3/R5.2). The other seven are not, and the reason is the encoding: the document carries a DIGEST of STG, not the forms, so a v1 reader cannot see a RuntimeRep or case/tag error. Criteria question, §7 of the operator handoff |
| 6 | DEMONSTRATED | `LEAKY`/`LEAK` asserted byte-identical, four scanned surfaces, ten negative fixtures; the arm count checked by a depth-aware parser beside the naive split; `ABSPATH` pinned against widening |
| 7 | DEMONSTRATED | bounded fuzz with a stated 3/N bound; `--cases < 1` now refused |
| 8 | DEMONSTRATED | `x-` accepted, named in the verdict, never interpreted (both directions + control) |
| 9 | DEMONSTRATED | one thing carries the document, caught by SHAPE not spelling — annotations, `__slots__`, plain attributes, `__init__` binding, `type()`, `make_dataclass`/`namedtuple`/`TypedDict`; one entry point however the name is bound; and the binary-encoder scan now shares that scope instead of globbing one package |
| 10 | **NOT SATISFIED** | fourteen rounds. Each of 11-14 refuted the previous repair by choosing its own mutations: phrases that held words not claims, a freeze bypassable by a heading inside a rule, a freeze covering one file of four normative documents. All repaired; round 15 pending |

**What these numbers assume, stated because a reproduce line that omits it is
a claim about one machine.** `make adapter-tests` exits 2 on a clean clone —
verified — because `test_real_evidence_passes` needs untracked sentinel build
products carrying their original mtimes (H8). Every row above therefore
reflects a machine that has those products. To reproduce: seed them with
`cp -Rp` from a tree that has built the sentinel, or accept the one failure and
read the other three suites.

Reproduce: `make adapter-tests` — EXIT 0, **293 tests** across adapter /
identity / sentinel / jstg (70+31+18+174 = 293). This figure moves whenever a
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
  * **Two flaky gate tests needing OPPOSITE fixes.** `usagefile_drvpath` times
    out at a 120s budget with a measured maximum of 120.2s; `mkdir_race` never
    times out and asserts that a race DID fire inside 2.5s, failing when the
    nondeterminism does not occur. A third, `hook_fail_fast`, is 0/36 in
    isolation and its single loaded failure is UNRESOLVED.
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
