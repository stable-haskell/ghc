# Goal 0003 acceptance criteria — current state

Everything below is derived from the tree, not from commit prose. Numbers were
measured at the time of writing and are reproducible with the commands named.

## Current state

Measured at **HEAD**. No SHA is written here, deliberately.

Periodic review 928, H1. This said "Measured 2026-09-06 at `b09320cc`"
with a parenthetical warning that the SHA and the numbers must move
together — directly above numbers from a different commit. Counted at each:
`review-877` 267, `b09320cc` 282, HEAD 299. **The guard is why.**
`tests/foundation/test_documented_suite_counts.py` forces the breakdown to
equal the tree, so the numbers are HEAD values by construction, and nothing
forces a SHA to follow them. A guard added to stop this drift was the
mechanism producing it. A SHA written beside guard-enforced numbers can only
ever be wrong, so there is none.

| AC | criterion (abbreviated) | state |
|---|---|---|
| 1 | spec describes every v1 node/rule the corpus uses | **PARTIAL — 4 of 7 categories described; operator decision, handoff §9** |
| 2 | canonical parse→write byte-stable and idempotent | DEMONSTRATED |
| 3 | Goal 0002 golden bundles validate, no identity special cases | DEMONSTRATED |
| 4 | a minimal negative fixture per rule and unknown feature | DEMONSTRATED |
| 5 | referential/arity/tag/FFI errors rejected before codegen | **PARTIAL — 1 of 8, and the 1 is reading-dependent; operator decision, handoff §7** |
| 6 | diagnostics carry context, no nondeterministic paths | DEMONSTRATED |
| 7 | parser/validator fuzzing bounded, no crash or hang | DEMONSTRATED |
| 8 | unknown optional fields per policy; required features fail closed | DEMONSTRATED |
| 9 | no binary encoding, no hidden second semantic model | **DEMONSTRATED (present tree; enforcement bounded — see Invalidating revision 1)** |
| 10 | independent review maps code to every rule, no unresolved critical/high | **PARTIAL — 23 of 24 rules; R1.6 bounded, see Invalidating revision 1 + outcome** |

AC10 is not satisfied. **Eighteen rounds have run**, and round 18's report is recorded at
`evidence/2026-09-06-ac10-review-18/`.
Every round from 10 onward found at least one real defect, and each of 11–17
refuted the previous round's repair.

Periodic review 928, H2. This section used to narrate round 10 and end with
"AC10 needs an eleventh round" — eight rounds stale, while AC1 and AC5 stood
recorded above as DEMONSTRATED even though the completion draft graded both
PARTIAL and the operator handoff carries the decision. Two documents that
disagree are worse than one that is out of date, and this is the one a reader
reaches first. It now points at the other rather than paraphrasing it.

**Current state lives in
`evidence/2026-09-06-completion-draft/DRAFT-COMPLETION-RECORD.md`**, which
grades every criterion and names the round-8/9/12 evidence gap. Round reports
are under `evidence/2026-09-06-ac10-review-<n>/`. Rounds 8, 9 and 12 left no
directory and survive only in commit messages.

Round 17's finding is the one that changed the approach: the instrument that
kept failing was the ENUMERATED SET — of names, constructors, node types,
directories, extensions — and six rounds had each extended one and been beaten
by its next member. The repair at `338da982` declares what may exist instead.

Periodic review 928's own judgement belongs here too: of 6666 lines inserted
since `review-877`, **128 are production Python**, and three of its five HIGHs
are errors in the guards rather than in the product. Whether a nineteenth
round is worth more than deleting the redundant half of the suite is an open
question for the operator, not a settled one.

Per-AC evidence, with exit codes captured without pipelines:

    12 modules, 204 tests, 0 failures     evidence/2026-09-06-ac1-ac9-evidence/
    four suites, 325 tests                make adapter-tests -> EXIT 0
      adapter 75, identity 31, sentinel 18, jstg 222  (75+31+18+222 = 346)
    full gate                             make ready -> EXIT 0

Reproduce — on a machine holding the untracked sentinel build products. On a
clean clone `make adapter-tests` exits 2 at `test_real_evidence_passes` (H8),
so these numbers are not reproducible from a bare checkout and do not claim to
be:


    make adapter-tests            # adapter 75, identity 31, sentinel 18, jstg 222
    make ready                    # run ONCE; check+validate+ready runs check twice

## Deliverables

| deliverable | state |
|---|---|
| `docs/spec/JSTG-V1.md` normative spec | present |
| `schemas/jstg-v1.schema.json` + feature registry | present, GENERATED from live modules |
| model / parser / canonical writer / semantic validator | present |
| CLI: validate canonicalize hash pretty diff feature-inventory | all six registered |
| positive / negative / regression / cross-adapter fixtures | present |
| canonical hashing and path normalization tests | present |
| compatibility policy and fuzz/property tests | present |

The schema is generated by `patches/ghc/jstg/schema.py` from `features.py` and
`canonical.py` rather than handwritten, which is what keeps it from becoming
the second semantic model AC9 forbids. `test_schema` asserts the committed file
matches what generation produces.

## Two open items, named rather than absorbed

**H8 — `make check` is red on a clean clone.** `test_real_evidence_passes`
needs untracked sentinel build products carrying their original mtimes. Every
row above therefore reflects a machine that has them. Building them fails the
mtime rule and tracking them is barred.

**Superseded.** This recommended a `skipUnless` guard. That recommendation is
withdrawn — it would be the first skip in suites that currently have zero.
Measured since, on a real clean clone: `check-report` is **15/17**, and
retiring the one row takes it to **16/17** with `adapter-tests` rc=0, while
`test_a_fresh_disabled_run_passes_on_a_clean_checkout` holds the property from
a live compile. The decision and its full price live in
`handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md` §1, which is the source of
truth; this file does not restate it, because restating is how the two came to
disagree.
See `evidence/2026-09-06-h8-clean-checkout/`.

**Invalidating revision 1 (2026-09-07) supersedes the note below in part.**
The operator authorised A′ and the goal file now defines AC10's threat model in
artifact terms, for all of AC10, with the coverage of every R1.6 instrument
stated together with what it does **not** cover. AC9's grade is unchanged —
the rule holds in the present tree — and its row now says so is *bounded*, so a
Goal 0004+ reader cannot take DEMONSTRATED as a guarantee about enforcement.
The distinction the note draws is what the revision formalises; it is kept
because it explains why one row moved and the other did not.

**AC9 and R1.6 are about different objects, and the difference is not stated.**
AC9 above reads DEMONSTRATED. `PENDING-OPERATOR-DECISIONS.md` §11 says spec rule
**R1.6** — *the same property in words* — cannot be closed by any repair, and
that round 18 defeated its guard six ways. On their face those contradict.

They do not — but the reason is narrower than "different rules". The spec
binds them explicitly: R1.6's own annotation reads *"(AC9;
`test_single_model.py`.)"*, so R1.6 **is** AC9's rule and they are one chain.
The split is between two different questions asked about that one rule:

- **AC9 asks whether it holds.** Does the shipped tool contain a binary
  encoding or a second semantic model? It does not, and `schema.py` generating
  the schema from `features.py` and `canonical.py` under `test_schema` is what
  keeps it that way. That is a checkable fact about the present tree.
- **AC10 asks whether review can certify it.** AC10's criterion is *"no
  unresolved critical/high"*, and the R1.6 findings are unresolved HIGHs. They
  report that the guard can be walked around, not that a second model exists.

So the artifact satisfies the rule while the review cannot close it.

This is recorded because §11's decision may move a second row. If the intended
reading of AC9 is the enforcement one rather than the artifact one, AC9 belongs
at PARTIAL beside AC10, and choosing §11 would then be deciding AC9 too. This
file does not choose; it names the dependency.
See `evidence/2026-09-07-periodic-review-983/H2-ac9-and-r16-read-as-contradictory.md`.

**An unstated asymmetry under AC9.** An unrecognised header is refused (R2.4,
with a stated rationale) and an unrecognised record is accepted (R1.5, which
requires preservation). Measured and judged correct; the spec simply does not
say why the asymmetry is safe.
See `evidence/2026-09-06-record-kind-mutation/`.

## Outside this goal, found while working in it

46 of 118 tracked `tests/provenance` modules that no Makefile target names fail
on a clean archive. A digest is pinned as `LIVE_SHA` in 33 modules and ZERO of
them match the file they name; they have drifted into ten distinct values,
and sampling shows the population majority-stale since it first existed (22 of
24 on 2026-08-24). One module was additionally bisected to `510e8193`, where a
refusal also stopped happening. So this is not one commit breaking a healthy
invariant -- it is an invariant written down 33 times and maintained
approximately never. Goal 0020's territory; recorded in
`evidence/2026-09-06-ungated-provenance-suites/` with a demonstration guard
(`check_live_sha.py`, wired into nothing), and counted neither for nor against
any criterion here.
