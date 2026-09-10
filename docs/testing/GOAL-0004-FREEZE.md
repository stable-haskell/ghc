<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 freeze — fixed BEFORE implementation

Frozen at Goal 0003 completion, before any backend code exists. Nothing below
may be changed after implementation results are visible except by an explicit
invalidating revision that states what was learned.

The purpose is the one `GOAL-0003-FREEZE.md` states: **so a result cannot
retroactively choose the bar it is measured against.**

## 1. Severity is defined NOW, in artifact terms

AC10 reads *"no unresolved critical/high verifier, classloader, determinism, or
ABI finding"* and does not define **critical**, **high**, or **finding**. That
is the identical shape that cost Goal 0003 eleven review rounds, three
invalidating revisions and an eventual PARTIAL. It is defined here, in advance.

* **HIGH** — the shipped artifact exhibits the defect: a class the verifier
  rejects, a build that is not byte-identical, a symbol that resolves
  differently, a loader that leaks. **Or** a plausible non-adversarial change
  introduces one that no instrument catches.
* **BOUND** — the finding requires deliberately constructing an input designed
  to evade a **named instrument whose coverage is stated in §2**, and it lands
  outside that stated coverage. A bound is **recorded, never waived**, and must
  name the instrument and the uncovered dimension.

**Severity attaches to the artifact, never to the reviewer's process.** Goal
0003 rejected a proposed rule that graded by whether the reviewer "had to read
the gate", because every reviewer reads every gate and the test would be
vacuous. The same rejection applies here in advance.

## 2. Every instrument states what it does NOT cover, when it lands

No instrument is accepted into the gate without a written statement of its
uncovered dimensions. Goal 0003's rounds 19, 20 and 21 each found a dimension
the declaration had missed — a directory that was not the run directory, one
`open` primitive out of several, one syscall family out of several — and each
cost a round. An undeclared gap is a HIGH; a declared one is a bound.

## 3. Determinism claims carry their N and their bound

AC2 requires classes byte-identical *"across repeated clean builds"*. **N
matching builds bound the variation rate at ~3/N and never establish zero.**
Every determinism claim in this goal states its N and its bound. "Deterministic"
unqualified is not a result. Goal 0001's corpus is frozen on exactly this basis:
N=40, 0 variations, bounding at ~7.5%.

## 4. A criterion is not satisfied by absence of evidence

Every check needs a **control observed failing** before it is trusted. Goal
0002 shipped three gates that could not fail; Goal 0003 found a guard whose own
"control" could not distinguish the mutation it existed for. For this goal:
before any verifier or determinism check is cited, a deliberately malformed
class and a deliberately non-reproducible build must be shown to **fail** it.

## 5. The stopping rule is fixed before the rounds, not during

If adversarial review is run against a stated coverage, the rule for when to
stop is written **before the round is dispatched**. Goal 0003 recorded that
"one more round" always feels like progress because each round produced a
genuine repair, and fixed its rule in advance for exactly that reason.

## 6. What is out of scope, so it cannot be discovered as a gap

Per the goal's own non-goals, and stated here so no round grades them:
general thunk/PAP/exception/scheduler semantics; direct-call optimisation
beyond a trivial proven leaf case; `invokedynamic`, vector optimisation, TH,
FFI, Cabal integration; class-per-closure as a default.

## 7. Protected surfaces, unchanged by this goal

JSTG v1 semantics and version; Goal 0001's stack and direct-call decisions;
the classfile/JDK profile and dependency pins; and the rule that no generated
class initializer may evaluate Haskell code.

## Invalidating revision 1 — 2026-09-10 — §5 clause 1 scoped to source commits

Authorised by the operator on 2026-09-10, on a recommendation recorded before
authorisation at `oracle/0004/AC-STATUS.md`, *The R20 terminal case*. This is
the procedure this document's own header requires: nothing frozen may change
after results are visible **except by an explicit invalidating revision that
states what was learned**. What was learned is below.

### What was learned: the rule could not be discharged as written

§5 clause 1 required two consecutive clean rounds, each covering every commit
since the last, and said a round over unchanged code does not count. *What
forces another round regardless* said **any commit** — not any code commit.

Those two sentences do not compose. A records commit forces a round. That
round, if it finds only record defects, counts clean — but its own repairs are
commits, which force the next round. A round over a frozen tree counts as
nothing. **Working does not discharge the rule and stopping does not discharge
it.** The goal recorded this as R20 and stated it must be fixed through the
revision process, and explicitly **not** by manufacturing a change to make a
round countable.

It was not hypothetical. The coverage-slice round at pin `3b619904` returned
three record defects — an evidence report that had been 18.7 MB of a repeated
line since `f42aba8c`, an R06 measurement recorded with no retained artifact,
and `docs/research/CODEBASE-REVIEW-2026-09-08.md`, the catalogue every
R-number in every ledger cites, never committed at all. All three are real,
all three are repaired at `6fcd2372` and `c3be2779`, and those repairs would
have reset the count again.

### Why this scoping and not a waiver

§1 of this document defines HIGH in artifact terms: *the shipped artifact
exhibits the defect.* A commit that changes no tracked source under `backend/`
or `patches/` cannot change the shipped artifact, so it cannot introduce a
HIGH as §1 defines one. Clause 1 was resetting on commits that §1 could never
grade. The revision aligns clause 1 with §1 rather than lowering either.

**Record defects are not thereby excused.** They are found, repaired and
reviewed exactly as before — three were, in the round that prompted this. What
changes is only that repairing them does not reset a counter measuring
something else.

### The arithmetic, stated so the revision cannot choose its own result

The bar this document exists to protect is that a result may not retroactively
choose the bar it is measured against. So: **this revision changes no verdict.**

    git log --oneline 8b591a81..HEAD -- backend patches   ->   0 commits

Zero source commits have landed since Round B's pin. Rounds A (`b75026b2`, pin
`9e292253`) and B (`1ff866e5`, pin `8b591a81`) each returned no HIGH and each
covered every source commit since the previous round. They satisfied clause 1
under the old wording at the moment they ran, and they satisfy it under the
new wording now. The revision does not rescue a failed round, promote a
disputed one, or reinterpret any finding. It stops a satisfied clause from
being un-satisfied by records work.

If a source commit lands after this revision, clause 1 resets exactly as
before and two fresh rounds are owed.

### What this revision does NOT do

* It does not settle AC10. AC10 also depends on clause 2 and on §1's artifact
  test; both are argued in `AC-STATUS.md` row 10, not here.
* It does not touch §1, §2, §6, or clause 2.
* It does not make the tree green. The full gate is rc=2 with an open failure
  in `tests/provenance/test_d9c_p0_slice2_stable_supervisor`, undiagnosed and
  not called a flake.
* It does not close the seven repository-wide HIGHs, which are outside every
  active goal.

## §5 Stopping rule — fixed 2026-09-08, after five rounds without one

The freeze required a stopping rule before rounds began. Goal 0004 ran five
adversarial review rounds without one, and that omission is why each result
was re-litigated rather than accepted. Goal 0003 wrote its rule before round
21; this one is late, and is recorded as late.

It binds from the **sixth** round onward. It cannot be applied retroactively
to make an earlier round's verdict mean something it did not mean.

### The rule

Goal 0004's review rounds stop when **both** hold:

1. **Two consecutive rounds return no HIGH finding in the code**, each round
   reviewing every **source commit** landed since the previous one — including
   the repairs made in response to it. A round that reviews only unchanged
   source does not count toward the two.
   **[Invalidating revision 1, 2026-09-10]** — *source commit* means a commit
   changing tracked files under `backend/` or `patches/`. Before the revision
   this read "every commit" and "unchanged code"; see the revision below.
2. **Every MEDIUM is either closed or declared** in the module docstring or
   `AC-STATUS.md`, with the measurement behind it, so a later reader can
   re-derive the decision without this session's context.

When both hold, AC10 is PASS-WITH-BOUND and the bound is the union of the
two rounds' stated coverage — not a claim of absence.

### What does not stop the rounds

* The suite going green. It has gone green over fifteen HIGH findings.
* A round returning only LOW findings and record defects — those are closed
  or declared, and the round still counts as clean for clause 1.
* Disagreement about grading. The consistency principle already applies:
  hand-built-IR reachability is graded the same across H3, HIGH-A, HIGH-M and
  the join rule. Regrade all together or none.

### What forces another round regardless

Any **source commit** landing after the round that cleared it. This has bitten
twice: repairs 14 and 15 landed after a clean verdict and were not covered by
it. A clean verdict names a commit; source work after that commit is
unreviewed by definition.

**[Invalidating revision 1, 2026-09-10]** — this read "Any commit" and is now
scoped to source commits, matching clause 1. Records commits still get
reviewed; they simply do not reset clause 1's count. Nothing here weakens what
a round must cover when a source commit does land.

### Why a rule was needed

Six of this goal's defects were introduced by repairs, and two rounds found
defects inside fixes for that round's own earlier findings. That is a real
pattern and it justifies reviewing repairs. It is also unbounded without a
stopping rule: every repair invites a review, every review finds something,
and "every round found something" becomes evidence for one more round rather
than a reason to state a bound and stop.

The rule is what makes a clean result **acceptable** rather than suspicious.
