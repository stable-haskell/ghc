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
   reviewing every commit landed since the previous one — including the
   repairs made in response to it. A round that reviews only unchanged code
   does not count toward the two.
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

Any commit landing **after** the round that cleared it. This has bitten
twice: repairs 14 and 15 landed after a clean verdict and were not covered by
it. A clean verdict names a commit; work after that commit is unreviewed by
definition.

### Why a rule was needed

Six of this goal's defects were introduced by repairs, and two rounds found
defects inside fixes for that round's own earlier findings. That is a real
pattern and it justifies reviewing repairs. It is also unbounded without a
stopping rule: every repair invites a review, every review finds something,
and "every round found something" becomes evidence for one more round rather
than a reason to state a bound and stop.

The rule is what makes a clean result **acceptable** rather than suspicious.
