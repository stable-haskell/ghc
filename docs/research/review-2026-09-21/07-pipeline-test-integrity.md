# 07 — Pipeline and Test/Evidence Integrity (read-only adversarial review)

Reviewer: read-only. Repository untouched. Date: 2026-09-21. Tip at review:
`4b33af2d`. Every claim below is labelled **FACT** (quoted file content or
observed command output), **INFERENCE**, or **HYPOTHESIS**.

---

## (a) Fifteen-line summary

1. The end-to-end pipeline is **real and honest for Goals 0005–0007**: native
   GHC produces every expected byte, and the driver cannot skip the validator.
2. The pipeline is **absent for Goals 0008–0011**. `oracle/0008`, `0009`,
   `0010`, `0011` contain **no `corpus/` and no `expected/` directory at all**
   — only `AC-STATUS.md` and evidence logs (FACT).
3. Since Goal 0008 activated, `git diff --stat ee862fe8..HEAD -- tests/e2e
   oracle/0022 jvm/compiler` is **empty** (FACT). Four goals added nothing
   that passes through the compiler.
4. All 36 acceptance criteria of Goals 0008–0011 are settled by hand-written
   Java harnesses in `jvm/rts/test/` plus prose in `AC-STATUS.md`.
5. Case-count thresholds ("≥100", "≥150") are met by `for (int i=0;i<N;i++)`
   loops that re-run one assertion with the index in the name (FACT, quoted).
6. The Haskell corpus is one shape: **298 of ~300 corpus modules declare
   `entry :: Int# -> Int#`**; 305/314 carry `NoImplicitPrelude`; the only
   import in practice is `GHC.Exts`; **zero `class`/`instance`/`deriving`**
   anywhere (FACT).
7. Structural de-duplication: oracle/0006's "102 programs" are **12 distinct
   module shapes** (46+46 are two templates differing in two integer
   literals); oracle/0007's "80 programs" are **5 shapes**, zero unique (FACT).
8. Goal 0007 AC4 ("synchronous exceptions unwind every frame kind") is settled
   by `SelfCheck`, and its own freeze states "**no Haskell `catch` in the
   differential corpus**" (FACT). Not one corpus program raises or catches.
9. Goal 0008 AC4 requires no-replay "relative to the pinned native oracle";
   the evidence is "there is no production `noDuplicate#` lowering and no new
   native differential" — the AC is discharged by removing its subject (FACT).
10. Goal 0009 — capabilities, fibers, MVars, masking, synchronous `throwTo` —
    is **one implementation commit**, `16f1ebc8` (FACT). Its scheduler starts
    no threads; AC7 (no thread leak) is met because nothing is spawned.
11. Positive: **no commit touches both `oracle/*/expected` and `jvm/`** (FACT).
    INV-TEST-001 holds at commit granularity. All 160 Goal 0007 expected files
    were confirmed `same` against native GHC (FACT, 160 `: same`, 0 DIFFERENT).
12. `make check` costs ≈**55 minutes** of unittest time for 2462 tests. Goals
    0008+0009+0010+0011 together take **0.713 s**; the **dead** legacy Python
    backend takes **298.6 s** — 419× more (FACT).
13. The legacy `backend/` (11 831 lines) is imported by nothing outside
    `backend/tests/`; last touched 2026-09-10; frozen by ADR 0011 §5 (FACT).
    It is gated dead weight, not a live risk.
14. `tests/provenance` is 56 229 lines; **118 of 215 modules are named in no
    Makefile target**, and the repo's own pinned note records 46 of those 118
    failing when run (FACT).
15. Only Goal 0005 ran a detached clean-checkout (19/21, four tests reading
    untracked files). Goals 0006–0010 each record "**not re-run**" (FACT).

### Claimed vs evidenced

| Goal | #ACs | ACs with real differential Haskell evidence | ACs with Java-harness-only evidence | ACs weak / inherited / no evidence | Verdict |
|---|---|---|---|---|---|
| 0005 strict subset | 9 | 7 (AC1–AC5, AC7, AC8) | 0 | 2 (AC6 determinism re-run, AC9 review) | **Sound** for an `Int#`-only strict subset; the one goal whose word matches its evidence |
| 0006 laziness/PAP/CAF | 9 | 3 (AC1 partial, AC3, AC8) | 5 (AC2, AC4, AC5, AC6, AC7 — LitmusCheck/SelfCheck) | 1 (AC9) | **Overstated.** Sharing is unobservable from an `Int#` stdout; 102 programs = 12 shapes |
| 0007 stack + sync exceptions | 9 | 1 (AC8 — and it contains no exception) | 5 (AC1, AC3, AC4, AC5, AC6 — SelfCheck) | 3 (AC2 "by inheritance", AC7 re-run of 0006, AC9) | **Substantially unevidenced** for the exception half |
| 0008 async exceptions | 9 | **0** | 8 (AsyncCheck + static scanner) | 1 (AC4 discharged by declaring the feature absent) | **Not evidenced as specified** |
| 0009 scheduler/MVar/throwTo | 9 | **0** | 8 (SchedCheck) | 1 (AC9) | **Not evidenced as specified**; no concurrency executed |
| 0010 STM/sparks/timers/NIO/bound | 9 | **0** | 8 (StmCheck + Python model) | 1 (AC9) | **Not evidenced as specified**; strongest harness of the four |
| 0011 memory/arrays/atomics | 9 | **0** | 8 (MemCheck) | 1 (AC9 **PENDING**) | **Not evidenced as specified**; goal still ACTIVE |

**INFERENCE.** "Complete" for Goals 0008–0011 means *the RTS Java classes exist
and a Java `main` in the same package asserts about them*. It does not mean any
Haskell program exercising async exceptions, concurrency, STM or primitive
memory has ever been compiled and run, still less compared with GHC.

---

## (b) End-to-end Haskell programs (GHC → JSTG → jvm/compiler → jvm/rts, vs native GHC)

**FACT.** Four corpora, 295 programs, 590 native-GHC-produced expected files.

| Corpus | Programs | Distinct module shapes* | Expected files | Runner | Feature exercised |
|---|---|---|---|---|---|
| `oracle/0005/corpus/` | 98 (67 P-positive, 31 N-negative) | **109** | 192 (`.out` + `.status`) | `tests/goal0005/test_corpus_differential.py`, `test_corpus_negative.py` | Strict `Int#`/`Word#`/`Double#`/`Float#`/`Char#` primops, self/mutual/local recursion, join points, cross-module link, stale-interface refusals |
| `oracle/0006/corpus/` | 102 (52 `L01`, 50 `L02`) | **12** | 204 | `tests/goal0006/test_corpus_differential.py` | Thunk/CAF entry (`L01Share01–46`), PAP under/over-saturation (`L02Partial01–46`), `L01Seq01`, `L01Bottom01`, 4 ex-`N01`, 4 ex-`N02` |
| `oracle/0007/corpus/` | 80 | **5** | 160 | `tests/goal0007/test_corpus_differential.py` | `S01Deep` deep self-recursion (20), `S02Mut` mutual (16), `S03Case` (16), `S04Lazy` CAF (14), `S05Apply` oversat apply (14) |
| `oracle/0022/corpus/` | 15 (10 `S`, 5 `N`) | **16** | — | `tests/e2e/test_execution.py` | Literals, arithmetic, fuel loop, 1 000 000-deep recursion under `-Xss256k`, tuples, data, cross-module, join points, unused, and 5 refusal cases |

\* Structural shapes computed read-only by stripping module identifiers and all
integer literals, then hashing; `Main.hs` excluded (it is oracle-only and never
compiled by the JVM path).

**FACT — the shape of every one of them.**

```haskell
-- oracle/0007/corpus/S03Case01/S03Case01.hs
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module S03Case01 (entry) where
import GHC.Exts
entry :: Int# -> Int#
entry n = case n of
  0# -> 1#
  _  -> n +# 1#
```

- `grep -h "^entry ::" … | sort | uniq -c` → `298  entry :: Int# -> Int#`.
- Largest module that runs end to end: `oracle/0005/corpus/N08LocalOverflow/N08LocalOverflow.hs`, **48 lines** — and it is a *negative* case. Largest positive: `oracle/0005/corpus/P04FloatLitCase/P04FloatLitCase.hs`, **40 lines**.
- Type classes: none. Prelude: none (`NoImplicitPrelude` in 305/314). `String`,
  `Integer`, records, `IO` beyond the oracle-only `Main.hs`: none.
- **Nothing from `base` compiles.** `oracle/0022/corpus/N04Base` exists
  specifically as a *refusal* case.

**INFERENCE.** The pipeline compiles a single-argument, single-result,
unboxed-integer, closed-module language. Every program's entire observable
behaviour is one `Int` printed by an oracle-only `Main.hs` that the JVM path
never compiles.

---

## (c) Findings

### TI-1 — CRITICAL — Goals 0008–0011 have no corpus, no expected outputs, and no compiler involvement

**Location:** `oracle/0008/`, `oracle/0009/`, `oracle/0010/`, `oracle/0011/`;
`tests/goal0008/`, `tests/goal0009/`, `tests/goal0010/`, `tests/goal0011/`.

**FACT.** Each `oracle/00NN` for NN ∈ {08,09,10,11} contains exactly one
non-evidence file: `AC-STATUS.md`. No `corpus/`. No `expected/`.

**FACT.** `git diff --stat ee862fe8..HEAD -- tests/e2e oracle/0022 jvm/compiler`
prints nothing. `ee862fe8` is "Activate Goal 0008."

**FACT.** `tests/goal0009/test_sched.py` in full is 39 lines whose only
assertion is:

```python
r = procgroup.run([java(), "-Xmx1g", "-cp", cp, "ghcjvm.rts.SchedCheck"], …)
self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
lines = [ln for ln in r.stdout.splitlines() if ln.startswith("ok ")]
self.assertGreaterEqual(len(lines), MINIMUM, r.stdout)
```

**Why it matters.** AGENTS.md test policy requires "native-GHC differential
tests" as a standing category, and each goal's own Test-and-evidence matrix
lists a "Native differential … corpus" as a deliverable. Four consecutive goals
delivered none. The system has never executed a Haskell program that throws an
async exception, forks a thread, takes an `MVar`, runs `atomically`, or writes
a `MutableByteArray#`.

**Confidence:** high (absence is directly observable).

**Fix.** Before any further goal, add `oracle/0008..0011/corpus/` with programs
whose *stdout differs* under the fault being tested, and run them through
`scripts/ghc_jvm.py`. Where JSTG v2 genuinely cannot express the primop, say so
in the AC verdict as **not evidenced**, not as **met**.

---

### TI-2 — CRITICAL — An acceptance criterion was discharged by deleting its subject

**Location:** `oracle/0008/AC-STATUS.md`, AC4 row.

**FACT — the criterion** (`goals/0008-…md`):

> `noDuplicate#`-protected observable-effect cases do not replay relative to the pinned native oracle.

**FACT — the evidence recorded:**

> | 4 | `noDuplicate#` does not replay relative to the pinned native oracle | **met** within the declared bound | `ApStack.Enter` faults on a second entry. **JSTG v2 is not amended, so there is no production `noDuplicate#` lowering and no new native differential.** STACK-006 (`oracle/0001`) is unchanged. |

**Why it matters.** The criterion names a comparison against the native oracle.
The evidence states the comparison does not exist. "Met within the declared
bound" is doing work that the goal file forbids: "A criterion is not satisfied
by source presence or an agent assertion." This is the precise failure mode
INV-TEST-003 exists to prevent — not a weakened test, but a criterion redefined
after the fact so that an empty set satisfies it.

**Confidence:** high (verbatim).

**Fix.** Re-verdict AC4 as **not evidenced**, record it as an open obligation
against Goal 0013/0015, and state in `state/goal-state.json` that Goal 0008 is
complete-with-carried-debt rather than complete.

---

### TI-3 — CRITICAL — Case-count thresholds are met by loop multiplicity, not by distinct cases

**Location:** `jvm/rts/test/ghcjvm/rts/SchedCheck.java`, `AsyncCheck.java`,
`StmCheck.java`, `MemCheck.java`.

**FACT — `SchedCheck.java` is 153 lines and prints "sched-cases 150".** Its
150 "cases" are five loops:

```java
private static void seeds() {
  for (int seed = 1; seed <= 45; seed++) {
    List<String> a = script(seed);
    List<String> b = script(seed);
    check("seed " + seed + " stable", a.equals(b), a + " vs " + b);
```

```java
private static void cancel() {
  for (int i = 0; i < 25; i++) {
    …
    check("cancel " + i, st == Abi.BLOCK && cancelled && twice && m.waiters() == 0 && f.blockedOn == null, …);
```

The 150 cases are: seed 45, mvar 40, throwTo 30 (3 masks x 2 blocked x 5 identical n), cancel 25, and two further groups of 4 and of 6. The `n` loop in `throwTos()` varies only the
exception message string `"t" + n`.

**FACT — `MemCheck.java`:**

```java
for (int i = 0; i < 10; i++) {
  …
  check("sname-loop " + i, t.mkName(x).equals(t.mkName(x)), "");
```

**FACT — the gate that consumes this** (`tests/goal0009/test_sched.py:34`):
`self.assertGreaterEqual(len(lines), MINIMUM, r.stdout)` with `MINIMUM = 150`.

**Why it matters.** Goal 0009 AC8 says "At least 150 deterministic
scheduler/MVar/throwTo cases **and bounded multi-capability stress** pass".
The 150 is satisfied arithmetically. Distinct behaviours asserted: roughly
**10**. The same pattern gives AsyncCheck 110, StmCheck 199, MemCheck 163.

**Confidence:** high.

**Fix.** Count *distinct assertion sites*, not printed `ok` lines. Make the
threshold a property of the harness (`assert distinctNames.size() >= N`), and
re-state each AC's number against that.

---

### TI-4 — HIGH — The Goal 0006/0007 corpora are integer-literal clones

**Location:** `oracle/0006/corpus/L01Share01–46`, `L02Partial01–46`;
`oracle/0007/corpus/` (all 80).

**FACT.** `diff oracle/0006/corpus/L01Share01/L01Share01.hs
oracle/0006/corpus/L01Share02/L01Share02.hs`:

```
4c4
< module L01Share01 (entry) where
---
> module L01Share02 (entry) where
15c15
< caf = mkPair 1# 2#
---
> caf = mkPair 2# 3#
```

**FACT.** Structural shape count (module identifiers and integer literals
stripped, `Main.hs` excluded): **oracle/0006 = 12 shapes over 102 programs**;
**oracle/0007 = 5 shapes over 80 programs**, with no shape appearing once.

**FACT.** The `L02Partial` template is *re-used verbatim* as Goal 0007's
`S04Lazy` category — the same structural hash `ab8ad9bc…` appears 46× in
oracle/0006 and 14× in oracle/0007. Compare `oracle/0007/corpus/S04Lazy05/`
with `oracle/0006/corpus/L01Share01/`: identical `data Pair = Pair Int# Int#` /
`caf = mk 5# 6#` / `case caf of Pair x y -> x *# n +# y`.

**FACT — the commit that created them**, `47bde92c` (2026-09-19):
"Expand Goal 0006 differential corpus to **100** lazy/PAP programs." Goal 0006
was signed the same day.

**Why it matters.** `oracle/0006/AC-STATUS.md` AC8 reads "**met** | 102
programs under `oracle/0006/corpus/`". The AC asks for "at least 100 lazy/
application differential **source cases**". 46 copies of one source with a
different literal are one case run 46 times at 46 different arguments —
defensible as *value* coverage, indefensible as *case* coverage. `make check`
spends 234 s on Goal 0006 and 152 s on Goal 0007 re-compiling the same two
programs.

**Confidence:** high.

**Fix.** Keep the clones as a value sweep driven by `ARGS` over one source, and
count the AC against distinct shapes. Spend the recovered ~6 minutes of gate
time on new shapes.

---

### TI-5 — HIGH — Goal 0007's exception half has no Haskell evidence, by its own freeze

**Location:** `oracle/0007/AC-STATUS.md`, AC4 and "Declared bounds".

**FACT — the criterion:** "Synchronous exceptions unwind correctly through
every frame kind and restore mask/update state."

**FACT — the evidence:** "Dispatcher `RAISE` path. SelfCheck: catch (clears
`raised`), mask restore, update revert, apply pop-without-apply, underflow
restore, RAISE-through-underflow after spill."

**FACT — the declared bound in the same file:**

> - JSTG v2 is not amended; catch/raise are RTS-only (**no Haskell `catch` in the differential corpus**).

**FACT.** AC8's 80 programs are the five arithmetic/recursion templates of
TI-4. None can raise.

**Why it matters.** AC8's own wording is "At least 80 **stack/exception**
differential and state-machine cases pass". Eighty stack cases pass; zero
exception cases exist. `SelfCheck.java` is written by the same slice that wrote
`Dispatcher.java`, in the same package, with package-private access — it is not
an independent oracle under `docs/testing/ORACLE-POLICY.md` §1.

**Confidence:** high.

**Fix.** Either amend JSTG v2 so `catch#`/`raise#` lower, or re-verdict AC4 as
**bounded: RTS-internal only, no differential** and carry it forward.

---

### TI-6 — HIGH — Goal 0009 claims concurrency; nothing runs concurrently

**Location:** `jvm/rts/test/ghcjvm/rts/SchedCheck.java`;
`oracle/0009/AC-STATUS.md` AC5, AC7.

**FACT.** `grep -rn "new Thread\|Thread.ofVirtual\|ExecutorService\|startVirtualThread" jvm/rts/`
returns exactly three sites: `BoundThread.java:41/68` (production) and
`LitmusCheck.java:255–258` (Goal 0006's litmus, two threads). `SchedCheck`
starts none.

**FACT — AC5 verdict:** "**met** within the declared bound | Scheduler steps
1–3 capabilities round-robin **on the caller thread**."

**FACT — AC7 verdict:** "**met** | `SchedCheck.safepointAndShutdown`:
non-daemon thread count unchanged across `shutdown`. **The scheduler does not
start carrier threads.**"

**Why it matters.** AC5 is "Multi-capability stress passes JMM/race tests
without Java monitor behavior becoming an accidental public guarantee." A
single-threaded round-robin cannot exhibit a JMM race, so the test cannot fail
for the reason it exists. AC7 is vacuously true: a system that spawns nothing
leaks nothing. The goal title is "Implement Capabilities, Fibers, MVars,
Masking, and Synchronous throwTo" and it is **one commit**, `16f1ebc8`
(`git log 849db06b~1..16f1ebc8` = activation + one implementation commit).

**Confidence:** high.

**Fix.** Re-verdict AC5 and AC7 as **not evidenced**. Port `LitmusCheck`'s
two-thread harness to the scheduler before claiming either.

---

### TI-7 — HIGH — 118 of 215 provenance suites run in no gate, and the repo knows 46 of them fail

**Location:** `tests/foundation/UNGATED-PROVENANCE.json`;
`tests/foundation/test_gate_covers_all_suites.py:1–44`.

**FACT — measured now:** 215 `tests/provenance/test_*.py` modules; 97 named in
`Makefile`; **118 ungated**. `UNGATED-PROVENANCE.json` pins `"count": 118`.

**FACT — the guard's own docstring:**

> Re-measured 2026-09-07, each module run individually: **46 of those 118 FAIL** …
> Adding them to `check` would make the gate red for another goal's unfinished work.

**Why it matters.** 56 229 lines of test code — more than four times the
product — of which over half is unexecuted and a known fifth of that is red.
The honesty is exemplary (the set is pinned so it can shrink but not grow); the
situation is not. It inflates every "tests pass" claim by suggesting coverage
that the gate does not run.

**Confidence:** high.

**Fix.** Triage on a schedule: wire, re-anchor, or archive-with-reason, as the
pinned note itself instructs. Until then, no completion record should cite a
provenance count without subtracting the ungated set.

---

### TI-8 — MEDIUM — Goal 0006's differential corpus cannot observe sharing

**Location:** `oracle/0006/AC-STATUS.md` AC1; `oracle/0006/corpus/L01Share*`.

**FACT — AC1:** "Ordinary lazy expressions are evaluated only when entered and
results are shared." Verdict "met", settled by "Corpus category `L01` …
matches native stdout at `-O0` and `-O1`".

**FACT.** Every `L01Share` program is `entry :: Int# -> Int#` returning
`x *# n +# y`. A fully strict implementation prints the same integer.

**INFERENCE.** Of 102 programs, exactly one — `L01Bottom01`, which keeps a
bottom CAF reachable from a dead branch — can distinguish lazy from strict, and
only by *not* diverging. Sharing (evaluate-once) is unobservable without a side
effect or a counter, and the corpus has neither. The genuine sharing evidence
is `LitmusCheck` L1–L5, a Java harness.

**Confidence:** high for the observability argument; the verdict wording is the
defect, not the implementation.

**Fix.** Add a counter primop or an `unsafePerformIO`-style observable to JSTG
v2 so "evaluated once" is a stdout difference; or re-word AC1's verdict to name
the litmus as its sole evidence.

---

### TI-9 — MEDIUM — Goal 0005's freeze was revised twice after its corpus failed the revised rule

**Location:** commits `5bfee639`, `b08a0671`, `58c55358`, `02842bb9`,
`ff45d107`.

**FACT.** `5bfee639` "Move Goal 0005 N01 thunk/CAF corpus to Goal 0006 under
freeze §14 Revision 3." — four programs Goal 0005 was required to **refuse**
became Goal 0006 **positives**; "Goal 0005 negatives drop to 33". `b08a0671`
does the same for N02/PAP and, in the same commit, edits
`tests/e2e/test_execution.py`, `tests/goal0005/test_audit.py`,
`tests/goal0005/test_counted_corpus.py` and `SelfCheck EXPECTED_CHECKS`.

**FACT.** `58c55358` and `02842bb9` edit corpus *sources and their expected
outputs* to make a classifier distinctness rule pass, after measuring that
"**126 pair-levels** are accepted by the fallback alone". `ff45d107` then undoes
part of it.

**Mitigating FACT.** Each is a separate commit with a long, specific,
measurement-bearing rationale, which is exactly what AGENTS.md ("explicit,
separately committed goal revision with rationale") requires. `02842bb9`'s
expected outputs were **re-captured from the oracle**, and `58c55358` explicitly
records "the expected outputs are **not** re-captured, and
`goal0005_expected.py --check` confirms they still match."

**Why it matters.** This is the boundary case of INV-TEST-003. It is not
concealed weakening; it is scope movement after observing a failure, four
times, in the goal with the most scrutiny. It deserves a standing policy, not a
finding per instance.

**Confidence:** high on the facts; **medium** on the severity — a reasonable
reviewer could call this correct engineering.

**Fix.** Require freeze revisions to carry an explicit "criterion N is now
weaker/narrower than at activation" line, so the delta is greppable.

---

### TI-10 — MEDIUM — Java harnesses are not independent oracles

**Location:** `jvm/rts/test/ghcjvm/rts/*.java` (2 612 lines) vs
`jvm/rts/src/ghcjvm/rts/*.java` (5 532 lines).

**FACT.** Both trees are `package ghcjvm.rts`. `SelfCheck` calls
package-private production internals (`Fiber.checking`, `disableLimitForTest`,
`Fiber.stackSummary`). `docs/testing/ORACLE-POLICY.md` §1 lists six oracle
classes; a same-package assertion harness written by the implementing slice is
none of them.

**Mitigating FACT.** Goal 0010 is the exception and the model to follow:
`tests/goal0010/stm_model.py` is a genuinely independent Python serializability
model, and `test_stm.py:53` compares its trace with `StmTraceDump`'s for two
pinned scripts. That is a real reference-model oracle.

**Why it matters.** Forty-plus ACs across four goals rest on evidence class
that the project's own policy does not recognise.

**Confidence:** high.

**Fix.** Generalise the Goal 0010 pattern: every harness that settles an AC
gets an independent model in Python, and the AC cites the *agreement*, not the
harness.

---

### TI-11 — MEDIUM — Detached clean-checkout validity is claimed once and inherited six times

**Location:** completion records of Goals 0006–0010.

**FACT.** Goal 0005: "a fresh `git clone --no-local` … ran `make check-report`
detached: **19 of 21 targets pass**, exit 2 … each failing test reads a file
git does not carry" — `patches/ghc/sentinel/test_observe.py`, and 3 of 632 in
`native-ghc-recipe` reading `.cache/forensics/` or an ignored `Hub.o`.

**FACT.** Goals 0006, 0007, 0008, 0009: "**Detached clean-checkout result: not
re-run**". Goal 0010: "signing-tip `make ready` on this working tree".

**FACT.** 467 files under `oracle/` are untracked, including
`oracle/0010/evidence/2026-09-21-adversarial-review-remediation/` and
`oracle/0011/evidence/2026-09-2{0,1}-completion-gate/`.

**Mitigating FACT (checked individually).** Every evidence path *cited* by
`oracle/0008..0011/AC-STATUS.md` is **tracked**:
`…/2026-09-20-completion-gate/make-ready.log` (0008, 0009),
`…/2026-09-21-resign-gate/make-ready.log` (0010),
`…/2026-09-21-h10-m1-m3-m6/` (0010),
`…/2026-09-21-memcheck/memcheck.out` (0011). The untracked
`2026-09-21-adversarial-review-remediation/` is cited nowhere. **No completion
record cites uncommitted evidence.**

**Why it matters.** A four-goal chain of green gates all ran in a tree where
four tests are known to read files git does not carry. The gates are valid *on
this machine*; their reproducibility is asserted, not measured.

**Confidence:** high.

**Fix.** Make `make check-report` detached a prerequisite of signing, and fix
the four untracked-file readers (they are named and diagnosed already).

---

### TI-12 — LOW — A commit message understates its own evidence

**Location:** `1d4c57de`.

**FACT — commit body:** "Five categories … with closed-form expected outputs
checked against the pinned oracle GHC **on a representative sample**."

**FACT — `oracle/0007/evidence/2026-09-19-corpus-gate/native-expected-check.log`:**
160 lines matching `: same`, **0** matching `DIFFERENT`, over 160 expected
files — i.e. the *whole* corpus, not a sample. `GATE_DONE exit=0`.

**Why it matters.** It is the benign direction of error, but it means the
commit log cannot be trusted as a summary of evidence strength in either
direction. A later reader doing exactly what I did would have to open the log
to learn the claim was too modest.

**Confidence:** high. **Fix:** amend the freeze record, not the commit.

---

### TI-13 — LOW — `check-report` exists precisely because `check` is fail-fast, and `ready` uses `check`

**Location:** `Makefile:106` vs `Makefile:109–136`, `Makefile:138`.

**FACT.** `check` is a literal prerequisite list, so make stops at the first
failure. The `check-report` comment says so: "On a clean clone that is
`adapter-tests`, third in the list, so every check after it never runs — which
is exactly when their result is wanted."

**FACT.** `ready: spikes-build-check check review-status resources`. Every
signing gate in Goals 0006–0011 is `make ready`, i.e. the fail-fast variant.

**Why it matters.** A green `ready` proves all targets passed. A **red** ready
proves almost nothing about the targets after the first failure — and the three
untracked `make-ready-fail-*.log` files under
`oracle/0010/evidence/2026-09-20-completion-gate/` are exactly that situation.

**Confidence:** high. **Fix:** make `ready` depend on `check-report`.

---

## (d) Legacy Python backend — verdict: **DEAD, GATED, AND EXPENSIVE. Retire it.**

**FACT — it is on no execution path.**

```
$ grep -rn "import backend\|from backend\|backend\." --include='*.py' scripts/ tests/ jstg2/
(no output)
```

The only reference anywhere outside itself is `Makefile:15–16` and its
membership in `CHECKS`:

```make
backend-tests: ## Goal 0004 backend suites under backend/tests/
	@$(PYTHON) -m unittest discover -s backend/tests -t . -p "test_*.py" -v
```

`scripts/ghc_jvm.py` — the sole driver — runs `.build/frontend`, `jstg2`,
`ghcjvm.compiler.Main`, `ghcjvm.rts.Main`. It never mentions `backend/`.

**FACT — it is frozen by an accepted ADR.** `docs/adr/0011-…md` §5:

> **The Goal 0004 Python backend is frozen.** It gets no new features and stays
> gated until Goal 0022 completes. Before any of its tests is retired, the Java
> compiler re-establishes each property that still applies — method size,
> constant-pool limits, deterministic refusal of oversized forms — with its own
> tests. Each retirement is a test change and needs operator approval.

Goal 0022 **is** complete (`state/goal-state.json`; memory notes confirm). The
retirement condition named in the ADR has been reached and not acted on.

**FACT — the cost.** 11 831 lines (4 558 product + 7 273 tests), 262 test
functions, **298.643 s** in every `make check` — the third-largest single
target, and **419× the combined cost of Goals 0008–0011** (0.713 s). Last
touched 2026-09-10.

**Bugs that would matter if it were load-bearing:** none material, because it
is not. Its last three commits are hardening (`0ab58451` "Refuse a class whose
combined constant pool would overflow"; `b2e2d326` iterative pool estimation) —
exactly the properties ADR 0011 §5 names as needing re-establishment in
`ghcjvm.compiler`. **INFERENCE:** those two refusals are the retirement
checklist. `jvm/compiler/src/ghcjvm/compiler/Admission.java` is the place to
look for whether they already exist.

**Recommendation.** Obtain the operator approval ADR 0011 §5 requires; confirm
`ghcjvm.compiler` refuses oversized methods and overflowing constant pools with
its own tests; then delete `backend/` and drop `backend-tests` from `CHECKS`.
That returns ~5 minutes per gate run and removes 11 831 lines of code that
every future reviewer must first discover is dead. `backend/adversarial/` and
`backend/tests/plant/` (the planted-control corpus) are worth porting, not
deleting — they are the only negative-control fixtures in the tree.

---

## (e) `make check` / `make ready` composition and timing

**Composition (FACT, `Makefile:98–106, 138`).**

```
ready := spikes-build-check  check  review-status  resources
check := validate source-verify adapter-tests backend-tests foundation-tests
         corpus-phase-check progress-report-check supervisor-launch-check
         nix-realization-evaluate-check d9c-attribution-probe-check
         phase0-ac6-check-unsoundness-check host-link-serial-jobs-check
         no-live-authorized-check goal-status-consistency-check
         manifest-inputs-check no-tracked-build-artifacts-check
         supervise-realization-check native-ghc-recipe jstg2-tests
         goal0005-tests goal0006-tests goal0007-tests goal0008-tests
         goal0009-tests goal0010-tests goal0011-tests e2e
```

21 targets. `goal000{5..11}-tests` and `e2e` each invoke
`$(MAKE) frontend jvm` in the recipe (8 redundant rebuilds per run, cheap
because `nix build` and `javac` are incremental/deterministic).

**Timing (FACT, from `oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`,
the Goal 0010 re-sign gate). Total 2 462 unittest tests, 3 292.9 s ≈ 54.9 min.**

| Target | Tests | Seconds | % of check |
|---|---:|---:|---:|
| `goal0005-tests` | 201 | **1 821.5** | 55.3 % |
| `backend-tests` (**dead code**) | 262 | **298.6** | 9.1 % |
| `goal0006-tests` | 2 | 234.9 | 7.1 % |
| `adapter-tests` (patches/ghc) | 188 | 235.9 | 7.2 % |
| `goal0007-tests` | 2 | 152.2 | 4.6 % |
| `jstg2-tests` | 64 | 125.7 | 3.8 % |
| `e2e` | 56 | 112.0 | 3.4 % |
| `d9c-attribution-probe-check` (multi-invocation) | ~450 | ~200 | ~6 % |
| `native-ghc-recipe` | 637 | 79.3 | 2.4 % |
| `foundation-tests` | 222 | 17.8 | 0.5 % |
| **`goal0008` + `goal0009` + `goal0010` + `goal0011`** | **7** | **0.713** | **0.02 %** |

**What is skipped.** 118 of 215 `tests/provenance` modules (TI-7). Goal 0005's
determinism re-run (`goal0005-heavy`, "hours; not in check"). Reproduction
bundles (`goal0005-bundles`, needs `BUNDLES=`). The supervised D9c probe
(`d9c-attribution-probe-run`, needs `EVIDENCE_DIR`). All heavy Nix builds.

**What can be trivially green.** Any goal from 0008 onward: add a Java class
under `jvm/rts/test/` whose `main` prints ≥N lines beginning `ok `, and a
≤40-line Python file that asserts the line count. `make check` grows by under a
second and the AC table gains nine **met** rows. Nothing in the gate can
distinguish that from an implementation. **This is not hypothetical — it is
what Goals 0008, 0009 and 0011 are.**

**Positive controls that do exist and work** (worth preserving):
`tests/goal0008/test_async_cases.py::test_scanner_sees_a_planted_hit` plants a
`Thread.currentThread().interrupt()` and asserts the scanner sees it;
`tests/e2e/test_litmus.py` requires each litmus's *plant* to fire;
`tests/foundation/test_no_test_hides_after_main.py`;
`tests/e2e/test_frontend.py:15` — "These tests fail, never skip, when the
frontend or the oracle is missing." There are **zero** `skipTest` /
`expectedFailure` occurrences in `tests/goal0005..0011` and `tests/e2e`
(90 repo-wide, all in `tests/provenance` and `tests/foundation`).

**Positive: expected outputs are oracle-produced and refuse-before-overwrite.**
`scripts/goal0006_expected.py:41–43` resolves `ghc` from
`artifacts/native-ghc/manifest.json`; `:120–125`:

```python
if args.write:
    frozen = [t for _, _, t in targets if t.exists()]
    for t in frozen:
        print(f"refusing to replace {t.relative_to(ROOT)}", file=sys.stderr)
    if frozen:
        return 1
```

And **no commit in the repository touches both `oracle/*/expected` and `jvm/`**
(checked over every commit in the `oracle/*/expected` history). INV-TEST-001
holds at commit granularity.

---

## (f) Recommendations — a conformance harness that scales

The current design cannot grow: one Python file per goal, one corpus directory
per goal, one `--write` script per goal (`goal0005_expected.py`,
`goal0006_expected.py`, `goal0007_expected.py` are 180/141/141 lines of the
same code). Adding Goal 0013's boot libraries would mean a fourth copy.

**1. One driver, feature directories, no per-goal scripts.**

```
conformance/
  <feature>/            # laziness/, stack/, async/, mvar/, stm/, memory/, ffi/…
    <Case>/
      TEST.toml         # args, opt levels, expected exit, oracle mode, timeout, owner-goal
      *.hs
      expected/         # written ONLY by conformance/capture.py, never by hand
```

`conformance/run.py --features stack,async --shard k/n --jobs J` replaces all
three `goalNNNN_expected.py` and all seven `tests/goalNNNN/`. A new goal adds a
directory, not a script and not a Makefile target.

**2. Shard by feature directory, so agents parallelise without colliding.**
`--shard k/n` over a sorted case list gives disjoint work with no shared state
(each case already builds into its own temp dir). Two write agents plus one
reviewer — the AGENTS.md concurrency cap — map onto `--shard 1/2`, `2/2`, and a
read-only `--check` pass. Feature directories are also the natural file
allowlist for a delegated slice, which the multi-agent policy requires.

**3. Make observability a schema field, not an afterthought.**
`TEST.toml` declares `observes = ["sharing"]` or `["exception"]`, and `run.py`
**refuses a case whose declared observation cannot appear in its output**. That
single rule would have blocked TI-8 (46 sharing cases that print an integer)
and TI-5 (80 exception cases with no exception) at commit time.

**4. Count shapes, not files.** `run.py --census` prints distinct structural
shapes per feature (the literal-stripped hash used in TI-4). ACs cite the
census. A corpus that grows by cloning shows no gain.

**5. Import a GHC testsuite subset, gated on the frontend's real limits.**
The pinned GHC tree is already in Nix. Start with
`testsuite/tests/primops/should_run/` and `testsuite/tests/codeGen/should_run/`
— both are heavily `MagicHash`/`GHC.Exts` and closest to what the compiler
accepts today. Import with an `IMPORTED` marker naming the upstream path and
commit, so provenance and licensing are recorded per AGENTS.md §11. Track the
*admitted fraction* as the headline conformance number; it will start near
zero, which is the point — it is a number that cannot be satisfied by cloning.

**6. Promote the Goal 0010 pattern to the rule.** `tests/goal0010/stm_model.py`
is the only true reference-model oracle in the tree. Every Java harness that
settles an AC should be paired with one, and the AC should cite the agreement
(`test_reference_model_agrees_with_rts_seed_scripts`), not the harness's own
`ok` count.

**7. Budget the gate.** Move the 46+46 literal clones to an `ARGS` sweep over
one source (≈ −6 min), retire `backend/` (≈ −5 min), and spend the recovered
time on `--shard`-parallel new shapes. Make `ready` depend on `check-report`,
not `check`, so a red gate reports all 21 outcomes.

---

## (g) Open questions

1. **Can JSTG v2 express `catch#`, `raise#`, `noDuplicate#`, `fork#`,
   `takeMVar#`, `atomically#` at all?** Every AC-STATUS for 0007–0011 says
   "JSTG v2 is not amended" as a declared bound. If the schema cannot carry
   them, then Goals 0007–0011 were *structurally unable* to produce differential
   evidence, and the roadmap ordering — not the slices — is the defect. This is
   the single most important question raised by this review, and it is answered
   in `schemas/` and `jstg2/`, which I did not audit (outside my area).
2. **What is the smallest `base` module that could compile?** The answer bounds
   Goal 0013 and would give the first non-synthetic conformance number. My
   HYPOTHESIS is that nothing compiles today: no type classes means no `Num`,
   hence no `Integer`, hence no `Prelude`.
3. **Has `ghcjvm.compiler` re-established the two constant-pool/method-size
   refusals (`0ab58451`, `b2e2d326`) that ADR 0011 §5 names as the precondition
   for retiring `backend/`?** `Admission.java` is the place to check.
4. **Were the four untracked-file-reading tests ever fixed?** Goal 0005's record
   diagnoses all four precisely (`patches/ghc/sentinel/build/` products,
   `.cache/forensics/`, an ignored `Hub.o`). If they were, every goal since
   could have re-run the detached check cheaply.
5. **Is `SelfCheck`'s `EXPECTED_CHECKS = 55` still meaningful?** It has not
   changed since Goal 0007 (`9e02ec9b`, 2026-09-19). Four goals added zero
   end-to-end checks — which is itself the finding, but it also means a pinned
   count that never moves is no longer a guard.
6. **Why is `oracle/0011` signing evidence untracked while Goal 0011 is ACTIVE
   with AC9 PENDING?** Benign if the goal is mid-flight; a blocker the moment a
   completion record cites it.
