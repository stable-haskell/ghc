# Independent review — WP W1.1 second attempt

- Branch: `agent/grok/w1.1-harness-r2`
- Tip reviewed: `fcf6c28f7d3b15f02757d6ff9d1c4b2e8b92628b` (the tip named in the task; worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.1-harness-r2` is clean and at this exact commit — FACT, `git status --porcelain` empty, `git rev-parse HEAD` = `fcf6c28f`)
- Base: `e3915a2e` (master). Commits: `1db92fe0`, `fcf6c28f`.
- Method: read-only. `git archive` of `fcf6c28f`, of `e3915a2e` and of the W1.2 donor `9d3821eb` into the scratch dir; `javac --release 25 -Xlint:all -Werror` over `jvm/rts/src` + `jvm/rts/test`; ran the branch's own gate and unit module. No repository tree or worktree was modified. `make check` / `make ready` / Nix builds were not run.
- Prior review of attempt 1 (`52cac319`/`8f887eeb`): `scratchpad/wave0-reviews/W1.1-REVIEW.md`; verdict `jvm-ghc-gates/coord/verdicts/W1.1-8f887eeb.md`.

---

## VERDICT: DO-NOT-INTEGRATE

Three blocking reasons, each VERIFIED-BY-EXECUTION.

**B1 — H1R-1: the `check` leaf asserts that the RTS stays broken.** The gate is built from `expectDefect(...)`, which fails when the defect is *absent*. I compiled the W1.2 donor `9d3821eb`'s production RTS read-only and ran this branch's own gate against it: `FAIL WaitWakeHarness gate fails=3`. `rts-wait-litmus` is added to `CHECKS` and to the `check` prerequisite list, so `make check` on master turns red the moment W1.2 integrates, and the cheapest route back to green is to edit this test — the INV-TEST-003 hazard.

**B2 — H1R-2/H1R-3/H1R-4: the r2 requirements for exploration, for the oracle and for failing-first are not met; H1-3, H1-8, H1-9 and H1-10 recur.** There is no randomness and no replay (`java.util.Random` appears nowhere under `jvm/rts/test/ghcjvm/rts/conc/`; `seed` is carried into the `Result` record and never read). Across 8 scenarios x 8 schedules x 4 seeds, every wait/wake scenario produced exactly one behaviour. The protected Python model is imported but never used as an oracle — the model-facing assertions are `inclusion(model.trace, model.trace)` and a comparison against a six-element list written inside the test. Four of the six failing-first rows are decided by `Capability.drainInbox()` being an empty method body on master or by the harness's own audit counter, and the `DONE` invariant becomes structurally unfalsifiable on any tree that has a production `Waker`.

**B3 — H1R-5: `make check` fails on this branch.** Neither commit carries the `Goal-0005-Category:` trailer that `tests/goal0005/test_order.py` requires for any commit touching `jvm/`. Executed: branch 2 failures, master 0.

### What is genuinely good (keep it)
- `git diff --stat e3915a2e fcf6c28f -- jvm/rts/src` is **empty**. No production hook, no new field, no test seam in `jvm/rts/src`. The r2 requirement "NO hooks in production classes" is met (FACT).
- Both trees compile clean under `--release 25 -Xlint:all -Werror` (FACT).
- H1-2 **is fixed in kind**: `Rc4RealThreadLitmus` uses real `java.lang.Thread` pairs against the production `Thunk` and the ADR 0013 package-private plants. No `rng.random()` line anywhere (FACT).
- The two MVar scenarios are the one place the harness produces real new signal: they drive the production `MVar` and expose two genuine GHC divergences (taker woken before readers; put-to-blocked-taker leaves the cell FULL).
- The protected model is untouched; `tests/foundation/test_wait_wake_model_protected.py` passes on the worktree (4 tests, OK).

---

## Findings

### H1R-1 — CRITICAL — the gate requires the defect, and it is wired into `check`
**File:** `jvm/rts/test/ghcjvm/rts/conc/WaitWakeHarness.java:113-122`, `:54-64`; `Makefile:145,147,209-220`
**Confidence:** VERIFIED-BY-EXECUTION

```java
  private static int expectDefect(String name, long seed, String schedule) {
    HarnessScenarios.Result r = HarnessScenarios.run(name, seed, schedule);
    printResult(r);
    if (!r.defectObserved()) {
      System.out.println("FAIL " + name + " expected defect on master RTS");
      return 1;
    }
```

and the Makefile leaf that runs it is a `check` prerequisite:

```make
-  rts-iface-check compiler-test nix-gate-path-check
+  rts-iface-check compiler-test nix-gate-path-check rts-wait-litmus
```

**Executed.** Built the W1.2 donor `9d3821eb`'s `jvm/rts/src` read-only from `git archive`, compiled this branch's `jvm/rts/test` against it, ran this branch's own gate:

```
RESULT ledger=F7D-1 ... defect=false behaviour=wake-ready-repark-ok
FAIL F7D-1 expected defect on master RTS
RESULT ledger=DONE ... defect=false behaviour=done-wake-consumed
FAIL DONE expected defect on master RTS
RESULT ledger=shutdown ... defect=false behaviour=shutdown-readied
FAIL shutdown expected defect on master RTS
FAIL WaitWakeHarness gate fails=3
```

**Failure scenario.** W1.2 integrates. `make check` on master goes red in `rts-wait-litmus`, and again in `tests/rts_conc/test_harness_r2.py::TestFailingFirstAgainstMaster` and `::TestGateAndBehaviours`, which assert `defect=true` for six ledger ids and `returncode == 0` for the gate. The branch's own `DONOR.md` already records `defect=false` on both W1.2 tips and does not mention that this makes its gate fail. The next slice's fastest path to green is to weaken this test — exactly what INV-TEST-003 forbids.

**Fix.** A failing-first ledger is *evidence*, not a gate. Move the `expectDefect` table into `oracle/0000/evidence/...` behind an explicitly non-`check` target (e.g. `rts-conc-ledger`), and make `rts-wait-litmus` assert the *invariants* — green on master where the invariant is not yet reachable, green on a correct RTS, red on a wrong one. **Tests:** run the leaf against both a master export and a W1.2 export in CI; both must be green.

---

### H1R-2 — CRITICAL — no bounded preemption, no seeded random, no replay; one behaviour per scenario
**File:** `jvm/rts/test/ghcjvm/rts/conc/HarnessScenarios.java:41-53`, `:73`, `:117-126`
**Confidence:** VERIFIED-BY-EXECUTION

The wave plan (`goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal:259-260`) requires "bounded-preemption plus seeded-random exploration with replay". `grep -n "Random\|nextInt\|nextLong"` over `jvm/rts/test/ghcjvm/rts/conc/*.java` returns **nothing**. `seed` occurs 27 times in `HarnessScenarios.java` and every one is either a parameter being forwarded or a field of the `Result` record; it never influences control flow.

The `schedule` argument is likewise inert on the scenario it is advertised on. `F7D-1`'s two branches are the same two statements:

```java
    if ("drain-late".equals(schedule)) {
      ctl.postToOwner(f, new MessageWakeup(f, token));
      // adversarial: do not drain yet
    } else {
      ctl.postToOwner(f, new MessageWakeup(f, token));
      ctl.drainOwner(0);
    }
    if ("drain-late".equals(schedule)) {
      ctl.drainOwner(0);
    }
```

Nothing runs between the two halves, so both paths are post-then-drain. The gate passes `"drain-early"`, a string this scenario does not handle at all.

**Executed.** All 8 scenarios x 8 schedule strings x 4 seeds (`1, 2, 99, 12345`), 32 runs each, deduplicated:

| scenario | distinct `defect`/`behaviour` outcomes over 32 runs |
|---|---|
| F7D-1 | 1 (`true` / `wake-not-applied-blocked`) |
| lost-wakeup | 1 (`true` / `blocked-with-pending-wake`) |
| DONE | 1 (`true` / `done-with-undrained-wake`) |
| shutdown | 1 (`true` / `blocked-shutdown-pending`) |
| MVar-FIFO | 1 (`true` / `fifo-broken`) |
| MVar-reader-priority | 1 (`true` / `taker-before-readers`) |
| CC-1 | 1 (`false` / `conserved`) |
| lock-order | 3 (it tests the checker, not the RTS) |

The gate's own `distinct-behaviours count=9` is a count of `(scenario, behaviour)` pairs over 40 executions that collapse to one outcome per scenario. H1-10 ("1-3 distinct behaviours per scenario over 200 seeds") is unchanged; the `>=6` threshold in `WaitWakeHarness.java:100` is satisfied by having six scenarios, not by exploring six interleavings.

**Failure scenario.** A W1.3 MVar implementation with a race that only manifests when a put interleaves between two takes cannot be found: the harness never interleaves anything. It replays one fixed straight-line program per scenario.

**Fix.** Add a real schedule enumerator: a `Schedule` object the scenario asks "who runs next" at each seam, driven either by exhaustive enumeration under a preemption bound or by a seeded RNG, with the chosen sequence printed and a `--replay <sequence>` path. Report distinct behaviours per scenario and fail if a scenario yields fewer than a stated minimum. **Tests:** a test that the same seed reproduces byte-identically and that two different seeds produce at least two behaviours on at least one scenario.

---

### H1R-3 — CRITICAL — the protected Python model is imported but is not the oracle
**File:** `tests/rts_conc/test_harness_r2.py:169-217`
**Confidence:** VERIFIED-BY-EXECUTION (both tests pass; both are vacuous)

```python
    def test_model_inclusion_reflexive_and_driver_uses_oracle(self) -> None:
        model = WaitWakeRef(n_caps=1)
        ...
        self.assertTrue(inclusion(model.trace, model.trace))
```

That is reflexivity of `inclusion` — true for any input. The second test does not use the model's trace either; it hand-writes the reference inside the test:

```python
        allowed = [
            TraceEvent("park", 1),
            TraceEvent("postToOwner", 1),
            TraceEvent("drain", None),
            TraceEvent("wake_applied", 1),
            TraceEvent("wake_lost", 1),
            TraceEvent("ready", 1),
        ]
        observed = [TraceEvent(e["label"], e.get("fiber")) for e in events]
        self.assertTrue(inclusion(observed, allowed), msg=str(events))
```

`inclusion` (`oracle/0010/model/wait_wake_ref.py:632-642`) is a multiset `<=` over `(label, fiber)`. The RTS emitted `[{"label":"park","fiber":1},{"label":"postToOwner","fiber":1},{"label":"drain"}]` — three events, each allowed at most once, so the assertion holds for any RTS that emits at most one of each seam. The model is never *run over the same schedule* and its trace is never compared with the RTS's. The r2 requirement — "the trace of the real RTS is checked against it (trace refinement), never the model against itself" — is not met.

Answering the review question directly: **the oracle on this branch is Java-side literals, not the model.** The model on master is used unchanged (`tests/foundation/test_wait_wake_model_protected.py` digest pins pass on the worktree) and was **not** revised: `git log -- oracle/0010/model/` shows exactly one commit, `e3915a2e` by `Moritz Angermann <moritz@zw3rk.com>`, the coordinator commit that added it as protected. So H1-7 (no reader priority in the model, FIFO unasserted) and H1-4 (`_condition_holds` returns `False` unconditionally for `NIO` and `STM`, and `TIMER` falls through to the final `return False`) are still present and frozen.

**Failure scenario (the W1.3 hazard named in the task).** If a later slice *does* make the model the oracle without a governor-level revision, a correct GHC-faithful MVar with reader priority will be graded wrong, because the frozen model does not implement reader priority. Today that hazard is dormant only because nothing consults the model.

**Fix.** Either (a) run `WaitWakeRef` over the same schedule and assert `inclusion(rts_trace, model_trace)` plus the reverse where totality is claimed, which requires a governor-level model revision for reader priority and for `_condition_holds` over TIMER/NIO/STM first; or (b) drop the model import entirely and state plainly that the oracle is Java-side invariants. What must not stand is importing a protected oracle and asserting nothing with it. **Tests:** a negative test where a deliberately wrong RTS trace fails inclusion.

---

### H1R-4 — HIGH — four of six failing-first rows are tautologies; the `DONE` invariant is unfalsifiable on any W1.2 tree
**File:** `jvm/rts/test/ghcjvm/rts/conc/HarnessScenarios.java:190`, `:240`, `:278`, `:309`; `ControlledScheduler.java:97-103`, `:119-137`
**Confidence:** VERIFIED-BY-EXECUTION

`Capability.drainInbox()` on master (`jvm/rts/src/ghcjvm/rts/Capability.java:29-31`) is an empty method body:

```java
  public void drainInbox() {
    // Goal 0023: apply or forward queued Message values for this capability.
  }
```

So `defect = parkedOnce && !wakeWroteReady` (`:190`), `defect = stillBlocked` (`:240`) and `defect = f.state == FiberState.BLOCKED` (`:309`) are decided at compile time, not by a schedule. `lost-wakeup` is run by the gate with `"no-drain"`, so it never calls `drainOwner` at all; it observes that an undrained wake did not arrive.

Worse, the `DONE` invariant reads the harness's *own* audit counter:

```java
    boolean defect = f.state == FiberState.DONE && ctl.pending(0) > 0;
```

`ctl.pending(0)` counts `ControlledScheduler.posted`, which is appended to **only when `productionWaker` is false**. On any tree where `Scheduler implements Waker`, `posted` is never written, so `pending(0)` is 0 and `defect` is `false` regardless of what the RTS does with a wake aimed at a DONE fiber. Confirmed on the donor: `detail=state=DONE pending=0 defect=false`. The wave plan's "no ready of DONE" invariant is therefore **not checked on the only kind of tree it matters for** — H1-8's species (an unfalsifiable invariant) recurs.

**Failure scenario.** A W1.2-r2 that readies a DONE fiber on drain passes this scenario, because the scenario never inspects `f.state` after the drain for the ready-of-DONE violation — it only asks whether the harness's own queue is empty.

**Fix.** Assert on RTS state, not harness bookkeeping: after `drainOwner`, require `f.state == FiberState.DONE` (never `READY`) and require that the production inbox for that capability is empty. Delete the `posted` audit queue from the invariant path entirely. **Tests:** a donor-side negative — a scratch RTS that readies DONE must go red.

---

### H1R-5 — HIGH — `make check` fails on this branch: missing `Goal-0005-Category:` trailer
**File:** commit messages of `1db92fe0` and `fcf6c28f`
**Confidence:** VERIFIED-BY-EXECUTION

`tests/goal0005/test_order.py:31-32` defines `LOWERING = ("jvm/", "frontend/", "jstg2/", ...)` and `:100-101` fails any post-freeze commit that touches a `LOWERING` path with no trailer. The rule **does** cover test paths: `jvm/rts/test/...` starts with `jvm/`.

Executed `order_report()` against the worktree and against master:

```
FAILURES on branch worktree:
   1db92fe0: changes jvm/rts/test/ghcjvm/rts/Rc4RealThreadLitmus.java without a Goal-0005-Category trailer
   fcf6c28f: changes jvm/rts/test/ghcjvm/rts/conc/ControlledScheduler.java without a Goal-0005-Category trailer
total failures = 2
master failures = 0
```

Every one of the last six master commits touching `jvm/` carries `Goal-0005-Category: none`. `goal0005-tests` is a `check` prerequisite, so this branch cannot pass `check` as committed.

**Fix.** Amend both commits to carry `Goal-0005-Category: none`.

---

### H1R-6 — HIGH — the documented RC-4 mutation goes red only about half the time at the gate's sample size, and the stated FN bound does not apply to the arm that guards production
**File:** `oracle/0000/evidence/2026-09-23-w1.1-r2-rc4/MUTATION.md`; `jvm/rts/test/ghcjvm/rts/Rc4RealThreadLitmus.java:78-117` vs `:119-202`
**Confidence:** VERIFIED-BY-EXECUTION

MUTATION.md says of its production `Thunk.publish` / `stateAcquire` mutation:

```
# Expect: FAIL rc4 correct path must be 0  (forbidden > 0)
```

I reproduced the mutation verbatim in a scratch copy of the tip export (never in a repository tree) and ran the `correct` arm repeatedly:

| sample size | runs | runs that went red |
|---|---|---|
| `correct 400` (the gate's own size) | 10 | 5 |
| `correct 2000` (MUTATION.md's size) | 10 | 6 |

So the gate would miss this mutation about half the time. The cause is an asymmetry between the arms: `runPlant` and `runPlainWeakened` widen the window with `busy(4096)` and spin the observer 8192 times, while `runCorrect` has no widening and spins only 64 times:

```java
                for (int k = 0; k < 64; k++) {
                  int st = t.stateAcquire();
                  Object p = t.payload();
```

MUTATION.md's "FN bound `(1 - p̂)^N`" is computed from the *plant* and *plain* arms (measured p̂ ≈ 0.11-0.14 and ≈ 0.04-0.06, bounds 1e-21 to 1e-08). Those arms exercise a test-only `PlainCell` and deliberately-reordering production plant methods; they say nothing about the detection power of the `correct` arm, which is the only arm that can ever fail because production `publish` is wrong. Presenting the plant/plain bound as the RC-4 false-negative bound conflates a measurement of one arm with a claim about another (INV-TEST-002).

Healthy-tree runs are stable — no flakiness in the green direction across 4 runs (`correct forbidden=0` every time; `plant` 45-57/400; `plain` 15-22/400).

**Fix.** Give `runCorrect` the same widening and observer budget as the plant arm, then re-measure the mutant detection rate and state the bound **for that arm**. Add a `mutation` mode that applies the weakening to a test-only copy of the production publication shape so the detection power is measured in the gate itself rather than in prose. **Tests:** a test asserting the mutant is detected in N of N runs at the gate's sample size.

---

### H1R-7 — HIGH — `LockOrderChecker` is still not wired to the RTS (H1-9 not fixed)
**File:** `jvm/rts/test/ghcjvm/rts/conc/HarnessScenarios.java:468-504`; `ControlledScheduler.java:147-156`
**Confidence:** CONFIRMED-BY-READING (corroborated by the gate output)

The only scenario that touches the checker calls it with synthetic lock ids:

```java
    if ("violating".equals(schedule)) {
      ctl.locks.acquire(2);
      ctl.locks.acquire(1);
```

`ControlledScheduler.withRtsLock` is the one place the checker would wrap a real `RtsLock.LOCK` acquisition, and **no scenario calls it** (`grep -n "withRtsLock" HarnessScenarios.java` returns nothing). `notePostToOwner()` is called on every post, but the lock stack is always empty, so `postUnderLock` is structurally 0. `noteReady()` is called only by the synthetic `ready-under-lock` schedule. The `lock-order` rows in the gate are a unit test of `LockOrderChecker` itself — they would stay green if the RTS acquired every lock in the wrong order.

**Fix.** Route the RTS-side lock acquisitions in the scenarios through `withRtsLock`, and assert `ctl.locks.ok()` at the end of **every** scenario, not just the lock-order one. **Tests:** a donor negative where a `ready()` under `RtsLock` is detected.

---

### H1R-8 — MEDIUM — invariant coverage against the wave plan is still thin; H1-4/H1-6 unaddressed
**File:** `jvm/rts/test/ghcjvm/rts/conc/HarnessScenarios.java:55-65`
**Confidence:** CONFIRMED-BY-READING

The wave plan names, for W1.1: value conservation; no fiber on a run queue twice; no ready of DONE; no armed edge after completion; MVar FIFO and reader priority; exactly-once `throwTo` ack; and "every parked fiber whose condition holds becomes READY within the stated bound under a fair schedule".

| wave-plan invariant | in the harness |
|---|---|
| value conservation | yes, `CC-1`, one put/take, no interleaving |
| no fiber on a run queue twice | **absent** |
| no ready of DONE | present in name only — see H1R-4 |
| no armed edge after completion | **absent** |
| MVar FIFO | yes, asserted in order (`took.equals(List.of(100, 200))`) — H1-7's "the one test sorts" is fixed |
| MVar reader priority | yes |
| exactly-once `throwTo` ack | **absent** — no `throwTo` scenario at all |
| fair-schedule liveness bound | **absent** — no bound is stated anywhere, and no fair-schedule notion exists |

Timers and masks are still unrepresented (H1-6), so `R2-2`, `R3-2`, `R3-3` remain unreachable. Six of 68 ledger ids are claimed (H1-5 barely moved from nine). H1-4 is neither fixed nor worked around: the harness computes no condition-holds predicate of its own, and the frozen model's `_condition_holds` still returns `False` for `NIO` and `STM`, with `TIMER` falling through to the final `return False`. The harness's `lost-wakeup` scenario uses `WaitEdge.Kind.TIMER` and `shutdown` uses `Kind.NIO` — precisely the two kinds for which the model has no liveness.

**Fix.** Add `throwTo`, timers and masks; state the fair-schedule bound as a number and assert it; extend the ledger to at least the W1.2 and W1.3 ids.

---

### H1R-9 — MEDIUM — `expectDefect` prints `ok` for a broken RTS
**File:** `jvm/rts/test/ghcjvm/rts/conc/WaitWakeHarness.java:120`
**Confidence:** VERIFIED-BY-EXECUTION

```java
    System.out.println("ok " + name + " defect observed (" + r.behaviour() + ")");
```

The gate's output on master is a wall of `ok F7D-1 defect observed`, `ok shutdown defect observed`, ending in `ok WaitWakeHarness gate`. A reader of a CI log sees an all-green concurrency gate for an RTS in which wake delivery is an empty method. This is the "green evidence" failure mode the attempt-1 verdict called out.

**Fix.** If the ledger stays (it should move out of `check` — H1R-1), print `RED-EXPECTED` or `defect-confirmed`, never `ok`.

---

### H1R-10 — LOW — the Python module alone is green when the classes are absent
**File:** `tests/rts_conc/test_harness_r2.py:46-61`, `:248-255`
**Confidence:** VERIFIED-BY-READING

`_require_classpath()` raises `unittest.SkipTest`, and `TestMinimumSuiteSize` counts *discovered* cases, so `python3 -m unittest discover -s tests/rts_conc` with no build products reports `OK (skipped=9)` with the count test passing. **This is mitigated, not open:** the Makefile leaf runs `rts-test-build-fast` first and then greps `^OK$`, which does not match `OK (skipped=N)`, so `make rts-wait-litmus` fails closed. Worth closing anyway so the module is honest when run directly.

**Fix.** Make `_require_classpath` `self.fail(...)` when `BUILD_ROOT` is explicitly set, or assert the run count rather than the discovered count.

---

### H1R-11 — LOW — the W0.3 follow-up row for this Makefile edit is not closed
**File:** `oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md:29`
**Confidence:** CONFIRMED-BY-READING

The ledger row exists on master:

```
| W1.1-8f887eeb H1-11 | **`W0.3m-check-rts-conc-ledger`** | W0.3 / governor | Record coordinator Makefile `check-rts-conc` / `rts-wait-litmus` leaf when W1.1-r2 lands it (unrecorded on DNI tip) |
```

The branch lands the leaf and does not touch the ledger. Whether the branch or the governor closes it is a coordinator call; it is not closed today.

---

### Retraction
An earlier draft of this report listed "commit the attempt-1 review byte-identical" as an outstanding item. **Retracted.** `oracle/0000/evidence/2026-09-23-w1.1-independent-review/REVIEW.md` is already on master (added by `e3915a2e`) and `diff -q` against `scratchpad/wave0-reviews/W1.1-REVIEW.md` reports the files identical. Nothing is owed here.

---

## Answers to the specific review questions

**1. Does the harness execute the real RTS?** Partly — and the "partly" is the problem. `jvm/rts/src` is byte-identical to master (FACT). `ControlledScheduler` uses only public surface: `new Scheduler(n)`, `scheduler.caps.get(id)`, `Capability.drainInbox()`, `Fiber.park(...)`, `RtsLock.LOCK`; it implements the frozen `Waker` interface rather than subclassing anything. A schedule decision reaches production through exactly two calls — `ctl.drainOwner(capId)` -> `c.drainInbox()` (owner only, `ControlledScheduler.java:119-122`), and, when the tree has a production `Waker`, `((Waker) (Object) scheduler).postToOwner(fiber, message)` (`:99`). The MVar and Thunk paths *are* genuinely real. The wait/wake paths call real `Fiber.park` and real `Dispatcher.run`, but their verdict is decided by an empty production method (H1R-4).

**2. What can it observe on this branch?** On master, `productionWaker` is `false` (I verified `Scheduler` is `public final class Scheduler` with no `implements`), so every post lands in the harness's own `posted` list and `drainInbox()` does nothing. What the gate observes is: `park` sets BLOCKED and stores a token; a second `park` on a BLOCKED fiber throws `park requires FiberState.RUNNING, got BLOCKED`; and the two real MVar divergences. Everything else is the empty method. **The donor gate is not a legitimate module gate** — it compiles an unintegrated, unreviewed tree (`9d3821eb`, plus a *dirty* w1.2-r2 worktree per DONOR.md) and runs against it. As evidence of the harness's coupling it is fine and, to the branch's credit, `scripts/w11_donor_gate.sh` is not referenced from any Makefile target: `check-rts-conc` -> `rts-wait-litmus` uses only `$(BUILD_ROOT)/jvm/rts` and `$(BUILD_ROOT)/jvm/rts-test` built from this branch's own sources (FACT). One caveat: the script exits 0 on `defect=true` as well as on `defect=false`, so it cannot fail for a donor reason — it is a report, not a gate, and should be named as such.

**3. Exploration.** None. See H1R-2. There is nothing to replay because nothing varies; I confirmed determinism by running each scenario at four seeds and eight schedules.

**4. Oracle.** Java-side literals. See H1R-3. The model on master is unrevised and its H1-7/H1-4 defects are frozen.

**5. Invariants.** See the table in H1R-8. Safety only, no liveness bound, H1-4 not fixed.

**6. Failing-first TABLE.md.** The two MVar rows are honest observations of production `MVar`. The four ownership rows are not observations of a schedule — they are restatements of "`drainInbox` is empty on master" and of the harness's own audit counter. I reproduced all six against a master export (all `defect=true`) and re-ran the same six against a `9d3821eb` export: `F7D-1`, `DONE` and `shutdown` flip to `defect=false`, `lost-wakeup` stays `true` only because its gate schedule never drains, and both MVar rows stay `true` — which is correct, since MVar is W1.3's work, not W1.2's.

**7. RC-4.** Real threads, production `Thunk`, ADR 0013 plants. Three runs at the gate's `n=400`: `correct 0/0/0`; `plant 51, 50, 57, 45`; `plain 16, 21, 15, 22` (I ran it four times in total). `n=2000`: `correct 0`, `plant 99`, `plain 101`. No flakiness in the green direction. Sample size and an FN bound are stated — but for the wrong arm, and the documented mutation goes red only about half the time at the gate's size: see H1R-6.

**8. LockOrderChecker.** Wired into `ControlledScheduler` but never exercised against the RTS; H1-8's unfalsifiability recurs at `DONE` (H1R-4) rather than at invariant 7. A double-ack mutation is untestable here because no `throwTo` scenario exists.

**9. Gate.** `check-rts-conc` -> `rts-wait-litmus`, and `rts-wait-litmus` is in both `CHECKS` and `check` (and in `gate-jvm`). `tests/foundation/test_java_test_classes_are_gated.py` **does** see the new subpackage classes and passes on the tip export (4 tests, OK) — the Makefile recipe names `WaitWakeHarness` and `Rc4RealThreadLitmus`; the four helper classes have no `main`/`@Test` so the guard does not scan them. A minimum test count **is** asserted, in two places (`Makefile` `test "$$n" -ge 10`, and `TestMinimumSuiteSize`) — H1-13 is addressed for this module. Wall time on this host, excluding `rts-test-build-fast`: harness gate 0.08 s, RC-4 `all 400` 0.24 s, Python module 1.5 s for 10 tests.

**10. Metadata.** See the ALWAYS-CHECK table.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>` on both commits; no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | **PASS** (verified with `%an %ae %cn %ce` and full `%B`) |
| (b) | does not touch `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** — 13 paths changed, all under `Makefile`, `jvm/rts/test/`, `oracle/0000/evidence/2026-09-23-w1.1-r2-*`, `scripts/w11_donor_gate.sh`, `tests/rts_conc/` |
| (b') | `oracle/0010/model/` untouched | **PASS** — not in the diff; `tests/foundation/test_wait_wake_model_protected.py` runs 4 tests OK on the worktree |
| (c) | SPDX `Apache-2.0` on every new `.java`/`.py`/`.sh`/`.md` | **PASS** — all 12 added files carry it in the first three lines |
| (d) | every new test class/module run by a target reachable from `check`; no silent green skip | **PASS with a caveat** — `rts-wait-litmus` is in `check`; `test_java_test_classes_are_gated` green. The module alone is green-on-skip, but the Makefile's `grep -q '^OK$'` rejects `OK (skipped=N)` — see H1R-10 (LOW) |
| (e) | no test hooks in production classes; counts are distinct behaviours, not loop-padded | **FAIL on the second half** — no new production hook (`git diff --stat ... -- jvm/rts/src` empty; `tryClaimForTest`/`plant*` are pre-existing on master from `ca1d101b`). But the `distinct-behaviours count=9` is 40 executions collapsing to one outcome per scenario — H1R-2 |
| (f) | small, coherent, buildable, one concern each | **PASS** — both commits compile clean under `-Werror`; `1db92fe0` is the harness, `fcf6c28f` is the production-`Waker` delegation plus the donor script |
| (g) | `Goal-0005-Category:` trailer on commits touching `jvm/rts` | **FAIL** — absent on both; `order_report` gives 2 failures on the branch, 0 on master — H1R-5 |
| (h) | no absolute machine paths or secrets in committed evidence | **PASS** — `DONOR.md` uses the placeholder `/path/to/w1.2-tree` and bare worktree basenames; `w11_donor_gate.sh` takes `DONOR` from the environment |
| (i) | stayed inside the W1.1 allowlist; did not do another WP's work | **PASS on scope** — no `jvm/rts/src` change, so no W1.2 work was done. The wave plan's W1.1 requirements for exploration, liveness and the third layer are under-delivered rather than over-reached |

---

## Tests I ran

All from `git archive` exports in the scratch dir; no repository tree was written.

| # | Command | Result |
|---|---|---|
| 1 | `javac --release 25 -Xlint:all -Werror` over tip `jvm/rts/src` (62 files) | clean |
| 2 | `javac --release 25 -Xlint:all -Werror` over tip `jvm/rts/test` (17 files) | clean |
| 3 | `java ... WaitWakeHarness --gate` on the tip | exit 0, `ok WaitWakeHarness gate`, 0.08 s |
| 4 | Same gate against a `9d3821eb` (W1.2 donor) RTS build | **exit 1, `FAIL WaitWakeHarness gate fails=3`** |
| 5 | 8 scenarios x 8 schedules x 4 seeds = 256 single-scenario runs | one distinct outcome per wait/wake scenario; three for `lock-order` |
| 6 | `python3 -m unittest discover -s tests/rts_conc -v` with `BUILD_ROOT` pointed at the tip build | Ran 10 tests, OK, 1.556 s |
| 7 | `java ... Rc4RealThreadLitmus all 400`, four runs | exit 0 each; `correct 0`; `plant 51, 50, 57, 45`; `plain 16, 21, 15, 22` |
| 8 | `java ... Rc4RealThreadLitmus all 2000` | `correct 0`, `plant 99` (p̂ 0.0495), `plain 101` (p̂ 0.0505) |
| 9 | MUTATION.md's `Thunk.publish`/`stateAcquire` mutation in a scratch copy, `correct 400` x 10 | **5 of 10 red** |
| 10 | Same mutation, `correct 2000` x 10 | **6 of 10 red** |
| 11 | `tests/foundation/test_java_test_classes_are_gated` on the tip export | Ran 4, OK (also OK on the master export) |
| 12 | `tests/foundation/test_wait_wake_model_protected` in the r2 worktree | Ran 4, OK |
| 13 | `tests/goal0005/test_order.order_report` on the r2 worktree and on master | branch 2 failures, master 0 |
| 14 | `tests/foundation/test_gate_covers_all_suites` on the tip export | Ran 7, OK |

(Runs 11, 12 and 14 pass on the tip; runs of `test_ungated_provenance_pinned` errored in the export because it shells out to `git ls-files`, which an export has no history for — not a branch finding, and I did not count it.)

---

## What W1.2-r2 must provide so this harness can judge it

Plainly: **as written, this harness cannot judge W1.2-r2 at all.** Three of its four ownership scenarios are green on master only because `drainInbox` is empty and go red the moment W1.2 works (H1R-1), and the fourth — `DONE` — becomes structurally unfalsifiable as soon as a production `Waker` exists (H1R-4). Fixing that is W1.1's job, not W1.2's.

The parts of the seam that W1.2-r2 must keep stable, and which the donor build shows `9d3821eb` already satisfies, are:

1. `Scheduler implements Waker` with a public `postToOwner(Fiber, Message)` that appends to the owning capability's inbox and **does not apply** the message. The harness detects this at runtime via `((Object) scheduler) instanceof Waker`, so the interface must be the frozen `ghcjvm.rts.Waker`, not a new one.
2. A public, idempotent `Capability.drainInbox()` that applies **only** that capability's queued messages and returns without touching a foreign capability's inbox or run queue, so the harness can choose the drain point (`drainOwner(capId)`).
3. `Scheduler.caps` (or an equivalent public accessor) reachable by capability index, and `Scheduler.newFiber(capId)` returning a fiber whose `capId` is set, since `ControlledScheduler.postToOwner` routes on `fiber.capId` and throws `IllegalStateException` if it is out of range.
4. `Fiber.park` keeping its current contract — `RUNNING` precondition, `waitToken` published, state `BLOCKED` — because the harness's only park seam is "call `Fiber.park`, then `notePark`". Any change to the precondition silently changes what `F7D-1` measures.
5. No capability-owned thread that drains on its own. The harness must be the only thing that decides when a drain happens; if W1.2 starts a dispatch loop in `new Scheduler(n)`, every scenario becomes racy against a thread the harness does not control.
6. A way to advance a fiber one step without the capability loop. Today the harness uses `Dispatcher.run(f)` directly and hand-assigns `f.state = FiberState.RUNNING`; if W1.2 makes that illegal, the harness needs a public single-step entry, and that entry must be part of the W0.7 freeze rather than a test hook.

And what W1.1 owes before any of this matters: move the failing-first ledger out of `check`, assert on RTS state rather than the harness's audit queue, add a real schedule enumerator with replay, and either make the model a real oracle or stop importing it.
