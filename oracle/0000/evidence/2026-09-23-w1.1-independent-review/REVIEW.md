# W1.1 review — harness and reference model

- Branch: `agent/grok/w1.1-harness`
- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.1-harness`
- Tip reviewed: **`8f887eeb`** (rebased onto master `7a012aa4` during this review;
  the brief named tip `52cac319` / base `6982a542`)
- Reviewer: fresh read-only adversarial reviewer, prefix **H1**.

---

## Verdict

**DO-NOT-INTEGRATE.**

Plain statement as requested:

> **This harness does not execute the real RTS.** It contains no Java, starts no
> JVM, starts no thread, and imports no production class. It is a ~1460-line
> Python program in which the "system under test" and the "reference model" are
> the *same object* (`WaitWakeRef`). **W1.2's implementation could not be judged
> by it**, because nothing in it observes an implementation. Every green result
> it produces is a statement about `oracle/0010/model/wait_wake_ref.py` and
> about nothing else.

This is not a style objection. The wave plan's evidence rule 3 requires that a
concurrency property have "a test that starts real threads or a
controlled-interleaving harness, **and it must fail when the ordering primitive
is weakened**". I performed that mutation (H1-2, below). The RC-4 plant is red
only because of one hard-coded coin-flip line inside the harness; remove that
line and the "weakening" arm reports zero and the test would fail. No ordering
primitive is involved, because there is none.

Three CRITICAL findings block integration (H1-1, H1-2, H1-3). Six further HIGH /
MEDIUM findings describe gaps that would remain even if a real layer-2 were
bolted on.

### Blocking (must precede integration)

1. **H1-1** — decide and state, in the goal record, whether W1.1 is (a) a
   reference model only, with the *harness* deferred to a later WP, or (b) a
   harness. If (a), the branch must be renamed and re-scoped and the wave plan's
   W1.1 acceptance text revised in a separate commit; the WP as written is not
   delivered. If (b), it must drive the Java RTS.
2. **H1-2** — the RC-4 memory-order plant must be withdrawn or rebuilt against
   real threads and the real ordering primitive. As it stands it is an oracle
   that cannot fail for the reason it claims, i.e. an INV-TEST-003 hazard
   pointed the wrong way: it will report RC-4 discharged when it is not.
3. **H1-3** — the "failing-first" suite is circular for three of its twelve
   rows: the fixture raises the exception the test asserts. Those rows must be
   rewritten to be detected by an invariant, or deleted.

### Follow-ups (need not precede integration only if H1-1..H1-3 are resolved by re-scoping)

H1-4, H1-5, H1-6 (coverage/expressiveness), H1-7, H1-8, H1-9 (unfalsifiable or
unwired invariants), H1-10 (exploration size), H1-12 (protection not enforced),
H1-11, H1-13, H1-14 (hygiene).

---

## Rebase addendum (coordinator request)

FACT, verified at the rebased tip:

- `git diff --name-only 52cac319 8f887eeb -- . ':!Makefile'` yields exactly:
  `MANIFEST.json`, `SHA256SUMS`, `bench/samples.py`,
  `bench/schema/raw-sample.schema.json`,
  `oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md`,
  `scripts/d9c_stimulus_gcroot.py`, `tests/bench/test_sample_schema.py`.
  That is master's own `679d07c4..7a012aa4` file set minus `Makefile`. **No W1.1
  content changed in the rebase.**
- `git diff --stat 7a012aa4 8f887eeb -- . ':!Makefile' ':!oracle/0010/model' ':!tests/rts_conc'`
  is **empty** — everything outside W1.1's two directories is byte-identical to
  master tip.
- `git diff 52cac319 8f887eeb -- Makefile` is 4 added / 1 removed lines and is
  purely master's `d9c-stimulus-gcroot` target plus its `.PHONY` entry. No W1.1
  Makefile content moved.
- W1.1's **own** Makefile delta at the rebased tip
  (`git diff --numstat 7a012aa4..HEAD -- Makefile`) is **10 added / 5 removed**
  lines: five in-place list edits (`.PHONY` twice, `CHECKS`, `check`) and five
  new lines (`gate-rts-conc`, a blank line, the `rts-wait-litmus` target with its
  recipe, `check-rts-conc`). The coordinator's note said seven changed lines;
  the numstat says ten added and five removed. It is still a mechanical merge —
  no existing target's behaviour is altered.
- Gate rerun at `8f887eeb`: `Ran 15 tests in 0.008s / OK`.

MANIFEST.json and SHA256SUMS are **not** touched by W1.1 (an earlier
intermediate check of mine compared against the pre-rebase base and appeared to
show them; retracted — they come from master's commits).

---

## What actually runs, and where

FACT (`git diff --stat 7a012aa4..HEAD`): 14 files, `Makefile` plus
`oracle/0010/model/{PROTECTED.md,wait_wake_ref.py}` plus `tests/rts_conc/*.py`.
`git diff --stat 7a012aa4 HEAD -- jvm` is **empty**: no new hook, no new field,
no change of any kind under `jvm/`. `advanceVirtual` does not appear anywhere in
`tests/` or in the new model; `grep -rn "subprocess\|java\|classpath"` over
`tests/rts_conc/` and `oracle/0010/model/` returns nothing.

So, to answer question 1 directly: `scheduler.py` controls interleavings of a
**Python model of the RTS**, not of the RTS. It registers one callback with
`WaitWakeRef.on_seam` and that callback is invoked from exactly two places,
`WaitWakeRef.park` and `WaitWakeRef.postToOwner`. The seam discipline itself is
clean — the assertion `assert name in self.SEAMS` at `scheduler.py:58` is real,
and no third seam exists. It is clean and it is vacuous, because the thing being
interleaved is the oracle.

---

## Findings

### H1-1 — CRITICAL — the harness executes no implementation; oracle and system under test are the same object

`tests/rts_conc/scheduler.py:11-14`, and identically at the head of
`scenarios.py`, `defects.py`, `test_invariants.py`, `test_failing_first.py`:

```python
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "oracle" / "0010" / "model"))

from wait_wake_ref import WaitWakeRef  # noqa: E402
```

Every test in the gate constructs a `WaitWakeRef`, calls methods on it, and then
calls `WaitWakeRef.check_all()` on the same instance. `check_all` is defined at
`oracle/0010/model/wait_wake_ref.py:622-624`. There is no second implementation
to compare against; `inclusion()` at `wait_wake_ref.py:632-642` is exercised only
as `inclusion(model.trace, model.trace)` (`test_invariants.py:42`), which is
reflexivity and is true for any input.

The module docstrings are candid about this. `defects.py:6-7`:

```python
Each injector breaks one invariant the W1.1 harness owns. Tests assert the
harness goes red. These are NOT production RTS runs; layer-2 against master is
W1.2+.
```

**Failure scenario.** W1.2 lands `postToOwner` in `jvm/rts`. `make check-rts-conc`
goes green in 8 ms without loading a single class W1.2 wrote. The gate that the
wave plan designates as the judge of W1.2..W1.8 cannot distinguish a correct
implementation from an empty one. Worse, it will be *cited* as having judged it:
the wave plan says "every later RTS slice is judged by this harness".

The wave plan names two seams, `park` and `postToOwner`, which are Java methods
on `Fiber` and `Capability` on master (`Fiber.park`, `Capability.drainInbox`,
`Waker.postToOwner`, `Blocker.cancel`). Instrumenting *those* — via a JVM
subprocess driven by a scripted schedule, using the already-existing
`TimerService.advanceVirtual` and `NioWait.signal`/`poll` ingress that the r3
protocol note (`WAIT-WAKE-PROTOCOL-OPTIONS-r3.md:128-130`) explicitly blesses —
is the deliverable. None of it is present.

- Confidence: **VERIFIED-BY-EXECUTION** (diff is empty under `jvm/`; the whole
  suite runs in 0.008 s, which is not a thread-bearing time).
- Fix: either re-scope W1.1 to "reference model only" with a separately committed
  wave-plan revision and a new WP for the harness, or add a layer-2 driver: a
  `--schedule` JSON consumed by a tiny Java main that exercises the SPIs under a
  deterministic single-carrier executor, with the Python side comparing the
  emitted trace to the model by `inclusion()`.
- Tests: one end-to-end test that fails when a known-broken RTS class is on the
  classpath.

---

### H1-2 — CRITICAL — the ADR 0013 / RC-4 plant is red because of a hard-coded coin flip, not because of ordering

`tests/rts_conc/memory_order.py:33-43`:

```python
def observe(cell: PubCell, *, allow_tear: bool, rng: random.Random) -> tuple[int, Any]:
    """Acquire-observe, or plain tear window when allow_tear=True."""
    if not allow_tear:
        return cell.state, cell.payload
    # Plain / reordered path: may observe state=1 with payload still None.
    if cell.state == 1 and cell.payload is None:
        return 1, None
    if cell.state == 1 and rng.random() < 0.35 and cell.payload is not None:
        # Simulate seeing an older payload after a torn write pair.
        return 1, None
    return cell.state, cell.payload
```

`PubCell.use_release` (`memory_order.py:24`) is written and never read. There is
no memory model. "Weakening the ordering primitive" is the boolean argument
`plain=True`, whose only effect is to enable the `rng.random() < 0.35` branch
above, which *returns a violation by construction*.

**The mutation the brief asked for, performed.** I exported the tree to
`/private/tmp/.../scratchpad/w11probe` and monkey-patched `observe` to remove
exactly that one fabricated line, leaving everything else identical:

```
gate numbers:
  plain=False plant=False n=500 -> 0
  plant=True             n=500 -> 500
  plain=True             n=800 -> 271        <- the READY note's "plain=271 plant=500"
  under_global_lock plant n=500 -> 0

mutation: neutralise ONLY the fabricated tear branch in observe()
  plain=True n=800 with fabrication removed -> 0   (test asserts > 0)

threads alive during litmus: 1 (main only == no real threads)
seeds (0..299) where the CORRECT arm reports forbidden>0: []
```

So `test_plain_weakening_goes_red` (`test_rc4_plant.py:23-30`), whose docstring
reads *"RC-4 mutation: replace release/acquire with plain → harness red"*, is
detecting the presence of a line of Python that simulates redness. `plant=True`
returns 500 out of 500 because `run_litmus:72-77` counts a forbidden outcome
unconditionally on that path — a tautology, not a measurement.

To the sub-questions: **no real threads are started** (verified: 1 live thread).
**Determinism/flakiness**: the counts are a seeded `random.Random` with no I/O,
so they are perfectly reproducible on a quiet or a loaded host — which is itself
the tell. A genuine RC-4 plant on real threads *would* be load-sensitive and
would need a repeat budget; this one cannot be, because it never races.

**Failure scenario.** W1.5 replaces `setRelease`/`getAcquire` in the wait/wake
publication path with plain field writes. `make check-rts-conc` stays green and
the project records RC-4 as discharged by a plant that never saw the change.

- Confidence: **VERIFIED-BY-EXECUTION**.
- Fix: delete `memory_order.py` and `test_rc4_plant.py`, or replace with a real
  JCStress-style or raw-`Thread` litmus against the actual publication class,
  with a documented repeat count and a recorded red run under the plain mutation.
- Tests: the plant must be run once with the production class and once with a
  locally weakened copy, and the weakened run must be recorded red.

The one honest piece here is `run_under_global_lock` and
`test_global_lock_hides_plant_not_accepted_as_rc4_proof`
(`test_rc4_plant.py:32-39`), which records that a global lock hides the plant.
The point is correct; the vehicle does not support it.

---

### H1-3 — CRITICAL — "failing-first" is circular for three ledger rows; the invariants do not detect them

`tests/rts_conc/test_failing_first.py:18-31` asserts only that *something*
raised `InvariantError` between `inject(model)` and `model.check_all(...)` — the
`try` block spans both:

```python
try:
    inject(model)
    model.check_all(fair=True)
except InvariantError:
    raised = True
```

Three fixtures raise `InvariantError` **themselves**, so `check_all` is never
reached. `defects.py:95-98` (R2-1), `defects.py:110-111` (CC-10),
`defects.py:122-123` (CC-4), e.g.:

```python
    if self.fibers[0].state == FiberState.BLOCKED:
        raise InvariantError(
            "inv 13 / R2-1: write to watched set member a left fiber BLOCKED"
        )
```

I instrumented the split (probe 1) and then re-ran the same defects *without*
the self-raise, asking whether `check_all` detects them (probe 2):

```
ledger  | inject_raises | check_all_detects
R3-1    | False         | True
CC-1    | False         | True
CC-6    | True (model _ready guard)  | -
CC-7    | True (model _ready guard)  | -
CC-5    | False         | True
RC-1    | False         | True
R2-1    | True (fixture's own raise) | -
CC-10   | True (fixture's own raise) | -
CC-4    | True (fixture's own raise) | -

with the self-raise removed:
R2-1   defect present (fiber left BLOCKED) -> NOT DETECTED
CC-10  defect present (fiber left BLOCKED) -> NOT DETECTED
CC-4   defect present (fiber left BLOCKED) -> DETECTED (inv 12)
CC-11  defect present (fiber left BLOCKED) -> NOT DETECTED
```

So **R2-1 and CC-10 are not detectable by any invariant this harness owns**, and
their green "failing-first" rows are self-fulfilling. CC-4 is genuinely detected,
so its self-raise is merely redundant. CC-6 and CC-7 raise from
`WaitWakeRef._ready` (`wait_wake_ref.py:310-314`), which is a real model guard,
though the fixtures reach it by calling the private `_ready` directly rather than
through a scenario.

- Confidence: **VERIFIED-BY-EXECUTION**.
- Fix: forbid `raise InvariantError` inside `defects.py`; split the test so
  `inject` runs outside the `try` and only `check_all` is guarded; then fix the
  invariants (H1-4) so R2-1 / CC-10 / CC-11 are actually caught.

---

### H1-4 — HIGH — the liveness invariant is vacuous for STM, NIO and timers

`oracle/0010/model/wait_wake_ref.py:603-620`:

```python
    def _condition_holds(self, f: Fiber) -> bool:
        ...
        if k == EdgeKind.NIO:
            return False  # only signal/close satisfy
        ...
        if k == EdgeKind.STM:
            return False
        return False
```

`check_liveness` (`wait_wake_ref.py:587-601`) raises only when
`_condition_holds` is true. For three of the six `EdgeKind` members — `NIO`,
`STM`, and `TIMER` (which falls through to the final `return False`) — it is
false unconditionally. A fiber parked on any of those can be stranded forever
and the harness reports green. That is the direct cause of H1-3's R2-1 / CC-10 /
CC-11 misses.

The wave plan's wording is "every parked fiber whose condition holds becomes
READY within the **stated bound** under a fair schedule". There is no bound: the
check is at quiescence after `drain_all()`. The fairness assumption is a keyword
argument `fair=True` and a docstring, which is weaker than WE-13 asked for but
is at least present.

- Confidence: **VERIFIED-BY-EXECUTION**.
- Fix: implement the conditions — STM: any watched TVar's value differs from the
  value read in the retry's read set; NIO: an unconsumed readiness token or a
  closed fd; TIMER: virtual now past the deadline. Add a negative test per
  condition that fails before the fix.

---

### H1-5 — HIGH — ledger coverage is 9 ids of 68, and none of them is run against master

`goals/0023-unify-rts-wait-wake-ownership.md` names ids CC-1..CC-20,
R2-1..R2-12, R3-1..R3-14, RC-1..RC-22 — sixty-eight distinct ids.
`defects.py:132-145` (`LEDGER_DEFECTS`) has twelve keys, of which nine are
ledger ids (`R3-1`, `CC-1`, `CC-6`, `CC-7`, `CC-5`, `RC-1`, `R2-1`, `CC-10`,
`CC-4`) and three are not (`inv6`, `inv1-null`, `inv7`). Two functions are
reused for two keys each, so ten distinct injectors back twelve rows.

The wave plan text is "**Failing-first against master for every ledger ID**".
Neither half holds: not every id, and not against master — `defects.py:6-7` says
so in its own words. The r2 review already flagged this shape as **WE-14**
("11 rows against ~40 in-scope ledger ids"); the branch reproduces it at nine.

Per-defect walk-through the brief asked for:

| id | scenario encoded? | detected by an invariant? | evidence |
|---|---|---|---|
| R2-1 multi-TVar retry lost watch | yes (`defects.py:84`, `scenarios.py:98`) | **NO** — fixture self-raises | probe 2 |
| R2-2 timeout cancels a legitimate wait | **no** — no timer in the model | n/a | probe 5 |
| R3-1 MVar put value clobbered/duplicated | yes (`defects.py:26`) | **yes**, inv 1 conservation | probe 1 |
| R3-2 timer fire clears blockedOn of MVar waiter | **no** — no timer | n/a | probe 5 |
| R3-3 STM watches survive a timeout | **no** — no timer | n/a | probe 5 |
| R3-5 multi-waiter ApStack | **no** — no ApStack/resume-stack concept | n/a | reading |
| R3-8 killed throwTo sender readied when DONE | partial — CC-4 shape only; no "sender killed" state | yes for the CC-4 shape | probe 2 |
| CC-4 ackThrowers empty | yes (`defects.py:114`) | **yes**, inv 12 | probe 2 |
| CC-5 thunk publish never readies | yes (`defects.py:56`) | **yes**, inv 12 blackhole | probe 1 |
| CC-10 NIO one wake for two signals | yes (`defects.py:101`) | **NO** — fixture self-raises | probe 2 |
| CC-11 close strands waiters | **no fixture** | **NO** | probe 2 |
| CC-12 state before payload | only the fake plant (H1-2) | **NO** — unobservable in a Python model | H1-2 |

- Confidence: **VERIFIED-BY-EXECUTION** for the "detected?" column;
  **CONFIRMED-BY-READING** for the "encoded?" column.

---

### H1-6 — HIGH — no timers and no masks, so a third of the protocol is unrepresentable

Probe 5:

```
EdgeKind members: ['MVAR', 'STM', 'TIMER', 'NIO', 'THROWTO', 'BLACKHOLE']
any timer API: NONE
any mask API:  NONE
```

`EdgeKind.TIMER` is declared and never constructed. There is no `delay`, no
virtual clock, no `advanceVirtual` bridge, and no masking state on `Fiber`
(`wait_wake_ref.py:74-86`). The brief requires "throwTo synchronous semantics
with masks" and "timers as GHC does them". Neither exists, which is why R2-2,
R3-2 and R3-3 have no home (H1-5). The r3 protocol note specifically told the WP
that `TimerService.advanceVirtual` already exists in production and is ingress
the harness may drive; the branch neither uses it nor says why not.

- Confidence: **VERIFIED-BY-EXECUTION**.

---

### H1-7 — MEDIUM — MVar reader priority is absent and MVar FIFO order is never asserted

The wave plan names "MVar FIFO **and reader priority**" as a required invariant.
`MVar.read_q` exists (`wait_wake_ref.py:94`) and is referenced eight times, but
**nothing ever appends to it** (probe 5: `appends to read_q: 0`). There is no
`mvar_read` / `readMVar` operation on the model at all, so reader priority is
dead code.

Worse, the one place a reader would matter is wrong. `mvar_put`'s hand-off
branch, `wait_wake_ref.py:374-380`:

```python
            if mv.take_q:
                tid = mv.take_q.pop(0)
                t = self.fibers[tid]
                assert t.state == FiberState.BLOCKED
                # FIFO hand-off: payload travels in the message (Option 4).
                self.in_flight.append(value)
                tok = t.token
                # Drain readQ on transition toward empty→handed (inv 8 partial).
                mv.read_q.clear()
```

`read_q` is *cleared without waking anyone*. GHC's `stg_putMVarzh` walks the
blocked queue and serves every reader with the value **before** the first taker
consumes it. Here readers would be silently discarded, and `_condition_holds`
for `MVAR` (`wait_wake_ref.py:606-608`) returns `mv.cell is not None or
bool(mv.put_q)` — both false after a hand-off — so the strand would also be
invisible to inv 12. The bug is currently unreachable only because no reader can
be enqueued.

Separately, `check_safety` (`wait_wake_ref.py:534-585`) contains **no ordering
assertion** for `take_q` or `put_q`. The only order-sensitive line in it is the
lock-order counter. The sole FIFO-flavoured assertion in the suite is
`test_invariants.py:26`:

```python
        self.assertEqual(sorted(model.take_values), [100, 200])
```

`sorted(...)` destroys exactly the information FIFO is about.

- Confidence: **VERIFIED-BY-EXECUTION** (probe 5) and **CONFIRMED-BY-READING**.
- Fix: add `mvar_read`; serve all readers before the taker on put; assert
  `take_values` equals the put order per MVar, unsorted; add a negative test
  where a LIFO hand-off must fail.

---

### H1-8 — MEDIUM — "exactly-once throwTo ack" is unfalsifiable, and the ack is recorded on the wrong fiber

`wait_wake_ref.py:580-582` checks `len(f.throwto_acks) > 1`. But every writer
guards with `if ack not in f.throwto_acks` (`wait_wake_ref.py:272-273`,
`288-289`), so a duplicate can never be appended by the model's own code. Probe 3
drove two distinct senders throwing to one target:

```
target throwto_acks after TWO deliveries: ['delivered']
inv7: NOT triggered (dedup by `if ack not in acks` makes it unfalsifiable)
```

The only way to make inv 7 fire is the fixture at `defects.py:126-129`, which
appends `["delivered", "delivered"]` by hand. That is not a test of exactly-once.

The modelling is also off: `throwto_acks` lives on the **target** Fiber
(`wait_wake_ref.py:84`), so it is a per-target set of distinct ack *strings*,
not a per-sender count. Exactly-once is a property of each (sender, target)
delivery. With two senders the model records one ack and both senders are readied
by `_ready_throwto_senders` (`wait_wake_ref.py:294-305`), which is right by
accident — the invariant that is supposed to police it cannot see the pair.

- Confidence: **VERIFIED-BY-EXECUTION**.
- Fix: record acks per (sender, target, token); assert each sender is acked
  exactly once; add a negative fixture that double-acks one sender through the
  normal message path.

---

### H1-9 — MEDIUM — the "third layer" is unwired: the lock-order checker is dead code and `ready_under_lock` is never asserted

`tests/rts_conc/lock_order.py` defines `LockOrderChecker` with `acquire`,
`release`, `note_ready`, `note_post_to_owner`. Probe 5:

```
lock_order.LockOrderChecker referenced by the model or any scenario? False | by scenarios/scheduler: False
```

`LockOrderChecker` is imported by exactly one file, `test_lock_order.py`, which
tests the checker against three hand-written calls. It is never fed an
acquisition order from anything. Answering question 6 directly: it checks a
**static rule** (increasing lock id, no re-entry) against **hand-written input**
— neither a static analysis of the RTS nor observed runtime order.

The model has its own parallel, and equally unwired, bookkeeping. `_ready`
increments `ready_under_lock` (`wait_wake_ref.py:308-309`), which is the WE-11
property "ready and postToOwner are not invoked while an object lock is held".
Probe 5:

```
ready_under_lock counter after mvar_2x2 = 0
referenced by check_safety/check_liveness? False
```

It is collected and thrown away. `check_safety` asserts only
`lock_order_violations` (`wait_wake_ref.py:584-585`), and `acquire`
(`wait_wake_ref.py:180-185`) counts a violation only on a strictly *decreasing*
id, so acquiring the same id twice — the re-entry case `LockOrderChecker` does
catch — is silently allowed by the model.

- Confidence: **VERIFIED-BY-EXECUTION**.
- Fix: route the model's `acquire`/`release`/`_ready`/`postToOwner` through the
  `LockOrderChecker` instance, and assert `ok()` in `check_safety`. Add a
  scenario that posts while holding a lock and must go red.

---

### H1-10 — MEDIUM — the exploration is one to three distinct interleavings per scenario

Question 3, answered by counting rather than by reading the claim. Probe 3 ran
each scenario under 200 seeds:

```
mvar_2x2             distinct traces over 200 seeds =  3   distinct preemption-point sets = 11
throwto_blocked      distinct traces over 200 seeds =  1   distinct preemption-point sets =  7
two_bh_waiters       distinct traces over 200 seeds =  3   distinct preemption-point sets = 11
nio_close_two        distinct traces over 200 seeds =  3   distinct preemption-point sets = 11
stm_retry_two_tvars  distinct traces over 200 seeds =  1   distinct preemption-point sets =  4
nio_two_signals      distinct traces over 200 seeds =  3   distinct preemption-point sets = 11
```

Eleven distinct schedules collapse to three distinct behaviours; two scenarios
are fully deterministic regardless of seed. The reason is structural: the
scenarios in `scenarios.py` are straight-line scripts that call `model.drain_all()`
themselves (`scenarios.py:34, 56, 74, 91, 105, 121`) and ignore their `_sched`
argument entirely, and both `finish_fair` (`scheduler.py:89-95`) and
`check_liveness(fair=True)` (`wait_wake_ref.py:590-591`) drain again — so
whatever the preemption hook reordered is re-converged before any check.

**Schedules actually run in the gate**: six scenarios × one bounded schedule in
`test_reference_model.test_every_fixed_scenario_passes_invariants`, one seeded
plus one replay in `test_seeded_exploration_and_replay`, and four single fixed
schedules in `test_invariants` — twelve schedule executions in total. The bound
is `preemption_bound=2` everywhere (`scheduler.py:36`, "Bound starts at 2"); the
time budget in the gate is unstated, and the whole suite finishes in **0.008 s**.
Replay does work: `test_reference_model.py:35-39` compares the trace label
sequence and it matches, and probe 3 confirms a hand-written schedule can change
the trace (two distinct traces over eight hand-written schedules). So the replay
mechanism is sound; there is just almost nothing to replay.

- Confidence: **VERIFIED-BY-EXECUTION**.

---

### H1-11 — LOW — `Makefile` is coordinator-owned and the edit is not recorded

`docs/roadmap/FILE-OWNERSHIP.md:13` reserves "root `flake.nix`, `flake.lock`,
`Makefile` after Goal 0000 unless explicitly leased". The wave plan permits a WP
to add its own module gate target if recorded; I found no record — the W0.3
follow-up ledger at
`oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md` has no
`rts-conc` / `W1.1` row (grep returns only an unrelated `W1.10` line).
The edit itself is mechanical and benign (see the rebase addendum).

- Confidence: **CONFIRMED-BY-READING**.
- Fix: one line in the follow-up ledger, or an explicit lease note in the goal.

---

### H1-12 — MEDIUM — `oracle/0010/model/` is declared protected but nothing enforces it

`goals/0023-unify-rts-wait-wake-ownership.md:52` names
`oracle/0010/model/wait_wake_ref.py` as coordinator-owned under INV-TEST-001, and
the branch adds `oracle/0010/model/PROTECTED.md` saying so. But:

- `scripts/agent_leases.py:148` `PROTECTED_PREFIXES` does **not** contain
  `oracle/0010/model/`. The derived entries at `agent_leases.py:142-144` are
  `oracle/{gid}/evidence/` and `docs/testing/GOAL-{gid}-FREEZE.md` only — so
  `oracle/0010/evidence/` is denied to leased agents and `oracle/0010/model/` is
  **not**. `scripts/run_agent.py:295` builds its denylist from the same tuple.
- `docs/roadmap/FILE-OWNERSHIP.md:17` lists the protected oracle surfaces and
  does not mention it either.
- There is no digest/checksum test asserting the model is unchanged by
  implementation commits.

So a W1.2..W1.8 subagent can be leased write access to the oracle it is judged
by. `PROTECTED.md` is a sign on a door with no lock. This is precisely the
2026-09-05 review-696 finding-12 pattern quoted in the comment block at
`agent_leases.py:170-176`.

- Confidence: **CONFIRMED-BY-READING**.
- Fix: add `"oracle/0010/model/"` to `PROTECTED_PREFIXES` and a row to
  `FILE-OWNERSHIP.md`; add a test that pins the model's SHA-256 and fails when an
  implementation commit changes it. (`PROTECTED_PREFIXES` lives in a
  coordinator-owned script, so this is a coordinator edit, not a W1.1 one.)

---

### H1-13 — LOW — `unittest discover` on an empty directory is silently green

`Makefile:203`:

```make
	@$(PYTHON) -m unittest discover -s tests/rts_conc -v
```

If `tests/rts_conc/` were emptied, renamed, or its imports broken in a way that
discovery swallows, `unittest discover` exits 0 with "Ran 0 tests". Every other
`discover` target in the Makefile shares the shape, so this is a pre-existing
project pattern rather than a W1.1 regression — but given that this gate is the
designated judge of eight later WPs, a floor assertion is cheap.

- Confidence: **CONFIRMED-BY-READING**.
- Fix: assert a minimum test count in the recipe, or add a self-test that
  enumerates the expected suite names.

---

### H1-14 — LOW — `check_liveness` mutates the model it is checking

`wait_wake_ref.py:587-591`:

```python
    def check_liveness(self, fair: bool = True) -> None:
        """Inv 12 at quiescence; fair-schedule strengthening when fair=True."""
        # Drain remaining messages first under fair assumption.
        if fair:
            self.drain_all()
```

A check that advances the system it checks cannot be run twice, cannot be run at
an intermediate point without changing the outcome, and can itself raise from
`_ready` (`wait_wake_ref.py:312, 314`) — so an invariant failure surfaces as a
`_ready` exception from inside a checker rather than as a check result. Make the
fair drain an explicit step the caller performs (`finish_fair` already exists for
this) and leave the checker pure.

- Confidence: **CONFIRMED-BY-READING**.

---

## Question-by-question summary

| # | Question | Answer |
|---|---|---|
| 1 | Seams park/postToOwner only? Drives Java or Python? | Seams are correctly and exclusively `park`/`postToOwner` (`scheduler.py:38,58`). It drives a **Python model**, not the Java RTS. No `jvm/` change; no `advanceVirtual`; no subprocess. |
| 2 | Reference model independent, or mirrors the Java? | Neither mirrors nor validates: it is a standalone sequential spec, but it is also the SUT (H1-1). MVar reader priority absent (H1-7), throwTo masks absent (H1-6), timers absent (H1-6), black-hole waiters correct. Protected by prose only, no mechanical guard (H1-12). |
| 3 | Bounded preemption? seeded replay? how many schedules? | Bound 2, seeded random, replay all present and working. **Twelve** schedule executions in the gate; 1–3 distinct behaviours per scenario over 200 seeds; 0.008 s wall (H1-10). |
| 4 | Invariants; liveness; per-defect | Inv 1,2,3,4,5,6,7 + lock-order counter (safety) and inv 12 (liveness). Liveness vacuous for STM/NIO/TIMER (H1-4). Per-defect table in H1-5. No failing-first run against master at all. |
| 5 | RC-4 plant | No real threads; red by a hard-coded coin flip; goes green when that one line is removed; deterministic, hence never load-sensitive (H1-2). |
| 6 | Lock order | Static rule (increasing id, no re-entry) over hand-written input; unwired from the model (H1-9). No production instrumentation, so no hook violation. |
| 7 | Gate | 15 tests, all distinct behaviours, no loop padding; 0.008 s; reachable from `check` via `CHECKS` and the `check` recipe. W1.1 did edit the coordinator-owned Makefile, unrecorded (H1-11). No `test_java_test_classes_are_gated` / `gate_covers_all_suites` module exists in this tree to re-run. |
| 8 | Metadata | Clean: authorship, SPDX, no MANIFEST/protected touch, no `jvm/` so no trailer needed. New protected path not registered (H1-12). |

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on both commits | **PASS** — `de6e1340`, `8f887eeb`; grep for `co-authored`/`generated by`/`cursoragent`/`claude` over both messages: none |
| (b) no touch of MANIFEST.json, SHA256SUMS, `goals/`, `state/`, `docs/adr/`, `*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** at `7a012aa4..HEAD` (an earlier apparent hit came from comparing against the pre-rebase base; retracted) |
| (c) SPDX on every new `.py` / `.md` | **PASS** — 12 new files, all carry `SPDX-License-Identifier: Apache-2.0` in the first three lines, including `PROTECTED.md` |
| (d) new test module run by a target reachable from `check`; no silent skip | **PASS** for reachability (`CHECKS` and `check` both gained `rts-wait-litmus`). **LOW concern** H1-13 on empty-discovery greenness |
| (e) no test hooks in production classes; case counts distinct | **PASS** — no `jvm/` change at all; 15 tests are 15 distinct behaviours, no loop padding |
| (f) small, coherent, buildable, one concern each | **PASS** — commit 1 the model, commit 2 the harness plus wiring |
| (g) `Goal-0005-Category:` trailer on `jvm/rts`/`jvm/compiler` commits | **N/A** — no `jvm/` files touched |
| (h) no absolute machine paths or secrets in committed evidence | **PASS** — all paths are repo-relative via `Path(__file__).resolve().parents[2]` |
| (i) stayed inside the W1.1 allowlist; did not do another WP's work | **PASS on scope** (only its own two directories plus the gate line). **H1-11** on the coordinator-owned `Makefile` being edited without a recorded lease |

---

## Tests run

All from the worktree, read-only, after reading the sources.

| Command | Result |
|---|---|
| `timeout 900 nix develop --command python -m unittest discover -s tests/rts_conc -v` (pre-rebase HEAD) | **Ran 15 tests in 0.012s — OK** |
| `timeout 900 nix develop --command python -m unittest discover -s tests/rts_conc` (rebased tip `8f887eeb`) | **Ran 15 tests in 0.008s — OK** |
| `make -n check-rts-conc` | prints `python3 -m unittest discover -s tests/rts_conc -v` |

Probes, run against a `git archive` export in the scratch directory (no
repository tree was modified):

| Probe | Purpose | Result |
|---|---|---|
| `probe1.py` | split "fixture raised" from "check_all detected" | 5 of 12 rows raise before `check_all`; table in H1-3 |
| `probe2.py` | do the invariants detect R2-1 / CC-10 / CC-4 / CC-11 without the self-raise | R2-1 NOT DETECTED, CC-10 NOT DETECTED, CC-11 NOT DETECTED, CC-4 detected |
| `probe3.py` | count distinct schedules and behaviours | 1–3 distinct traces per scenario over 200 seeds; 12 schedule runs in the gate |
| `probe4.py` | the RC-4 mutation the brief asked for | removing one fabricated line makes the "plain weakening" arm return 0; 1 live thread throughout |
| `probe5.py` | reader priority, FIFO, inv 7, `ready_under_lock`, timers, masks | `read_q` never appended; inv 7 unfalsifiable; `ready_under_lock` unasserted; no timer or mask API |

---

## Closing note

The seam discipline, the replay machinery, the commit hygiene and the SPDX /
attribution metadata are all genuinely clean, and the `run_under_global_lock`
control shows the author understood the RC-4 objection. The problem is not care;
it is that the WP built layer 1 (a reference model) and labelled it layers 1–3.
Integrating it as "the harness that judges W1.2..W1.8" would put a green gate in
front of eight unverified work packages — the exact failure mode INV-TEST-003
exists to prevent, arriving from the unusual direction of an oracle that is
incapable of going red.
