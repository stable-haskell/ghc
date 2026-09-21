<!-- SPDX-License-Identifier: Apache-2.0 -->
# Independent design review — `coord/tasks/W1.1-DESIGN.md`

- Target: `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/coord/tasks/W1.1-DESIGN.md` (229 lines)
- Reviewer: fresh read-only adversarial DESIGN reviewer, prefix **WD1**. No prior context.
- Method: read-only. Read the design, both DNI reviews (`W1.1-REVIEW.md`, `W1.1-R2-REVIEW.md`),
  both coordinator verdicts, Goal 0023, the W0.7 freeze, the wave plan §4 and its W1.1–W1.8
  text, the protected model, the second wait/wake design review (WE-11..WE-14 and the
  per-defect walk-through), master's `jvm/rts/src/ghcjvm/rts/**`, the `agent/grok/w1.2-ownership-r2`
  tip `c9bb75b3` (`HarnessSeamDriver.java`, `Scheduler.java`, `Capability.java`, `Dispatcher.java`,
  `Fiber.java`), and the pinned GHC `rts/PrimOps.cmm`. No repository tree was written; no build,
  no gate, no git mutation. All code claims below are **CONFIRMED-BY-READING** at the named
  path and revision unless marked otherwise.
- Labels: **FACT** = measured/quoted from an artifact; **INFERENCE** = my reasoning from facts;
  **JUDGEMENT** = a call the operator may make differently.

---

## VERDICT

**NOT ACCEPTABLE** as the basis for a W1.1-r3 implementation task.

The verdict `coord/verdicts/W1.1-fcf6c28f.md` set this document five questions:

> what runs where, how a schedule decision reaches the production dispatcher, what the oracle
> is and how a trace is checked against it, how exploration is bounded and replayed, and which
> invariant catches which ledger id.

Three of the five are unanswered, including the central one.

| Verdict question | Answered? |
|---|---|
| What runs where | **Partially** — §3 offers A and C, which are not alternatives (WD1-1); the package the harness lives in, which decides whether the seam surface exists at all, is never named (WD1-3) |
| How a schedule decision reaches the production dispatcher | **No** — §3/§4 give no mechanism for choosing which fiber runs, and §4's one concrete claim ("harness chooses drain order/timing") is false on the tip it targets (WD1-4) |
| What the oracle is, and how a trace is checked against it | **Named, but unsound** — the relation §5 names (`inclusion`) is an order-insensitive multiset subset and cannot go red for under-delivery or for any ordering defect (WD1-6); the trace vocabulary is undefined; the GHC citation plan for the oracle revision is factually wrong about MVar (WD1-5) |
| How exploration is bounded and replayed | **No** — §6 lists required properties and defers every number to the reviewer ("state the floor in the chosen option") (WD1-8) |
| Which invariant catches which ledger id | **No** — §7 is 8 rows, of which 1 is a Goal 0023 ledger id; most of the wave plan's required invariants are absent (WD1-9) |

This is **not** a repeat of the two implementation failures — the document diagnoses both
correctly and its process spine is sound. §1 (why W1.1 is stopped), §2 (salvage), §8.1–§8.3
(invariants are the gate, failing-first is evidence, the gate stays green when ownership
improves), §9, §10 and §11 survive review and should be carried into a design-r2 unchanged or
nearly so. The parts that must be re-authored are **§3, §4, §5, §6, §7 and §8.4–§8.6**, i.e.
every section that an implementer would actually build from.

The revisions in WD1-5, WD1-6, WD1-8, WD1-9, WD1-11 and WD1-13 are precise enough for a
coordinator to check without another full review. The revisions in **WD1-1, WD1-2, WD1-3 and
WD1-4 are new architecture content** — they require the design to choose and specify a dispatch
architecture that is not currently on the page. Given that the STOP condition here was *two
implementation attempts failing for one architectural reason*, new architecture content should
be reviewed before an implementer receives it. Hence NOT ACCEPTABLE rather than ACCEPTABLE
AFTER REVISIONS: the right next artifact is **W1.1-DESIGN-r2**, not W1.1-r3.

**JUDGEMENT.** A design-r2 is a short job. Roughly half the document is already right, and
WD1-1..WD1-4 converge on one concrete architecture, specified below.

---

## RECOMMENDED OPTION

**Neither A nor C as written. Option A′ — "owner-step driver": a test class in package
`ghcjvm.rts` that sequences production `Scheduler`/`Capability`/`Dispatcher` phase methods,
with `Scheduler.step()` decomposed (by W1.2, in production) into the phases it already
performs, so the harness calls exactly the methods `step()` calls, in a schedule-chosen order.**

### Why this is the only shape that meets the brief's own criterion

The brief asks which option "lets the SAME binary run in production and under the harness with
only the schedule decisions injected". Neither A nor C does, because of four FACTs:

1. **FACT** — `Scheduler` is `public final class Scheduler` (master
   `jvm/rts/src/ghcjvm/rts/Scheduler.java:14`; on `c9bb75b3`, `public final class Scheduler
   implements Waker`, `:18`). There is no test subclass.
2. **FACT** — `Capability.runq` is package-private: `final ArrayDeque<Fiber> runq`
   (`Capability.java:9`); on `c9bb75b3` the inbox is too (`final ArrayDeque<Message> inbox`).
   A harness under `jvm/rts/test/ghcjvm/rts/conc/` — the package the r2 attempt used, per the
   joint contract's file split — cannot see either.
3. **FACT** — `Scheduler.step()` is the only public dispatch entry, and it chooses the fiber
   itself: round-robin over `caps` via the private field `rr`, then `c.runq.pollFirst()`. A
   harness calling `step()` injects no schedule decision at all.
4. **FACT** — `Dispatcher.run(Fiber)` is `public static`, and `Fiber.park`,
   `Waker.postToOwner`, `Capability.drainInbox` and `Scheduler.pollIngress` are public.

So the harness can reach *park*, *post*, *drain*, *ingress* and *run one fiber* — but it cannot
reach *"take this specific fiber off that capability's run queue"*, and it cannot observe the
run queue. That single missing phase is why the r2 attempt kept its own `posted` audit queue
and why its `DONE` invariant read harness bookkeeping instead of RTS state (H1R-4). Option A as
written ("a test-only driver under `jvm/rts/test/.../conc/`") reproduces exactly the conditions
that produced that defect.

### What A′ requires, concretely

- **Package.** The harness driver lives in `jvm/rts/test/ghcjvm/rts/` (package `ghcjvm.rts`),
  not `.../conc/`. Package-private access to `runq`, `inbox`, `waitEpoch`, `wakeCredits`,
  `drainOwnerInbox`, `applyInboxMessage` is how it observes **RTS state** rather than its own
  bookkeeping. A same-package test class is not a hook under WE-17, whose property is
  structural: *no production class has a mutable static, or a public mutable instance field,
  whose only writer is a test* (wave plan §4). No such field is added.
- **Production decomposition (W1.2's file, not W1.1's).** `step()` is re-expressed as its
  existing phases, each a named package-private method: `pollIngress()` (already public),
  `drainOwnerInbox(Capability)` (already exists on `c9bb75b3`, `Scheduler.java:298`),
  `takeNext(Capability)` (the `runq.pollFirst()` under `RtsLock.LOCK`), `resumeStm(Fiber)`
  (the `Stm.resumeIfPending` arm), `runOne(Capability, Fiber)` (`Dispatcher.run` plus the five
  status arms including `f.state = DONE` and `ackThrowers`). **`step()` itself must be rewritten
  to call them**, so production is the primary caller.
- **Freeze.** This is permitted without an ADR. **FACT** — the W0.7 freeze inventory
  (`docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md` §2) lists `Stack`, `ResumePoint`,
  `ReEnter`, `Blocker`, `CancelResult`, `Interruptibility`, `Waker`, `Message*`, `FiberState`,
  `Fiber.park`, `Info.reEnter()`, `RtsLock.LOCK`, `Capability.drainInbox`. `Scheduler` is not in
  it, and §1 puts "Scheduler inbox apply" explicitly **out of scope** of the freeze — it is
  Goal 0023's work. The mechanical pin `RtsIfaceCheck.IFACE_INVENTORY_PIN` covers the listed SPI
  signatures; package-private phase methods on `Scheduler` do not touch it.
- **Schedule injection.** The driver holds a `Schedule` object asked "which alternative now?"
  at each decision point, and appends the answer to a decision log. Production asks nothing:
  the production implementations do not consult a test scheduler (the property the second
  design review called "the right answer to R2-9 and R3-13").

### The strongest objection to my own recommendation

**The line between "a refactor that makes existing phases callable" and "a production surface
that exists only for a test" is a judgement, not a rule, and A′ sits on it.** WE-17 forbids a
mutable static or public mutable instance field whose only writer is a test. A package-private
method is neither, so A′ passes the letter. But if W1.2 extracts `takeNext`/`runOne` *because
W1.1 asked for them*, production has grown a surface whose only non-`step()` caller is a test —
which is WE-17's spirit. Two mitigations, both of which the design must adopt and state:

1. `step()` must be rewritten in terms of the extracted phases, so deleting or breaking a phase
   breaks production, not only the harness. A phase that `step()` does not call is a hook.
2. The phases stay package-private; no public API grows; `RtsIfaceCheck`'s fingerprint is
   unchanged and must be shown unchanged in the r3 evidence.

**Residual, stated honestly:** if the W1.2-r3 reviewer judges the decomposition to be a hook
anyway, this is an operator/ADR question, not something a subagent resolves. The design must
name that residual rather than assume the answer. A second, real cost: A′ puts W1.1 back on
W1.2's critical path for a *production* change, days after the governor separated them. I still
prefer it, because the alternative (Option A as written) delivers a harness that tests a copy of
the dispatcher (WD1-2), and a copy that passes proves nothing about the product.

### Why B stays out, and why C is not an option

**B is correctly rejected, but for a slightly wrong reason.** §3 says B needs "an ADR [to] amend
the W0.7 freeze". **FACT:** a dispatch-policy interface on `Scheduler` would not amend the
freeze, because `Scheduler` is not in the freeze inventory. The real objection to B is WE-17 and
the joint contract's "No new production 'dispatch policy' interface beyond what the freeze
already has" — a *policy* interface is a production abstraction whose only implementor in
production is the default, and whose reason to exist is the test. That objection stands on its
own and is stronger than the freeze argument. Fix the reason; keep the conclusion.

**C is not an alternative to A.** See WD1-1: it differs from A only in where the oracle and the
reporting live, which is an orthogonal axis. My recommendation on that axis: **keep the Python
model as the oracle and emit comparable traces from Java** — which is what §3's own Option C
"Cons" bullet concludes. That is right, and it should be stated as a decision rather than as a
con of a rejected option.

---

## FINDINGS

### WD1-1 — CRITICAL — A and C are not alternatives; the document forces a choice on a false axis and omits the only option meeting its own criterion

> **Option C — Pure Java schedule enumerator + thin Python reporter**
> Same as A, but schedule generation and invariant checks live entirely in Java; Python only
> aggregates / compares digests to the model.
> …
> **Design review must pick A or C (or a hybrid).** B is out of scope without ADR.

(§3, lines 81–91.)

**The gap.** C is defined as "same as A, but…" — it differs from A only in the *language and
location of the oracle and the report*. Both leave the load-bearing question untouched: who owns
the capability loop, and how does the harness choose which fiber runs. A reviewer who "picks A"
and a reviewer who "picks C" hand an implementer the same unanswered question, which is the
question that killed r2. The two axes are:

| Axis | Alternatives | Answered by the document? |
|---|---|---|
| Where dispatch decisions are made | test-owned loop / production policy interface / **owner-step driver over production phases** | A and B only; the third is absent |
| Where the oracle and reporting live | Python model as oracle + Java traces / all-Java + Python aggregation | A vs C, and the answer is already in C's own Cons bullet |

**Required revision.** Split §3 into two decisions. On the dispatch axis, add and evaluate
Option A′ (owner-step driver, above), with the four FACTs about `final Scheduler`,
package-private `runq`, `step()`'s self-chosen fiber, and `public static Dispatcher.run` as the
evidence that A and B are the only ones currently on the page and that neither is right. On the
oracle axis, record C's Cons bullet as the decision.

---

### WD1-2 — CRITICAL — Option A's "test-owned capability loop" replicates production dispatch, so the harness would test a copy

> ### Option A — Test-owned capability loop (preferred sketch)
> **HYPOTHESIS:** A test-only driver under `jvm/rts/test/.../conc/` owns the schedule: it calls
> production `Fiber.park` and `Waker.postToOwner`, and calls **owner-only**
> `Capability.drainInbox()` at harness-chosen points. Production `Scheduler.step()` is not the
> schedule oracle.

(§3, lines 61–68.)

**The gap.** "Production `Scheduler.step()` is not the schedule oracle" is right. "A test-owned
capability loop" is the wrong conclusion from it. **FACT** — `Scheduler.step()` on `c9bb75b3`
performs six responsibilities in one method: `pollIngress()`; `drainOwnerInbox(c)`;
`runq.pollFirst()` under `RtsLock.LOCK`; `Stm.resumeIfPending(f)` with its RETRY/COMMITTED/
ABORTED arms; `Dispatcher.run(f)`; and five status arms, of which the DONE and FAULT arms write
`f.state = FiberState.DONE` under the lock and call `ackThrowers(f, "dead")`.

A test-owned loop must re-implement responsibilities 1, 3, 4 and 6. Two of the ledger ids the
harness exists to judge live in exactly that code:

- **CC-4** — "Master `ackThrowers` is an empty loop" (Goal 0023 ledger). `ackThrowers` is called
  from the DONE/FAULT arms. A test-owned loop that calls `ackThrowers` itself is asserting
  against its own call, not against the product's; a test-owned loop that *forgets* to call it
  makes CC-4 unobservable.
- **R2-6** — `atomicallyValue` reruns inside the retry bound; the STM resume ingress is
  responsibility 4.

**FACT** — this is not hypothetical: the r2 attempt's `DONE` invariant read
`ControlledScheduler.posted`, the harness's own counter, and H1R-4 measured it structurally
unfalsifiable on any tree with a production `Waker`.

**Required revision.** Replace the "test-owned loop" wording with a **table: harness step →
production method it calls**, one row per decision point, naming the method and file on the
ownership tip. Add the rule: *the harness re-implements no `step()` responsibility; if a phase is
not callable, the fix is to make production call it by name, not to copy it.*

---

### WD1-3 — CRITICAL — the design never names the harness's package, and never names `HarnessSeamDriver`, although the joint contract already promised W1.1 would extend it

> | Seam | Production owner | Who decides *when* in harness mode |
> …
> No mutable production test hooks (WE-17). Interleaving of park/postToOwner happens only in the
> test tree.

(§4, lines 97–105.) And §9: "**W1.2-r2** stands on its own real-thread / mutation tests for now".

**The gap, part 1 — the package decides whether the seam surface exists.** §3 places the driver
"under `jvm/rts/test/.../conc/`". **FACT** — that is package `ghcjvm.rts.conc`, from which
`Capability.runq`, `Capability.inbox`, `Scheduler.drainOwnerInbox`,
`Scheduler.applyInboxMessage`, `Fiber.waitEpoch` and `Fiber.wakeCredits` are all invisible.
Every invariant about run-queue membership ("no fiber on a run queue twice", wave plan) and
every invariant about undrained wakes at quiescence then has to be asserted against something
other than RTS state — which is H1R-4's defect, reproduced by construction.

**The gap, part 2 — `HarnessSeamDriver` is not named.** **FACT** — the joint contract
(`W1.1-W1.2-JOINT-CONTRACT.md:48`) says W1.2-r2 may land "a **minimal**
`jvm/rts/test/.../HarnessSeamDriver.java` scaffold that W1.1-r2 then replaces/extends". It
exists on `c9bb75b3` at `jvm/rts/test/ghcjvm/rts/HarnessSeamDriver.java`, 128 lines, and it is
in package `ghcjvm.rts` — it reads production state directly:

```java
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.pollFirst();
    }
    int first = Dispatcher.run(f);
    check("seam: park returns BLOCK", first == Abi.BLOCK, "st=" + first);
```

**Answering the brief's question directly: it provides the *proof that the surface is reachable*,
and none of the surface.** It is a straight-line four-step script (`park` → `postToOwner` →
`drainInbox` → repark) with a `main`, hard-coded `check(...)` calls, one scenario, no `Schedule`
object, no decision points, no seam callback, no trace emission, no seed, no replay. It
demonstrates that a same-package driver can drive park/post/drain against the real RTS and
observe `runq` — which is exactly what the design needs to assert and does not.

**Required revision.** (a) State the package as `ghcjvm.rts` and say why (observation of RTS
state, not harness bookkeeping), with the WE-17 structural test spelled out so the choice is
visibly not a hook. (b) Name `HarnessSeamDriver` as the surface W1.1-r3 extends, state what it
provides today (reachability of the four-step seam sequence from the same package) and what it
must grow into (a `Schedule`, a decision log, a trace emitter, per-scenario invariants), and
record the joint-contract clause that makes this W1.1's file to take over.

---

### WD1-4 — CRITICAL — §4's central claim is false on the tip it targets: production drains the owner inbox at the top of every dispatch iteration

> | Owner `drainInbox` | W1.2+ | **Harness** chooses drain order/timing in litmus schedules;
> production must not drain foreign capabilities |

(§4, line 101.)

**FACT** — on `c9bb75b3`, `Dispatcher.drainAtSafePoint(f)` is called at three sites:
`Dispatcher.java:32` (the `Abi.CONTINUE` arm, *first statement*), `:64` (`Abi.YIELD`) and `:91`
(`Abi.BLOCK`). `Dispatcher.run` opens with `int status = Abi.CONTINUE;`, so **the first thing any
`Dispatcher.run(f)` call does is drain `f`'s owning capability's inbox.** `drainAtSafePoint`
resolves `f.scheduler`, bounds-checks `f.capId` and calls `s.caps.get(id).drainInbox()`.
`Scheduler.step()` drains again, before `takeNext`, via `drainOwnerInbox(c)`.

**INFERENCE — the consequence.** The harness does *not* choose drain timing. It chooses when to
call `Dispatcher.run`, and every such call drains first. A "drain-late" schedule is expressible
only in the window between `postToOwner` and the next `Dispatcher.run` — which is precisely the
window in which F7D-1 and "lost-wakeup" live, so the rows are not lost, but the design's stated
model of the seam is wrong and an implementer building from it will write the r2 defect again.
**FACT** — r2 did: its two `F7D-1` branches were the same two statements and the gate passed a
schedule string (`"drain-early"`) the scenario did not handle (H1R-2).

**The second gap.** §6's decision-point list is "after park return, after post, before/after
owner drain, before READY→RUNNING". Three of those four are *inside* `Dispatcher.run` on the
ownership tip, so the harness cannot preempt at them at all without a seam it does not have.
Only "after post" is a point the harness genuinely owns.

**Required revision.** Enumerate the decision points that exist *after W1.2*, each with the
production site that reaches it and whether the harness can schedule there; state plainly that
the owner drain inside `Dispatcher.run` is not a harness choice, and that the harness's drain
lever is *when to re-enter the dispatcher*. If the design wants more decision points than that
(it needs them — see WD1-5, WD1-9, and WE-11/WE-12), it must say which and how they are obtained
without a hook. §4's "production must not drain foreign capabilities" should be restated as
**FACT**, citing `Scheduler.java:298` `drainOwnerInbox(Capability c)` called inside the per-cap
loop on `c9bb75b3` (O2-10), rather than as a requirement of unknown status.

---

### WD1-5 — CRITICAL — the oracle revision's GHC citation plan is wrong about GHC's MVar and would produce a wrong oracle

> - Must cite GHC:
>   - **Readers before takers** — `PrimOps.cmm` / GHC MVar read vs take queue policy
>     (Goal 0009 freeze: FIFO single wakeup; readMVar non-consuming).
>   - **Single-wakeup FIFO**; put-to-blocked-taker leaves **EMPTY**; take refill leaves **FULL**.

(§5, lines 119–123.) And §7: `| MVar FIFO | Wake order matches enqueue order |` /
`| MVar readers-before-takers | readQ before takeQ |` (lines 167–168.)

**FACT — what GHC actually does** (`.cache/ghc-native/src/rts/PrimOps.cmm`):

1. **There is one queue, not two.** `StgMVar_head` / `StgMVar_tail`. There is no reader queue.
2. **`readMVar` blockers are pushed to the head, not appended.** `stg_readMVarzh`:
   ```
   // readMVars are pushed to the front of the queue, so
   // they get handled immediately
   StgMVarTSOQueue_link(q) = StgMVar_head(mvar);
   StgMVarTSOQueue_tso(q)  = CurrentTSO;
   SET_HDR(q, stg_MVAR_TSO_QUEUE_info, CCS_SYSTEM);
   %release StgMVar_head(mvar) = q;
   ```
   with `why_blocked = BlockedOnMVarRead`.
3. **`takeMVar` and `putMVar` blockers append at the tail** (`stg_takeMVarzh`, `stg_putMVarzh`:
   `head == END ? head = q : link(tail) = q; tail = q`), with `why_blocked = BlockedOnMVar`.
4. **`putMVar` walks from the head, serving readers, and stops at the first taker.**
   `stg_putMVarzh`, after `loop:`: `PerformTake(stack, val)` then `tryWakeupThread`, then
   ```
   // If it was a readMVar, then we can still do work,
   // so loop back. (XXX: This could take a while)
   if (why_blocked == BlockedOnMVarRead)
       goto loop;
   ASSERT(why_blocked == BlockedOnMVar);
   ```
   The taker's path writes no `StgMVar_value`, so the MVar is left **EMPTY** — the design is
   right there. When the queue empties first, `StgMVar_value(mvar) = val` — full.
5. **`takeMVar` with blocked putters** does `PerformPut(stack, StgMVar_value(mvar))` on the first
   queue entry and returns the old `val`, leaving the MVar **FULL** — the design is right there.

**The gap.** "Readers before takers" is an *observable*, not a *policy*: it is a consequence of
head-insertion into one queue. Two things follow that the design's plan gets wrong:

- **The `readQ before takeQ` framing is the wrong data structure.** The model's split
  `read_q` / `take_q` (`wait_wake_ref.py:92-94`) cannot represent a queue in which a reader
  blocking *later* is served *earlier*. An oracle revision that adds "reader priority" to that
  split will encode a rule GHC does not have.
- **"MVar FIFO | Wake order matches enqueue order" is false in GHC whenever readers are
  present.** Readers wake in **reverse** blocking order (LIFO), because each is pushed to the
  head. An implementation that is GHC-faithful would be graded **wrong** by that invariant —
  the exact hazard H1R-3 named ("a correct GHC-faithful MVar with reader priority will be graded
  wrong") arriving from a second direction. The first time it fails, the cheapest fix is to
  weaken the invariant: INV-TEST-003.

**Required revision.** Restate the MVar obligation as one queue-discipline property with four
sub-obligations, each with its `PrimOps.cmm` citation: (i) one queue; (ii) `readMVar` blockers
head-inserted, so all blocked readers precede all blocked takers and readers wake LIFO among
themselves; (iii) takers and putters tail-appended, FIFO among themselves; (iv) `put` serves
consecutive readers non-consumingly then exactly one taker and stops, leaving EMPTY; `take` with
blocked putters refills, leaving FULL. Drop `readQ before takeQ` from the plan. Also fix the
salvage wording in §2.3, which justifies the master observation by a rule GHC does not have.

**Note for the salvage evidence row.** The *observation* "taker woken before readers" is a real
divergence from GHC and stays; only its citation changes.

---

### WD1-6 — CRITICAL — the trace check the design names cannot go red for under-delivery and is blind to order

> **Trace check:** layer-2 RTS trace ⊆ model-allowed traces for that schedule id (inclusion).
> Never model ⊆ model.

(§5, lines 128–129.)

"Never model ⊆ model" fixes r1's and r2's defect and is right. The relation itself is the
problem. **FACT** — `oracle/0010/model/wait_wake_ref.py:632-642`:

```python
def inclusion(observed: Iterable[TraceEvent], allowed: Iterable[TraceEvent]) -> bool:
    """DECISION surface: observed event multiset labels ⊆ allowed prefixes."""
    from collections import Counter
    o = Counter((e.label, e.fiber) for e in observed)
    a = Counter((e.label, e.fiber) for e in allowed)
    return all(o[k] <= a[k] for k in o)
```

**The gap.** This is a multiset subset over `(label, fiber)` pairs, with `detail` discarded.
Therefore:

- **An RTS that emits nothing is always included.** `o` is empty; `all(...)` over an empty set
  is `True`. Every lost wakeup, every stranded waiter, every un-acked sender passes.
- **It is order-insensitive.** Waking the taker before the readers, waking LIFO instead of FIFO,
  applying a wake before the drain — all produce the same multiset. The three defects W1.1
  exists to catch (FIFO, reader order, lost wakeup) are exactly the ones it cannot see.
- **`detail` is discarded**, so values are invisible: invariant 1 (conservation) cannot be
  checked through it.

The brief asks whether the model is used "as a sequential specification with trace refinement or
linearizability checking". As written: **neither**. `inclusion` is a containment test on a
projection that destroys the information the specification is about.

**Required revision.** The design must define, as part of the oracle revision:

1. **The trace vocabulary** — the exact event set (`park`, `post`, `drain`, `apply`, `ready`,
   `wake_lost`, `take`, `put`, `read`, `ack`, `done`, …), and for each, its key fields
   (`fiber`, `resource`, `token`, `value`, `epoch`).
2. **Where production events are emitted from** — this is a real problem the design ignores:
   `Scheduler.trace` is a `public final List<String>` of formatted strings, and the W1.2 review
   found it **not thread-safe** (O2R-3: null entries; 1845 of 2400 `post` lines retained under
   6 threads). A structured, ordered, lock-guarded observation channel is needed, and whether it
   is `Scheduler.trace` hardened or a same-package harness recorder is a design decision.
3. **The refinement relation** — ordered, two-sided: *every observed event sequence is a
   linearization the model allows for that schedule id* **and** *every event the model mandates
   occurs*. The second half is what makes under-delivery red. State the projection (which
   production events are observable) and the normalization.
4. A statement that `inclusion()` as it stands is insufficient, and that replacing it is part of
   the ORACLE REVISION commit — it lives in the protected model, so an implementer cannot do it.
5. **A negative test for the oracle itself**: a hand-built wrong trace that the refinement check
   must reject. Without it, the same "green because vacuous" failure recurs in the oracle layer.

---

### WD1-7 — HIGH — the oracle-revision defect list omits most of the model defects the first integrate depends on

> **FACT — known model defects on master:** no MVar reader priority; `_condition_holds` vacuous
> for STM/NIO/TIMER (r1/r2 reviews).

(§5, lines 115–116.)

Both are real. **FACT** — `_condition_holds` (`wait_wake_ref.py:603-620`) returns `False`
unconditionally for `NIO` and `STM`, and `TIMER` falls through to the final `return False`. But
the list is missing every other defect the two reviews measured, and several of them block rows
the design claims in §7:

| Model defect | Evidence | Blocks |
|---|---|---|
| No `mvar_read` operation exists; nothing appends to `read_q` (0 appends) | H1-7, confirmed: `grep "read_q.append"` → none; the only defs are `mvar_put`, `mvar_take` | §7's `MVar readers-before-takers` row — the property cannot even be *expressed*, let alone revised |
| `mvar_put`'s hand-off branch does `mv.read_q.clear()` — readers discarded without waking | `wait_wake_ref.py:374-380`, H1-7 | same row |
| `inclusion` order-insensitive and one-sided | WD1-6 | §5's trace check |
| Invariant 7 unfalsifiable: every writer guards `if ack not in f.throwto_acks`; acks are strings on the *target*, not per `(sender, target)` | H1-8, VERIFIED-BY-EXECUTION in r1 | any exactly-once throwTo row (absent from §7 — see WD1-9) |
| `check_liveness(fair=True)` calls `self.drain_all()` — the checker advances the system it checks | H1-14, `wait_wake_ref.py:587-591` | every quiescence assertion in §7 |
| `ready_under_lock` incremented and never asserted; `acquire` counts a violation only on a strictly decreasing id, so re-entry passes | H1-9 | §7's `Lock order` row |
| No timer state, no virtual clock, no mask state | H1-6 | R2-2, R3-2, R3-3 (see the walk-through) |
| Invariant 2 not restated for Option 4's in-flight window | second design review, per-defect table, R3-2 | R3-2; and it is a live INV-TEST-003 trap |

**Required revision.** §5 must list every model defect on which a claimed §7 row depends, each
with its citation and its GHC or protocol-note reference, and must state which §7 rows are
*deferred* because the model cannot express them. The design's own rule — "Non-vacuous liveness
conditions for TIMER/NIO/STM edge kinds, **or explicitly mark those edge kinds out of W1.1
harness scope until modeled**" — is the right rule; apply it to the whole list.

**Two things §5 gets right and should keep.** (a) **FACT, verified:** the protection claim is
accurate — `oracle/0010/model/` *is* in `PROTECTED_PREFIXES` (`scripts/agent_leases.py:180`),
*is* listed in `docs/roadmap/FILE-OWNERSHIP.md:18`, and the digest + mixed-commit guard exists
(`tests/foundation/test_wait_wake_model_protected.py`, which pins full sha256 of both model
files and fails any commit touching both `oracle/0010/model/` and `jvm/rts/`). H1-12 is closed.
(b) **INFERENCE worth stating in the design:** that mixed-commit guard makes the process
self-enforcing — since W1.1-r3's harness lives under `jvm/rts/test/`, an r3 commit *cannot* also
touch the model. The oracle revision is mechanically forced to be a separate governor commit.

---

### WD1-8 — HIGH — exploration: the design states the requirement and defers every number to the reviewer

> 5. Minimum distinct behaviours per scenario — state the floor in the chosen option
>    (e.g. ≥K digests over S seeds or fail the exploration self-check).

(§6, lines 144–145.)

**The gap.** K, S, the preemption bound, the gate wall budget, the replay format, and — most
importantly — the *definition of "distinct"* are all unspecified. §10 then asks the design
reviewer to answer "Exploration bounds + replay format", i.e. the document defers its hardest
deliverable to its reviewer. That is the section r2 failed most completely (**FACT**: seed never
read; 8 scenarios × 8 schedules × 4 seeds = 256 runs yielding one outcome per wait/wake
scenario), so it is the section that most needs numbers.

**"Distinct" is the load-bearing word, and it is undefined.** r2's gate reported
`distinct-behaviours count=9` from 40 executions that collapsed to one outcome per scenario — it
counted `(scenario, behaviour)` pairs. r1 measured the other failure mode on the Python harness:
11 distinct preemption-point sets collapsing to 3 distinct traces, and two scenarios fully
deterministic over 200 seeds. Both numbers are "distinct something".

**Required revision.** Define both quantities and require both to be reported:

- **Schedule signature** = the ordered sequence of `(decision point id, chosen alternative
  index)` — i.e. the decision log. This is also the replay key.
- **Behaviour digest** = the ordered observable trace (WD1-6's vocabulary), normalized.

Then state the self-check as three conditions, all of which must hold per scenario:
`distinct behaviour digests ≥ K_scenario`; `distinct schedule signatures ≥ S_scenario`; and
**not** (`signatures ≥ S` and `digests == 1`) — that last conjunct is r2's exact failure
signature and r1's too, and a floor on behaviours alone does not catch it when K is 1.

**Required additions.** (a) `K_scenario` and `S_scenario` belong in the §7 scenario table, per
row, not as one global number. (b) State the preemption bound, the seed count and the wall-clock
budget per scenario and for the gate leaf (the second design review's own figures were 2 s per
scenario, 120 s for layers 1+2+4). (c) State the replay format: `(seed, bound, decision log)`,
printed on failure, consumable by a `--replay` path, and a test that the same seed reproduces
byte-identically. (d) **DPOR vs bounded preemption:** §6 names bounded preemption only. With the
decision-point set of WD1-4 and 2–3 fibers, the small scenarios are *exhaustively* enumerable
under bound 2, which gives an exact count rather than a floor and is strictly stronger than
seeded random. The design should either adopt exhaustive enumeration for the small scenarios
(keeping seeded random for the large ones) or state why not — the second design review noted
that "DPOR and the state-space estimate the first review asked for are dropped without saying
so", and this document drops them again without saying so.

---

### WD1-9 — HIGH — the invariant→ledger map is 8 rows, carries one ledger id, and silently drops most of the wave plan's required invariants

> | Ledger / concern (initial W1.1 scope) | Invariant / check | Notes |
> |---|---|---|
> | F7D-1 second park after owner wake | … | Green only when ownership wired |
> | Lost-wakeup window | … | |
> | DONE | `ready` / wake of DONE refused; no ownership debt | |
> | Shutdown | … | |
> | MVar FIFO | … | Observes rule |
> | MVar readers-before-takers | … | Needs oracle revision + GHC cite |
> | RC-4 | … | Salvage; fix FN math |
> | Lock order | … | r2: observes nothing — must fix or defer with named residual |

(§7, lines 161–171. Eight rows.)

**The gap, in three parts.**

1. **Ledger coverage.** Of the eight row labels, exactly **one** — `RC-4` — is an id in Goal
   0023's ledger table. `F7D-1` is a freeze/WE id, not a ledger id. The other six are scenario
   names. The goal's ledger names 68 ids (CC-1..CC-20, R2-1..R2-12, R3-1..R3-14, RC-1..RC-22).
   The column heading says "Ledger / concern", which is honest, but the document then asserts in
   §10.5 that the table is "sufficient for the first harness integrate" without saying which
   ledger ids the first integrate claims. This is WE-14's finding, unaddressed for the third
   time: the second design review required "one row per in-scope id, or a third column to the
   ledger naming the invariant and the scenario", and the goal's ledger already has that third
   column — the design should be *joining* to it, not inventing labels.

2. **Wave-plan invariants dropped.** The wave plan's W1.1 list is: value conservation; no fiber
   on a run queue twice; no ready of DONE; no armed edge after completion; MVar FIFO and reader
   priority; exactly-once throwTo ack; liveness within a stated bound under a fair schedule.
   Against §7:

   | Wave-plan invariant | In §7? |
   |---|---|
   | value conservation (inv 1) | **absent** — r2 had it as `CC-1`; the design dropped it |
   | no fiber on a run queue twice (inv 4) | **absent** (H1R-8 also found it absent) |
   | no ready of DONE (inv 5) | present in name — but see part 3 |
   | no armed edge after completion (inv 6) | **absent** |
   | MVar FIFO and reader priority | present, and mis-stated — WD1-5 |
   | exactly-once throwTo ack (inv 7) | **absent**; no throwTo scenario at all, as in r2 |
   | fair-schedule liveness bound | **absent** — WD1-10 |

3. **Invariant 2 is not restated, and that is the sharpest omission.** The second design review
   said, of R3-2: *"invariant 2 is **false** under Option 4 in the in-flight window… Either the
   harness produces false failures, or invariant 2 gets weakened after a failure — the
   INV-TEST-003 trap. Invariant 2 must be restated to distinguish 'unlinked because a hand-off
   is in flight' from 'readied while still linked' **before** the harness is written."* The goal
   ledger did restate it (`R3-2 | in scope | Invariant 2 as restated…`). This design does not
   mention invariant 2 at all, and it is the design that is supposed to be written before the
   harness.

**Required revision.** Replace §7 with one row per ledger id the first integrate claims, with
columns: ledger id · invariant number (1–15 from the protocol note) · schedule shape · seam
sequence · layer (2 = controlled interleaving, 3 = real threads — see WD1-14) · `K`/`S` floors ·
expected on master (red / not-applicable, with the reason) · expected on the branch. Every
in-scope id not claimed gets an explicit "deferred to W1.x, named residual" row. Restore the
dropped wave-plan invariants or record each as a named deferral. Add invariant 2 as restated,
before an implementer is hired.

---

### WD1-10 — HIGH — liveness has no fairness assumption and no bound

§7's only liveness-flavoured row is "Lost-wakeup window | No BLOCKED with pending undrained wake
at quiescence (inv 12 / WE quiescence)". §6 states no fairness assumption. §5 asks for
"Non-vacuous liveness conditions for TIMER/NIO/STM edge kinds" in the model but the design says
nothing about how liveness is checked in the harness.

**The gap.** WE-13 required exactly this and gave the wording: state the fair-schedule
assumption explicitly; give the bound in the option-neutral quiescence form (*"at quiescence, no
fiber is `BLOCKED` on a wait whose satisfying event has already occurred"*); keep the inbox
bound as an Option-4-specific strengthening. Under adversarial bounded-preemption exploration
the schedule is unfair by construction, so quiescence is the only checkable form — and the
design must say which arm of the exploration is the fair arm.

**Required revision.** State (a) the fairness assumption and which exploration arm supplies it;
(b) that under the adversarial arm only quiescence is asserted; (c) the quiescence procedure as
an explicit harness step — *drain to fixpoint, then check*, never inside the checker, because
the model's `check_liveness` currently drains (H1-14) and a checker that advances the system
cannot be run twice or at an intermediate point; (d) the step bound for the fair arm, as a
number.

---

### WD1-11 — MEDIUM — gate semantics are right in principle, and unspecified in the three places that decided r2's verdict

> 3. When ownership improves, the gate **stays green** because invariants hold; it must not
>    require defects to persist (H1R-1).

(§8, lines 185–186.)

§8.1–§8.3 are correct and are the most valuable paragraphs in the document. Three holes remain,
each of which is a route back to r2's defect.

**(a) The design never says how a scenario whose invariant is known-violated on master is
marked — and this is the hole `expectDefect` filled.** §8.3 says the gate stays green "because
invariants hold". On master the F7D-1 invariant does **not** hold: `Capability.drainInbox()` is
an empty method body and `Scheduler` does not implement `Waker`. So on master the gate is either
red — unacceptable, since `rts-wait-litmus` is a `check` prerequisite — or the scenario must not
assert. The design does not say which, and §7's "Green only when ownership wired" is a note, not
a mechanism. An implementer given this document invents a mechanism, and the cheapest one is a
branch on a hard-coded name: `expectDefect`, again.

**Required revision.** Specify an `appliesWhen` predicate per scenario, evaluated from
*production capability actually measured at runtime*, never from a tree name or a branch string.
The r2 attempt's own `((Object) scheduler) instanceof Waker` probe is the right raw material
(salvage it — WD1-13). A scenario whose predicate is false reports `SKIPPED-NOT-APPLICABLE` with
the measured reason, and a **separate gate leaf asserts the skipped count equals the declared
count**, so a regression cannot silently skip its way to green. Note the direction this cuts:
as ownership lands, the skip count must *fall*, and the declared number must be updated in a
commit that says so.

**(b) RC-4 sample size and false-negative bound are named and not stated.** §8.1 says "with
honest FN bounds"; §2.2 names the residual. No number. **FACT** — H1R-6 measured the documented
`Thunk.publish`/`stateAcquire` mutation going red **5 of 10 runs at n=400** (the gate's size) and
**6 of 10 at n=2000**, and diagnosed the cause: `runCorrect` spins the observer 64 times with no
window widening, while `runPlant`/`runPlainWeakened` use `busy(4096)` and spin 8192 times. The
stated bound was computed from the plant and plain arms — arms that exercise a test-only
`PlainCell` and deliberately-reordering plant methods — and presented as the bound for the
`correct` arm, which is the only arm that can fail because production `publish` is wrong
(INV-TEST-002).

**Required revision.** The design must state: the observer loop and window widening are matched
across arms; the FN bound is measured **on the `correct` arm**; the claim is of the form *"the
documented mutant is detected in N of N runs at the gate's sample size"*, with 5/10 at n=400 as
the number to beat; and the mutation is applied by a committed, runnable mode rather than by
prose in a MUTATION.md.

**(c) Flakiness policy on a loaded host is absent entirely.** **Required revision.** State the
repeat budget; state a green-direction flake tolerance of zero (r2 measured `correct forbidden=0`
on 4 of 4 healthy runs, so this is achievable); state that a red statistical arm is re-run
before it is believed, with both runs recorded; and state what the gate does when the host is
loaded — a timing-sensitive arm that cannot meet its budget must fail loudly, not skip.

**(d) §8.6 donor gating needs one prohibition.** "prefer W1.2-r2 (or later ownership tip)
integrated or donor-gated so park/postToOwner are live; document the tip SHA in the gate log."
The r2 review's finding stands: *"The donor gate is not a legitimate module gate — it compiles
an unintegrated, unreviewed tree"*, and r2's own `scripts/w11_donor_gate.sh` exited 0 on
`defect=true` as well as `defect=false`, so it could not fail. **Required:** state that a donor
build is never reachable from `check`; the module gate builds only from the tree under test; a
donor run is evidence, is named a report rather than a gate, and records the donor tip SHA
(`c9bb75b3` today) and the fact that the tip is under review and must not move (the joint
contract's process rule).

---

### WD1-12 — MEDIUM — §9 does not say what W1.3..W1.8 must add, which is the question the coordinator will be asked eight times

> - **W1.3..W1.8** remain blocked on W1.2-r2 INTEGRATE; they cannot COMPLETE before a sound
>   W1.1 harness exists (acceptance criteria require harness runs).

(§9, lines 199–200.)

**The gap.** True, and it does not tell a family WP what it owes. Without a rule, eight WPs each
grow their own harness code, and the eight-way divergence is worse than r2's single bad harness.

**Required revision.** State the division: **the core (W1.1) owns the harness; a family WP adds
scenarios, ledger rows, and *requests* to the governor for oracle-model operations it needs.**
A family WP adds no `Schedule` class, no new decision-point kind, and no new trace-event kind
without a W1.1 amendment commit. Then define *complete in harness terms* for a family WP: every
ledger id it claims has a §7 row with a named invariant and schedule shape; a recorded
distinct-behaviour count meeting that row's `K`; a recorded failing-first evidence row against
the named parent commit; green on the WP's tip; and every in-scope id it does **not** close
carries a named residual. Also state what the core must expose so a family WP needs no harness
code: the `Schedule`/decision-point API, the trace emitter, the invariant library, the
`appliesWhen` predicate helper, and the replay entry point.

---

### WD1-13 — MEDIUM — the salvage list is right in substance, incomplete, and conflates artifacts with process defects

> **Do not keep:** `WaitWakeHarness.runGate` expectDefect scaffolding in CHECKS; model-vs-model
> compares; vacuous schedule branches; missing Category trailers.

(§2, lines 54–56.)

**Answering the brief's question: the three keeps are correct.** (1) No production hooks — FACT,
`git diff --stat` under `jvm/rts/src` is empty on both DNI tips. (2) The RC-4 real-thread layer —
real `Thread` pairs against production `Thunk` with the ADR 0013 plants; this is the one thing
attempt 2 genuinely fixed (H1-2 closed), and the H1R-6 residual is correctly named. (3) The two
MVar observations against master are genuine GHC divergences and correctly classified as
evidence, never as `expectDefect`.

**Three gaps.**

- **Missing: the production-capability probe.** r2's `ControlledScheduler` detected a production
  `Waker` at runtime via `instanceof`. That is the raw material for WD1-11(a)'s `appliesWhen`
  predicate and it is the only mechanism on either DNI tip that distinguishes "the invariant does
  not apply here" from "the defect is expected here". Salvage it explicitly.
- **Missing: attempt 1's global-lock control.** `run_under_global_lock` /
  `test_global_lock_hides_plant_not_accepted_as_rc4_proof` — the r1 review called it *"the one
  honest piece here"* and *"the point is correct; the vehicle does not support it"*. It is the
  direct discharge of ledger row RC-4's prohibition (*"a global lock is not accepted as that
  proof"*), and under D2 the RTS **is** one global lock (`RtsLock.LOCK`), so the control is
  load-bearing, not decorative. The second design review measured the same thing independently:
  under one lock, `OPT2_PLAIN` — ordering removed entirely — produced the same zero result as the
  ordered version over 8000 hand-offs. Rebuild this control on real threads and keep it.
- **Wording.** "missing Category trailers" is a commit-hygiene defect (H1R-5), not an artifact to
  discard. Minor, but the "Do not keep" list should list artifacts; process defects belong in the
  r3 manifest's checklist.

---

### WD1-14 — MEDIUM — O2-2's species is unreachable by a two-seam controlled scheduler, and the design does not say so

**FACT** — W1.2 attempt 1's **O2-2** was: `Capability.runq` and `Scheduler.trace` unguarded; a
foreign wake duplicates run-queue entries and kills the owner carrier. The reviewer measured
`ArrayIndexOutOfBoundsException` at `Scheduler.ackThrowers` in the owner carrier at round 94 of a
2-thread run; a run queue that dequeued 64 fibers of which 62 were distinct; and `trace` holding
1845 of 2400 `post` lines under 6 threads.

**INFERENCE.** That is a data race between ordinary Java operations *between* the two seams. A
scheduler that may preempt only at `park` and `postToOwner` can never schedule it. This is
WE-11's finding — *"A scheduler that may preempt only at `park` and `postToOwner` can never
interleave two threads between two lock acquisitions or inside a locked region"* — applied to
W1.2's own ledger rather than to CC-15/CC-16/R3-12. The design inherits WE-11 and never mentions
it, and §7 has no layer column, so a reader cannot tell which rows are controlled-interleaving
rows and which need real threads.

**Required revision.** Add a **layer** column to §7 (2 = controlled interleaving; 3 = real
threads with a stated repeat budget and FN bound). Assign O2-2's species — and CC-15, CC-16,
R3-12 per WE-11 — to layer 3 or to the static lock-order check, explicitly, and name
`OwnershipCheck.java` on the W1.2-r2 branch as their evidence rather than the harness. State the
consequence plainly: **the harness is not the judge of every Goal 0023 property**, and the design
should say which properties it does not judge, so no later completion record claims it did.

---

### WD1-15 — MEDIUM — the F7D-1 invariant as worded conflates two schedule shapes with different correct outcomes

> | F7D-1 second park after owner wake | After postToOwner + owner drain, fiber is READY (or
> equivalent token clear) before repark | Green only when ownership wired |

(§7, line 163.)

**FACT — the ownership tip has two distinct correct behaviours here**, depending on the fiber's
state when the wake is applied (`c9bb75b3`):

- Wake applied while the fiber is **BLOCKED** with a matching token → `READY` and on the run
  queue. `HarnessSeamDriver` checks exactly this: `check("seam: owner drain READY", f.state ==
  FiberState.READY, ...)` and `check("seam: on runq", ...)`.
- Wake applied while the fiber is **RUNNING** → this is O2-3's shape, and the fix is a *credit*,
  not a state change. `Fiber.park` on the branch: `if (fiber.wakeCredits > 0) { fiber.wakeCredits--;
  return edge; }` — the fiber stays `RUNNING` and the producer returns `CONTINUE`. And
  `Dispatcher.run` drains *before* `READY → RUNNING` precisely "so an applyWake cannot leave
  READY across the rest of this dispatch iteration (park would throw)".

**The gap.** The design states one unconditional predicate — "fiber is READY … before repark" —
covering both shapes. On the second shape a correct implementation leaves the fiber `RUNNING`,
so the invariant as worded **fails against the correct implementation**. The escape hatch "(or
equivalent token clear)" is undefined and load-bearing; an implementer will either (i) hit a
false failure and weaken the invariant — INV-TEST-003, the same hazard as H1R-1 approached from
the opposite direction — or (ii) define "equivalent" broadly enough that nothing can fail, which
is H1R-4's unfalsifiable `DONE` check.

**Required revision.** Split the row into two schedule shapes with their own predicates, and
state the shape-independent invariant separately in quiescence form: *at quiescence, no fiber is
BLOCKED on a wait whose satisfying message has been posted, and no posted wake is lost — the sum
of applied wakes and outstanding credits equals the number of posts*. That form is falsifiable on
both shapes and is not weakened by either. The same treatment is owed to the `DONE` row, whose
"no ownership debt" is the wording that became `ctl.pending(0)` — a harness counter — in r2
(H1R-4). Restate it as RTS state: after drain, `f.state == FiberState.DONE` (never `READY`), `f`
is not on any `runq`, and the capability's **production** `inbox` is empty.

---

### WD1-16 — LOW — factual corrections

1. **§3, Option A Cons: "requires W1.2 ownership wired (`postToOwner` live); donor gating until
   integrate."** On `c9bb75b3` it *is* live: `public final class Scheduler implements Waker`
   (`Scheduler.java:18`) with `postToOwner` at `:138` appending to the owning capability's inbox
   under `RtsLock.LOCK`. The con is "requires a tree that carries the ownership core"; name the
   tip SHA and the joint contract's process rule that a tip under review does not move.
2. **§3, Option B: "rejected for now unless an ADR amends the W0.7 freeze".** A dispatch-policy
   interface on `Scheduler` would not amend the freeze — `Scheduler` is not in the freeze
   inventory, and "Scheduler inbox apply" is explicitly out of the freeze's scope. Keep the
   rejection, fix the reason (WE-17 plus the joint contract's own prohibition).
3. **§4, "production must not drain foreign capabilities"** — restate as FACT with a citation:
   `Scheduler.drainOwnerInbox(Capability)` is called inside the per-capability loop of `step()`
   on `c9bb75b3` (O2-10). It is a property the tip already has, not an open requirement.
4. **§5's protection FACT is accurate** — verified above (WD1-7). Say so with the three
   citations rather than a parenthetical, since it is the one INV-TEST-001 claim the design
   makes and it happens to be true.
5. **§8.5 "Minimum test count > 0"** — `> 0` is not a floor; `unittest discover` on an emptied
   directory exits 0 with "Ran 0 tests" (H1-13), and r2 already used `test "$$n" -ge 10`. State a
   real floor and derive it from the declared scenario count, so adding a scenario without
   registering it fails.
6. **§2 header "Keep from r2 (salvage — not a gate)"** and §2.1's "Preserve WE-17" are right;
   note that WE-17's test is structural, not the name-based grep, so an r3 that adds a
   package-private phase method does not trip it (relevant to A′).

---

## PER-LEDGER WALK-THROUGH

Would the design as written catch each id? "Design as written" means: only §7's eight rows, only
§6's four decision points, with the model's known defects and the `inclusion` relation as §5
names them.

| Ledger id | What it is (goal ledger) | Invariant | Schedule shape that catches it | Caught by the design as written? |
|---|---|---|---|---|
| **R2-1** | Multi-TVar retry watches only the last TVar | 13 (one live edge per watched member) | retry on `a` and `b`; commit a write to `a` only; fiber must be READY | **NO.** No STM row, no TVar, no STM scenario. Blocked twice over: the model's `_condition_holds` for `STM` returns `False` unconditionally (design names this), and there is no STM decision point. r1 measured this id undetectable by any invariant the r1 harness owned. Needs: STM scenario + invariant 13 + the STM half of the oracle revision. Legitimately W1.4's — but §7 must carry it as a named deferral, not omit it |
| **R2-2** | A second registration cancels a legitimate wait | 14 | two schedule ids: arm the timer-manager throwTo then the MVar wait, and the reverse | **NO**, and not merely deferred. Needs a clock decision point. §6's four decision points contain no clock or NIO ingress. WE-12 already ruled that `TimerService.advanceVirtual` is existing production ingress the harness may drive (and `R2-9` in the ledger says "`advanceVirtual` stays"). The design does not list it. This is a design-level omission |
| **R3-1** | Lost + duplicated MVar values | 1 (conservation) | 2×2 and 4×4 put/take with interleaving at park/post | **NO.** §7 has no conservation row at all — r2 had one (`CC-1`), and the design dropped it. Also unreachable through §5's `inclusion`, which discards `detail` and so cannot see values (WD1-6). Cheapest row to restore; fails first on master (`MVar.put` both stores and hands the same value) |
| **R3-2** | Fired timer readies a fiber still in `takeQ` | 2 **as restated** + 3 | fiber READY while its MVar link remains | **NO**, and this is the worst miss. Needs timers (absent) *and* invariant 2 restated for Option 4's in-flight window. The second design review said in terms that invariant 2 must be restated *before the harness is written* or the harness produces false failures and the invariant gets weakened after a failure — the INV-TEST-003 trap. This document is the "before", and it does not mention invariant 2 |
| **R3-3** | `timeout` does not cancel the STM watch set | 6 + 14 | worker throwTo delivered; every watch gone; resume body does not run on a later commit | **NO.** Needs STM + throwTo + timers; all three absent from §7 and §6 |
| **R3-5** | Two black-hole waiters share a one-shot `ApStack` | 9 | one observable effect inside the suspended computation, two waiters; effect count 1, same result, neither faults | **NO.** No black-hole row. Cheap and high-value: it fails first on master with a visible fault (`ApStack` entered twice on a plain boolean). W1.7's id, but the harness must be able to express "effect count" and §5's trace vocabulary does not |
| **R3-8** | Killed throwTo sender readied after DONE | 5 + 7 | sender removed from the target's queue; `ready` after DONE refused at the chokepoint | **HALF — and the half that exists is stated in the wording that produced r2's unfalsifiable check.** Invariant 5's half is §7's `DONE` row; invariant 7's half (per-sender exactly-once ack) has no row and there is no throwTo scenario anywhere, as in r2 (H1R-8). The `DONE` row's "no ownership debt" is the phrasing that became `ctl.pending(0)` — a harness counter — in r2. See WD1-15 |
| **CC-4** | `ackThrowers` is an empty loop; a sender blocked on a finished target | 12 (quiescence) | sender blocked on a target that finishes | **NO as written, but the named invariant is right.** §7's lost-wakeup/quiescence row would catch it, and `_condition_holds` for `THROWTO` is one of the three *non*-vacuous kinds in the model (target DONE / unwinding / "delivered" acked) — so the oracle can express it today. What is missing is a throwTo scenario. Fails first on master: `ackThrowers` is literally `for (Capability c : caps) { /* comment */ }`. Cheapest unclaimed row in the document |
| **CC-5** | `Thunk.publish` never readies the waiter | 12 (quiescence) | publish, then every waiter READY | **NO as written, catchable by the named invariant.** Same shape as CC-4: the quiescence row plus a black-hole scenario, which does not exist. No value moves, so conservation is blind — the liveness row is load-bearing here. Fails first on master |
| **CC-10** | Second NIO waiter stranded; two waiters, two signals | 12 (quiescence) | interleave `NioWait.signal`/`poll` against two waiters | **NO**, blocked twice. (i) The oracle: `_condition_holds` for `NIO` returns `False` — design names this. (ii) The harness: needs the NIO signal/poll ingress as a decision point — WE-12 — and §6 does not list it. Only blocker (i) is acknowledged |
| **CC-11** | `close` clears edges and readies nobody | 15 | after `close`, every waiter READY with the defined outcome | **PARTIAL and conflated.** §7's `Shutdown` row ("parked fibers get a defined outcome; inbox settled") may cover `MessageShutdown`, but `NioWait.close` is a different path and needs the NIO ingress. r1 found CC-11 had no fixture and was detected by nothing. Split into two rows: scheduler shutdown, and resource close |
| **CC-12** | State published before payload | 10 (ADR 0013 §5 plant); RC-4 prohibition | the plant convention, real threads | **YES — the one row the design genuinely carries**, via the RC-4 salvage (real threads, production `Thunk`, ADR 0013 plants). Two conditions the design must state: the FN bound must be re-measured on the `correct` arm with matched observer loops (WD1-11(b)), and the global-lock control must be rebuilt (WD1-13) — under D2 the RTS is one lock, and the second design review measured that under one lock the plant does **not** fail, which is exactly RC-4's prohibition |
| **O2-2** (W1.2 attempt 1) | Unguarded `runq`/`trace`; foreign wake duplicates run-queue entries; AIOOBE in the owner carrier | — | two carriers racing `runq.addLast` against `runq.pollFirst` | **NO, and not catchable at layer 2 by construction.** The race is between ordinary Java operations *between* the seams; a two-seam scheduler cannot schedule it (WE-11). Must be assigned to layer 3 with a repeat budget, and `OwnershipCheck.java` named as its evidence. The design has no layer column and does not say this (WD1-14) |
| **O2-3** (W1.2 attempt 1) | Inbox wake applied to a RUNNING fiber writes READY; the next `park` throws `IllegalStateException` and kills the carrier | 2/5 family | post a wake while the fiber is RUNNING; drain at a safe point; then park | **CATCHABLE, and the invariant as worded is wrong for it.** This is §7's `F7D-1` row, and it is the right first row. But the correct behaviour on the ownership tip is a *credit* with the fiber staying RUNNING, while the row asserts the fiber "is READY … before repark". As worded, the row goes red against the correct implementation. See WD1-15 |

**Summary of the walk-through.** Of the fourteen ids, the design as written catches **one**
(CC-12, by salvage, with two stated conditions), states one in a form that would false-fail a
correct implementation (O2-3 / F7D-1), half-catches one (R3-8), and misses eleven — R2-1, R2-2,
R3-1, R3-2, R3-3, R3-5, CC-4, CC-5, CC-10, CC-11 and O2-2.

The misses do not all cost the same, and several ids are blocked by more than one thing, so the
groups below overlap rather than partition:

- **Cheap — the invariant already named would catch it; only the scenario is missing:** CC-4,
  CC-5, R3-1, R3-5.
- **Blocked on a decision point the design does not list** (the WE-12 clock and NIO ingress):
  R2-2, R3-3, CC-10, CC-11.
- **Blocked on the model's vacuous STM condition**, which the design does name for revision:
  R2-1, R3-3.
- **Blocked on invariant 2's restatement**, which no one has done and which a prior review said
  must precede the harness: R3-2.
- **Not a layer-2 property at all:** O2-2.

---

## CHECKLIST FOR THE NEXT TASK MANIFEST

**Ordering note.** Given the verdict, the next artifact is **W1.1-DESIGN-r2**, and only then a
W1.1-r3 implementation manifest. Items 1–9 belong to the design-r2; items 10–22 to the r3
manifest. Items 1–9 are the ones that must be settled before an implementer is hired, because
each of them is a decision that an implementer would otherwise make silently — which is how both
previous attempts failed.

### A. W1.1-DESIGN-r2 must settle

1. **Dispatch architecture.** Evaluate A′ (owner-step driver) alongside A and C; state the chosen
   one; state the harness package (`ghcjvm.rts`) and why a same-package test class is not a hook
   under WE-17's structural test. Fix B's rejection reason.
2. **Harness step → production method table**, one row per decision point, naming the method and
   file on the ownership tip, plus the rule that the harness re-implements no `step()`
   responsibility.
3. **`HarnessSeamDriver`**: named, with what it provides today and what it must grow into, and
   the joint-contract clause that makes it W1.1's to take over.
4. **Decision-point inventory after W1.2**, each marked reachable or not, including the WE-12
   clock (`TimerService.advanceVirtual`) and NIO `signal`/`poll` ingress, reconciled with the
   hook prohibition; and the correction that the drain inside `Dispatcher.run` is not a harness
   choice.
5. **Oracle revision specification** (for the governor's separate commit): the corrected MVar
   queue discipline with `PrimOps.cmm` citations (one queue; readers head-inserted, LIFO among
   themselves; takers/putters FIFO at the tail; put serves consecutive readers then one taker,
   leaving EMPTY; take refill leaves FULL); the replacement of `inclusion` by an ordered,
   two-sided refinement relation with a defined event vocabulary and projection; the full model
   defect list of WD1-7; and a negative test for the oracle itself.
6. **Trace format**: event vocabulary, key fields, emission sites, and whether the channel is
   `Scheduler.trace` hardened (it is currently a `public final List<String>` and was measured not
   thread-safe) or a same-package recorder.
7. **Exploration numbers**: schedule signature and behaviour digest defined separately; per-row
   `K` and `S`; the three-condition self-check including the `signatures ≥ S and digests == 1`
   conjunct; preemption bound; seed count; wall budget; replay format; and a statement on
   exhaustive enumeration vs seeded random for the small scenarios.
8. **§7 rebuilt**: one row per claimed ledger id, joined to the goal ledger's own third column,
   with invariant number, schedule shape, seam sequence, layer, `K`/`S`, expected-on-master and
   expected-on-branch; restored wave-plan invariants (conservation, run-queue-twice, armed edge,
   exactly-once ack) or named deferrals; **invariant 2 as restated**; the F7D-1 and DONE rows
   restated per WD1-15; named deferrals for every in-scope id not claimed.
9. **Liveness**: fairness assumption, which exploration arm supplies it, quiescence as the only
   adversarial-arm form, quiescence as an explicit harness step outside the checker, and the
   fair-arm bound as a number.

### B. W1.1-r3 implementation manifest must contain

10. **`appliesWhen` per scenario**, evaluated from measured production capability (salvage r2's
    `instanceof Waker` probe), reporting `SKIPPED-NOT-APPLICABLE` with the measured reason; plus
    a separate gate leaf asserting the skipped count equals the declared count.
11. **A prohibition on `expectDefect` in any `CHECKS`-reachable target**, stated as a manifest
    rule, with the failing-first table living under `oracle/0000/evidence/` behind a non-`check`
    target.
12. **Gate output vocabulary**: never print `ok` for an observed defect (H1R-9).
13. **RC-4**: matched observer loops and window widening across arms; FN bound measured on the
    `correct` arm; "mutant detected in N of N at the gate's sample size", beating 5/10 at n=400;
    the mutation as a runnable committed mode; the rebuilt global-lock control.
14. **Flakiness policy**: repeat budget, zero green-direction tolerance, re-run-before-believed
    for a red statistical arm, loud failure rather than skip on a loaded host.
15. **Donor rule**: a donor build is never reachable from `check`; the module gate builds only
    from the tree under test; donor runs are reports, with the tip SHA recorded; no tip under
    review is moved.
16. **Layer assignment**: every §7 row marked layer 2 or layer 3; O2-2's species, CC-15, CC-16
    and R3-12 assigned to layer 3 or the static lock-order check, with `OwnershipCheck.java`
    named as their evidence; and an explicit statement of which Goal 0023 properties the harness
    does *not* judge.
17. **Lock-order checker wired to real acquisitions** or deferred with a named residual — §7's
    own note, made binding. `ctl.locks.ok()` asserted at the end of every scenario, not only the
    lock-order one.
18. **Observation rule**: every invariant reads production state (`runq`, `inbox`, `Fiber.state`,
    `waitToken`, `waitEpoch`, `wakeCredits`); no invariant reads harness bookkeeping. This is
    H1R-4 made a rule.
19. **Minimum test count** derived from the declared scenario count, not `> 0`.
20. **W1.3..W1.8 contract**: family WPs add scenarios, ledger rows and oracle-operation requests;
    no harness code; and the definition of "complete in harness terms" from WD1-12.
21. **Commit hygiene**: `Goal-0005-Category:` trailer on every commit touching `jvm/` including
    test paths (H1R-5 made `make check` red on the r2 tip); SPDX on every new file; author and
    committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution; the W0.3
    follow-up row `W0.3m-check-rts-conc-ledger` closed by whoever lands the Makefile leaf.
22. **Failing-first evidence format**: seed, schedule signature, decision log, observed state,
    parent commit SHA, recorded under `oracle/0000/evidence/`, regenerable by a documented
    command — and never wired into a gate assertion.

---

## CONFIDENCE AND RESIDUAL UNCERTAINTY

- **CONFIRMED-BY-READING** at the named paths/revisions: every claim about master's
  `jvm/rts/src/ghcjvm/rts/**`, about `agent/grok/w1.2-ownership-r2` tip `c9bb75b3`, about
  `oracle/0010/model/wait_wake_ref.py`, about the W0.7 freeze inventory, about
  `scripts/agent_leases.py` / `FILE-OWNERSHIP.md` / `test_wait_wake_model_protected.py`, and
  every GHC quotation from `.cache/ghc-native/src/rts/PrimOps.cmm`.
- **Inherited, not re-measured by me**: the execution results of the two DNI reviews (the 5/10
  and 6/10 RC-4 mutation rates, the 256-run one-outcome measurement, the O2-2 real-thread
  observations, r1's probe tables). I read them and they are internally consistent with the code
  I did read, but I ran no build and no gate, per the brief.
- **JUDGEMENT, and the operator may differ**: (i) NOT ACCEPTABLE rather than ACCEPTABLE AFTER
  REVISIONS — the line I drew is "does the revision require new architecture content", and a
  coordinator who judges WD1-1..WD1-4 to be mechanically checkable could downgrade the verdict
  and skip the design-r2; (ii) whether A′'s production decomposition is a refactor or a hook is
  a judgement I have argued but not settled, and I have named it as a residual rather than
  assumed it.
- **Not assessed**: whether W1.2-r2 itself should integrate (that is its own review, running);
  the wall-clock cost of the exploration bounds I recommend; and whether exhaustive enumeration
  is feasible at the real scenario sizes, which needs a state-space estimate the design should
  produce.

---

## CHECKLIST FILL STATUS (governor — 2026-09-23)

Authority: `coord/verdicts/W1.1-DESIGN.md`. Design-r2 document:
`coord/tasks/W1.1-DESIGN-r2.md`. W1.2-r3 manifest updated with phase
decomposition (item 8).

### A. Design-r2 (items 1–9)

| # | Item | Status | Where |
|---|---|---|---|
| 1 | Dispatch A′ + package `ghcjvm.rts` + B reason fix | **FILLED** | DESIGN-r2 §3 |
| 2 | Harness step → production method table | **FILLED** | DESIGN-r2 §3.4 |
| 3 | HarnessSeamDriver named + growth | **FILLED** | DESIGN-r2 §3.3 |
| 4 | Decision-point inventory; drain=re-enter | **FILLED** | DESIGN-r2 §4 |
| 5 | Oracle: GHC one-queue MVar + ordered refinement | **FILLED** | DESIGN-r2 §5 |
| 6 | Trace vocabulary + emission | **FILLED** | DESIGN-r2 §5.2 |
| 7 | Exploration K/S/signature/digest/replay/exhaustive | **FILLED** | DESIGN-r2 §6 |
| 8 | §7 rebuilt + inv 2 + deferrals + layer | **FILLED** | DESIGN-r2 §7 |
| 9 | Liveness / quiescence / fair arm | **FILLED** | DESIGN-r2 §6–§7 / §5.4 |

### B. W1.1-r3 manifest (items 10–22)

| # | Item | Status |
|---|---|---|
| 10–22 | appliesWhen, no expectDefect, RC-4 FN, flakiness, donor, layers, lock-order, observation rule, min tests, family contract, Category, failing-first format | **PENDING** — fill in W1.1-r3 task manifest after design-r2 INTEGRATE |

### W1.2-r3 coupling

Phase decomposition (`step()` → package-private phases `step()` calls) added to
`coord/tasks/W1.2-ownership-r3.md` item 8 **now** (verdict requirement).
