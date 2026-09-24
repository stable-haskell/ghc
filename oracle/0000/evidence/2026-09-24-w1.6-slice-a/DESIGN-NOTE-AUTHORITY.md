<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.6-r2 — async throwTo delivery (design note only)

**Status:** phase-1 design **REVISED** 2026-09-24 (ACCEPT-WITH-REVISIONS
`f01febc7` → this tip); **no RTS/compiler code** until operator confirms this
revision by diff, then slice A may start.  
**Authority:** `coord/verdicts/W1.6-r2-f01febc7.md` (ACCEPT-WITH-REVISIONS);
design review `coord/reviews/W1.6-r2-f01febc7-DESIGN-REVIEW.md` (prefix DO);
prior `coord/verdicts/W1.6-r2-8b901c95.md` + DN review.  
**Keep from a9308f7c:** MR-3 deferral semantics (RaiseAsync.c:380–388) as
requirements — **do not continue tip `a9308f7c`**.  
**Base for r2 code:** current master after note confirm + freeze Rev (below).  
**Invariant:** INV-STACK-002 — catch/mask/update/apply on the target's
**explicit Haskell stack**.

Pointer: `docs/architecture/W1.6-R2-THROWTO-DELIVERY.md`.

---

## 1. One mechanism

```
throwTo(sender, target, ex)
  → self-throw? raise immediately (no classify; mask ignored) — §6
       set deliveringAsync; return Abi.RAISE to the RAISE unwind arm
  → foreign?
       build MessageThrowTo / AsyncReq (PENDING); under RtsLock arrange
       BlockedOnMsgThrowTo park (SPI §2); return "blocked"
       — never mutate target harness / pending from foreign thread
  → owner applyThrowToMessage: enqueue request exactly once onto the
       **target Fiber's** LIFO pending (pending lives on Fiber; harness is
       per-owner bookkeeping only); tryDeliver / mask+cancel classify
  → RAISE-now | DEFER (deferredAsync marker) | PENDING (LIFO)
  → commit raise: CAS AsyncReq PENDING→RAISED; set deliveringAsync + raised;
       never overwrite a committed raise
  → raise gate at EVERY safe point (DO-2):
       Dispatcher.run entry AND top of pollAsync:
         if (f.deliveringAsync) → Abi.RAISE before any new delivery decision
       One *unwind* site: RAISE arm → AsyncUnwind.run (deliveringAsync)
  → on successful raise: releaseThrowToSender via postToOwner(sender,
       MessageWakeup) — sender stays blocked until this wake or target death
```

There is **no foreign mutation** of harness / pending. Raise *checks* are at
every safe point; unwind is single-pathed through RAISE.

---

## 2. Ownership, sender SPI, R-3 (DO-1, DN-2, DN-3)

| Role | May do | Must not |
|---|---|---|
| Foreign `throwTo` | Build request; arrange sender park on throwTo `Blocker`; return `"blocked"` | Touch `AsyncHarness`, `target.pending`, `deferredAsync`, `raised`, `deliveringAsync`, runq; clear sender fields after park; remove from target's pending |
| Owner `applyThrowToMessage` | Enqueue **exactly once** onto target Fiber pending; classify/deliver; CAS claim PENDING→RAISED | Drop because "already queued"; mutate foreign sender fields; treat REVOKED as live |
| Safe-point gate (`run` entry + `pollAsync` top) | If `deliveringAsync` → `Abi.RAISE` before `f.next` / new delivery | Ignore committed raise and CONTINUE to DONE |
| Sender's owner (wake / kill) | Clear throwTo Blocker on wake; CAS PENDING→REVOKED on kill | Mutate target's `pending` list |

### DO-1 (OPERATOR DECIDED): MATCH GHC — sender blocks until raise or target death

A `throwTo` sender blocks with **BlockedOnMsgThrowTo** semantics until its
exception is **raised** in the target or the target **dies**
(RaiseAsync.c / Threads.c / Schedule.c — cites in freeze Rev § below).
Immediate sender release on a different caller's deliver is **not** GHC.

**SPI shape (review option a):** split the call.

1. `Scheduler.throwTo` builds `AsyncReq` / `MessageThrowTo` and returns
   `"blocked"` without requiring `sender.next`.
2. The primop / harness `Code` then parks with a ResumePoint via
   `Fiber.park(sender, throwToBlocker, edge)`.
3. `ThrowToBlocker.link` performs `postToOwner(target, msg)` under the park
   guard (OU-6: post after sender linked) — analogue of GHC locked message +
   `stg_block_throwto` (Exception.cmm:352–356).

`sender.blockedOn` is the throwTo **Blocker**, not the target Fiber.

**Pending / deferred live on the Fiber** (travel with `migrate`). Per-owner
`AsyncHarness` is capability bookkeeping (`events` / `nextSeq`); it does **not**
own the LIFO queue. On `migrate`, re-point `f.asyncHarness` (or resolve via
`caps.get(f.capId)`) — DO-5, during implementation.

### Frozen / gate assertion impact (DO-1) — moved by freeze Rev, not dropped

A **numbered freeze revision** (own governor commit; operator reviews **before**
any code that depends on it) changes **exactly** these expectations to GHC
behaviour (no assertion dropped; each cites GHC):

| Assertion (today) | File | Moves to (GHC) | Cite |
|---|---|---|---|
| `senderA.blockedOn == target` | `RtsIfaceCheck.throwToAckTiedToDelivered` `:778` | `senderA.blockedOn` is throwTo Blocker (BlockedOnMsgThrowTo) | RaiseAsync.c message / block_throwto; Exception.cmm:352–356 |
| `senderA.blockedOn == null` synchronously when B's throwTo raises A's deferred | same `:787–790` | A stays blocked until **A's** exception is raised (or target death); release via wake at raise site, not sync on B's call | RaiseAsync.c:551–557, 573–576; maybePerformBlockedException |
| `s.async.lastRaised()` shared harness | same `:785–786` | Per-owner / Fiber-visible raised request (no shared `s.async.lastRaised` obligation); assert `target.raised == exA` and/or owner-local lastRaised | per-owner harness (DN-3) |
| `senderB.blockedOn == target` | same `:793` | B blocked on throwTo Blocker; pending count still 1 | same BlockedOnMsgThrowTo |
| OwnershipCheck cases that encode immediate / `blockedOn == target` ack | `OwnershipCheck` O2T-2 foreign throwTo blocked ack; OT-1 P1 unbound throwTo blocked ack (and any sibling that asserts `blockedOn == target` or sync release) | Same GHC: block until raise/death; Blocker identity; `"blocked"` ack still required | Schedule.c:1343 death; RaiseAsync.c:594–613 |

TT-5b StubBlocker ×8 stays: assertions **unchanged** there (only fixture type).

---

## 3. Raise gate at every safe point (DO-2, DN-1 refined)

**One unwind site:** `deliveringAsync` → `AsyncUnwind.run` on the RAISE arm.

**Raise *check* at every safe point** (probe `Dn2Drain`):

```
// Dispatcher.run entry
int status = f.deliveringAsync ? Abi.RAISE : Abi.CONTINUE;

// top of pollAsync (before new delivery decisions)
if (f.deliveringAsync) return Abi.RAISE;
```

An in-loop inbox drain can commit `deliveringAsync` on the *running* fiber
after entry; without the `pollAsync` gate the body runs to DONE and the
exception is lost. Between commit and RAISE, nothing runs `f.next`.
"Consumed" = `AsyncUnwind` cleared `deliveringAsync`.

Self-throw and unmask delivery enter the same RAISE arm (not a second unwind
path).

---

## 4. Exactly-once, LIFO, revoke claim (DO-3, DO-4)

- Message is the request; enqueue once; remove `prefer already-queued`.
- **LIFO** = owner-application order per target (RaiseAsync.c:523–524, 573–576).
  Concurrent cross-sender order is not claimed (DO-7 / R-6).
- **DO-3 freeze paragraph (1) replacement** (exact):

> The deferred request is an ordinary entry of the target's LIFO pending order
> at the time of LOST; a later request is raised before it
> (RaiseAsync.c:523–524, 573–576).

  `deferredAsync` may mark "LOST wait token, not interruptible yet" but **must
  not jump the queue**.

- **DN-4 / DO-4 — atomic claim on `AsyncReq.state`** (CAS only):

  | Transition | Who | Meaning |
  |---|---|---|
  | PENDING → RAISED | target's owner | commit raise |
  | PENDING → REVOKED | **sender's** owner (`ThrowToBlocker.cancel`) | killer won |
  | PENDING → RELEASED | target's owner (death drain) | target died |

  - Target's owner treats REVOKED as absent at apply **and** poll. **Revoke
    never touches the target's `pending` list** (that would be foreign
    mutation of owner-only state).
  - `Blocker.cancel` → REMOVED if CAS wins; LOST if CAS loses (wake in flight;
    killer's exception defers on sender per mask — MR-3 shape).
  - Wake carries park token (`WaitEdge`) stored in the request; stale wakes
    refused (`Scheduler.applyWake`).

---

## 5. Sender release (TT-4)

Release only at raise site (or death drain for committed-but-unraised / all
pending): `postToOwner(sender, MessageWakeup)`. Sender's owner clears the
throwTo Blocker. Death/shutdown paths must call the same drain (DO-9).

**MR-3 precondition (DO-8):** a raise committed while T is still BLOCKED and
linked to a LOST hand-off must **not** enqueue T; the hand-off wake enqueues
(clear `blockedOn`/`waitToken`, READY). Raise then runs at the next safe-point
gate.

---

## 6. Masks, self-throw, DONE, kill, death

| Case | Outcome |
|---|---|
| MASKED_UNINTERRUPTIBLE | Leave pending (LIFO); no raise; sender blocked until later raise, revoke, or target death |
| MASKED_INTERRUPTIBLE + still blocked (cancel REMOVED) | Raise now |
| MASKED_INTERRUPTIBLE + LOST | Defer (blockedThrowTo); LIFO — later raised first (DO-3) |
| UNMASKED + LOST | Raise now (RaiseAsync.c:276–279 after tryWakeupThread); may defer until hand-off wake then raise at first safe point — target-defined timing; **sender stays blocked until raise** |
| UNMASKED + interruptible block | Raise now |
| UNMASKED + black hole | Raise now (RaiseAsync.c:410–418) — interruptibility table does not suppress UNMASKED |
| **Self-throw** | Raise immediately (no classify); set `deliveringAsync`; return `Abi.RAISE` |
| Target DONE / dead | Wake **all** blocked senders; release committed-unraised; clear pending; no raise on finished fiber |
| Sender killed while blocked | CAS PENDING→REVOKED on sender's owner; do not raise that request |

**DN-11:** handlers run unmasked after async raise — known pre-existing; LIFO /
exactly-once tests must not depend on uncaught second raise in handler.

---

## 7. Freeze revisions

### TT-5 keep §3.3 + additive parts (prior operator decision)

Keep §3.3 LOST row (does not clear `blockedOn`/`waitToken`). `a9308f7c`
assertion rewrites remain void.

**(1)** LOST-means-deferred paragraph — last sentence is **DO-3 text** above
(later raised first), not "stack LIFO behind it".

**(2)** Non-Blocker interruptibility table, **plus:**

> Interruptibility is consulted only under `MASKED_INTERRUPTIBLE`; an
> `UNMASKED` target is always unlinked and raised, including a black hole
> (RaiseAsync.c:410–418).

**(3)** §4 writers: `deferredAsync` → "Dispatcher LOST path; Owner throwTo
apply (LOST); Owner death drain". Add `asyncHarness` writer (Scheduler /
migrate). Add any Fiber field holding the committed `AsyncReq` for raise-site
release.

### TT-5b StubBlocker ×8 — unchanged assertions (prior decision)

### DO-1 freeze Rev (OPERATOR DECIDED 2026-09-24) — **own commit, review first**

Numbered revision of `GOAL-0023-RTS-INTERFACE-FREEZE.md` **plus** moving the
table in §2 to GHC behaviour. **No assertion dropped.** Separate tip; operator
reviews before any depending RTS code. Slice A may start only after **this note**
is confirmed by diff; freeze Rev may land in parallel review but blocks sender-
side code that needs the new expectations.

---

## 8. Tests (DN-12 + DO probes)

**Slice A — delivery** (after note confirm)

- Handler E2E via `stepCapability`/`runOne`/`Dispatcher.run`: assert handler ran
  **and** continuation did not (DO-2 drain probe).
- Self-throw under every mask → RAISE arm.
- Exactly-once / one-in-flight (pollAsync gate).
- LIFO: later raised first (DO-3); single deterministic owner.
- LOST → deferred as ordinary LIFO entry; MU never raises.
- Two-owner harness + migrate re-point (DO-5).
- Thunk-blocked MASKED_INTERRUPTIBLE hold; UNMASKED black-hole raise (DO-6).

**Slice B — sender side** (after freeze Rev ACCEPT)

- Park SPI (option a); wake only via `postToOwner`.
- Sender kill: CAS revoke; target pending untouched by sender owner.
- Target death wakes all; committed-unraised released.
- R-3 probe re-cut on this design.
- Fixtures updated per freeze Rev (no drops).

---

## 9. Non-goals (this note tip)

- No `jvm/rts` / `jvm/compiler` / freeze-file edits in **this** commit.
- Freeze Rev and slice A/B are separate tips.
- **R-3 stays HOLD**; re-cut onto this design after note confirm.
