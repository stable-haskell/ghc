<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0013 — Document INV-RTS-004 confinement and Goal 0006 thunk/CAF ordering

- **Status:** proposed
- **Date:** 2026-09-18
- **Goal:** 0006
- **Refines:** INV-RTS-004 (`AGENTS.md`); `docs/architecture/RTS-SEMANTICS.md`
  §§5–8; ADR 0012 §7 (deferred thunks/PAPs/BH/indirections/CAFs);
  INV-STACK-002/003

Research basis (evidence, not authority):
`docs/research/GOAL-0006-GROUNDWORK-MEMORY-ORDERING-PLAN.md`. Two read-only
review rounds over the draft closed all CRITICAL/HIGH findings before this
file landed as proposed (`oracle/0006/evidence/2026-09-18-preactivation-review/`).

## Context

Today every mutable RTS field is implicitly confined to the launcher thread
running `Dispatcher.run` (`Main.java`). No VarHandle/volatile/atomic appears
under `jvm/`. Goal 0006 introduces the first mutable closure state. INV-RTS-004
and RTS-SEMANTICS §8 require a documented ordering table and litmus tests.
INV-STACK-002/003 and RTS-SEMANTICS §5 require update/apply state on the
explicit Haskell stack, including an explicit UPDATE frame before interruptible
work.

## Decision

### 1. Confinement contract (baseline; no strengthening)

All mutable state of `Fiber`, `Linker`, `Loader` instances, and `Dispatcher` is
confined to the single thread executing `Dispatcher.run`. Access is plain.
Cross-thread use (Goals 0008/0009) requires re-derivation under INV-RTS-004 and
an ADR if an observable promise changes. `Info` and `Con` remain immutable and
safe-published by final-field freeze. The `Code` this-escape remains valid only
while publication precedes any other consumer thread and generated classes keep
no mutable state outside constructors (ADR 0012).

### 2. States

Thunk/BH machine uses only: `UNEVALUATED`, `BLACKHOLE(owner)`,
`INDIRECTION(value)` (architecture plan §7.2). There is no separate COMPLETED
state; successful evaluation publishes `INDIRECTION(value)`.

### 3. Memory-order table (RTS-SEMANTICS §8 columns)

| Location | Writers → readers | Allowed races | VarHandle mode | Happens-before | Litmus |
|---|---|---|---|---|---|
| Thunk claim UNEVALUATED→BLACKHOLE(owner) | entering fibers | concurrent claims | CAS (or getAndSet+verify) | winner is sole owner | L2 |
| Owner payload then state | owner → observers | observers may spin/wait | payload plain; state `setRelease` → INDIRECTION | acquire observe ⇒ full payload | L1 |
| Observer entry | any enter → — | — | `getAcquire(state)` | pairs with release | L1 |
| Indirection forward | owner / external update → enter paths | concurrent forwards | single-word getAndSet/CAS | monotone convergence | L6 optional |
| Selector-thunk shortening | first entrant → later selectors | concurrent first-enter | same as indirection forward | selected field visible after acquire | (share L6 / L1) |
| Waiter registration | contenders → owner drain | register vs complete | `setRelease` + acquire recheck (or WAITING CAS) | no lost wakeup | L3 |
| Owner drain / wake | owner → waiters | — | release-publish `INDIRECTION`; wake once | no double wake; no wake after cancel | L3 |
| Owner-death revert | harness/scheduler → next entrant | — | token-checked CAS → UNEVALUATED | no permanent BH | L4 |
| CAF cell | same as thunk; RTS registry | concurrent first-enter | same claim/publish | INV-RTS-003; one evaluation | L5 |
| CAF registry map / transition diagnostics buffer | RTS → tests/harness | bounded test readers | plain under confinement until 0008 | registry mutations confined | L5 plant (b) for `<clinit>` |
| PAP payload | constructor → enter/apply | none after publish | final fields | safe publication | (structural) |
| UPDATE frame on Fiber | enter/update codegen → unwinder / 0008 | — | plain frame slots under confinement | frame published before interruptible work | stack/extent tests |
| APPLY frame on Fiber | apply codegen → enter | — | plain under confinement | oversat args on explicit stack | apply unit tests |
| Fiber fields (w,r,stacks,next,fuel,…) | carrier → same fiber | none cross-thread at 0006 | plain; §1 | single-carrier | — |

### 4. Explicit stack obligation (non-optional)

- UPDATE and APPLY are frame kinds on `Fiber`'s explicit stack (ADR 0012 Why;
  RTS-SEMANTICS §3/§5; goal escalation on Java-frame hiding).
- Claiming/evaluating a thunk that may suspend or wait installs an UPDATE frame
  before interruptible work.
- Goal 0006 may use a deterministic wait abstraction instead of a full
  scheduler; that abstraction still must not store unique update ownership only
  in Java locals.

### 5. Litmus harness

Hand-rolled deterministic harness in-repo (Java + unittest driver). No jcstress
without a separate ADR. Each litmus ships with a failing plant.

| ID | Scenario | Forbidden |
|---|---|---|
| L1 | release-publish update | completed/indirect observed with stale payload |
| L2 | single-owner CAS | evaluation count ≠ 1 |
| L3 | waiter vs owner completion | lost wakeup / permanent block |
| L4 | owner-death revert | permanent BH |
| L5 | CAF single eval + no `<clinit>` | double eval; `<clinit>`-backed CAF passes audit |
| L6 | indirection / selector convergence (optional at first land) | torn intermediate |

**Seeds and N for L1–L5 are frozen in this ADR's acceptance commit** (Status
line flip only is not enough if seeds are still unset; record them then).

### 6. Explicit non-decisions

- Java monitor wait/notify is not Haskell BH semantics.
- Java interruption is not owner-death or async delivery (INV-RTS-001).
- Strengthening Fiber fields to volatile at 0006 is rejected.
- jcstress adoption deferred.

## Consequences

- Mutable thunk/CAF types land only after this ADR is operator-accepted (Status
  accepted) or a recorded alternate covers the same rows.
- ADR 0012 §7 remains true until implementation; a follow-up may refine §7 when
  UPDATE/APPLY frames ship.
- `docs/testing/GOAL-0006-FREEZE.md` pins this ADR as memory-order authority
  once accepted.

## Rejected alternatives

- Import the research document wholesale.
- Adopt jcstress now.
- Leave ordering undocumented until Goal 0009.
- A COMPLETED state distinct from INDIRECTION.
- Activation with this ADR still proposed while landing mutable closure state.
