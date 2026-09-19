<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0007 — interface and path map

Reconciliation gate step 5. Prerequisite Goal 0006 is complete at signing pin
`184075da` (`oracle/0006/AC-STATUS.md`). This map changes no acceptance
criterion. `docs/testing/GOAL-0007-FREEZE.md` is the bar.

## 1. Protected (governor-owned; never silently edit)

| Surface | Path |
|---|---|
| Goal criteria | `goals/0007-explicit-stack-and-synchronous-exceptions.md` |
| This freeze | `docs/testing/GOAL-0007-FREEZE.md` |
| Goal 0006 freeze and corpus | `docs/testing/GOAL-0006-FREEZE.md`, `oracle/0006/**` |
| Goal 0005 freeze and corpus | `docs/testing/GOAL-0005-FREEZE.md`, `oracle/0005/**` |
| Dispatcher ABI | `docs/adr/0012-dispatcher-execution-abi.md` |
| Thunk ordering | `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md` |
| JSTG v2 contract | `docs/spec/JSTG-V2.md`, `jstg2/` |
| Profile stack limit | `profiles/initial-profile.json` `default_stack_limit_slots` |
| Abi status/kind numbers | `jvm/rts/src/ghcjvm/rts/Abi.java` |

JSTG v2 has no catch or raise form. This goal does not amend that contract.
Synchronous catch, mask, and raise are an RTS frame protocol. A Haskell
`catch` differential requires a later invalidating JSTG revision, which this
goal does not make.

## 2. Existing surfaces this goal migrates

| Path | Today | This goal |
|---|---|---|
| `jvm/rts/.../Fiber.java` | One growable array per lane; `reserve` fails closed at the profile limit; live-extent scan | Segmented chunks linked by an UNDERFLOW frame. Logical overflow raises a Haskell stack-overflow value, not `StackOverflowError`. |
| `jvm/rts/.../Dispatcher.java` | CONTINUE / RETURN / YIELD / ENTER / BLOCK / DONE / FAULT. `RAISE` faults as unimplemented | `RAISE` walks explicit frames |
| `jvm/rts/.../ThunkUpdate.java` | UPDATE publishes an indirection on return | Same on return; unwind reverts a black hole this frame owns |
| `jvm/rts/.../ApplyFrame.java` | Unary APPLY | Kept; unwind pops it without applying |
| `jvm/rts/.../Thunk.java` | Owner-death revert is test-only | A production revert used by UPDATE unwind, same CAS BLACKHOLE → UNEVALUATED |
| `jvm/compiler/.../Codegen.java` | Return Info and ApplyFrames on the explicit stack | No new unique live state in Java locals. Non-tail local oversat stays fail-closed (Goal 0006 bound) |

## 3. Frame inventory (RTS-SEMANTICS §3, sequential subset)

Each frame is a `Code` with `Info.kind = RETURN_POINT`. Shape is the Info
name. Slots sit under the Info. FOREIGN is not this goal (native boundary).

| Shape | Slots under the Info | Return | Unwind |
|---|---|---|---|
| return Info (existing) | the block's saved slots | resume the block | pop |
| `<update>` | thunk ref | `publish` | revert black hole, pop |
| `<apply/w>`, `<apply/r>` | one arg | `Apply` | pop, do not apply |
| `<catch>` | handler `Info`, saved mask (word) | not a return target | install handler, restore mask |
| `<mask>` | previous mask (word) | restore mask, return | restore mask, pop |
| `<underflow>` | previous chunk | pop chunk | pop chunk |
| `<profile>` | source label ref | pop, return | pop |
| `<capture>` | none | snapshot boundary, return | pop |

## 4. Exception and overflow contract

- The Haskell exception value is `ghcjvm.rts.HsException`. It is not a
  `Throwable`. Payload is one closure reference plus a stable tag string.
- `Abi.RAISE` is the only way generated or runtime code starts an unwind.
  The dispatcher does not catch `Throwable` and reinterpret it.
- Logical overflow (`Fiber.reserve` would pass `default_stack_limit_slots`)
  raises tag `stackOverflow`. A `<catch>` frame may catch it. No supported
  test may observe `java.lang.StackOverflowError`.
- Uncaught raise ends the run with a deterministic stack summary, exit status
  fault, not an uncaught Java exception.
- Mask is an `int` on `Fiber` (`0` unmasked, `1` masked). Asynchronous
  delivery is Goal 0008 and must not be implemented here. Mask restore is
  still required so Goal 0008 inherits a frame, not a Java local.

## 5. Capture and roots

- Stack capture walks explicit frames only and prints a deterministic line
  per frame: shape name, then slot summary. No timestamps, no identity hash
  codes, no Java stack frames.
- The development root check remains `Fiber.liveExtentViolation`. A planted
  test that leaves a reference only in a Java local, or a stale register,
  must be rejected at the next safe point. The production dispatcher does
  not read Java locals to recover Haskell state.

## 6. Paths this goal adds

| Path | Content |
|---|---|
| `docs/testing/GOAL-0007-FREEZE.md` | the bar |
| `docs/architecture/GOAL-0007-INTERFACE-MAP.md` | this map |
| `jvm/rts/src/ghcjvm/rts/HsException.java` | exception value |
| `jvm/rts/src/ghcjvm/rts/CatchFrame.java` | `<catch>` |
| `jvm/rts/src/ghcjvm/rts/MaskFrame.java` | `<mask>` |
| `jvm/rts/src/ghcjvm/rts/UnderflowFrame.java` | chunk link |
| `jvm/rts/src/ghcjvm/rts/ProfileFrame.java` | source label |
| `jvm/rts/src/ghcjvm/rts/CaptureFrame.java` | capture boundary |
| `jvm/rts/src/ghcjvm/rts/StackCapture.java` | deterministic summary |
| `jvm/rts/test/...` | frame, unwind, overflow, capture, hidden-local units |
| `oracle/0007/corpus/`, `oracle/0007/expected/` | ≥ 80 differential stack programs |
| `tests/goal0007/` | differential runner |
| `oracle/0007/AC-STATUS.md` | completion evidence |

## 7. Ownership

One writer. `Fiber.java`, `Dispatcher.java`, and `Abi.java` are not split
across agents. Goal 0006 corpus and expected outputs are read-only.
