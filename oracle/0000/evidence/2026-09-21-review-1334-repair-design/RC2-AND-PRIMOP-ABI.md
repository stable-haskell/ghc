<!-- SPDX-License-Identifier: Apache-2.0 -->
# Design note — RC-2 BLOCK resume and primop calling ABI

**Status:** options only. No implementation in this step.
**Authority:** AGENTS.md rule 7 — architecture-sensitive; stop for a fresh
read-only adversarial review before choosing.
**Context:** periodic review of `review-1334` repair branch
`agent/grok/review-1334-repairs` (stacked on `c28383c0`). Repairs C1–C6 landed;
RC-2 and the primop calling-ABI extension are explicitly out of blind-patch
scope per the 2026-09-21 governor directive.

Evidence (not authority): `docs/research/review-2026-09-21/03-rts-core.md` RC-2;
`docs/research/review-2026-09-21/05-rts-memory-goal0011.md` MM-1 and primop
inventory; `Codegen.primop` refusing references today
(`jvm/compiler/.../Codegen.java` around the `v.ref()` check in `primop`).

---

## 1. RC-2 — `Abi.BLOCK` has no resume point

### Problem (FACT from review + RC-1 fix interaction)

When a block returns `Abi.ENTER` after pushing saved locals and a return
`Info`, and `Thunk.enter` / an MVar wait returns `Abi.BLOCK`, `f.next` still
names the **caller block**. `Scheduler.step` resumes with
`Dispatcher.run` → `CONTINUE` → re-run that block from its first instruction.
The push sequence runs again: duplicate frames, double effects, INV-STACK-003
pressure.

RC-1 now correctly re-queues waiters via `scheduler.ready`. That makes RC-2
**more** observable under the real scheduler: woken fibers actually resume
and re-execute the entering block. Pre-RC-1, many waiters were simply lost.

SelfCheck / LitmusCheck already paper over this by installing a
`JustEnter` / `EnterThunk` resume `Info` by hand after wake.

### Options

| ID | Option | Sketch | Pros | Cons / risks |
|----|--------|--------|------|----------------|
| A | **Runtime `ReEnter` Info** | On every `Abi.BLOCK` producer (`Thunk.parkWaiter`, MVar, STM, timer, NIO), set `f.next = ReEnter.frame()` where `ReEnter` is `return Abi.ENTER` with `r[0]` already the wait target (or MVar resume convention). | Small RTS change; matches harness; one place per wait kind | Must define resume register conventions per wait structure; easy to miss a producer (same class as CC-2) |
| B | **Compiler-installed resume label** | Codegen, for every `ENTER` that may block, emits a sibling resume block that only re-issues `ENTER` without re-pushing; park path stores that label in `f.next` before `BLOCK`. | Exact INV-STACK-003: resume is an Info on the Haskell stack / fiber | Touches every ENTER site; needs a naming/ABI rule; larger compiler surface |
| C | **Dispatcher BLOCK restart protocol** | `Dispatcher` records bytecode-ish resume differently: e.g. on BLOCK, set `f.next` to current `Info` but a flag `resumeEnterOnly`; CONTINUE honors the flag | Localized to Dispatcher | Flag is Java-local state across a safe point unless stored on Fiber — still a new Fiber field; easy to get wrong with async delivery |
| D | **Defer: refuse BLOCK under scheduler until A/B** | Harness-only BLOCK; scheduler treats unexpected BLOCK as FAULT | Honest gate | Blocks Goals 0009+ semantics that already use BLOCK |

### Non-goals for the first land

- Fixing RC-2 by weakening tests that hand-install `JustEnter`.
- Claiming MVar/STM/timer/NIO are correct if only `Thunk.parkWaiter` is fixed.

### Suggested review questions

1. Is option A acceptable under ADR 0012 (Info as sole resume currency) without a Fiber flag?
2. Must every BLOCK producer share one SPI (`park(Fiber, resumeInfo)`) so a new wait structure cannot omit the resume install (parallel to CC-2's cancel SPI)?
3. Does async delivery (`clearBlockForAsync` → RAISE) require a different resume than black-hole wake?

### Minimum regression (when implementing)

- (−) R1 shape: push one saved slot + return Info, park on black hole, resume via scheduler; `framesPushed` unchanged by resume; return block runs once.
- (+) Already-evaluated thunk: still exactly one push.
- Matrix: MVar take BLOCK resume; STM retry wake (if in scope).

---

## 2. Primop calling ABI — references and `State#`

### Problem (FACT)

`Codegen.primop` today:

- Looks up `Primops.Spec` by name.
- Requires `args.size() == spec.arity()`.
- **Refuses any argument with `v.ref()`** (`Failure("primop … given a reference")`).
- Emits only word-lane ops from the current `Primops.java` table (~70 of ~585 GHC primops).

Goal 0011 / 0013 need memory and concurrency primops whose unarised STG
arguments include heap references (`MutableByteArray#`, `MutVar#`, `MVar#`,
`TVar#`, `State#`, etc.). `State#` is zero-width after unarisation in many
shapes but still appears in GHC's primop signatures; reference payloads are
not optional.

Blindly deleting the `v.ref()` refusal without a Spec extension will mis-assign
lanes (word vs ref) and violate ADR 0012 register conventions.

### Options

| ID | Option | Sketch | Pros | Cons / risks |
|----|--------|--------|------|----------------|
| A | **Extend `Primops.Spec` with per-arg reps** | `Spec` carries `Rep[] args` / `Rep[] results` (word vs ref, and later sized). Codegen loads refs with `aload` / stores with `astore`; words stay on the long lane. Generate Spec rows from pinned `primops.txt.pp`. | Matches JSTG unarised calling; one table drives compiler + docs + stubs | Large freeze (F1 in roadmap); must classify zero-width / `State#` / void |
| B | **Two-tier Spec** | Keep word-only Spec for arithmetic; add `RefPrimop.Spec` for heap ops with an explicit allowlist | Smaller first land for Goal 0011 | Two code paths; drift risk |
| C | **Lower ref primops as ordinary calls** | Treat array/MutVar ops as RTS method invokes with hand-written Codegen cases, not the generic `primop` emitter | Fast path for 0011 | Bypasses the inventory discipline; hard to scale to 585 |
| D | **Refuse with classified inventory** | Until Spec lands, every non-word primop is an Admission/Codegen refusal naming the primop and `target_defined` / `unsupported` row | Honest; unblocks differential planning | No executable memory primops until Spec lands |

### Interaction with Goal 0011 MM-1

MM-1 (no memory primop admitted) is the inventory gap. Option A+D sequencing:
freeze the table (F1) → implement Spec-driven word+ref lowering for the Goal
0011 families → keep refusal for unclassified rows. Option C alone does not
discharge MM-1's "generate the inventory" obligation.

### Suggested review questions

1. Is `State#` always zero-width at codegen-input STG for the Goal 0011 set, or must Spec model it explicitly?
2. Does ADR 0012 need a revision for primop result tuples that mix word and ref lanes, or does existing `deliver` / unarisation already cover it?
3. Should the first land be D (refuse closed) + F1 table only, with executable ref primops in a follow-up goal?

### Minimum regression (when implementing)

- (−) A primop Spec that declares a ref arg must not hit today's "given a reference" refusal; a word-only Spec must still refuse a ref.
- (+) Existing arithmetic corpus unchanged.
- (−) Unclassified primop name still refuses closed.

---

## 3. Stop condition

No code change for RC-2 or primop Spec in this repair round.
Operator-requested next step: fresh read-only adversarial review of this note
(and the C1–C6 diffs) before selecting options or opening an ADR / goal edit.
