<!-- SPDX-License-Identifier: Apache-2.0 -->
# E6 FFM joint — verdict: UNRESOLVED, with an observed intermittent flip

`ac6: false`. FFI-001..010.

## Verdict

**`ffi` = UNRESOLVED.** Per-case `{PASS=7, PASS-WITH-BOUND=2, UNRESOLVED=1}`,
17/17 negative controls observed failing.

A specification verdict, not an engineering failure. Nine of ten cases are
determined by the frozen documents and all nine hold. FFI-006 is ungradeable.

## SUPERVISOR FINDING — the joint verdict is not stable

**This was not in the writer's report, which stated "0 failed assertions".** It
was found by re-running in the MAIN checkout instead of accepting the report.

The FIRST execution after the spike landed in the main tree produced:

```
FFI-006 observed=r=1,progressAtReturn=1,samples=nonzero,holderAlwaysA=false
  call_ran_its_full_budget_no_other_fiber_could_unblock_it=FAILED
  no_other_fiber_progressed_during_call=FAILED
  capability_never_left_the_calling_fiber=FAILED
failed_assertions_by_case = {FFI-006=3}
joint_ffi = FAIL-IMPLEMENTATION
```

18 further observations (15 `run`, 3 `check`) all produced retention
(`r=-1, progressAtReturn=0, holderAlwaysA=true`) and `joint_ffi = UNRESOLVED`
with `failed_assertions_by_case = {}`.

**One flip in 18 observations ≈ 5.6% observed rate.** Under R2 that does not
establish a rate of zero in either direction, and the flip is NOT dismissed as
noise. The likely mechanism is timing sensitivity on a cold JVM: FFI-006 measures
whether another fiber progresses during a foreign call, `check` runs `build` and
`forbidden` first, and the flip occurred on the first run after fresh file
placement. That is a hypothesis, not a confirmed cause.

**Consequences that must not be lost:**

1. A single CI or reviewer run of this joint can legitimately report
   `FAIL-IMPLEMENTATION`. The verdict recorded here is the majority observation,
   not a stable property.
2. The writer's "controllability demonstrated in both directions… same code
   path, one flag" is a claim about a TIMING-SENSITIVE measurement. It stands,
   but it is weaker than a deterministic demonstration.
3. FFI-006 needs a determinism fix (pin the rendezvous, as FFI-010 already does
   with `-Djdk.virtualThreadScheduler.parallelism=1`) before this joint can be
   graded PASS under any profile.

## FFI-006 is ungradeable, and the silent document is named

Required observation: "unsafe long call retains the **declared** capability".
There is no declaration.

- `RTS-SEMANTICS.md` §4 defers to a "safe/unsafe/interruptible policy" it never
  states.
- `COMPATIBILITY-CONTRACT.md` §4 says the **platform profile** lists that
  behaviour.
- `profiles/initial-profile.json` names platform profile
  `pure+ffm-darwin-aarch64` and lists none of it.
- **No document defining that platform profile exists in the tree.**

The word "declared" therefore has no referent. Graded under DECISION 2:
NOT-FALSIFIED on its falsifier ("behavior cannot be controlled"), which is
disproved — controllability was demonstrated both ways — contributing no
positive confirmation.

**This is the fourth joint blocked on the same missing artifact.**

## Three findings beyond the required observations

1. **An unsafe-style downcall stalls the whole JVM.** Measured, from the
   artifact: `gc_baseline_ms=4`, `gc_ms_best_during_ordinary_call=4`,
   `gc_ms_worst_during_critical_call=576`. `Linker.Option.critical` suppresses
   the thread-state transition so no safepoint can be reached. The safe/unsafe
   choice is therefore not only about the Haskell capability: an unsafe long call
   stalls host GC process-wide. Graded as an A/B pair — worst case for the
   blocking claim, best case for the non-blocking one.
   (The writer's prose said 582 ms; the artifact says 576 ms. The artifact governs.)
2. **FFM cannot validate a struct layout against the C declaration.** It rejects
   implausible layouts, but a well-formed WRONG layout is UB: same-size /
   wrong-offset returned a wrong value; wrong-size changed the AAPCS64 argument
   class and killed the JVM. Layout correctness is a compiler obligation.
3. **A confined arena gives no protection at the callback boundary.** An upcall
   stub in a confined arena was entered successfully from a pthread the JVM had
   never seen.

## The negative cases held — no FAIL-ARCHITECTURE

FFI-008 and FFI-009 produce deterministic safe failures on every supported path:
use-after-close and closed-segment-to-downcall raise `IllegalStateException`
(with `spike_touch_calls` proving C was never entered), confined cross-thread
raises `WrongThreadException`, shared-arena close under 4 readers x 32 rounds
rejected all 128 with 0 torn reads. FFI-009's gate design (a permanently mapped
stub in `Arena.global()` plus a revocable token) rejected 64/64 late calls, and
also 64/64 for the harder context-free C signature.

**The unsupported paths, run OUT OF PROCESS, show why that design is
load-bearing**: an owner-scoped stub called after `arena.close()` gives SIGSEGV
in `StubRoutines::upcall_stub_load_target` (child exit 134), and
`MemorySegment.ofAddress(a).reinterpret(n)` after close **read AND WROTE freed
memory and exited 0, silently**. `make forbidden` now fails the build if either
restricted call appears in the bytecode of any class except the out-of-process
probe — with a control proving the gate fires.

## Bounds and who inherits them

- **-> Goal 0015.** FFI-007: an interruptible call is cancellable only through a
  channel the caller owns; for arbitrary native code the only result is deferral
  to call return, and a call that never returns wedges its fiber. Force-killing
  native code is the falsifier itself.
- **-> Goal 0015.** FFI-009: a context-free C callback signature forces one
  permanently retained upcall stub per distinct callback registered. FFM offers
  no way to unmap a stub native code may still call, so unbounded dynamic
  registration leaks without bound.
- **-> Goal 0011 / 0015.** Layout correctness and the ban on
  `reinterpret`/`ofAddress` for guest-visible memory are compiler obligations.
- **-> operator.** The missing platform-profile document.

## N and bounds

FFI-004 N=200 (~1.5%); FFI-009 N=64 per shape (~4.7%); FFI-008 N=128 (~2.3%);
FFI-010 N=256 (~1.2%). Each is paired with a structural argument, and FFI-010's
scope is stated as the MAXIMAL one a runtime could promise so the choice cannot
flatter the result.

## Toolchain, recorded for attribution

```
cc_resolved_path   = /nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang
cc_version         = clang version 21.1.8   (arm64-apple-darwin)
cc_pinned_in_flake = NO (recorded finding: clang is not a flake input)
```

JDK Temurin 25.0.3+9, `--enable-native-access=ALL-UNNAMED`, no `--enable-preview`.

## Writer honesty note

Two of the spike's own assertions were wrong and were caught by its harness
rather than tuned away: an off-by-one in the FFI-004 depth expectation, and an
inverted control polarity on FFI-009 that the harness reported as
`VACUOUS-assertion-still-held`. Both were test defects; no threshold and no
required observation was changed.
