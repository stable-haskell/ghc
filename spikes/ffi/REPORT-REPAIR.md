<!-- SPDX-License-Identifier: Apache-2.0 -->
# FFI repair — gate exit code and FFI-006 exit-race observation

**Joint:** `ffi` = **PASS-WITH-BOUND**
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-ffi-repair`
**Branch:** `agent/grok/0001-ffi-repair`
**HEAD (unchanged):** `dff91a9610ad1ea69176a718d445d2b7fa82012c`
**Commit:** none. Push: none.

---

## DEFECT 1 — gate exit code

**Where.** `Main.write` now returns 0 iff `joint_ffi` is `PASS` or
`PASS-WITH-BOUND` **and** no graded assertion failed; `Main.main` calls
`System.exit(code)`. Repeats exit 1 if `flips > 0`.

**Proof.** `-Dffi.forceFail=true` (`make gate-fail`): `GATE forced_failure=FAILED`,
`joint_ffi = FAIL-IMPLEMENTATION`, **GATE_FAIL_EXIT=2** (make wrapping Java 1).
Restored `make check`: **TEST1_EXIT=0**, **TEST2_EXIT=0**,
`joint_ffi = PASS-WITH-BOUND`, `failed_assertions_by_case = {}`.

---

## DEFECT 2 — observer exit race

**Cause (established, not adopted from the sketch).** The entry latch only
orders *start*. A then did `popForeign` then `cap.release` while the observer
looped on a plain `ArrayDeque.isEmpty()` and then `cap.holder()`. Those two
reads were not one critical section with teardown. Reviewer: 3/600 with
`r=-1` and `progressAtReturn=0` — retention held, `holderAlwaysA` flipped.

**Fix.** `Capability.inCall` and `holder` mutate only under `Capability.lock`.
A `enterCallWindow()` after pushForeign, then the entry latch. After the native
call, `leaveCallWindow()` (sets `inCall=false`) **before** pop/release. The
observer only samples via `sampleCallWindow`, which reads `inCall` and `holder`
in one lock section: `0` = window closed (stop), `1` = in window and held by A,
`-1` = in window and not held by A.

**Structural argument — entry.** A acquires, pushForeign, `enterCallWindow`,
then counts down. B and the observer `await` that latch. Happens-before: A is
in the window (and, on the retain path, holds the cap) before they run.

**Structural argument — exit.** A sets `inCall=false` and only then pops and
releases, all holder/`inCall` writes under the same lock. The observer never
records a sample unless `inCall` is still true in that same section. Therefore
it cannot observe `holder != A` from teardown while `inCall` is true. The old
`isEmpty()` then `holder()` pair is gone.

**R7.** `sampleHolderAfterTeardown` reads `holder()` after joins (after the
window closed): observed `r=-1,progressAtReturn=0,holderAlwaysA=false` —
retention held, only the observation flipped, `control[...]=fired`.

**N=600, flips=0, bound ~3/600 = 0.005.** Observed sample, not a zero-rate
claim.

---

## Also recorded, not fixed

`spikes/ffi/results/ffi-measurements.txt` is tracked and embeds PIDs/SIGSEGV
addresses, so it cannot match `SHA256SUMS` after a run. Governor decision
whether to untrack it.

---

## R7

`controls_vacuous = 0`. New: `sampleHolderAfterTeardown`. Prior FFI-006
controls still fire.

---

## Porcelain

`git status --porcelain=v1 -uno`:

```
 M spikes/ffi/Makefile
 M spikes/ffi/results/ffi-cases.txt
 M spikes/ffi/results/ffi-measurements.txt
 M spikes/ffi/src/jvmghc/spike/ffi/Cases2.java
 M spikes/ffi/src/jvmghc/spike/ffi/Defects.java
 M spikes/ffi/src/jvmghc/spike/ffi/Main.java
 M spikes/ffi/src/jvmghc/spike/ffi/Rt.java
```

No writes outside `spikes/ffi/`.
