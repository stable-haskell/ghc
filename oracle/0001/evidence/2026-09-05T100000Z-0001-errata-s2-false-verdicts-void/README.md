<!-- SPDX-License-Identifier: Apache-2.0 -->
# ERRATA — S-2 was FALSE, S-3 unsupported; three joint verdicts void

`ac6: false`. The most serious error of Goal 0001, made by the supervisor.

Reviewer: Opus 5, adversarial, read-only. Its verdicts:
`reachability CHANGE-TO-UNRESOLVED`, `deadlock CHANGE — VOID`,
`ffi CHANGE-TO-UNRESOLVED`. **All three are accepted.**

## S-2 was FALSE, and a frozen document already said so

`SELECTED-SEMANTICS.md` S-2 stated: "a mutual blocked cycle classifies ONE fiber,
not both." **It classifies every participant.**

The probe was broken. `BlockedProfile.hs::dead002` used a helper that forked a
fiber AND THEN WAITED for its result:

```haskell
a <- inFiber (takeMVar mvB >>= putMVar mvA)   -- forks A, waits up to 3s
b <- inFiber (takeMVar mvA >>= putMVar mvB)   -- only THEN forks B
```

A blocked on `mvB` while **B did not yet exist**. No cycle existed to detect, so
A could not be classified and timed out. "One participant" was an artifact of
sequential construction.

Corrected probe (`S2Fixed.hs`, forks both BEFORE observing): `classifiedCount=2`,
**10/10**. The reviewer independently measured rings of 2/3/4/8 giving 2/3/4/8
classified, `completed=0`, N=20, stable across four GHC versions.

**`docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md:25` already stated DEAD-002's
required observation as "both classified through selected GHC behavior."** That
is a frozen, protected document which had been read earlier in the same session.
A measurement contradicting a frozen document is a reason to re-examine the
measurement FIRST. That step was skipped.

### What the false selection corrupted

1. DEAD-002 was regraded FAIL-IMPLEMENTATION against it. The prototype's
   `classifiedCount=2` was **correct**.
2. The contract's ONE justified repeat was spent modifying a working classifier
   to match a false target.
3. The repair's negative control was left asserting that correct GHC behaviour
   must fail.

Reverted: `DeadlockPass.java`, `DeadMain.java` restored to their pre-repair
state; DEAD-002's assertion corrected from `classified == 1` to `classified == 2`
with the failure recorded inline. DEAD-002 now PASSES with the original
prototype.

**The `deadlock` verdict is VOID.** It re-enters at UNRESOLVED. Whether the spent
repeat is restored is a governor/operator decision, not the supervisor's: the
repeat was consumed on the supervisor's error, not the writer's.

## S-3 is WITHDRAWN — unsupported by its own probe

S-3 claimed a live `ThreadId` PREVENTS blocked-indefinitely classification. The
probe created the MVar in `main`:

```haskell
mv  <- newEmptyMVar
tid <- forkIO (classify (takeMVar mv) >>= putMVar box)
```

`main` retained `mv`, so the runtime could never declare the fiber
blocked-indefinitely — main might still fill it. The observed `TIMEOUT` was
caused by main's reference, not by the handle, and the probe had NO CONTROL
distinguishing them.

Corrected probe (`S3Fixed.hs`, MVar created inside the fiber, handle held vs
dropped): `withLiveThreadId=TIMEOUT`, `withoutIt=TIMEOUT`, **8/8 identical**. No
observable difference, so the claim is unsupported in either direction.

**Status UNRESOLVED.** No thread-handle profile is selected. DEAD-004 therefore
returns to NOT-FALSIFIED with no positive confirmation, under DECISION 2.

## The common root

Both failures are the same shape: a probe whose CONSTRUCTION made the
interesting outcome unobservable, producing a clean, stable, repeatable
measurement of the wrong thing. N=20 with 0 variation was reported for both. The
stability was real; the relevance was not.

**A bound describes the sampling, never the construction.** S-2 and S-3 each
carried an honest "~15%" bound while measuring an artifact. No amount of
repetition would have exposed either. What exposed them was a reviewer
constructing the experiment differently.

## Reviewer findings accepted without independent re-verification

Recorded as the reviewer's, not confirmed by the supervisor:

- `ffi`: the latch closes the ENTRY race but not the EXIT race
  (`Cases2.java:47-48` pops the frame and releases the capability
  non-atomically; the observer at `:86-88` reads a plain non-volatile deque).
  Measured 3 flips in 600 latched runs (~0.5%), where `r=-1` and
  `progressAtReturn=0` show retention actually HELD and only the observation
  flipped. So `README.md:57`'s "the race is closed by construction" is
  measurably false, and R2 is satisfied by neither sample nor structure.
- `ffi`'s gate cannot report failure: no `System.exit` anywhere in
  `spikes/ffi/src/`, so `make -C spikes/ffi check` returns 0 whether the joint is
  PASS-WITH-BOUND or FAIL-IMPLEMENTATION. The "verified in the MAIN checkout,
  exit 0" claim in `c6a7f2c` verified nothing. Contrast
  `spikes/deadlock/DeadMain.java:169`, which does return 2.
- `reachability`: the prior review's defects are unrepaired — `ADMIN_ONLY` still
  never constructed, 2 of 10 rows have controls, and reverting `dc46016` leaves
  `hrp-outcomes.txt` byte-identical, so the suite cannot detect the loss of the
  fix its correctness depends on.
- `make ready` runs no spike at all (`Makefile:63,66`).

## Status

| joint | recorded | now |
|---|---|---|
| reachability | PASS | **UNRESOLVED** |
| deadlock | PASS | **VOID -> UNRESOLVED** |
| ffi | PASS-WITH-BOUND | **UNRESOLVED** |
| stack | PASS-WITH-BOUND | unchanged, not re-reviewed |
| classfile | PASS | unchanged, not re-reviewed |
| storage | UNRESOLVED | unchanged |

**The continuation manifest MUST HOLD at `authorizes: null`.** Nothing here is
`FAIL-ARCHITECTURE`; all three are recoverable with precisely-named fixes. But
the manifest would otherwise authorize on a semantics selection that was
backwards, a suite that cannot see its own fix reverted, and a gate that cannot
return non-zero.

## Note on the reviewer

It first CONFIRMED `ffi`, having read the latch and reasoned that it closed the
race by construction — correct about the entry path, never checking the exit
path. It caught itself by running the case 600 times. That is the same error
shape as S-2: a correct local observation supporting an inference nobody tested.
Its structural arguments in this review deserve the same treatment.
