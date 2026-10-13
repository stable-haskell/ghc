<!-- SPDX-License-Identifier: Apache-2.0 -->
# Weak qualification sources (Goal 0024 prep, SOURCE-ONLY)

Status: sources only. Nothing here has been compiled or run; every
"predicted stdout" block below is an UNVERIFIED prediction, not an oracle
or expected-output claim. This directory is unrelated to the frozen
oracles under `oracle/` and the conformance corpus under `conformance/`.

## Layout

Each `*.hs` file is a standalone `module Main` program using `base` only,
aimed at future `Main --io` runs:

    Main --io PROGRAM.jar Main.main

where `main :: IO ()` takes the state token and returns a lifted value;
the launcher passes no `Int#` and prints nothing itself. Program bytes on
file descriptor 1 are the whole signal.

## stdin / argv bindings

None. No case reads stdin or argv; stdout lines are the only channel.
Line order within a case is fixed by construction; values after `=` are
the UNVERIFIED predictions.

## Cases

### 1. `WeakLiveKey.hs` -- live key

Intent: a rooted key keeps its weak dereferenceable across `performGC`.

Sequencing points: one `performGC`; key touched via `readIORef` after it.

Predicted stdout (UNVERIFIED):

    WEAK-LIVE-KEY start
    WEAK-LIVE-KEY key=1
    WEAK-LIVE-KEY alive=True
    WEAK-LIVE-KEY end

### 2. `WeakDeadKey.hs` -- dead key

Intent: a key reachable only inside a `NOINLINE` helper reads `Nothing`
after two collections.

Sequencing points: `performGC` twice after the helper returns.

Predicted stdout (UNVERIFIED):

    WEAK-DEAD-KEY start
    WEAK-DEAD-KEY alive=False
    WEAK-DEAD-KEY end

### 3. `WeakKeyValueCycle.hs` -- key/value cycle

Intent: value points back at key; the pair is reachable only via the weak
record, so the weak reads `Nothing` after two collections.

Sequencing points: `performGC` twice after the `NOINLINE` helper returns.

Predicted stdout (UNVERIFIED):

    WEAK-CYCLE start
    WEAK-CYCLE alive=False
    WEAK-CYCLE end

### 4. `WeakSingleFinalizer.hs` -- single finalizer action

Intent: one `Just` finalizer action, closing over a counter only, fires
after key death.

Sequencing points: `performGC`, then a bounded settle loop (up to 40
rounds of `performGC` + 50ms sleep) until the counter is positive.

Predicted stdout (UNVERIFIED):

    WEAK-FINALIZER start
    WEAK-FINALIZER fired=1
    WEAK-FINALIZER end

Note: the settle bound is a guess; native scheduling decides the true
round count. A `fired=0` line would mean the budget was too small (or the
backend never fires), not a fixed expectation.

### 5. `WeakRepeatFinalize.hs` -- repeat finalize

Intent: three explicit `finalize` calls on a live key run the action
exactly once; the weak reads dead afterwards. No GC or threads involved,
so this is the most deterministic case.

Sequencing points: three back-to-back `finalize` calls; key touched after.

Predicted stdout (UNVERIFIED):

    WEAK-REPEAT-FINALIZE start
    WEAK-REPEAT-FINALIZE key=1
    WEAK-REPEAT-FINALIZE fired=1
    WEAK-REPEAT-FINALIZE alive=False
    WEAK-REPEAT-FINALIZE end

## Open questions

- Settle budget for case 4: 40 x 50ms is arbitrary; Root should confirm
  against native timing before freezing any tolerance.
- Whether future qualification wants argv-driven repetition counts (kept at
  none for now to hold the stdout shape fixed).
- `Weak` liveness of `_w` in case 4 across the settle loop is assumed not
  to keep the key alive; worth one explicit review line before any run.
