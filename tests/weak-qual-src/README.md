<!-- SPDX-License-Identifier: Apache-2.0 -->
# Weak qualification sources (Goal 0024 prep, SOURCE-ONLY)

Status: sources only. Nothing here has been compiled or run; every
"predicted stdout" block below is an UNVERIFIED prediction, not an oracle
or expected-output claim. This directory is unrelated to the frozen
oracles under `oracle/` and the conformance corpus under `conformance/`.

## r1 fix lineage (source-only, no runs)

Early source review found all 5 cases keying boxed `mkWeak` on `IORef`
keys, repeating two established -O1 hazards (documented in the reviewed
`WeakKeyLive` witness, FINDING 1/2): IORef-box identity splits under
unbox/rebox (stillborn weak even with the box held -- WEAKCHAIN-003
shape), and a plain `readIORef` root folds to a constant (cell dead at
GC, flag reads 0). All 5 cases are therefore rekeyed to the primitive
`MutVar#` inside the `IORef` via `mkWeakIORef` (base keying shape, never
the box); the live and repeat cases additionally root key and value with
an opaque `touch#` sequenced after the dereference, mirroring the
witness `touchPrim`, so -O0/-O1 agree by construction. Each case keeps
its original intent and stdout tag shape. Case C of the witness (pinned
key) stays excluded per its relabeling and is not mirrored here.

## Layout

Each `*.hs` file is a standalone `module Main` program using `base` only
(live/repeat cases additionally use `GHC.Exts`/`GHC.IO` for the opaque
`touch#` root), aimed at future `Main --io` runs:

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

Keying/roots: `mkWeakIORef` (primitive `MutVar#` key); opaque `touch#`
on key and value sequenced after `deRefWeak` and the key read.

Sequencing points: one `performGC`; key/value touched opaquely after it.

Predicted stdout (UNVERIFIED, shape unchanged by r1):

    WEAK-LIVE-KEY start
    WEAK-LIVE-KEY key=1
    WEAK-LIVE-KEY alive=True
    WEAK-LIVE-KEY end

### 2. `WeakDeadKey.hs` -- dead key

Intent: a key reachable only inside a `NOINLINE` helper reads `Nothing`
after two collections.

Keying/roots: `mkWeakIORef` (primitive `MutVar#` key); no roots by
intent -- the key must die.

Sequencing points: `performGC` twice after the helper returns.

Predicted stdout (UNVERIFIED, shape unchanged by r1):

    WEAK-DEAD-KEY start
    WEAK-DEAD-KEY alive=False
    WEAK-DEAD-KEY end

### 3. `WeakKeyValueCycle.hs` -- key/value cycle

Intent: value points back at key; the pair is reachable only via the weak
record, so the weak reads `Nothing` after two collections.

Keying/roots: `mkWeakIORef` on `keyRef` (primitive `MutVar#` key, so no
wrapper-identity hazard); no roots by intent.

Sequencing points: `performGC` twice after the `NOINLINE` helper returns.

Predicted stdout (UNVERIFIED, shape unchanged by r1):

    WEAK-CYCLE start
    WEAK-CYCLE alive=False
    WEAK-CYCLE end

### 4. `WeakSingleFinalizer.hs` -- single finalizer action

Intent: one `Just` finalizer action, closing over a counter only, fires
after key death.

Keying/roots: `mkWeakIORef` (primitive `MutVar#` key); no roots by
intent -- the key must die. Finalizer still closes over the counter only.

Sequencing points: `performGC`, then a bounded settle loop (up to 40
rounds of `performGC` + 50ms sleep) until the counter is positive.

Predicted stdout (UNVERIFIED, shape unchanged by r1):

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

Keying/roots: `mkWeakIORef` (primitive `MutVar#` key); opaque `touch#`
on key and value after the observations, so no auto-GC path is in play
at any -O level and only the explicit finalize calls matter.

Sequencing points: three back-to-back `finalize` calls; key/value
touched opaquely after.

Predicted stdout (UNVERIFIED, shape unchanged by r1):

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
- r1 added `touch#`-based opaque roots (cases 1, 5) and `mkWeakIORef`
  keying (all): Root should confirm the JVM backend gives `touch#` true
  keep-alive semantics and keys `mkWeakIORef` on the same primitive
  cell as native before any run pins -O0/-O1 agreement.
- Dead-path cases (2, 3, 4) hold no roots by intent; worth one explicit
  accidental-root review line (helper frames, `ThreadId`s, closures)
  before any run, mirroring the witness F1 checklist.
- All predictions above remain UNVERIFIED by design (zero-execution fix);
  no -O0/-O1 agreement claim may be pinned until native captures exist.
