<!-- SPDX-License-Identifier: Apache-2.0 -->
# Weak qualification sources (Goal 0024 prep, SOURCE-ONLY)

Status: sources only. Nothing here has been compiled or run; every
"predicted stdout" block below is an UNVERIFIED prediction, not an oracle
or expected-output claim. This directory is unrelated to the frozen
oracles under `oracle/` and the conformance corpus under `conformance/`.
The single authorized compile-only probe (see "r2 preflight" below)
proves the shared helper pattern typechecks; it proves NOTHING about
outputs, and the five files themselves still await their first compile.

## r2 fix lineage (source-only, no runs)

Source review found the r1 "type-checked by review" note FALSE: r1
called `mkWeakIORef key val Nothing` / `mkWeakIORef key val (Just ...)`
(a 3-argument shape) imported from `System.Mem.Weak`. The pinned facts:

- `System.Mem.Weak` does NOT export `mkWeakIORef`. Its weak-construction
  exports are `mkWeak`, `mkWeakPtr`, `mkWeakPair` (plus `deRefWeak`,
  `finalize`, `addFinalizer`, handler functions).
  (pinned source: `libraries/base/src/System/Mem/Weak.hs`, module
  export list; general `mkWeak` implementation in
  `libraries/ghc-internal/src/GHC/Internal/Weak.hs`)
- `Data.IORef` exports `mkWeakIORef :: IORef a -> IO () -> IO (Weak (IORef a))`:
  TWO arguments (ref, finalizer action -- a plain `IO ()`, not `Maybe`),
  returning a weak whose value is fixed to the `IORef` itself.
  Internally it keys `mkWeak#` on the primitive cell:
  `mkWeakIORef r@(IORef (STRef r#)) (IO finalizer) = ... mkWeak# r# r finalizer ...`.
  (pinned source: `libraries/ghc-internal/src/GHC/Internal/Data/IORef.hs`)
  No case here is a deliberate key-as-value fit for the genuine 2-arg
  API (the cycle case needs `Weak Node`; the rest need `Maybe`-action
  and token/IORef values), so none uses it.
- General interface: `mkWeak :: k -> v -> Maybe (IO ()) -> IO (Weak v)`.
  (pinned source: `libraries/ghc-internal/src/GHC/Internal/Weak.hs`)
- Primops (`compiler/GHC/Builtin/primops.txt.pp`, "Weak pointers"
  section, ~lines 3385-3432):
  `mkWeak# :: a -> b -> (State# RealWorld -> (# State# RealWorld, c #)) -> State# RealWorld -> (# State# RealWorld, Weak# b #)`
  (key must be pointer-represented: lifted or unlifted);
  `mkWeakNoFinalizer# :: a -> b -> State# RealWorld -> (# State# RealWorld, Weak# b #)`;
  `deRefWeak# :: Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, a #)`;
  `finalizeWeak# :: Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, State# RealWorld -> (# State# RealWorld, b #) #)`;
  `touch# :: a -> State# s -> State# s` (code_size 0, ReadWriteEffect).
- `Weak`'s constructor is exposed only via `GHC.Weak` (`Weak(..)`);
  `System.Mem.Weak` keeps it abstract. The `IORef`/`STRef` constructors
  used to extract the key cell come from `GHC.IORef` (`IORef(..)`) and
  `GHC.STRef` (`STRef(..)`): `newtype IORef a = IORef (STRef RealWorld a)`,
  `data STRef s a = STRef (MutVar# s a)`. All four `GHC.*` modules are
  base exposed-modules (pinned `libraries/base/base.cabal.in`).
- Precedent for `import GHC.Exts` + direct `mkWeak#` use: frozen corpus
  `oracle/0005/corpus/N05Weak/N05Weak.hs`.

Repair (per Root qual-sources review): all 5 cases allocate keys with
public `newIORef`, extract the IORef's `MutVar#` (`IORef (STRef key#)`
unwrap -- the key is never re-boxed, and no raw `Weak#`/`MutVar#`
travels through lifted `IO`), key raw `mkWeak#`/`mkWeakNoFinalizer#`
on that primitive with arbitrary lifted value + `Maybe` finalizer, and
wrap the resulting `Weak#` in the lifted `Weak` constructor so the
public `deRefWeak`/`finalize` types are preserved:

- `mkWeakCell :: IORef k -> v -> Maybe (IO ()) -> IO (Weak v)` (both
  legs defined verbatim, canonical, in every file).
- `touchPrim :: IORef a -> IO ()` is the opaque `touch#` root on the
  primitive cell inside the IORef (reviewed witness shape), sequenced
  after observation. Live and repeat cases touch KEY ONLY; an
  independent val touch would hide a conditional-retention failure.
- Live case: the value is allocated inside a `NOINLINE` helper and is
  reachable solely via the weak record; the payload (99) is read ONLY
  through the returned weak value (`-1` sentinel on unexpected
  `Nothing`), proving conditional value retention, not just the flag.
  New stdout line `WEAK-LIVE-KEY payload=99` (review-forced change).
- Repeat case: new live-before-first-call control (`before=True`)
  proves the weak is alive before the first `finalize`, so a dead read
  later cannot masquerade as explicit-finalize behavior. "No GC or
  threads" in this case means no explicit `performGC`/`forkIO`, not no
  auto-GC. New stdout line `WEAK-REPEAT-FINALIZE before=True`
  (review-forced change).
- The r1 box-split hazard analysis stands (keying is on the primitive
  cell, never the box); internal weak types are back to `Weak (IORef
  Int)` (cases 1, 2, 4) and `Weak Node` with `Node` holding the key
  `IORef` (case 3). Case C of the witness (pinned key) stays excluded
  per its relabeling and is not mirrored here.

## r2 preflight (sole authorized execution; compile-only, no runs)

One tiny probe mirroring the exact helper/import shapes (both
`mkWeakCell` legs, `touchPrim`, the `IORef`/`STRef` unwraps, the
`mkLive`/`mkDead`/`mkCycle`/`mkFinalized` NOINLINE shapes, the
payload-through-weak and before-control reads, every import line used
across the 5 files):

    cd /tmp/weak-qualsrc-r2-own && timeout 120 \
      /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
      -fno-code Probe.hs

Result: exit 0, `[1 of 1] Compiling Main ( Probe.hs, nothing )`, zero
warnings. Proves: the IORef-extract `mkWeakCell`/`touchPrim` pattern and
all `GHC.Exts`/`GHC.IO`/`GHC.IORef`/`GHC.STRef`/`GHC.Weak`/`System.Mem`/
`System.Mem.Weak`/`Data.IORef`/`Control.Concurrent` imports typecheck
under the pinned GHC -- including `touch#` applied to the extracted
`MutVar#` (the phase-2 levity watch item: resolved, compiles). Proves
NOTHING about outputs, GC behavior, -O0/-O1 agreement, or any of the 5
files individually (all still await their first compile; no batch
capture, no native execution).

Lineage note: the first probe draft returned a raw `MutVar#` through
`IO` and failed honestly with GHC-83865 (`IO`'s parameter must be
lifted); an interim lifted-`Cell`-holder draft compiled clean, then the
Root sharpening mandated extracting the IORef's own `MutVar#` instead
(no re-boxing), which is the final v3 shape above. The r1 sources were
never compiled or run.

## r1 fix lineage (HISTORICAL; compile claim FALSE, shapes superseded)

Early source review found all 5 cases keying boxed `mkWeak` on `IORef`
keys, repeating two established -O1 hazards (documented in the reviewed
`WeakKeyLive` witness, FINDING 1/2): IORef-box identity splits under
unbox/rebox (stillborn weak even with the box held -- WEAKCHAIN-003
shape), and a plain `readIORef` root folds to a constant (cell dead at
GC, flag reads 0). r1 therefore rekeyed to the primitive `MutVar#`
inside the `IORef` via a presumed 3-argument `mkWeakIORef` imported
from `System.Mem.Weak`, with opaque `touch#` roots in the live and
repeat cases. That API shape does not exist (see r2 lineage above);
the r1 "type-checked by review" note was false. r2 keeps r1's hazard
analysis but replaces the mechanism throughout with review-mandated
primop-backed helpers.

## Layout

Each `*.hs` file is a standalone `module Main` program using `base` only
(all additionally use `GHC.Exts`/`GHC.IO`/`GHC.IORef`/`GHC.STRef`/
`GHC.Weak` for the raw-cell helpers, the `IORef`/`STRef` unwraps, and
the `Weak` constructor), aimed at future `Main --io` runs:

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

Intent: a rooted key keeps its weak dereferenceable across `performGC`,
and the weak-retained value payload reads back through the weak.

Keying/roots: `mkWeakCell` (primitive `MutVar#` key); value allocated
in a `NOINLINE` helper, reachable solely via the weak record; key-only
opaque `touchPrim` sequenced after `deRefWeak`, the key read, and the
payload read. No value root by design.

Sequencing points: one `performGC`; key touched opaquely after it.

Predicted stdout (UNVERIFIED; `payload=` line added by r2 review):

    WEAK-LIVE-KEY start
    WEAK-LIVE-KEY key=1
    WEAK-LIVE-KEY alive=True
    WEAK-LIVE-KEY payload=99
    WEAK-LIVE-KEY end

### 2. `WeakDeadKey.hs` -- dead key

Intent: a key reachable only inside a `NOINLINE` helper reads `Nothing`
after two collections.

Keying/roots: `mkWeakCell` (primitive `MutVar#` key); no roots by
intent -- the key must die.

Sequencing points: `performGC` twice after the helper returns.

Predicted stdout (UNVERIFIED, shape unchanged by r1/r2):

    WEAK-DEAD-KEY start
    WEAK-DEAD-KEY alive=False
    WEAK-DEAD-KEY end

### 3. `WeakKeyValueCycle.hs` -- key/value cycle

Intent: value points back at key; the pair is reachable only via the weak
record, so the weak reads `Nothing` after two collections.

Keying/roots: `mkWeakCell` on the key `IORef` (primitive `MutVar#` key,
so no wrapper-identity hazard); `Node` holds the key `IORef`; no roots
by intent.

Sequencing points: `performGC` twice after the `NOINLINE` helper returns.

Predicted stdout (UNVERIFIED, shape unchanged by r1/r2):

    WEAK-CYCLE start
    WEAK-CYCLE alive=False
    WEAK-CYCLE end

### 4. `WeakSingleFinalizer.hs` -- single finalizer action

Intent: one `Just` finalizer action, closing over a counter only, fires
after key death.

Keying/roots: `mkWeakCell` (primitive `MutVar#` key); no roots by
intent -- the key must die. Finalizer still closes over the counter only.

Sequencing points: `performGC`, then a bounded settle loop (up to 40
rounds of `performGC` + 50ms sleep) until the counter is positive.

Predicted stdout (UNVERIFIED, shape unchanged by r1/r2):

    WEAK-FINALIZER start
    WEAK-FINALIZER fired=1
    WEAK-FINALIZER end

Note (bounded observation, not a tolerance claim): `fired=1` is observed
delivery by that sample, not a no-duplicate proof; a `fired=0` line
leaves the cause unresolved (settle delay too short, accidental root,
registration gap, scheduling -- NOT established as budget-vs-never-fires).

### 5. `WeakRepeatFinalize.hs` -- repeat finalize

Intent: the weak is observably alive before the first call; then three
explicit `finalize` calls on a live key run the action exactly once and
the weak reads dead afterwards. No explicit `performGC`/`forkIO`
(auto-GC is not excluded), so this is the most deterministic case.

Keying/roots: `mkWeakCell` (primitive `MutVar#` key); the value is
never read or rooted after creation; key-only opaque `touchPrim` after
the observations.

Sequencing points: one `deRefWeak` control read before the first
`finalize`; three back-to-back `finalize` calls; key touched opaquely
after.

Predicted stdout (UNVERIFIED; `before=` line added by r2 review):

    WEAK-REPEAT-FINALIZE start
    WEAK-REPEAT-FINALIZE before=True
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
- Only the shared helper pattern has been compile-proven (probe exit 0);
  the 5 files themselves await their first compile before any run, and
  Root should confirm the JVM backend gives `touch#` true keep-alive
  semantics and keys `mkWeak#` on the same primitive cell as native
  before any run pins -O0/-O1 agreement. (`touch#`-on-`MutVar#` levity
  now compiles natively; backend semantics stay open.)
- Dead-path cases (2, 3, 4) hold no roots by intent, and case 1 holds no
  value root by intent; worth one explicit accidental-root review line
  (helper frames, `ThreadId`s, closures, in-scope dead bindings at -O0)
  before any run, mirroring the witness F1 checklist.
- All predictions above remain UNVERIFIED by design (zero-execution fix
  apart from the compile-only probe, which proves nothing about outputs);
  no -O0/-O1 agreement claim may be pinned until native captures exist.
