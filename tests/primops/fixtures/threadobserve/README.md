# threadobserve compiled-Haskell corpus (listThreads#) + M1 census notes

SCALAR Haskell qualification for `listThreads#`: ordinary programs over
`GHC.Conc.listThreads` compiled by the pinned oracle GHC, with native
`-O0`/`-O1` expected outputs and a JVM differential driver. The future
JVM comparison runs these same sources through the compiled Haskell path;
until the coordinator registers the `listThreads#` Spec, the driver
enforces the native outputs plus the narrow-built JVM legs and reports
the full-path comparison as an explicit SKIP (never a weakened PASS).

M1 adds the scheduler-owned eligibility census plus the first
production-shaped collection caller (`ThreadCensus.collect` over the real
`WeakSnapshotTaker.take` / `WeakTrace.runPass` pass): every registered
fiber starts eligible, all non-DONE fibers stay eligible, and a DONE
fiber survives a published collection exactly when the pass retained it.
Census membership is never a semantic root. The JVM side of all four M1
acceptance probes is proven by the narrow `ThreadObserveCheck` legs (real
passes, never a registry-only listing or host `System.gc`); the matching
Haskell cases below are wired-unproven until the coordinator captures
their native outputs.

## Cases

Captured (native O0/O1 outputs in `expected/`, transcripts in
`transcripts/`):

| Case | Scenario | Expected stdout (O0 and O1 identical) |
|---|---|---|
| `ListThreadsSingle.hs` | main thread only | `True` (self member), `True` (all distinct) |
| `ListThreadsMulti.hs` | main + 3 children | `3` (cohort delta), `True` (all members) |
| `ListThreadsCrossCap.hs` | main + `forkOn 0/1`, `+RTS -N2` | `2` (caps), `2` (delta), `True` (members) |
| `ListThreadsSnapshot.hs` | s1 + concurrent spawner, s2 | `2`, `3` (deltas), `True` (s1 stable), `True` (s1 ⊆ s2) |

M1 probes (wired-unproven: sources only, NO captured outputs yet):

| Case | Scenario | Predicted stdout (UNCONFIRMED) |
|---|---|---|
| `ListThreadsMvarGated.hs` | live MVar-gated child, s1, post-spawn | `1`, `True`, `False`, `1` |
| `ListThreadsDoneKept.hs` | finished child, ThreadId kept, GC | `True`, `True` |
| `ListThreadsArrayKeeps.hs` | s1 + holder kept across GCs, s2 | `True`, `True`, `True`, `True` |
| `ListThreadsDropped.hs` | NOINLINE drop, text only, GC | `False`, `True` |

`expected/<Case>-O{0,1}.out` holds the captured bytes;
`transcripts/<Case>-O{0,1}.json` records the capture (command, oracle
GHC, exit code, sha256; same keys as the `conformance/` transcripts).

`jstg/` holds the compiler-emit fixtures (`LPositive`, `LRefuseArity`,
`LRefuseArity2`, `LRefuseResult`): this slice's allowlisted home, read by
`ThreadObserveEmitCheck` first (compiler-tree copies, if the coordinator
relocates them at integration, are honored as a fallback).

## Design rules (why the corpus looks like this)

* **Deltas, not absolute counts.** Native snapshots include RTS system
  threads with no JVM counterpart (measured on the pinned oracle:
  IO-manager `BlockedOnForeignCall` threads, a running timer thread, and
  the finished primordial TSO). Absolute counts can never agree across
  targets; cohort deltas and membership must, so only those are printed.
* **Barrier discipline, no producer wait.** Every spawned thread signals
  readiness, then blocks on a release gate (alive, never DONE) during
  enumeration; the observation requires no child completion, so the
  pinned may-or-may-not latitude for finished threads never arises for
  an observed cohort.
* **GC-settled baselines.** Each cohort case runs `performGC` before the
  baseline snapshot so a collectible finished thread cannot slip between
  the baseline and the observation; the delta is exact by construction.
* **Order unspecified.** Snapshots are compared by count and membership
  only, never by position.
* **DONE-ness is polled, never assumed.** The M1 DONE probes poll
  `threadStatus` to `ThreadFinished`/`ThreadDied` before collecting; a
  bare `takeMVar` only proves the last action ran, not that the thread
  exited.
* **Dropped means dropped.** The M1 drop probe keeps its id text behind
  a NOINLINE helper and forces it (`length` under `seq`) before GC: a
  lazy `show` thunk would itself retain the ThreadId and the probe would
  prove nothing.
* **No native empty case.** GHC always lists at least the main thread, so
  emptiness is covered by the retained narrow leg
  (`ThreadObserveCheck` `empty-length`), not by a Haskell program.
* **Out of scope:** `threadLabel#` and allocation counters need RTS
  state/design first and are not started here.

## Native build/run (OUTROOT-contained)

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
SDK=/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk
OUT=/tmp/obs-hs-out
export TMPDIR="$OUT/tmp"   # keep linker temps inside OUTROOT
"$GHC" --make -O0 -threaded -optl-L"$SDK/usr/lib" \
  -outputdir "$OUT/native/<Case>-O0/out" -o "$OUT/native/<Case>-O0/prog" \
  tests/primops/fixtures/threadobserve/<Case>.hs
"$OUT/native/<Case>-O0/prog" [+RTS -N2 -RTS]   # flags only for CrossCap
cmp expected/<Case>-O0.out <(run output)
```

The `-optl-L$SDK/usr/lib` flag is an outside-`nix-develop` link shim
(library search path only; no semantic effect) recorded verbatim in
every transcript `command`. The driver resolves and provenance-checks
the oracle GHC against `artifacts/native-ghc/manifest.json` (live
`binary_sha256` must match) before building.

## JVM differential driver

```sh
OUTROOT=/tmp/obs-hs-out tests/primops/fixtures/threadobserve/run-differential.sh
```

* Phase N (native): rebuilds the 4 captured cases x O0/O1, runs with the
  recorded RTS flags, byte-compares against `expected/`. Any mismatch
  fails. The 4 M1 probe sources are NOT built here (no captured outputs;
  coordinator-owned capture).
* Phase J (JVM narrow feed): narrow-builds `ThreadCensus` /
  `ThreadObserveOps` / `ThreadObserveCheck` and `ThreadObserveFamily` /
  `ThreadObserveEmitCheck`, requires `threadobserve-checks 72` and
  `threadobserve-emit-checks 30`.
* Phase D (verdict): probes `ThreadObserveEmitCheck registered` on the
  narrow-built classes. Pre-registration it is red
  (`registered-supported`), which the driver reports as
  `DIFFERENTIAL-VERDICT: SKIP full Haskell path (precondition missing:
  coordinator listThreads# Spec registration)`; a differently-shaped
  failure fails instead of weakening. When registration lands, the same
  probe gates the real Haskell-entry comparison (runner not in slice).

Narrow legs alone (same commands the driver uses):

```sh
OUT=/tmp/obs-hs-out
javac --release 25 -Xlint:all -Werror -sourcepath jvm/rts/src \
  -d "$OUT/classes-rts" jvm/rts/src/ghcjvm/rts/ThreadCensus.java \
  jvm/rts/src/ghcjvm/rts/ThreadObserveOps.java \
  jvm/rts/test/ghcjvm/rts/ThreadObserveCheck.java
javac --release 25 -Xlint:all -Werror -cp "$OUT/classes-rts" \
  -sourcepath jvm/compiler/src -d "$OUT/classes-compiler" \
  jvm/compiler/src/ghcjvm/compiler/ThreadObserveFamily.java \
  jvm/compiler/test/ghcjvm/compiler/ThreadObserveEmitCheck.java
timeout 120 java -Xmx1g -Xverify:all -cp "$OUT/classes-rts" \
  ghcjvm.rts.ThreadObserveCheck
timeout 120 java -Xmx1g -Xverify:all \
  -cp "$OUT/classes-compiler:$OUT/classes-rts" \
  ghcjvm.compiler.ThreadObserveEmitCheck family "$PWD"
```

## Lineage

M1 slice `0028-w4m1-census`, reconciled to base
`HEAD 92367ec5c9728b9c74e62ab3318b6a3a507539f5`. Seed corpus
(`ListThreadsSingle/Multi/CrossCap/Snapshot`, `expected/`,
`transcripts/`, `run-differential.sh` shape, `L*.jstg.json`) reused from
the retained W4 worktree's untracked ThreadObserve files; stale tracked
seed files were never copied (the M1 census/epoch/collection design is
new in this slice). Narrow legs observed on this base:
`threadobserve-checks 72`, `threadobserve-emit-checks 30`,
`registered` red on `registered-supported` (pre-registration).
