# stm-transactions fixture (Goal 0028; prep-only, OWED)

`Main.hs` (module Main) is a single-threaded deterministic high-level
STM demo: three fixed transaction cases, printing exactly
`stm:start\nstm:commit\nstm:orelse\nstm:nested\nstm:done\n` (52B).

Each case prints its marker only when every predicate holds; a failed
predicate raises its distinct error label instead (no marker, nonzero
exit, stderr from the uncaught `error`). The test asserts the exact 52
stdout bytes, rc 0, and empty stderr on every leg.

## Why `GHC.Internal.Conc.Sync` directly

All six names are DEFINED in `GHC.Internal.Conc.Sync` in the pinned
source (`Sync.hs`: `STM` :676, `atomically` :781, `retry` :789,
`orElse` :798, `TVar` :841, `newTVarIO` :857, `readTVar` :873,
`writeTVar` :877; export list :81-91). There is no
`GHC.Internal.STM[.TVar]` module in this ghc-internal to depend on,
and no `stm`-package snapshot dependency is taken. The module is in
the shipped 207-document snapshot, so the direct defining-module
import resolves identically to the scheduling fixture's public
re-export precedent (GHC elaborates re-exports to defining-module Ids
before JSTG export; here no elaboration is even needed).

Primop closure of the six bodies: `atomically#`, `retry#`,
`catchRetry#` (via `orElse`), `newTVar#`, `readTVar#`, `writeTVar#`.
All six lower in `StmFamily.java` (no refusal at source level);
`sameTVar#` (the `Eq TVar` instance) is never used -- only `Int`
payloads are compared.

## Cases and predicates

1. `stm:commit` -- one transaction writes 41 then reads it back;
   a second transaction reads the committed value.
   `stm:commit-value` (in-transaction readback is 41),
   `stm:commit-readback` (post-commit read is 41).
2. `stm:orelse` -- the left alternative writes 111 then `retry`s, so
   its effects roll back; the right alternative first reads v
   (pristine 0 -- rolled-back 111 absent before the fallback
   writes), then writes 222 and reads it back; a post-commit read
   observes 222, never 111.
   `stm:orelse-pristine` (pre-write read is 0),
   `stm:orelse-value` (fallback result is 222),
   `stm:orelse-rollback` (rolled-back 111 is absent post-commit).
   This mirrors the protected raw-corpus rollback property
   (`StmOrElseRollback`: left writes-then-retries, right observes the
   pre-left state) through the high-level API.
3. `stm:nested` -- nested `orElse` resolves deterministically to the
   first non-retrying branch: `inner = retry `orElse` (write 7, read)`
   yields 7 without retrying, so `outer = inner `orElse` (write 9,
   read)` never runs the 9 branch; a post-commit read observes 7.
   `stm:nested-choice` (result is 7), `stm:nested-commit` (only the
   chosen effects committed).

## Scope (not claimed)

Single-threaded deterministic program: no `forkIO`, no wakeup or
blocking behavior, no timing or sleep, no `unsafeIOToSTM`, no
`catchSTM`, no STM contention or abort-rate claim. Left-bias of
`orElse` and discard of a retrying alternative's writes are the only
semantic properties under test, each pinned to fixed constants.

## Legs

`tests/e2e/test_packaged_haskell_stm.py` copies this exact source into
fresh directories outside the checkout (drift fails the leg). The
installed CLI compiles fresh source at `-O1` (explicit `-O0` opt-in
after `-O1` qualification); native GHC compiles it separately at
`-O0` and `-O1`. Only the resulting jar is copied into the JVM run
directory. Every leg requires exit 0, exactly 52 stdout bytes, and
empty stderr. Missing selectors skip loudly (`SKIP (NOT ACCEPTANCE)`);
a skip is never a passed acceptance case.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_STM_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_stm.InstalledPackagedHaskellStm.test_native_O0 \
    tests.e2e.test_packaged_haskell_stm.InstalledPackagedHaskellStm.test_native_O1 -v
GHC_JVM_STM_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_stm.InstalledPackagedHaskellStm.test_01_installed_O1 -v
GHC_JVM_STM_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_STM_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_stm.InstalledPackagedHaskellStm.test_02_installed_O0 -v
```

## Status

Prep-only, OWED: packaged JVM `-O1`/`-O0` builds, `java -jar` runs,
and the native `-O0`/`-O1` differential all run in the integrator's
leased window. Import resolution verified source-only against the
pinned ghc-internal revision and the shipped 207-document index (see
above); the six-primop lowering coverage is source-level only and
unverified at runtime. No shared-helper, oracle, or runtime change was
made or needed for this prep.
