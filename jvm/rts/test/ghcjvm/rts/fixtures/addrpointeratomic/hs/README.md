# Pointer-CAS compiled Haskell corpus (`hs/`)

Scalar Haskell differential programs for `atomicCasAddrAddr#` /
`atomicExchangeAddrAddr#`. Sibling `AtomicCasAddrAddr.hs` (parent dir)
is the prior slice's source-only reader template and is intentionally
not duplicated here; these programs extend it with disjoint-cell,
exchange-sweep, and contended shapes plus carrier-identity checks.

## Programs (all pinned-GHC 9.8.4 `-O0`/`-O1`, tags/booleans only)

- `AtomicCasAddrDisjoint.hs`: adjacent cells (offsets 0/8, one array)
  plus a disjoint cell (separate array); per-cell CAS win/loss and
  exchange with read-back non-interference and witness carrier-identity
  booleans. Expect `11 22 22 22 33 44 1 1 1`.
- `AtomicExchangeSweep.hs`: one cell sweeps `t0 -> t1 -> null -> t0`
  via exchanges, then a CAS null-win and a CAS loss against a stale
  expectation. Expect `55 66 55 55 55 1`.
- `AtomicCasAddrContended.hs`: 4 `forkIO` threads x 250 CAS-retry
  increments on one cell (blocking `MVar` joins, no spinning, no
  vectors); installed tags strictly increase so witness-tag equality
  proves same-carrier success. Only the final tag is compared: `1000`.

## Import note (pinned GHC 9.8.4)

Full `import GHC.Exts` already re-exports `Ptr` with its constructor,
so the programs import only `nullPtr`/`plusPtr` from `Foreign.Ptr`;
adding `Ptr (..)` there trips `-Wunused-imports`/`-Wdodgy-imports`
under `-Werror`. The `IO` constructor still needs
`import GHC.IO (IO (..))`.

## Runners

- `run_native.sh <corpus-dir> <out-dir>`: compiles each program with
  `ghc -Wall -Werror -threaded` at `-O0`/`-O1` (`-main-is` selects the
  named entry point), runs them (`+RTS -N4 -RTS` for contended),
  writes `<out-dir>/expected/<prog>.<opt>.expected` plus
  `ghc-version.txt` and `SHA256SUMS`.
- `ptr_cas_hs_diff.sh --expected <dir> [--jvm-actual <dir>]
  [--probe-frontend <repo-root>]`: byte-compares JVM actuals against
  native expecteds. Exit 0 = all compared and equal; 1 = mismatch or
  missing actual; 2 = JVM leg unavailable (nothing compared). Never
  exits 0 without a real comparison.

## JVM-leg status

BLOCKED from this slice: every documented in-tree `.hs` -> JVM
execution route requires `nix develop` (see `Makefile`
`frontend`/`goal0005-tests` targets), which the differential slice may
not invoke. `ptr_cas_hs_diff.sh --probe-frontend` reports this
explicitly; feed a future JVM run's outputs via `--jvm-actual` to
complete the differential. A failing differential must fail loud —
never weaken or re-baseline it.
