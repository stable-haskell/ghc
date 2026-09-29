<!-- SPDX-License-Identifier: Apache-2.0 -->
# CAF-XMOD fixtures

Cross-module CAF references (bug: linked, then faulted `ENTER of
non-closure: null`). Driver: `tests/e2e/test_caf_xmod.py` (runs under `make
e2e`). Each case holds its JVM modules, a `Main.hs` native harness compiled
only by the oracle, `ARGS`, and oracle-captured `EXPECTED-*.out` files.

## Provenance (failing-first reproducers)

| Case | Probe source | sha256 (probe) | Fixture body |
|---|---|---|---|
| p1/PA.hs | `/private/tmp/claude-501/adr0012-scc/p1/PA.hs` | `fa06c68b…` | byte-identical below the header |
| p1/PB.hs | `/private/tmp/claude-501/adr0012-scc/p1/PB.hs` | `e55b4498…` | byte-identical below the header |
| p5/D.hs | `/private/tmp/claude-501/xunit-r2/p5/src/D.hs` | `8a0bee78…` | byte-identical below the header |
| p5/E.hs | `/private/tmp/claude-501/xunit-r2/p5/src/E.hs` | `2d974993…` | byte-identical below the header |
| p5control/D2.hs | `/private/tmp/claude-501/xunit-r2/p5/src/D2.hs` | `e58d7c92…` | byte-identical below the header |

Fixture headers add only the SPDX line and a provenance comment. Verify with
`tail -n +5 <fixture> | cmp - <probe>` (`+6` for D2.hs, whose header has one
extra line).

## Oracle capture

Pinned oracle `artifacts/native-ghc/manifest.json`
(`ghc-jvm-native-oracle-9.14`, GHC 9.14 Stable Haskell Edition), per case and
level:

```sh
ghc <level> -outputdir out -o prog Main.hs -v0
./prog "$(cat ARGS)" > EXPECTED<level>.out
```

Captured values: p1 `12`, p5 `58`, p5control `58`, chain `1024`, shared `34`,
unreached `42` (identical at -O0 and -O1).

`share/` holds two entries, so it has two harnesses (`MainX.hs`, `MainY.hs`,
each `module Main`) and one `EXPECTED-<level>.out` pair both entries match:

```sh
ghc <level> -outputdir out -o progX MainX.hs -v0
ghc <level> -outputdir out -o progY MainY.hs -v0
./progX "$(cat ARGS)" > EXPECTED<level>.out
./progY "$(cat ARGS)" | cmp - EXPECTED<level>.out
```

Captured values: share `7014` for X and Y at -O0 and -O1.

## Adjacent cases (written for this fix)

- `chain/`: M0 owns CAF `k`; M1 re-exports M0 and adds `bump`; E2 names `k`
  two modules away and calls `bump`, mixing an import edge with the CAF edge.
- `shared/`: L owns CAF `k` and uses it locally (`useLocal`); R uses `k`
  remotely and through `useLocal`. Both slots must alias the one registry
  cell. Note: `k` must stay a thunk CAF (`I (sumTo …)`); a constructor
  literal (`I 40#`) lowers to a static constructor and does not exercise
  this path.
- `unreached/` (negative): U owns CAF `big`; V.entry never touches it. The
  `dead` binding references `big`, so the V manifest carries the CAF static
  while the reachable set excludes it; the link must leave it unresolved
  (no registry cell). Same thunk-CAF note as above.
- `share/` (CX-2, from the CAF-XMOD review): O owns a NOINLINE CAF `cell`
  holding a fresh MutVar and never references it; `A.bumpA` / `B.bumpB` each
  add `n` to it; `X.entry` imports A then B and computes `a*1000 + b` while
  `Y.entry` imports B then A (in the manifest too) and computes `b*1000 + a`.
  Native and JVM print `7014` in both orders at both levels; two cells would
  print `7007`.
- `cyc/` (CX-3, review shape; negative until X-cycle): A owns CAF `k` and
  imports B (`f`, `g`); B imports `{-# SOURCE #-}` A (`k`) via `A.hs-boot`.
  The build refuses `module import cycle through [A, B]` at both levels.
  Only the wired-in `Int` crosses the boot boundary (a custom datatype
  leaks internal TyCon reps the compiler refuses); `NOINLINE f` keeps `k`
  a thunk CAF at -O1 (else `f 4#` folds and the CAF edge dissolves).
  Native prints `13`; `Main.hs`/`ARGS` are kept for the X-cycle flip.
