<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-llvmtrial: ONE tiny ACTUAL retained-vector trial (PASS, 128-bit scope)

Question (from the structcap U1 defect): does the adopted LLVM-oracle
configuration open a working native-vector route on AArch64 at all?
Rule for this trial: an ACTUAL 128-bit fixture FIRST (not its scalar
model) before any full-driver retry. Verdict whatever it is.

## Fixture selection

`VecFmaMinMaxProbe128Slice.hs` (committed fixture, read-only here,
scratch copy sha256
`f5a1c7db2daf357340ba14dafde7fc146fcba25c8bc753b3ae5521da525416ac`):
the actual retained-vector leg of the standalone 128-bit probe — real
`packFloatX4#`/`fmaddFloatX4#`/`unpackFloatX4#` and
`packInt32X4#`/`minInt32X4#`/`unpackInt32X4#` (pack→compute→unpack over
FloatX4/Int32X4 only; narrow by construction, no wide unpack). Its
scalar twin `VecFmaMinMaxProbe128Model.hs` (scratch copy
`26b05e242907d8c58772bc63ecc232742e3a5e77447c4dff2cd107ca8a962c9e`)
plus the frozen committed `VecFmaMinMaxProbe128Expected.out` (17 rows,
sha256 `2de0c2eaa7d0b126df97b043e757f66a9abe7564020c3b5201d58f925ee56108`)
supply the independent oracle: the vector binary must reproduce those
bytes exactly.

Scratch-only driver `/tmp/llvmtrial-work/src/VecProbe128SliceMain.hs`
(sha256 `6abddaba94a5c638b34190d34b25e667a4b9a75ea4a9df719c385c7c42767a9b`,
NOT committed — owned scratch under `/tmp` only), mirroring the
committed ModelMain row-for-row against `probeEntry`:

```haskell
-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import VecFmaMinMaxProbe128Slice (probeEntry)

main :: IO ()
main = mapM_ observe [0 .. 16]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (probeEntry i)))
```

## Control A: scalar-model harness check (PASS)

Plain oracle `ghc --make -O1` (no `-B`, no `-fllvm`) of the committed
ModelMain + `-L<libiconv>/lib`, `timeout 180`: build rc 0 (1.6 s);
run rc 0, 17 rows, `cmp` byte-exact vs frozen `Expected.out`
(sha256 `2de0c2ea...` both). The harness, flags, and oracle agree.

## Control B: NCG refusal on the identical actual sources (rc 1, fast)

Plain oracle `ghc --make -O1` of the slice driver, `timeout 180`:
rc 1 in 1.0 s while compiling the Slice module (`[1 of 3]`), stderr
527 bytes, sha256
`3a616bc2de596c58454a2779e087a39abba591737d64a5484f7e1f028b3b6a75`:

```text
<no location info>: error:
    panic! (the 'impossible' happened)
  GHC version 9.14:
\tgetRegister' (CmmLit:CmmVec):
  <0.0 :: W32, 0.0 :: W32, 0.0 :: W32, 0.0 :: W32>
  Call stack:
      CallStack (from HasCallStack):
        pprPanic, called at ./GHC/CmmToAsm/AArch64/CodeGen.hs:836:21 in ghc-9.14:GHC.CmmToAsm.AArch64.CodeGen
```

The standing AArch64 `CmmVec` backend limit: this fixture genuinely
exercises the blocked path, so the LLVM leg below is a real trial.

## Trial: adopted `-fllvm` route (PASS)

```sh
ghc --make -O1 -B/tmp/llvmtrial-mirror/lib -fllvm \
  -pgmlo /nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/opt \
  -pgmlc /nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llc \
  -pgmlas /nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang \
  -outputdir out-llvm -o /tmp/llvmtrial-work/prog-llvm \
  VecProbe128SliceMain.hs -L<libiconv>/lib
```

(`timeout 600`, cwd `/tmp/llvmtrial-work/src`; all SHAs in
`00-window-ledger.md`.)

- Build: rc 0 in 1.1 s. Log 664 bytes (sha256
  `7dbd979563853fd56e0ccdb3acb9e017feaa1555127c10e353017b5fa36cab7b`):
  the three modules compile and link; the only diagnostics are six
  benign `llc` lines `'+zcm' is not a recognized feature for this
  target (ignoring feature)` — a GHC-passed unknown feature flag,
  non-fatal, and independent proof the LLVM backend (not NCG) ran.
- Binary: Mach-O 64-bit arm64 executable (PIE), 12604984 bytes, sha256
  `591000a92a04eb38b2b61fda20a476d1cec1c162b2f9b892be34b15970c99964`.
- Run (`timeout 60`): rc 0, 17 rows, empty stderr, `cmp` byte-exact vs
  the frozen scalar-model `Expected.out` (sha256 `2de0c2ea...` both).

## Verdict and scope (INV-TEST-002)

- PASS, narrowly scoped: the adopted LLVM-oracle configuration compiles
  and runs an ACTUAL 128-bit retained-vector program on AArch64, with
  output byte-identical to the independent scalar model. Native-vector
  feasibility for the 128-bit struct/arithmetic shapes is established;
  the structcap U1 block has a qualified route for narrow rows.
- NOT claimed: wide vectors (W256+) untested here — the standing
  AArch64 wide rejection and any LLVM wide behavior are untouched by
  this trial. GHC-configure `LLVM>=10<100` acceptance was never used
  as qualification; only this executed compile+run is.
- Full-driver retry (struct/offaddr lane+byte native captures): STAGED,
  not run — this lease budgets ONE tiny trial and it is spent. The
  retry is the coordinator's next heavy decision; it inherits this
  record's mirror recipe, flags, and control baselines.
- Unresolved: U1-full (three structcap native captures still absent —
  retry now unblocked at 128-bit only); U-wide (wide-row route
  unknown); `+zcm` flag provenance (cosmetic; GHC passes a feature
  LLVM 21.1.8 does not know — worth one line in any follow-up adoption).
