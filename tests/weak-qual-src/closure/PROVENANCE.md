<!-- SPDX-License-Identifier: Apache-2.0 -->
# Weak closure refresh: `GHC.Internal.System.Mem` JSTG document

## Why this file exists

`WeakQualSourceCheck` compiles the five `tests/weak-qual-src/*.hs`
programs at `-O0` and `-O1`. At `-O0` the `Main` units reference
`GHC.Internal.System.Mem.performGC` (the `System.Mem (performGC)` import;
`performGC = performMajorGC` is not inlined), whose document is absent
from the install `docs/` closure (all 207 install documents are other
`GHC.Internal.*` units). Admission keys callees by `(unit, module)`, so
only a genuine unit-`ghc-internal` document closes the gap. This
directory holds exactly that document, minted by the pinned frontend from
pinned upstream sources — it completes the check's *input*, exactly like
the `s0-prep/managed-span/closure` refresh. No Admission, Codegen, or
Loader rule was changed to accommodate it.

## How it was minted (reproducible)

- Frontend: `ghc-jvm-frontend 0.1` (pinned install,
  `libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend`, sha256
  `2cde7f14...`, the same binary the install provenance names), GHC 9.14
  inside.
- Sources: pinned upstream tree
  `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
  (the same tree the install provenance names as `ghc_src` for its own
  closure).
- Home unit: `-this-unit-id ghc-internal` (magic unit id, as required by
  `ghc-internal.cabal`: "We need to set the unit id to ghc-internal
  (without a version number) as it's magic").
- Flags: `-O1 -DBIGNUM_NATIVE -Wcompat -Wnoncanonical-monad-instances
  -XHaskell2010 -XNoImplicitPrelude` (the artefact recipe from
  `nix/ghc-internal-artefact.nix`, at `-O1` matching the install closure
  documents so interface hashes cohere; the document serves both the
  `-O0` and `-O1` program legs exactly like the S0 refresh).
- Oracle inputs (all read-only; the install-time oracle named by the
  install `provenance.txt`, NOT the default oracle store path): the
  pinned native oracle's installed `.hi` ground truth is unused — every
  needed module is compiled from source — but its stage2
  `ghc-internal` build dir (generated `Prim.hs` etc.), its `rts`
  include dir (the one carrying `MachDeps.h`), and its stage2 `hsc2hs`
  on `PATH` are required.
- Paths must be ABSOLUTE: run from a neutral working directory with
  absolute `-i`/`-I` dirs and the absolute source file as the target.
  Compiling from inside `libraries/ghc-internal` (as the artefact recipe
  suggests) records relative `src/...` `SrcLoc` literals, which change
  every downstream interface hash; the install closure carries absolute
  `/nix/store/...-source/...` literals, so only the absolute form
  coheres (measured: relative form matches 84/203, absolute form
  203/203).
- Target: the single source file
  `libraries/ghc-internal/src/GHC/Internal/System/Mem.hs` (the frontend
  compiles the needed transitive sources itself and wrote 204
  documents; only this one is vendored).

## Verification performed at mint time

- Frontend exit 0, wrote 204 documents.
- All 203 documents shared with the install closure are interface-hash
  identical to it (stronger than the S0 refresh's 201/203: even
  `IO.Handle.Lock` and `IO.Handle.Lock.LinuxOFD` match here).
- The vendored document carries unit `ghc-internal` and the
  `performMajorGC`, `performBlockingMajorGC`, `performGC` (and
  `performMinorGC`-bound) foreign rows.

## Maintenance

If the install `docs/` closure is ever refreshed upstream to include this
module, delete this directory and the check wiring that reads it; the
check will keep passing against the refreshed closure.
