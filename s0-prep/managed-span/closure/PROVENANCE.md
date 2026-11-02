# S0 closure refresh: `GHC.Internal.Control.Monad` JSTG document

## Why this file exists

Part B of `S0ManagedSpanCompilerCheck` compiles the real
`s0-prep/managed-span` Haskell sources at `-O0`. At `-O0` the call
`Control.Monad.unless` is not inlined, so the `Main` unit references
`GHC.Internal.Control.Monad.unless` from unit `ghc-internal`, whose
document is absent from the install `docs/` closure (only its `Fail`,
`Fix`, and `ST.Imp` siblings ship there). Admission keys callees by
`(unit, module)`, so only a genuine unit-`ghc-internal` document closes
the gap. This directory holds exactly that document, minted by the pinned
frontend from pinned upstream sources — it completes the check's *input*,
exactly like the two fresh S0 documents Part B already mints. No Admission,
Codegen, or Loader rule was changed to accommodate it.

## How it was minted (reproducible)

- Frontend: `ghc-jvm-frontend 0.1` (pinned install,
  `libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend`), GHC 9.14 inside.
- Sources: pinned upstream tree
  `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
  (the same tree the install provenance names as `ghc_src` for its own
  207-document closure).
- Home unit: `-this-unit-id ghc-internal` (magic unit id, as required by
  `ghc-internal.cabal`: "We need to set the unit id to ghc-internal
  (without a version number) as it's magic").
- Base language: `-XHaskell2010 -XNoImplicitPrelude` (the package's
  `default-language` and `default-extensions`; per-module pragmas in the
  sources supply the rest — notably, global `-XUnboxedTuples`/`-XUnboxedSums`
  must stay OFF or `(#.)` operator imports stop parsing, and global
  `-XOverloadedStrings` must stay OFF or string literals rewire to a
  `fromString` the home package cannot yet see).
- Backend: `-DBIGNUM_NATIVE` (matches the install closure, whose
  `Bignum.Backend.Selected` document references `Backend.Native`).
- Headers: the configured 9.14 tree's generated includes plus the native
  oracle's installed `ghc-internal`/`rts`/`rts-headers` include dirs
  (genuine build artifacts, same role as in any GHC package build).
- `.hsc` sources were preprocessed with the oracle's `hsc2hs 0.68.10` into
  a writable overlay (the nix store is read-only); all other modules were
  compiled from their store paths so path-sensitive literals
  (`HasCallStack` locations, `__FILE__`-style strings) match the install
  closure byte-for-byte.
- Opt level `-O1`, matching the install closure documents.

## Verification performed at mint time

- 204-module home-package build exits 0.
- 201 of 203 shared documents are interface-hash identical to the install
  closure; the only differences are `IO.Handle.Lock` and
  `IO.Handle.Lock.LinuxOFD`, neither of which is a direct dependency of
  any document in the `Control.Monad` closure (and neither is added to the
  Part B program — only this one file is).
- Full program (207 install documents + this document) compiles with
  `ghcjvm.compiler.Main` to exit 0 with zero new refusals, emitting
  `hs/ghc-internal/GHC/Internal/Control/Monad.class`.

## Maintenance

If the install `docs/` closure is ever refreshed upstream to include this
module, delete this directory and the Part B wiring that reads it; the
check will keep passing against the refreshed closure.
