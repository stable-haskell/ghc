<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ecosystem closure refresh: `Control.Concurrent.STM.TQueue` JSTG document

## Why this file exists

Slice 5 of the flagship ecosystem lane (`simplex-chat` / `cardano-node`
multi-module patterns) hit a hard link refusal on any real consumer of
STM queues: GHC keeps `Control.Concurrent.STM.TQueue.readTQueue`'s
strictness worker `$wreadTQueue` out of line at both `-O1` and `-O2`
(verified against the pinned oracle), so the importing module's JSTG
references `Control.Concurrent.STM.TQueue.$wreadTQueue` from unit
`stm-2.5.3.1`, whose document is absent from the install `docs/` closure
(none of the 207 install documents is an `stm` package module). Admission
keys callees by `(unit, module)`, so only a genuine unit-`stm-2.5.3.1`
document closes the gap. This directory holds exactly that document,
minted by the pinned frontend from the pinned upstream `stm` sources —
it completes the lane's *input*. No Admission, Codegen, or Loader rule
was changed to accommodate it.

TChan/TMVar need no document: their operations inline fully into
importers today (verified: no surviving `stm`-unit references at `-O1`).
If a future pattern leaves another out-of-line worker behind, the same
mint-and-close procedure applies to that module.

## Origin (reproducible)

- Source: `stm-2.5.3.1` `Control/Concurrent/STM/TQueue.hs` from the
  pinned offline Hackage closure
  (`nix/hackage-tarballs.nix` pins `stm-2.5.3.1`;
  `sha256 = "1rrh4s07vav9mlhpqsq9r6r0gh3f4k8g1gjlx63ngkpdj59ldc7b"`).
- Producer: pinned `ghc-jvm-frontend` (GHC 9.14 inside), JSTG export
  lane (`--jstg-out`, `-no-link`), `-O1`, `-XHaskell2010`.
- Home unit: `-this-unit-id stm-2.5.3.1` (the same package-identity
  override the `ghc-internal` closure refreshes use), so the emitted
  binding identities match the references GHC mints in importers.
- Import search path: `-i` at the extracted sdist root (the module's
  only imports — `GHC.Conc`, `Control.Monad`, `Data.Typeable` — resolve
  to installed `base`, exactly as in any downstream consumer build).
- Content: whole-module export of `Control.Concurrent.STM.TQueue`
  (unit `stm-2.5.3.1`): `TQueue`, `newTQueue`, `newTQueueIO`,
  `readTQueue`, `tryReadTQueue`, `flushTQueue`, `peekTQueue`,
  `tryPeekTQueue`, `writeTQueue`, `unGetTQueue`, `isEmptyTQueue` plus the
  `$w` workers GHC's strictness analysis keeps out of line. Every
  external reference is a `GHC.Internal.*` module already carried by the
  207 install boot documents (verified at mint time) or a primop the RTS
  lowers.

## Verification performed at mint time

- Two consecutive mints are byte-identical (deterministic emission).
- The document parses as JSON and carries module
  `{'name': 'Control.Concurrent.STM.TQueue', 'unit': 'stm-2.5.3.1'}`.
- `sha256` of the committed file:
  `5d7468107e02fd9ed7ae331129ba7336e1ba24c0480add018faa91294bf3d7a4`.
- The `iso/tq` isolation probe (`newTQueueIO`/`writeTQueue`/`readTQueue`
  across two queue elements) linked `ok` with zero refusals and ran
  byte-identical to the pinned native oracle once this document joined
  the program closure (before: `link refused ... $wreadTQueue ... which
  is not in the program`).
