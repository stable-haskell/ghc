# SPDX-License-Identifier: Apache-2.0
# StablePtrCell fixtures (Goal 0024 L-StablePtr, 12 ops)

## Files

- `StablePtrCellSlice.hs`: six NOINLINE differential workers over fresh
  32-byte pinned arrays, each folding deRef'd payloads and eq booleans
  into one `Int#` (injectable seam: new vectors are new call sites).
- `StablePtrCellEntry.hs`: `entry :: Int# -> Int#` dispatch, arms 0-17
  plus default (mirrors the `OffAddrEntry` corpus shape).
- `StablePtrCellNativeMain.hs`: prints `n result` lines for arms 0-18.
- `StablePtrCellPositive.hs`: all-12 positive exercise as one `IO`
  8-tuple; `StablePtrCellPositiveMain.hs` prints the eight `Int`s.
- `StablePtrCellNegative.hs`: JVM-ONLY refusal sites (past-end write,
  past-end read, unregistered read). GHC bounds are unchecked natively
  and unregistered reads are garbage pointers: never run natively
  unsandboxed, never deRef an unregistered read.
- `StablePtrCellVectors.json`: scalar differential vectors with
  construction-derived expectations (this README's formulas).
- This README.

## The 12 (exact primop names)

Bytearray carrier (stateful ops thread `State# s`; indexes are pure):
`indexStablePtrArray#`, `readStablePtrArray#`, `writeStablePtrArray#`,
`indexWord8ArrayAsStablePtr#`, `readWord8ArrayAsStablePtr#`,
`writeWord8ArrayAsStablePtr#`.
Offaddr carrier (over `mutableByteArrayContents#`):
`indexStablePtrOffAddr#`, `readStablePtrOffAddr#`,
`writeStablePtrOffAddr#`, `indexWord8OffAddrAsStablePtr#`,
`readWord8OffAddrAsStablePtr#`, `writeWord8OffAddrAsStablePtr#`.

Internal claim names (`primops/families/stableptrcell.json`):
`IndexByteArrayOp_StablePtr`, `IndexByteArrayOp_Word8AsStablePtr`,
`ReadByteArrayOp_StablePtr`, `ReadByteArrayOp_Word8AsStablePtr`,
`WriteByteArrayOp_StablePtr`, `WriteByteArrayOp_Word8AsStablePtr`,
`IndexOffAddrOp_StablePtr`, `IndexOffAddrOp_Word8AsStablePtr`,
`ReadOffAddrOp_StablePtr`, `ReadOffAddrOp_Word8AsStablePtr`,
`WriteOffAddrOp_StablePtr`, `WriteOffAddrOp_Word8AsStablePtr`.

## Scalar differential protocol

Compare printed `Int` lines only. Every worker returns deRef'd payload
values and `eqStablePtr#` results (0/1); raw StablePtr words and ids are
never observed (they differ across legs by construction). Index results
are folded in beside read results, so any F-P1 read/index skew changes
the sums and fails differential. Formulas:

- `spcBAElem v = 2*v` (read-deRef + index-deRef)
- `spcBAWord8 off v = 2*v+1` (+ self-eq; any in-span offset)
- `spcOffElem ix v = 2*v+1`, `spcOffWord8 off v = 2*v+1`
- `spcEqDistinct v = v+1` (deRef + self-eq 1 + distinct-eq 0)
- `spcReplace v = v+101` (replacement deRef + self-eq)

Positive main expects `(82, 15, 19, 23, 27, 35, 6, 124)`.

## Offaddr index sequencing

A pure `indexStablePtrOffAddr#` over the same address as a preceding
stateful write can float above the write if it uses only the pre-write
address. Each offaddr worker now freezes the array after the writes and
derives the index address from `byteArrayContents#` of that frozen array.
This is a real state/data dependency that survives O1; a value-identical
self-subtraction is not a barrier because GHC folds equal-argument
`IntSubOp` applications. See the Slice header.

## Lifted-cell overlap rule

Each registered StablePtr cell owns its full 8-byte range. Bulk input maps
and guest single-cell writes refuse partial overlap with a different lifted
cell offset; exact same-offset replacement is allowed, and disjoint or
abutting cells continue to coexist. Bulk installation replaces the owner's
whole table, while guest writes merge disjoint cells.

## Status (this slice)

- Haskell fixtures: delivered for future differential/JVM-only runs;
  NOT compiled here (no GHC per slice evidence policy).
- Runnable proof now: `StablePtrCellCheck` (RTS) + `StablePtrCellEmitCheck`
  (family + refusals modes) via narrow `javac` + `java`. Registered mode
  is the failing-first red (unsupported primop pre-wiring).
- Coordinator runs the heavy native/JVM differential.
