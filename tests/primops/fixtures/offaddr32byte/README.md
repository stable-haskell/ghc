# SPDX-License-Identifier: Apache-2.0
# OffAddr 32-bit byte-offset fixtures (Goal 0024 P7, BUILD policy, 13 ops)

## Files

- `OffAddr32BytePositive.hs`: all-13 positive exercise over one 32-byte pinned
  allocation (4 reads + 4 writes + 5 indexes). Returns seven `Int`s for
  native/JVM differential (see below). Covers element-vs-byte, unaligned,
  Int32-sign, and float-bits; LE byte order is proven bytewise by
  `OffAddr32ByteCheck` (all P7 ops are 32-bit, so Haskell-level mixed-width
  LE aliasing is out of reach; the Check asserts LE bytes directly).
  Index values are folded into the sums (any read/index skew changes the
  output). Note: pure index `let`s observe final memory (P3 precedent); the
  point-in-time F-P1 proof is the Check.
- `OffAddr32BytePositiveMain.hs`: prints the seven `Int`s, one per line.
- `OffAddr32ByteNegative.hs`: JVM-ONLY OOB sites (byte past-end, byte short
  span, element past-end). GHC bounds are unchecked natively (may crash);
  JVM must refuse per F-B1. Runnable proof is `OffAddr32ByteCheck` family
  mode (all 13 negatives).
- This README.

## The 13 (exact primop names)

Reads (State, 3/2): `readWord8OffAddrAsWideChar#`,
`readWord8OffAddrAsInt32#`, `readWord8OffAddrAsWord32#`,
`readWord8OffAddrAsFloat#`.
Writes (State, 4/1): `writeWord8OffAddrAsWideChar#`,
`writeWord8OffAddrAsInt32#`, `writeWord8OffAddrAsWord32#`,
`writeWord8OffAddrAsFloat#`.
Indexes (pure, 2/1): `indexWord8OffAddrAsWideChar#`,
`indexWord8OffAddrAsInt32#`, `indexWord8OffAddrAsWord32#`,
`indexWord8OffAddrAsFloat#`, `indexWideCharOffAddr#`.

Internal claim names (`primops/families/offaddr32byte.json`):
`ReadOffAddrOp_Word8As*`, `WriteOffAddrOp_Word8As*`,
`IndexOffAddrOp_Word8As*` (`WideChar`, `Int32`, `Word32`, `Float`) plus
`IndexOffAddrOp_WideChar`.

## Element-vs-byte distinction (must survive differential)

- Byte-offset group (12): offset is a byte offset (no scaling) into
  `Addr.readInt32OffAt`/`writeInt32OffAt`. Offset 4 = bytes 4..7;
  offset 1 = bytes 1..4.
- Element op (1): `indexWideCharOffAddr#` scales x4 in
  `Addr.readWideCharOff` (R-32, P3 precedent). Index 1 = bytes 4..7.
- `OffAddr32BytePositive.hs` proves alias and distinction: byte write at
  offset 4, then element read at index 1 sees the same word (alias);
  `OffAddr32ByteCheck.elementVsByte` proves byte-1 (bytes 1..4) vs
  element-1 (bytes 4..7) are distinct cells with computed overlaps.
- A scaling mutant (byte x4 or element x1) changes bytes and fails.

## Unaligned offsets (F-E1, LE + unaligned-tolerant)

- `OffAddr32BytePositive.hs`: `plusAddr# addr 1#` with byte offset 17
  reaches bytes 18..21 (odd address, 4-byte LE access). Must succeed.
- `OffAddr32ByteCheck`: base 1 + offset 1 (byte 2), base 1 + element
  index 1 (byte 5), with LE byte assertions.

## Int32 sign and Float bits

- INT32 lane is sign-extended (`l2i`/`i2l`); WORD32/FLOAT/WideChar lanes
  are zero-extended (`& 0xFFFFFFFFL` over the sign-extending helper).
- Fixture: Int32 writes -1 (reads back -1 via `int32ToInt#`); Float
  writes 1.0f (reads back raw bits 0x3F800000 via `castFloatToWord32#`).
- Check: 0xFFFFFFFF reads -1 signed / 4294967295 unsigned; 12 float
  vectors incl -0.0 vs +0.0 and NaNs round-trip bit-exact with oracle
  `Float.intBitsToFloat`/`floatToRawIntBits` (no arithmetic).

## Negative bounds (F-B1 fail-closed, JVM-only)

GHC unchecked vs JVM refusing (target-defined divergence, recorded):

- Past-end: 16-byte seg, byte offset 16 (needs 16..19); element index 4.
- Short span: base 13 + byte offset 0 (bytes 13..16, byte 16 OOB).
- Negative span: base 0 + offset -1 (byte -1).
- Add overflow: base near `Long.MAX_VALUE` + offset 1 (checked token
  addition, `IndexOutOfBoundsException`).
- Element multiply overflow/underflow: index `Long.MAX_VALUE` /
  `Long.MIN_VALUE` (checked `index*4`).
- Profiles: pure/static/closed refuse (`IllegalStateException`).
- Refused writes leave memory unchanged (bytewise assertion).

`OffAddr32ByteCheck` proves refusal for all 13 (each read/write/index has
at least one OOB arm). `OffAddr32ByteNegative.hs` records three Haskell
sites for future JVM-only runs (expect exception; never run natively
unsandboxed).

## Status (this slice)

- Haskell fixtures: delivered for future differential/JVM-only runs;
  NOT compiled here (no GHC per slice evidence policy).
- Runnable proof now: `OffAddr32ByteCheck` family mode (narrow `javac` +
  `java` against parent jars + frozen-reference RTS shadow compiled from
  the worktree). Registered mode is the failing-first red (unsupported
  primop pre-wiring).
- RTS prerequisite: the frozen `Addr.readInt32OffAt`/`writeInt32OffAt`
  seam (Luna commits 3e4fd70a+5c24352b, adopted) must be in the tree for
  family mode to run; the P7 commit carries only the owned family/claim/
  check/fixture/runner files, and the coordinator integrates the seam.
