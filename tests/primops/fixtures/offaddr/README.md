# SPDX-License-Identifier: Apache-2.0
# OffAddr fixtures (Goal 0024 P3, C3 GO/GO-R, 18 ops)

## Files

- `OffAddrPositive.hs`: all-18 positive exercise over one 32-byte pinned
  allocation (6 reads + 6 writes + 6 indexes). Returns eight `Int`s for
  native/JVM differential (see below). Covers element-vs-byte, unaligned,
  LE, truncation, and F-P1 index/read agreement (index values folded into
  the sums, so any skew changes the output).
- `OffAddrPositiveMain.hs`: prints the eight `Int`s, one per line.
- `OffAddrNegative.hs`: JVM-ONLY OOB sites (past-end, short span). GHC
  bounds are unchecked natively (may crash); JVM must refuse per F-B1.
  Runnable proof is `OffAddrCheck` family mode (all 18 negatives).
- This README.

## The 18 (exact primop names)

Reads (State, 3/2): `readInt8OffAddr#`, `readCharOffAddr#`,
`readWord8OffAddrAsChar#`, `readInt32OffAddr#`, `readWord32OffAddr#`,
`readFloatOffAddr#`.
Writes (State, 4/1): `writeInt8OffAddr#`, `writeCharOffAddr#`,
`writeWord8OffAddrAsChar#`, `writeInt32OffAddr#`, `writeWord32OffAddr#`,
`writeFloatOffAddr#`.
Indexes (pure, 2/1): `indexInt8OffAddr#`, `indexWord8OffAddr#`,
`indexWord8OffAddrAsChar#`, `indexInt32OffAddr#`, `indexWord32OffAddr#`,
`indexFloatOffAddr#`.

Internal claim names (`primops/families/offaddr.json`): `ReadOffAddrOp_*`,
`WriteOffAddrOp_*`, `IndexOffAddrOp_*` with the matching suffixes
(`Int8`, `Char`, `Word8AsChar`, `Int32`, `Word32`, `Float`, `Word8`).

## Element-vs-byte distinction (must survive differential)

- 8-bit group: offset is a byte offset (no scaling). Offset 4 = byte 4.
- 32-bit group: index scales x4 in `Addr.readWideCharOff`/`writeWideCharOff`
  (R-32). Index 1 = bytes 4..7.
- `OffAddrPositive.hs` proves the distinction: 8-bit write at offset 4,
  then 32-bit write at index 1 (byte 4), then 8-bit read at offset 4
  returns the low LE byte (0x44). A scaling mutant (8-bit x4 or 32-bit x1)
  changes bytes and fails differential.
- `OffAddrCheck.elementVsByte` proves the same through the emitters.

## Unaligned offsets (F-E1, LE + unaligned-tolerant)

- `OffAddrPositive.hs`: `plusAddr# addr 1#` with 32-bit index 1 reaches
  byte 5 (odd address, 4-byte LE access). Must succeed on x86-64/AArch64.
- `OffAddrCheck`: base 1 + index 1 (byte 5), base 1 + index 0 (byte 1),
  with LE byte assertions (e.g. 0x0A0B0C0D at byte 5 = bytes
  0D 0C 0B 0A).

## Negative bounds (F-B1 fail-closed, JVM-only)

GHC unchecked vs JVM refusing (target-defined divergence, recorded):

- Past-end: 16-byte seg, 8-bit offset 16; 32-bit index 4 (bytes 16..19).
- Short span: base 13 + 32-bit index 0 (bytes 13..16, byte 16 OOB).
- Negative span: base 0 + index -1 (byte -4 for 32-bit, byte -1 for 8-bit).
- Multiply overflow/underflow: 32-bit index `Long.MAX_VALUE`/`Long.MIN_VALUE`
  (checked `index*4`, `IndexOutOfBoundsException`).
- Add overflow: base near `Long.MAX_VALUE` + index 1 (checked token addition).
- Profiles: pure/static/closed refuse (`IllegalStateException`).
- Refused writes leave memory unchanged (bytewise assertion).

`OffAddrCheck` proves refusal for all 18 (each read/write/index has at
least one OOB arm). `OffAddrNegative.hs` records two Haskell sites for
future JVM-only runs (expect exception; never run natively unsandboxed).

## Float bit-exact (no arithmetic)

- FLOAT lane is zero-extended raw IEEE-754 bits (same as Word32 lane).
- Emitter is bits-identical to Word32 (identity reinterpret, same as the
  `castWord32ToFloat#` precedent). No `fadd`/`fmul`/conversion.
- Oracle uses `Float.intBitsToFloat`/`floatToRawIntBits` (bit reinterpret).
- Vectors incl `-0.0` vs `+0.0` (bits differ, value-equal) and NaNs
  (0x7FC00000, 0x7F800001): bits must round-trip exactly.
- `OffAddrCheck.floatGroup` asserts 12 vectors x (read/index/word32-alias/
  oracle-roundtrip) + LE + scaling + unaligned + negatives.

## Status (this slice)

- Haskell fixtures: delivered for future differential/JVM-only runs;
  NOT compiled here (no GHC per slice evidence policy).
- Runnable proof now: `OffAddrCheck` family mode (narrow `javac` + `java`
  against parent RTS + worktree compiler sources). Registered mode is the
  failing-first red (unsupported primop pre-wiring).
