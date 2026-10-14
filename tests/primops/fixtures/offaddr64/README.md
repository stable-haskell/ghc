# SPDX-License-Identifier: Apache-2.0
# OffAddr64 fixtures (Goal 0024 P6, BUILD policy, 30 ops)

## Files

- `OffAddr64Positive.hs`: all-30 positive exercise over one 64-byte pinned
  allocation (10 reads + 10 writes + 10 indexes). Returns twelve `Int`s for
  native/JVM differential (see below). Covers element-vs-byte, unaligned,
  LE, signed/unsigned readings, double bit-patterns, and F-P1 index/read
  agreement (index values folded into the sums, so any skew changes the
  output).
- `OffAddr64PositiveMain.hs`: prints the twelve `Int`s, one per line.
- `OffAddr64Negative.hs`: JVM-ONLY OOB sites (past-end, short span). GHC
  bounds are unchecked natively (may crash); JVM must refuse per F-B1.
  Runnable proof is `OffAddr64Check` family mode (all 30 negatives).
- This README.

## The 30 (exact primop names)

Element reads (State, 3/2): `readIntOffAddr#`, `readWordOffAddr#`,
`readInt64OffAddr#`, `readWord64OffAddr#`, `readDoubleOffAddr#`.
Element writes (State, 4/1): `writeIntOffAddr#`, `writeWordOffAddr#`,
`writeInt64OffAddr#`, `writeWord64OffAddr#`, `writeDoubleOffAddr#`.
Element indexes (pure, 2/1): `indexIntOffAddr#`, `indexWordOffAddr#`,
`indexInt64OffAddr#`, `indexWord64OffAddr#`, `indexDoubleOffAddr#`.
Word8As reads (State, 3/2): `readWord8OffAddrAsInt#`,
`readWord8OffAddrAsWord#`, `readWord8OffAddrAsInt64#`,
`readWord8OffAddrAsWord64#`, `readWord8OffAddrAsDouble#`.
Word8As writes (State, 4/1): `writeWord8OffAddrAsInt#`,
`writeWord8OffAddrAsWord#`, `writeWord8OffAddrAsInt64#`,
`writeWord8OffAddrAsWord64#`, `writeWord8OffAddrAsDouble#`.
Word8As indexes (pure, 2/1): `indexWord8OffAddrAsInt#`,
`indexWord8OffAddrAsWord#`, `indexWord8OffAddrAsInt64#`,
`indexWord8OffAddrAsWord64#`, `indexWord8OffAddrAsDouble#`.

Internal claim names (`primops/families/offaddr64.json`): `ReadOffAddrOp_*`,
`WriteOffAddrOp_*`, `IndexOffAddrOp_*` with suffixes `Int`, `Word`,
`Int64`, `Word64`, `Double`, `Word8AsInt`, `Word8AsWord`,
`Word8AsInt64`, `Word8AsWord64`, `Word8AsDouble`.

## The twelve differential outputs

`(eInt, eWord, eI64, eW64, eDbl, aInt, aWord, aI64, aW64, aDbl, evb, una)`:

- `eInt`: Int @ index 0 (-1), read + index.
- `eWord`: Word @ index 1 (maxBound), read + index.
- `eI64`: Int64 @ index 2 (0x123456789ABCDEF0), read + index.
- `eW64`: Word64 @ index 3 (0xFEDCBA9876543210), read + index.
- `eDbl`: Double @ index 4 (1.0), raw-bits read + index.
- `aInt`: AsInt @ offset 8 (-1234567890123456789), read + index.
- `aWord`: AsWord @ offset 16 (0xAAAAAAAAAAAAAAAA), read + index.
- `aI64`: AsInt64 @ offset 24, read + index.
- `aW64`: AsWord64 @ offset 32, read + index.
- `aDbl`: AsDouble @ offset 40 (-0.0) and @ offset 56 (NaN
  0x7FF8000000000000), raw-bits reads + indexes.
- `evb`: element-vs-byte (alias sum + shared-byte-8 full values).
- `una`: unaligned (odd Word8As offset 3 + base+1 element index 1).

Later phases overwrite earlier cells; every result is captured before
the next write, so ordering mutants change the outputs.

## Element-vs-byte distinction (must survive differential)

- Element group: index scales x8 in `Addr.readInt64Off`/`writeInt64Off`.
  Index 1 = bytes 8..15.
- Word8As group: raw byte offset in `Addr.readInt64OffAt`/`writeInt64OffAt`.
  Offset 1 = bytes 1..8.
- `OffAddr64Positive.hs` proves the distinction twice: element index 6
  aliases Word8As offset 48 (same 8 bytes), while element index 1 vs
  Word8As offset 1 share only byte 8 (the full post-write values fold
  into `evb`; a scaling mutant changes them).
- `OffAddr64Check.elementVsByte` proves the same through the emitters,
  plus the index-0/offset-0 and index-1/offset-8 alias pairs.

## Unaligned offsets (F-E1, LE + unaligned-tolerant)

- `OffAddr64Positive.hs`: `plusAddr# addr 1#` with element index 1
  reaches byte 9 (odd address, 8-byte LE access), and a Word8As write
  at odd offset 3. Both must succeed on x86-64/AArch64.
- `OffAddr64Check`: base 1 + index 1 (byte 9), odd Word8As offsets
  0..7, with LE byte assertions.

## Signed vs unsigned (64-bit lanes preserve all bits)

Int/Word/Int64/Word64 differ only in downstream interpretation: the
all-ones pattern reads `-1` on Int/Int64 lanes and `18446744073709551615`
(unsigned) on Word/Word64 lanes. The fixture folds both lanes' identical
bits into the sums; `OffAddr64Check` additionally asserts the unsigned
`Long.toUnsignedString` readings and MIN_VALUE corners.

## Double bit-exact (no arithmetic)

- DOUBLE lane rides the long word lane (same identity as the
  `castDoubleToWord64#` precedent). Emitters pass bits through with no
  FP arithmetic, no `Math`, no conversion calls.
- Oracle uses `Double.longBitsToDouble`/`doubleToRawLongBits`.
- Vectors incl `+0.0` vs `-0.0` (bits differ, value-equal), smallest
  and largest subnormals, min normal, infinities, quiet and signalling
  NaNs, and all-ones: bits must round-trip exactly.
- `OffAddr64Check.doubleGroup` asserts 14 vectors x (read/index/
  word64-alias/oracle-roundtrip/as-alias/as-index) + LE + scaling +
  unaligned.

## Negative bounds (F-B1 fail-closed, JVM-only)

GHC unchecked vs JVM refusing (target-defined divergence, recorded):

- Past-end: 32-byte seg, element index 4 (bytes 32..39); Word8As
  offset 32.
- Short span: base 25 + index/offset 0 (bytes 25..32, byte 32 OOB).
- Negative span: base 0 + index/offset -1.
- Multiply overflow/underflow: element index `Long.MAX_VALUE`/
  `Long.MIN_VALUE` (checked `index*8`); Word8As `Long.MAX_VALUE`
  offset (span fault, no scaling).
- Add overflow: base near `Long.MAX_VALUE` + index/offset 1.
- Profiles: pure/static/closed refuse (`IllegalStateException`).
- Refused writes leave memory unchanged (bytewise assertion).

`OffAddr64Check` proves refusal for all 30 (each read/write/index has at
least one OOB arm). `OffAddr64Negative.hs` records two Haskell sites for
future JVM-only runs (expect exception; never run natively unsandboxed).

## Status (this slice)

BUILD policy: emitters + claims + Check + fixtures + runner only.
`Primops` keeps the Spec shapes; the coordinator wires at READY and
regenerates the table. No GHC/native/heavy gates in this slice.
