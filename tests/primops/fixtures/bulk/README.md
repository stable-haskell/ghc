# SPDX-License-Identifier: Apache-2.0
# Bulk fixtures (Goal 0024 B1, BUILD policy, 1 op)

## Files

- `BulkSlice.hs`: differential workers over fresh pinned arrays
  (fill + sequenced-read checksum) plus four JVM-only negative workers
  (`negLen`, `overrun`, `lenMax`, `endPast`) that `BulkEntry` never
  calls. GHC bounds are unchecked natively (may crash); the JVM must
  refuse per F-B1.
- `BulkEntry.hs`: JVM-leg entry `entry :: Int# -> Int#`, arms 0-13.
- `BulkNativeMain.hs`: prints the fourteen `n result` lines.
- This README (observation policy).

## The one row

`setAddrRange#` (T491, `SetAddrRangeOp`, pinned
`primops/vendor/primops.txt.pp`:2240-2253):
`Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld`
(dst, len, byte; `ReadWriteEffect`). Spec `4|1
[ADDR,INT,INT,VOID]->[VOID]`; no poly; no control effect; parks false.
Claim: `SetAddrRangeOp {false,false,false}` in
`primops/families/bulk.json`. Frozen entry:
`ghcjvm/rts/Addr.setRange(JJ)V`, NATIVE-only.

## Observation policy

- Each arm returns ONE `Int#` checksum: the signed sum of sequenced
  `readInt8OffAddr#` reads over the whole array (arm 11 adds the pure
  `indexWord8OffAddr#` sum; the fill byte stays below `0x80` there so
  signed and unsigned readings agree and any read/index skew changes
  the total).
- Partial fills run over a `0x5A` background written by a first
  `setAddrRange#`, so both the filled range and the untouched
  neighbors are value-visible in the checksum.
- Low-8-bit rule: the `Int#` byte fills its low 8 bits (C
  unsigned-char conversion). Arms 3 (`511#`) and 4 (`-1#`) must equal
  arm 2 (`255#`); all fill `0xFF`.
- `len==0` is a normal no-op fill: arm 8 (in-span dst) and arm 9
  (end-exact dst, base+32 of 32) both checksum the untouched `0xA5`
  background. The base must still be in-span-or-end-exact: `endPast`
  (base+33, len 0) is a JVM-only refusal site.
- Negative length (`negLen`), span overrun (`overrun`, bytes 24..39
  of 32), and overflow-adjacent length (`lenMax`, `maxBound :: Int`)
  are JVM-only refusal sites (expect `IndexOutOfBoundsException`;
  never run natively unsandboxed). The unaligned fill (`fillUnal`,
  base+1 len 5) must succeed on x86-64/AArch64.
- Destination, length, and byte are all exercised: dst via `plusAddr#`
  (in-span, end-exact, unaligned, overrun-adjacent), len from 0 to 256
  plus negative/huge refusal sites, byte from `0` to `511` plus `-1`.

## The fourteen arms

| Arm | Worker | Geometry |
| --- | ------ | -------- |
| 0 | `fillFull 0xAB#` | full 32B fill |
| 1 | `fillFull 0#` | full 32B zeroing |
| 2 | `fillFull 255#` | full 32B `0xFF` |
| 3 | `fillFull 511#` | truncation to `0xFF`; equals arm 2 |
| 4 | `fillFull (-1#)` | low-8 of `-1`; equals arm 2 |
| 5 | `fillPart 8# 16# 0x41#` | middle range + neighbors |
| 6 | `fillPart 0# 64# 7#` | full-span via the part worker |
| 7 | `fillPart 60# 4# 9#` | tail edge (bytes 60..63) |
| 8 | `fillZero 8#` | in-span `len==0` |
| 9 | `fillZero 32#` | end-exact `len==0` |
| 10 | `fillUnal 0x7F#` | unaligned dst (base+1, len 5) |
| 11 | `fillAgree 42#` | read+index agreement |
| 12 | `fillBig 1#` | 256B full fill |
| 13 | `fillPart 0# 1# 0x80#` | single byte `0x80` + neighbors |

## Status (this slice)

BUILD policy: family + claim + Check + fixtures only. `Primops` keeps
the Spec shape; the coordinator wires at READY, integrates the RTS
`setRange` entry with the F-N2 batch, regenerates the table, and runs
the native/JVM differential plus the JVM-only refusal legs. No
GHC/native/heavy gates in this slice. Six future bulk rows (copy/fill
siblings under the owed F-N1-broad/F-O1/F-O2 contract) are shape-only;
none is named, claimed, or emitted here.
