# SPDX-License-Identifier: Apache-2.0
# ByteArrayAddrCopy fixtures (Goal 0024 W5 S3, BUILD policy, 3 ops)

## Files

- `ByteArrayAddrCopySlice.hs`: differential workers over fresh arrays
  (copy + sequenced-read checksum) plus thirteen JVM-only negative
  workers (`toNegLen`, `toNegOff`, `toSrcOverrun`, `toDstOverrun`,
  `toPureDst`, `toStaticDst`, `toEndPastSrc`, `toEndPastDst`,
  `fromPureSrc`, `fromOverrun`, `fromDstOverrun`, `fromNegLen`,
  `fromEndPastDst`) that `ByteArrayAddrCopyEntry` never calls. GHC
  bounds are unchecked natively (may crash); the JVM must refuse per
  the frozen S2/S3 copy-profile binding.
- `ByteArrayAddrCopyEntry.hs`: JVM-leg entry `entry :: Int# -> Int#`,
  arms 0-11.
- `ByteArrayAddrCopyNativeMain.hs`: prints the twelve `n result` lines.
- This README (observation policy).

## The three rows

`copyByteArrayToAddr#` (`CopyByteArrayToAddrOp`),
`copyMutableByteArrayToAddr#` (`CopyMutableByteArrayToAddrOp`), and
`copyAddrToByteArray#` (`CopyAddrToByteArrayOp`, pinned
`primops/vendor/primops.txt.pp`:2164-2198):
`ByteArray#/MutableByteArray# s -> Int# -> Addr# -> Int# -> State# s ->
State# s` and `Addr# -> MutableByteArray# s -> Int# -> Int# -> State#
s -> State# s` (`ReadWriteEffect`). Specs `5|1
[UNLIFTED,INT,ADDR,INT,VOID]->[VOID]` (both `toAddr` rows) and `5|1
[ADDR,UNLIFTED,INT,INT,VOID]->[VOID]` (`fromAddr`); no poly; no control
effect; parks false. Claims in
`primops/families/bytearrayaddrcopy.json`. Frozen entries:
`ghcjvm/rts/ByteArrayAddrCopyOps.toAddr(Object,J,Object,J)V` (shared by
both source rows) and `fromAddr(Object,Object,J,J)V`.

## Binding (frozen S2/S3 copy profile)

Native destinations; STATIC source incl NUL lawful; PURE refused;
closed/bounds refused; zero-len end-exact OK and past-end refused;
cross-owner lawful; ByteArray sources snapshot under the Pin monitor;
no unlocked destination writes. The vendor "Addr must not point into
the ByteArray" precondition stays unchecked, per vendor.

## Observation policy

- Each arm returns ONE `Int#` checksum: the signed sum of sequenced
  reads over the destination (`readInt8OffAddr#` for native dests,
  `readInt8Array#` for array dests). Source patterns are
  `[10,20,30,40]`, `[7,8,9,10]`, or `[97,98]` (`"ab"#`), all below
  `0x80`, so signed sums are exact small integers.
- `toAddr` arms (0-3): frozen `[10,20,30,40]` off 1 len 2 gives
  `[20,30,0,0]`; mutable likewise; pinned full copy gives
  `[10,20,30,40]`; frozen full copy likewise.
- `toAddr` zero-len (arms 4-5): the `9,9,9,9` background survives
  (sum 36), in-span and end-exact (`srcOff` 4, `dst+4` of 4).
- `fromAddr` arms (6-7): native `[7,8,9,10]` at off 1 len 2 into a
  zeroed heap dst gives `[0,7,8,0]` (no src offset: bytes come from the
  `Addr#` base); full copy into pinned dst gives `[7,8,9,10]`.
- `fromAddr` STATIC source (arms 8-9): `"ab"#` len 3 into zeroed dst
  gives `[97,98,0,0]`; offset `+1` len 2 gives `[98,0,0,0]`.
- `fromAddr` zero-len (arms 10-11): the zero background survives
  (sum 0), in-span and end-exact.
- Negative offsets/lengths, src/dst overruns, PURE lanes
  (`nullAddr#`), STATIC destinations, and past-end zero-len bases are
  JVM-only refusal sites (never run natively unsandboxed). The
  frozen-destination refusal is unobservable from well-typed Haskell
  and is pinned by `ByteArrayAddrCopyCheck`; closed-owner and
  wrong-carrier refusals likewise.

## The twelve arms

| Arm | Worker | Geometry |
| --- | ------ | -------- |
| 0 | `toFrozen` | frozen src, off 1 len 2 |
| 1 | `toMutable` | mutable src, off 1 len 2 |
| 2 | `toPinned` | pinned src, full copy |
| 3 | `toFull` | frozen src, full copy |
| 4 | `toZero` | in-span `len==0`, 9-background |
| 5 | `toZeroEnd` | end-exact `len==0`, 9-background |
| 6 | `fromHeap` | native src into heap dst, off 1 len 2 |
| 7 | `fromPinned` | native src into pinned dst, full |
| 8 | `fromStatic` | STATIC `"ab"#` len 3 incl NUL |
| 9 | `fromStaticOff` | STATIC `+1` len 2 |
| 10 | `fromZero` | in-span `len==0` |
| 11 | `fromZeroEnd` | end-exact `len==0` |

## Status (this slice)

BUILD policy: RTS entries + family + claim + Check + fixtures only.
`Primops` keeps the Spec shapes; the coordinator wires at READY,
regenerates the table, and runs the native/JVM differential plus the
JVM-only refusal legs. No GHC/native/heavy gates in this slice.
