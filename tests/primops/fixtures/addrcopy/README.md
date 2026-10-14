# SPDX-License-Identifier: Apache-2.0
# AddrCopy fixtures (Goal 0024 W5 S2, BUILD policy, 2 ops)

## Files

- `AddrCopySlice.hs`: differential workers over fresh pinned arrays
  (copy + sequenced-read checksum) plus nine JVM-only negative workers
  (`negLen`, `srcOverrun`, `dstOverrun`, `pureSrc`, `pureDst`,
  `staticDst`, `endPastSrc`, `endPastDst`, `staticOverrun`) that
  `AddrCopyEntry` never calls. GHC bounds are unchecked natively (may
  crash); the JVM must refuse per the frozen S2/S3 copy-profile binding.
- `AddrCopyEntry.hs`: JVM-leg entry `entry :: Int# -> Int#`, arms 0-11.
- `AddrCopyNativeMain.hs`: prints the twelve `n result` lines.
- This README (observation policy).

## The two rows

`copyAddrToAddr#` (`CopyAddrToAddrOp`) and
`copyAddrToAddrNonOverlapping#` (`CopyAddrToAddrNonOverlappingOp`,
pinned `primops/vendor/primops.txt.pp`:2200-2234):
`Addr# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld`
(src, dst, len; `ReadWriteEffect`). Spec `4|1
[ADDR,ADDR,INT,VOID]->[VOID]`; no poly; no control effect; parks false.
Claims in `primops/families/addrcopy.json`. Frozen entries:
`ghcjvm/rts/AddrCopyOps.copy/copyNonOverlapping(Object,Object,J)V`.

## Binding (frozen S2/S3 copy profile)

Native destinations; STATIC source incl NUL lawful; PURE refused;
closed/bounds refused; zero-len end-exact OK and past-end refused;
cross-owner lawful; both rows overlap-correct (`memmove` semantics;
the NonOverlapping row keeps its unchecked disjointness precondition
but still copies overlap correctly).

## Observation policy

- Each arm returns ONE `Int#` checksum: the signed sum of sequenced
  `readInt8OffAddr#` reads over the destination array. Pattern values
  stay below `0x80` except the STATIC `0x61/0x62` bytes, so signed sums
  are exact small integers.
- Forward overlap (arm 0): `[1..8]`, `p -> p+2` len 6 gives
  `[1,2,1,2,3,4,5,6]`. Backward overlap (arm 1): `p+2 -> p` len 6
  gives `[3,4,5,6,7,8,7,8]`.
- STATIC source incl NUL (arms 6-8): `"ab"#` len 3 copies
  `[97,98,0]`; offset `+1` len 2 copies `[98,0]`; offset `+2` len 1
  copies `[0]`.
- `len==0` is a normal no-op copy: arm 9 (in-span bases) and arm 10
  (end-exact bases, `p+8` of 8) both checksum the untouched pattern.
  Past-end bases (`endPastSrc`, `endPastDst`, `p+9` len 0) are JVM-only
  refusal sites.
- Negative length, src/dst overruns, PURE lanes (`nullAddr#`),
  STATIC destinations, and STATIC payload+NUL overruns are JVM-only
  refusal sites (never run natively unsandboxed). Closed-owner and
  wrong-carrier refusals are pinned by `AddrCopyCheck` (unobservable
  from typed Haskell).

## The twelve arms

| Arm | Worker | Geometry |
| --- | ------ | -------- |
| 0 | `copyFwd` | forward overlap, `p -> p+2` len 6 |
| 1 | `copyBwd` | backward overlap, `p+2 -> p` len 6 |
| 2 | `copyTouch` | touching spans, `p -> p+4` len 4 |
| 3 | `copySelf` | self copy, `p -> p` len 8 |
| 4 | `copyDisjoint` | cross-owner 4B + src checksum |
| 5 | `copyNonOverlap` | NonOverlapping row, cross-owner 8B |
| 6 | `copyStatic` | STATIC `"ab"#` len 3 incl NUL |
| 7 | `copyStaticOff` | STATIC `+1` len 2 |
| 8 | `copyStaticNul` | STATIC `+2` len 1 (NUL only) |
| 9 | `copyZero` | in-span `len==0` |
| 10 | `copyZeroEnd` | end-exact `len==0` |
| 11 | `copyBig` | NonOverlapping row, 256B |

## Status (this slice)

BUILD policy: RTS entries + family + claim + Check + fixtures only.
`Primops` keeps the Spec shapes; the coordinator wires at READY,
regenerates the table, and runs the native/JVM differential plus the
JVM-only refusal legs. No GHC/native/heavy gates in this slice.
