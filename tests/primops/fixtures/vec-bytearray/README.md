# SPDX-License-Identifier: Apache-2.0
# SIMD ByteArray memory candidate

This BUILD slice supplies six template claims and 180 exact concrete emitters
for the 30 shapes in the pinned GHC `ALL_VECTOR_TYPES`. `VecByteArrayFamily`
uses one reference lane per vector and supplies an exact `VecCarrier.Kind`
constant to `VecByteArrayOps`. Floating memory transfers never convert through
Java or Haskell floating values. This is scalarized byte transport; no SIMD
performance claim is made.

## Geometry and calling shapes

For element spelling E, lane count N and element size S bytes, B=N*S:

| Concrete name | Index scale | Complete transfer |
| --- | --- | --- |
| `indexEXNArray#`, `readEXNArray#`, `writeEXNArray#` | B | B bytes |
| `indexEArrayAsEXN#`, `readEArrayAsEXN#`, `writeEArrayAsEXN#` | S | B bytes |

The `EXN` notation means the literal spelling, e.g. `Int32X4` or `FloatX4`.
ArrayAs uses the matching scalar element; no cross-element view is claimed.
At index 1 an `Int32X4` ordinary access starts at byte 16 and its ArrayAs
access starts at byte 4. Lane zero comes first, little-endian. ArrayAs can
start unaligned to the vector width.

Exact logical Specs, including zero-width State positions:

- index: `(2,1,[UNLIFTED,INT],[vec:N:E])`.
- read: `(3,2,[UNLIFTED,INT,VOID],[VOID,vec:N:E])`.
- write: `(4,1,[UNLIFTED,INT,vec:N:E,VOID],[VOID])`.

State erases from physical emitter slots. The six helper calls take
`(Object,long,Kind)->VecCarrier` or `(Object,long,VecCarrier,Kind)->void`.
`concrete-shapes.json` records every exact name, rep, size, scale and Spec.

## Persisted programs

`VecByteArrayInt.hs`, `VecByteArrayWord.hs` and `VecByteArrayFloat.hs` contain
180 direct NOINLINE vector-primop wrappers and 30 NOINLINE workers. Each worker
uses a runtime scalar seed and sequenced byte initialization. It ordinary-reads,
ArrayAs-reads, freezes and ordinary-indexes, then ArrayAs-indexes. Each vector
result is written and the destination is observed through sequenced scalar
byte reads. Four weighted byte checksums preserve lane-position information.
The final value is `a + 3*b + 5*c + 7*d`.

Ordinary accesses use index 1; ArrayAs accesses use index 1. The indexed
ordinary result writes at index 2 (full-span end-exact); the indexed ArrayAs
result writes at scalar index 2. No top-level unlifted vector binding appears.
`VecByteArraySupport.hs` provides byte initialization and weighted reads.
`VecByteArrayEntry.hs` dispatches arms 0-29 in pinned catalog order.

`VecByteArrayScalarModel.hs` independently models the four byte-copy stages
using scalar lists and decodes each lane as a raw `Word64` through a base-256
fold. Its source has no vector types or vector primops. The byte motifs include
binary32/binary64 signaling NaNs, payloads, signs and negative zero.
`VecByteArrayScalarModelMain.hs` prints the 30 `arm checksum` rows for comparing
the production JVM Haskell entry. `VecByteArrayScalarBitsMain.hs` prints all 60
ordinary/ArrayAs raw lane rows for comparing the exact emitters, including FP
bit patterns. Native scalar-model results are not native vector-code evidence.

The committed compiler fixtures contain all 180 positive shapes and seven
negative documents: logical arity, missing State, scalar-for-vector rep,
wrong element, wrong width, unsupported lane count and wrong result count.

## Focused checks and status

`ghcjvm.compiler.VecByteArrayEmitCheck family` runs 5,920 assertions with
180 classfile-verified relocated-slot stubs, exact Kind constants/descriptors,
carrier casts, erased State, sentinel slots, complete byte-model reads/writes,
wrong-carrier/kind refusals and raw FP roundtrips. `refusals REPOSITORY_ROOT`
runs 1,610 assertions and consumes the persisted JSTG fixtures. On the
pre-registration candidate, malformed inputs can refuse at the unsupported
VEC feature or exact primop name; shape discrimination is owed after wiring.

`registered REPOSITORY_ROOT` requires all 180 live Specs, exact vector reps,
physical reference classification and positive admission, then consumes the
negative fixtures. It actually fails on the unwired base with
`unsupported primop indexInt8X16Array#`. This failure is retained as a shared
integration prerequisite, not reported as passing evidence.

The family and check compiled and ran sandboxed against the actual runtime
helper class, SHA256
`a1af94ea6ee9cbc164743d9e3f41606df28e5c28b0fe269f22848fb4bb71b6bf`.
The pinned JDK is Temurin 25.0.3. Compilation used `--release 25 -Xlint:all
-Werror`; execution used `-Xverify:all`, 256 MiB heap, `MaxRAM=512m`, one active
CPU and a 120-second project supervisor cap. No GHC/native/FE/heavy build ran
in this author slice. Haskell typechecking and optimized primop survival are
pending actual frontend captures.

Main must expand the six internal template keys into the 180 concrete Specs,
register `VecByteArrayFamily` and `vecbytearray` in the regression family list,
and supply VEC feature/admission/ABI/strict-value transport plus Loader
permission for `VecCarrier`, `VecCarrier$Kind` and `VecByteArrayOps`. The current
generator explicitly rejects `VecIndexByteArrayOp` as a vector-row claim
(`SG16-3`); no shared guard or generated count was changed here.

The source candidate is `tests/primops/reg_cases/vec-bytearray.json`, status
`wired-unproven`. Once shared wiring is present, the normal supervised matrix
command is:

```sh
nix develop -c python3 tests/primops/reg_suite.py --case vec-bytearray --permit-heavy --outroot /tmp/vec-bytearray-regression
```

That command requires the integration owner's heavy-slot grant. The manifest
contains the actual source/build/diff legs and an explicit pending native
vector differential leg: pinned aarch64 native vector lowering is unavailable.
Native Addr operations, overlapping lifted-cell numeric-read qualification,
external native-pointer races and full compatibility/release qualification
remain outside this candidate's claims.
