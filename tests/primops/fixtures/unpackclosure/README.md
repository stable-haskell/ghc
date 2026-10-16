# unpackclosure fixture (Goal 0028, first slice)

Haskell corpus for the first faithful `unpackClosure#` slice:
`UnpackClosureSlice.hs` defines the actual `P Int# Word# Double#`
constructor plus one- and two-word controls (`S1`, `S2`), each built at
runtime through a `NOINLINE` producer; `UnpackClosureNativeMain.hs`
drives `unpackClosure#` (bytes/counts/type/tag) and a raw `whereFrom#`
72-byte-buffer leg.

Status: **typecheck-only in this slice**. Execution (native oracle run
plus JVM differential) queues behind the single heavy lease and is the
integrator's intake work. No oracle expectations ship here and none are
weakened: this directory carries no expected-output files.

## Typecheck (exact command, pinned oracle GHC 9.14)

From the repository root:

```sh
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -fno-code -outputdir /tmp/unpackclosure-typecheck \
  -itests/primops/fixtures/unpackclosure \
  tests/primops/fixtures/unpackclosure/UnpackClosureNativeMain.hs; echo "ghc-exit:$?"
```

Expect `ghc-exit:0`. `-fno-code` performs renaming/typechecking only (no
codegen, no link, no heavy job); `-outputdir /tmp/...` keeps every
artifact out of the tree. What this proves: the slice types, the
`NOINLINE` producers, every primop use (including the `GHC.Prim`
`whereFrom#` import — it is deliberately hidden from `GHC.Exts`, see
`libraries/base/src/GHC/Exts.hs`), and the `IO` state threading are all
accepted by the pinned oracle compiler. What it does not prove: any
runtime behavior (nothing is executed).

## Driver output contract (for the queued differential)

Each `unpack` line prints stable fields only — name, `sizeofByteArray#`,
`sizeofArray#`, payload words as unsigned decimals, `dataToTag#` — so a
native run and the JVM leg can agree byte for byte. Deliberately never
printed: the closure header word and the info `Addr#` (run-varying
native pointers; the JVM header is a stable per-image ordinal instead —
explicit target-defined behavior pinned by `UnpackClosureCheck`, never
byte-compared).

Each `wherefrom` line prints the success flag plus the u32
`closure_desc` assembled from buffer bytes 16..19. Expected once IPE is
present: `1` and `7` (`CONSTR_NOCAF`) for `P`; validated at execution
time, not asserted here. If the execution build lacks IPE for these
info tables, pass `-finfo-table-map` explicitly (harmless if already
default-on).

## Ground-truth pins (pinned `ghc-src` rev `2c2ebfa8`)

- ABI order `(# Addr#, ByteArray#, Array# b #)`: `rts/PrimOps.cmm`
  `stg_unpackClosurezh` returns `(info, dat_arr, ptrArray)`; the byte
  array copies the entire closure including the header word.
- Constructor tags 1..7 (`CONSTR`..`CONSTR_NOCAF`):
  `rts-headers/include/rts/storage/ClosureTypes.h`.
- `(ptrs, nptrs)` selection (`(0,1)->3`, `(0,2)->6`, `(0,_)->7`):
  `compiler/GHC/Runtime/Heap/Layout.hs` `rtsClosureType`.
- `whereFrom# :: a -> Addr# -> State# s -> (# State# s, Int# #)`:
  `compiler/GHC/Builtin/primops.txt.pp` (`WhereFromOp`); internal to
  `GHC.Prim`, wrapped safely by `GHC.InfoProv.whereFrom`.
- 72-byte buffer: `InfoProvEnt` is 8 (`info`) + 64 (`InfoProv`:
  `table_name` @8, `closure_desc` u32 @16, pad, six string pointers @
  24..64) — `rts/include/rts/IPE.h`. The JVM side agrees
  (`IpeOps.ENT_BYTES = 72`, `OFF_CLOSURE_DESC = 16`).
- `dataToTag#` comes from `GHC.Magic` (the `dataToTagSmall#`/`Large#`
  primops are internal) and needs a `DataToTag` instance the solver
  discharges automatically — provided all constructors are in scope at
  the use site (`GHC.Tc.Instance.Class` condition C2), hence the
  `P(..)`-style imports.
- Scalar `indexWord64Array#`/`indexWord8Array#` resolve through
  `GHC.Exts` on the oracle but return NARROW words (`Word64#`/`Word8#`);
  convert explicitly with `word64ToWord#`/`word8ToWord#`.
- Destructure `unpackClosure#` results with strict `case`, never `let`
  (the `Array# b` element is polymorphic — GHC-20036). Unboxed tuples
  need `UnboxedTuples` explicitly (`MagicHash` alone is not enough).

## JVM-side pointers

- `jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java` — the slice
  implementation (first-slice admission, frozen-header ordinals, REAL
  `Info.heapInfo()` seam binding: struct/key addresses, counts, tag,
  and field offsets all come from the Linker-attached heap record,
  never inferred).
- `jvm/rts/test/ghcjvm/rts/UnpackClosureCheck.java` — the focused
  runnable pins (positive legs, refusal battery, frozen-ness, NPE,
  plus heap-record goldens, struct/key byte pins, and the
  `lookupImageByKey` roundtrip on exact-constructed and REAL
  Linker-built descriptors).

Queued behind the integrator (not this slice): family / registration /
Codegen / Loader wiring, fixture execution plus the
`test_unpackclosure_exec.py`-style differential driver, and any
expected-output oracles.
