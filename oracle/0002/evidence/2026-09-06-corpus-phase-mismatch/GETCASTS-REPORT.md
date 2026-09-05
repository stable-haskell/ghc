<!-- SPDX-License-Identifier: Apache-2.0 -->
# getCasts unarise-cast classification

Written report only. Classifier code was not edited.

Worktree `.worktrees/0002-overlay` was reset to master before analysis
(then reset again when master moved during the slice):

```text
wt_HEAD=380a3e6fe0dda6453827352fefcbb8bb314865a0
wt_master=380a3e6fe0dda6453827352fefcbb8bb314865a0
match=YES
```

Lease: `patches/ghc/` only. No commit. No push. No GHC rebuild.
No `make ready`. `refuse.py`, `test_refuse.py`, `bundle.py`,
`identity.py`, `observe.py` unmodified.

Overlay compiler (read-only, not rebuilt):

```text
path=.worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc
sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc
size=170974128
mtime_ns=1788626380475970565
```

Scratch compiles: `{SCRATCH}/src/*.hs`, dumps `{SCRATCH}/compile-*.log`,
per-form excerpts `{SCRATCH}/confirm-<form>.log`. Flags:
`-O0 -c -fforce-recomp -dsuppress-uniques -ddump-adapter-stg -ddump-stg-unarised`.
All compiled modules exit 0 except a type-error probe
(`IntToInt64Casts.hs`, `0#` is `Int#` not `Int64#`); that probe is not
used as evidence of a form.

INV-TEST-002 labels: **FACT**, **INFERENCE**, **DECISION**.

## How unarise emits these primops

**FACT.** The only call sites of `getCasts` in this GHC tree are
`GHC.Stg.Unarise`:

- matching: `Unarise.hs:851` `getCasts (typePrimRepU $ idType id) rep`
- construction: `Unarise.hs:960` `getCasts (stgArgRepU arg) $ slotPrimRep slot_ty`

`mkCast` at `Unarise.hs:895-901` wraps each primop as
`StgOpApp (StgPrimOp cast_op) [arg_in] out_ty` in a `case` with
`DEFAULT`. Binder name `cst_sum` is `Unarise.hs:893`.

**FACT.** Slot layout is `GHC.Types.RepType`:

- `primRepSlot` `RepType.hs:304-322`: `Int#`/`Int8#`/`Int16#`/`Int32#`/
  `Word#`/`Word8#`/`Word16#`/`Word32#`/`Addr#` → `WordSlot`;
  `Int64#`/`Word64#` → `Word64Slot`; `Float#` → `FloatSlot`;
  `Double#` → `DoubleSlot`.
- `slotPrimRep` `RepType.hs:324-331`: `WordSlot` → **`WordRep`**,
  `Word64Slot` → **`Word64Rep`**, `FloatSlot` → `FloatRep`,
  `DoubleSlot` → `DoubleRep`. The slot *canonical* rep is Word/Word64,
  never `IntRep` or `Int8Rep`.
- `fitsIn` `RepType.hs:338-348`: equal slots share; word slots merge
  to `max` (`Word64Slot` wins). Float and Double **do not** merge
  (`RepType.hs:346-348`: “we can't easily convert between float/double
  in a way that is both work free and safe”).
- `ubxSumRepType` `RepType.hs:198-236` puts a tag `WordSlot` at the
  head, then merged field slots.

**INFERENCE.** Unarise therefore calls `getCasts` with
`(fieldRep, WordRep|Word64Rep)` on construction and
`(WordRep|Word64Rep, fieldRep)` on matching. Paths that need
`IntRep` or `Word8Rep` as the *slot* side are not taken.

`getCasts` returns a **sequence**. Each atomic PrimOp is classified
separately. Example: Addr# → WordSlot is `addr2Int#` then `int2Word#`
(`Casts.hs:108`).

## The full `getCasts` set (30 PrimOps)

Every constructor reachable from `getCasts` and the helpers named in
the plan. Source:
`.worktrees/0002-overlay/.cache/ghc-overlay/src/compiler/GHC/Builtin/PrimOps/Casts.hs`.

| # | form | PrimOp | Casts.hs |
|---:|---|---|---|
| 1 | `double2Float#` | `DoubleToFloatOp` | 60 |
| 2 | `float2Double#` | `FloatToDoubleOp` | 63 |
| 3 | `int2Addr#` | `IntToAddrOp` | 97 (Word→Addr seq), 97 (`IntRep`→Addr) |
| 4 | `word2Int#` | `WordToIntOp` | 97 (Word→Addr seq), 120 |
| 5 | `addr2Int#` | `AddrToIntOp` | 107 |
| 6 | `int2Word#` | `IntToWordOp` | 108, 131 |
| 7 | `word8ToInt8#` | `Word8ToInt8Op` | 121 |
| 8 | `word16ToInt16#` | `Word16ToInt16Op` | 122 |
| 9 | `word32ToInt32#` | `Word32ToInt32Op` | 123 |
| 10 | `word64ToInt64#` | `Word64ToInt64Op` | 124 |
| 11 | `int8ToWord8#` | `Int8ToWord8Op` | 132 |
| 12 | `int16ToWord16#` | `Int16ToWord16Op` | 133 |
| 13 | `int32ToWord32#` | `Int32ToWord32Op` | 134 |
| 14 | `int64ToWord64#` | `Int64ToWord64Op` | 135 |
| 15 | `int8ToInt#` | `Int8ToIntOp` | 171 |
| 16 | `int16ToInt#` | `Int16ToIntOp` | 172 |
| 17 | `int32ToInt#` | `Int32ToIntOp` | 173 |
| 18 | `int64ToInt#` | `Int64ToIntOp` | 174 |
| 19 | `intToInt8#` | `IntToInt8Op` | 183 |
| 20 | `intToInt16#` | `IntToInt16Op` | 184 |
| 21 | `intToInt32#` | `IntToInt32Op` | 185 |
| 22 | `intToInt64#` | `IntToInt64Op` | 186 |
| 23 | `wordToWord8#` | `WordToWord8Op` | 195 |
| 24 | `wordToWord16#` | `WordToWord16Op` | 196 |
| 25 | `wordToWord32#` | `WordToWord32Op` | 197 |
| 26 | `wordToWord64#` | `WordToWord64Op` | 198 |
| 27 | `word8ToWord#` | `Word8ToWordOp` | 207 |
| 28 | `word16ToWord#` | `Word16ToWordOp` | 208 |
| 29 | `word32ToWord#` | `Word32ToWordOp` | 209 |
| 30 | `word64ToWord#` | `Word64ToWordOp` | 210 |

Default `code_size` is `primOpCodeSizeDefault = 1` at
`GHC/Builtin/PrimOps.hs:722-723`, applied by `primops.txt.pp:143`
unless a primop overrides it.

Scratch observation: **21 observed** in `-ddump-adapter-stg`,
**9 not observed** under current `slotPrimRep`/`fitsIn`. Not-observed
is not ALLOW-by-analogy of appearance. Each still has a verdict for
“if exported STG contains this application”.

---

## Family A — same-width Int↔Word (opNop, `code_size = 0`)

These are register relabels. Native lowering is `opNop`
(`StgToCmm/Prim.hs:1150-1159`). They reach the same machine word,
not a heap object and not an info table.

| form | Prim.hs | primops.txt.pp | `code_size` | observed | verdict |
|---|---|---|---|---|---|
| `word2Int#` | 1159 `WordToIntOp -> opNop` | 953 | 0 (954) | yes, WordSlotCasts / AddrIntCasts / C5Unar | **ALLOW** |
| `int2Word#` | 1158 `IntToWordOp -> opNop` | 844 | 0 (845) | yes, WordSlotCasts.mkI, AddrIntCasts.mkI | **ALLOW** |
| `int8ToWord8#` | 1150 | 318 | 0 (319) | yes, WordSlotCasts.mkI8 | **ALLOW** |
| `word8ToInt8#` | 1151 | 377 | 0 (378) | **no** | **ALLOW** |
| `int16ToWord16#` | 1152 | 428 | 0 (429) | yes, WordSlotCasts.mkI16 | **ALLOW** |
| `word16ToInt16#` | 1153 | 487 | 0 (488) | **no** | **ALLOW** |
| `int32ToWord32#` | 1154 | 538 | 0 (539) | yes, WordSlotCasts.mkI32 | **ALLOW** |
| `word32ToInt32#` | 1155 | 597 | 0 (598) | **no** | **ALLOW** |
| `int64ToWord64#` | 1156 | 643 | 0 (644) | yes, Word64SlotCasts.mkI64, Mixed64Casts.mkI64 | **ALLOW** |
| `word64ToInt64#` | 1157 | 697 | 0 (698) | yes, Mixed64Casts.pick | **ALLOW** |

**FACT.** `word8ToInt8#` / `word16ToInt16#` / `word32ToInt32#` are
in `wordToIntRep` (`Casts.hs:121-123`) for a *Word8/16/32Rep source*.
Unarise matching of `Int8#` from `WordSlot` is `WordRep → Int8Rep`:
`word2Int#` then `intToInt8#` (observed in `WordSlotCasts.pick` alt
`3#`). Same-size WordX→IntX is not taken. Verdict ALLOW is from the
primop, not from a dump of that token.

**What they reach:** the same bits as signed vs unsigned. No
`Addr#`, no closure payload, no info table.

**DECISION: ALLOW** (all ten). `word2Int#` matches the already-landed
justification.

---

## Family B — integer widen / narrow (MO_SS_Conv / MO_UU_Conv)

Native lowering is a width convert, not `opNop`. Default
`code_size = 1`. They change integer width. They do not load heap
and do not produce `Addr#`.

| form | Prim.hs | primops.txt.pp | observed | verdict |
|---|---|---|---|---|
| `int8ToInt#` | 1276 `MO_SS_Conv W8 wordWidth` | 283 | **no** | **ALLOW** |
| `intToInt8#` | 1277 `MO_SS_Conv wordWidth W8` | 284 | yes, WordSlotCasts.pick `3#` | **ALLOW** |
| `int16ToInt#` | 1322 | 394 | **no** | **ALLOW** |
| `intToInt16#` | 1323 | 395 | yes, pick `5#` | **ALLOW** |
| `int32ToInt#` | 1368 | 504 | **no** | **ALLOW** |
| `intToInt32#` | 1369 | 505 | yes, pick `7#` | **ALLOW** |
| `int64ToInt#` | 1414 `opTranslate64 MO_SS_Conv W64 wordWidth` | 614 | yes, Mixed64Casts.pick Int# alt | **ALLOW** |
| `intToInt64#` | 1415 | 615 | **no** | **ALLOW** |
| `word8ToWord#` | 1298 `MO_UU_Conv W8 wordWidth` | 335 | yes, WordSlotCasts.mkI8/mkW8 | **ALLOW** |
| `wordToWord8#` | 1299 | 336 | yes, pick `4#` | **ALLOW** |
| `word16ToWord#` | 1344 | 445 | yes, mkI16/mkW16 | **ALLOW** |
| `wordToWord16#` | 1345 | 446 | yes, pick `6#` | **ALLOW** |
| `word32ToWord#` | 1390 | 555 | yes, mkI32/mkW32 | **ALLOW** |
| `wordToWord32#` | 1391 | 556 | yes, pick `8#` | **ALLOW** |
| `word64ToWord#` | 1440 `opTranslate64 MO_UU_Conv W64 wordWidth` | 660 | yes, Word64NarrowCasts.pick | **ALLOW** |
| `wordToWord64#` | 1441 | 661 | yes, Mixed64Casts.mkI, Word64NarrowCasts.mkW | **ALLOW** |

**FACT.** `int8ToInt#` / `int16ToInt#` / `int32ToInt#` live in
`intToMachineInt` (`Casts.hs:171-173`) for `IntXRep → IntRep`.
Unarise construction of `Int8#` uses `Int8Rep → WordRep`:
`int8ToWord8#` then `word8ToWord#`. The IntX→Int# helper is not
taken. Same for `intToInt64#`: Mixed64 matching of `Int#` from
`Word64Slot` is `word64ToInt64#` then `int64ToInt#`
(`compile-Mixed64Casts.log`), not `intToInt64#`.

**What they reach:** a wider or narrower integer register. Truncation
is real (not a nop). Still no closure payload and no info table.

**DECISION: ALLOW** (all sixteen). Observation ≠ appearance claim
for the six not-observed tokens.

---

## Family C — Float ↔ Double

| form | Casts.hs | Prim.hs | primops.txt.pp | `code_size` | observed | verdict |
|---|---|---|---|---|---|---|
| `double2Float#` | 60 | 1576 `MO_FF_Conv W64 W32` | 1176 | default 1 | **no** | **ALLOW** |
| `float2Double#` | 63 | 1575 `MO_FF_Conv W32 W64` | 1448 | default 1 | **no** | **ALLOW** |

**FACT.** Scratch module `FloatDoubleCasts` type `(# Float# | Double# #)`
compiles. Adapter dump:

```text
mkF = {} \r [x] (#,,#) [1# x 0.0##];
mkD = {} \r [x] (#,,#) [2# 0.0# x];
```

Two data slots plus tag. No `double2Float#` / `float2Double#`.
That matches `fitsIn` refusing Float/Double merge
(`RepType.hs:346-348`) and `slotPrimRep FloatSlot = FloatRep`
(`RepType.hs:330`), so construction sees equal reps and `getCasts`
returns `[]` (`Casts.hs:54-55`).

**What they reach:** IEEE width convert of a floating value. No
heap, no `Addr#`, no info table.

**DECISION: ALLOW** as operations. **Not observed** from unarise
with current slot merging. A corpus module `(# Float# | Double# #)`
will **not** exercise them. There is no unboxed-sum shape under
current `fitsIn` that emits them.

---

## Family D — Addr ↔ Int/Word  (the interesting cases)

### `addr2Int#`

| | |
|---|---|
| PrimOp | `AddrToIntOp` |
| Casts.hs | 107 `addrToWordOrIntRep IntRep = [(AddrToIntOp, intPrimTy)]`; also 108 as first of Addr→Word |
| Prim.hs | **1161** `AddrToIntOp -> \args -> opNop args` |
| primops.txt.pp | **2400-2403** `Addr# -> Int#`, “Coerce directly from address to int. Users are discouraged … tagged pointers.” `code_size = 0` |
| observed | **yes** |

**FACT — dump** (`AddrIntCasts.mkA`, also `WordSlotCasts.mkA`):

```text
\r [x]
    case addr2Int# [x] of cst_sum {
    __DEFAULT ->
    case int2Word# [cst_sum] of cst_sum {
    __DEFAULT -> (#,#) [2# cst_sum];
    };
    };
```

Construction of an `Addr#` alternative stores the address in a
`WordSlot` (`slotPrimRep = WordRep`). Sequence: `addr2Int#` then
`int2Word#` (`Casts.hs:108`).

**What it reaches:** the *bits* of an `Addr#`, reinterpreted as
`Int#`. The primop does not load through the address. Native Cmm
is `opNop` (same register). GHC’s own comment says the coerce
“makes little sense on platforms with tagged pointers.”

### `int2Addr#`

| | |
|---|---|
| PrimOp | `IntToAddrOp` |
| Casts.hs | 97 `wordOrIntToAddrRep IntRep = [(IntToAddrOp, addrPrimTy)]`; Word→Addr is `WordToIntOp` then `IntToAddrOp` (same line) |
| Prim.hs | **1160** `IntToAddrOp -> \args -> opNop args` |
| primops.txt.pp | **2404-2407** `Int# -> Addr#`, same tagged-pointer warning, `code_size = 0` |
| observed | **yes** |

**FACT — dump** (`AddrIntCasts.pick` alt `2#`; `WordSlotCasts.pick` alt `9#`):

```text
2# ->
    case word2Int# [us] of cst_sum {
    __DEFAULT ->
    case int2Addr# [cst_sum] of cst_sum { __DEFAULT -> 0#; };
    };
```

Matching recovers `Addr#` from the `WordSlot`: `word2Int#` then
`int2Addr#` (`Casts.hs:97`).

**What it reaches:** an `Addr#` value whose bits are those of the
`Int#` / slot word. The primop does **not** dereference. Native
lowering is `opNop`.

### Extra paragraph — could a backend use this to reach a closure payload?

**FACT.** `unpackClosure#` (already DENY) returns
`( # Addr#, ByteArray#, Array# b # )`. The first component is an
info-table pointer as `Addr#`. So `Addr#` is the GHC type used to
hold pointers into runtime structures, including info tables.

**FACT.** Unarise does not call `unpackClosure#`. It only
round-trips an `Addr#` the program already had through a `Word#`
slot. In `AddrIntCasts.pick` the recovered `Addr#` is unused
(RHS is `0#`); the `case int2Addr#` is still in the exported STG.

**FACT.** Native `opNop` means on GHC’s Cmm backend the bits never
leave the register. That does **not** describe a JVM backend.

**INFERENCE (not settled).** A JSTG lowering of `int2Addr#` must
choose what `Addr#` is:

1. A 64-bit integer (like `Long`). Then this primop is a relabel,
   same as `word2Int#`. Later `readOffAddr#` / `plusAddr#` would be
   the operations that touch memory (Goal 0015 / native FFM). Those
   are not `getCasts` forms.
2. A memory capability / native pointer object. Then `int2Addr#`
   *materialises* that capability from integer bits. An arbitrary
   `Int#` (including bits that came from a heap object identity, if
   a program ever put those bits in `Int#`) becomes something a
   later addr-read could follow.
3. A Java object reference. That would let integer bits become a
   `Closure` handle, which is INV-HEAP-005 (raw closure refs must
   not escape) if those bits were a heap identity. GHC source does
   not implement (3). A JVM backend *could*, and that is exactly
   the question this family raises.

`word2Int#`’s reasoning (“same machine word, no Addr#, no payload”)
does **not** carry over: the *result type* here is `Addr#`.

GHC source plus these dumps show the bit-cast and the unused
recovered `Addr#`. They do not show what JSTG `Addr#` is. Goal 0002
must not guess a later FFI/heap representation.

**DECISION: UNRESOLVED** for both `int2Addr#` and `addr2Int#`.
Fail-closed (`REFUSE unclassified-stg-form`) is the current master
behaviour for `int2Word#` until classified; the same stance is
correct here until an ADR or Goal 0015 says what `Addr#` is on
JVM. Do **not** ALLOW by analogy with `word2Int#`. Do **not** DENY
as “info-table-pointer-and-raw-closure-payload”: this primop does
not load an info table. A null is the result.

---

## Sequences actually emitted (atomic forms, not a fifth name)

| direction | sequence | dump |
|---|---|---|
| `Int#` → WordSlot | `int2Word#` | AddrIntCasts.mkI |
| WordSlot → `Int#` | `word2Int#` | AddrIntCasts.pick DEFAULT |
| `Addr#` → WordSlot | `addr2Int#` ; `int2Word#` | AddrIntCasts.mkA |
| WordSlot → `Addr#` | `word2Int#` ; `int2Addr#` | AddrIntCasts.pick `2#` |
| `Int8#` → WordSlot | `int8ToWord8#` ; `word8ToWord#` | WordSlotCasts.mkI8 |
| WordSlot → `Int8#` | `word2Int#` ; `intToInt8#` | WordSlotCasts.pick `3#` |
| `Int#` → Word64Slot | `int2Word#` ; `wordToWord64#` | Mixed64Casts.mkI |
| Word64Slot → `Int#` | `word64ToInt64#` ; `int64ToInt#` | Mixed64Casts.pick DEFAULT |
| `Word#` → Word64Slot | `wordToWord64#` | Word64NarrowCasts.mkW |
| Word64Slot → `Word#` | `word64ToWord#` | Word64NarrowCasts.pick DEFAULT |

---

## Proposed corpus shapes (not added)

`oracle/0002/corpus/` was not written. Porcelain empty
(`{SCRATCH}/corpus-untouched.txt`).

These are names for a later operator-owned corpus revision.

| proposed module | type | forms it would show (from scratch) |
|---|---|---|
| e.g. `C8WordSlot` | `(# Int# \| Word# \| Int8# \| Word8# \| Int16# \| Word16# \| Int32# \| Word32# \| Addr# #)` | `int2Word#` `word2Int#` `int8ToWord8#` `word8ToWord#` `intToInt8#` `wordToWord8#` and the 16/32 analogues; **and** `addr2Int#` `int2Addr#` |
| e.g. `C8Addr` | `(# Int# \| Addr# #)` | smallest Addr pair: `int2Word#` `word2Int#` `addr2Int#` `int2Addr#` |
| e.g. `C8W64` | `(# Int64# \| Word64# #)` | `int64ToWord64#` (Word64# construction is a nop) |
| e.g. `C8Mix64` | `(# Int# \| Int64# #)` | `int2Word#` `wordToWord64#` `int64ToWord64#` `word64ToInt64#` `int64ToInt#` |
| e.g. `C8Narrow64` | `(# Word# \| Word64# #)` | `wordToWord64#` `word64ToWord#` — **keep the Word# payload live** or Core folds `pick` to `0#` and matching casts vanish |

C5Unar already shows `word2Int#` on `(# Int# \| Char# #)`. Char# is
`WordRep`; that is one WordSlot pair, not the Addr/width families.

Shapes that **do not** emit the missing tokens under current GHC:

| wanted form | why no shape works today |
|---|---|
| `double2Float#` / `float2Double#` | FloatSlot ≠ DoubleSlot; `fitsIn` does not merge |
| `word8ToInt8#` / `word16ToInt16#` / `word32ToInt32#` | slot canonical rep is `WordRep`, not `Word8Rep` |
| `int8ToInt#` / `int16ToInt#` / `int32ToInt#` | construction uses IntX→WordX→Word#, not IntX→Int# |
| `intToInt64#` | matching `Int#` from Word64Slot uses `word64ToInt64#`+`int64ToInt#` |

A later GHC that changed `slotPrimRep WordSlot` to `IntRep` would
take those dead helpers. Until then they are getCasts-reachable on
paper and unarise-dead in this revision.

---

## UNRESOLVED

1. **`int2Addr#`** — observed; native `opNop` + `code_size = 0`;
   result type is `Addr#`. JVM reachability of a closure payload
   via that `Addr#` is not answered by this GHC tree. Not ALLOW.
   Not DENY-as-unpackClosure.
2. **`addr2Int#`** — inverse of (1); same verdict.
3. **JSTG representation of `Addr#`** — out of Goal 0002. Blocks
   closing (1)(2).

Not unresolved: Family A and B (ALLOW, with observation noted);
Family C (ALLOW as ops, not observed from unarise).

---

## What this slice did not do

- Did not edit `ALLOW_FORMS` / `DENY_FORMS` or any classifier.
- Did not add modules under `oracle/0002/corpus/`.
- Did not rebuild GHC, run `make ready`, commit, or push.
- Did not re-classify `unpackClosure#`, `(#,#)`, `<TagProper>`,
  or free-var `{…}`.

## Operator application (recommendations, not patches)

- Keep `word2Int#` ALLOW.
- ALLOW the rest of Family A and B when they appear in exported STG.
- Leave `int2Addr#` / `addr2Int#` unclassified (fail-closed) until
  Addr# on JVM is specified.
- Do not ALLOW `float2Double#` merely because `getCasts` can return
  it; it does not appear from unarise today. If a later GHC emits
  it, Family C’s lowering is the justification.
