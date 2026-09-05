<!-- SPDX-License-Identifier: Apache-2.0 -->
# Corpus-shapes: sum-slot families and width-conversion verdicts

Written report only. `refuse.py` was not edited.

Worktree `.worktrees/0002-overlay` was reset to master at the start of
the joint (`813bded7`) and reset again when master moved during the
measurement:

```text
wt_HEAD=501c94ae79132b71026b8863d9f97dcbcd7d847d
master=501c94ae79132b71026b8863d9f97dcbcd7d847d
match=YES
```

Master's delta from `813bded7` is AC10-review-11 notes plus an
eighteen-line comment in `refuse.py` (unexercised sum/tuple allowlist
entries). No `ALLOW_FORMS` / `DENY_FORMS` keys changed. Classifier
verdicts below were re-run on this HEAD.

Lease: `patches/ghc/` only. No commit. No push. No GHC rebuild.
No `make ready`. `refuse.py`, `test_refuse.py`, `bundle.py`,
`identity.py`, `observe.py` unmodified. `oracle/`, `goals/`, `nix/`
untouched.

Overlay compiler (read-only, not rebuilt):

```text
path=.worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc
sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc
size=170974128
mtime_ns=1788626380475970565
```

Scratch compiles: `{SCRATCH}/src/CastShapes.hs` (matching, no getCasts
in source), `{SCRATCH}/src/CastShapesMk.hs` (construction, no getCasts
in source). FINDINGS modules compiled from
`oracle/0002/evidence/2026-09-06-corpus-shapes/{C8Casts,C8Widths}.hs`.
Flags: `-O0 -c -fforce-recomp -dsuppress-uniques -ddump-adapter-stg`.
All four compile `exit=0`. Compiler hash and mtime unchanged after.

INV-TEST-002 labels: **FACT**, **INFERENCE**, **DECISION**.

---

## 1. FINDINGS reproduced; the Addr/width split is real

**FACT.** Independent overlay compile of `C8Casts.hs` / `C8Widths.hs`
byte-matches the committed dumps:

```text
C8Casts_match_committed True
C8Widths_match_committed True
```

`refuse.forms_in_dump` on those dumps:

| module | primop applications (unique, occurrence order) |
|---|---|
| `C8Casts` | `word2Int#` `int2Addr#` `addr2Int#` `word64ToInt64#` `int64ToInt#` `wordToWord8#` `word8ToWord#` |
| `C8Widths` | `word64ToInt64#` `int64ToInt#` `wordToWord8#` `word8ToWord#` |

That is exactly FINDINGS.md:14-21. Difference is

```text
C8Casts \ C8Widths = {addr2Int#, int2Addr#, word2Int#}
C8Widths \ C8Casts = {}
address casts in C8Widths = none
```

`word2Int#` is the Addr-pair's WordSlot matching of `Int#`. It is not
a width convert. FINDINGS listed it in the C8Casts form set; the
subtraction above makes that explicit.

Classifier on current master `ALLOW_FORMS` (this joint did not change
it):

```text
C8Casts  REFUSE form=int2Addr#      reason=unclassified-stg-form
C8Widths REFUSE form=word64ToInt64# reason=unclassified-stg-form
```

Fail-closed is still correct.

Per-function split of the same dumps (`dump-C8Casts.log`,
`dump-C8Widths.log`):

| function | shape | forms |
|---|---|---|
| `C8Casts.addrPair` | `(# Int# \| Addr# #)` | `word2Int#` `int2Addr#` `addr2Int#` |
| `C8Casts.widthPair` / `C8Widths.widthPair` | `(# Int# \| Int64# #)` | `word64ToInt64#` `int64ToInt#` |
| `C8Casts.wordPair` / `C8Widths.wordPair` | `(# Word# \| Word8# #)` | `wordToWord8#` `word8ToWord#` |

The two width functions are identical STG in both modules. The Addr
function is the only extra.

---

## 2. FINDINGS is not complete as written

Two corrections, both measured.

### 2.1 `word64ToInt64#` is not `MO_SS_Conv` / `MO_UU_Conv`

FINDINGS.md:26-29 says the four C8Widths forms are “the `MO_SS_Conv` /
`MO_UU_Conv` kind that `word2Int#`'s justification already covers”.

**FACT.** Three of the four are width converts. One is not:

| form | Prim.hs | primops.txt.pp | lowering | `code_size` |
|---|---|---|---|---|
| `int64ToInt#` | 1414 `opTranslate64 (MO_SS_Conv W64 wordWidth)` | 614, default | signed width convert | 1 (`PrimOps.hs:722-723` via `primops.txt.pp:143`) |
| `wordToWord8#` | 1299 `MO_UU_Conv wordWidth W8` | 336, default | unsigned width convert | 1 |
| `word8ToWord#` | 1298 `MO_UU_Conv W8 wordWidth` | 335, default | unsigned width convert | 1 |
| `word64ToInt64#` | **1157** `Word64ToInt64Op -> opNop` | **697-698** `code_size = 0` | same-width relabel | **0** |

`word64ToInt64#` is Family A, the same class as landed `word2Int#`
(`Prim.hs:1159`, `primops.txt.pp:953-954`). It is not a width convert.

**INFERENCE.** An integration that ALLOW-lists only `MO_SS_Conv` /
`MO_UU_Conv` forms still REFUSES `C8Widths` on `word64ToInt64#`. The
classifier walks applications in dump order; `widthPair` emits that
token first.

### 2.2 Addr sharing forces *at least one* UNRESOLVED form, not always both

FINDINGS.md:32-36: “You cannot exercise WordSlot sharing with an
`Addr#` payload without generating `int2Addr#`/`addr2Int#`.”

**FACT — matching only, no source address cast**
(`CastShapes.intAddr`, `dump-CastShapes.log:11-29`). Source keep-alive
is `eqAddr#`, not `addr2Int#`:

```text
__DEFAULT -> case word2Int# [us] of …      -- Int# alt
2#        -> case word2Int# [us] of
               case int2Addr# [cst_sum] of
                 eqAddr# [cst_sum z]       -- Addr# alt
```

Forms: `word2Int#` `int2Addr#`. **No `addr2Int#`.**

**FACT — construction only, no source address cast**
(`CastShapesMk.mkIntAddrA`, `dump-CastShapesMk.log:18-28`):

```text
case addr2Int# [a] of
  case int2Word# [cst_sum] of
    (#,#) [2# cst_sum]
```

Forms: `addr2Int#` `int2Word#`. **No `int2Addr#`.**

**FACT — FINDINGS `addrPair` mixes unarise matching with source
`addr2Int#`** (`C8Casts.hs:12`). Dump `dump-C8Casts.log:21-27`:

```text
2# -> case word2Int# [us] of
        case int2Addr# [cst_sum] of
          addr2Int# [cst_sum]     -- SOURCE, after unarise recovered Addr#
```

**DECISION (blocker).** Any *live* `Addr#` alternative in a WordSlot
sum forces at least one of `{int2Addr#, addr2Int#}`. Both remain
UNRESOLVED (GETCASTS-REPORT Family D; `refuse.py:194-201`). An
Addr#-payload corpus module is still BLOCKED. Matching-only does not
dodge `int2Addr#`; construction-only does not dodge `addr2Int#`.

### 2.3 C8Widths's four tokens mix source and unarise

**FACT.** `C8Widths.hs` writes `int64ToInt#` and `word8ToWord#` in
source. Matching-only counterparts with no those primops in source:

| shape | matching-only dump | unarise-inserted |
|---|---|---|
| `(# Int# \| Int64# #)` | `CastShapes.intI64` | `word64ToInt64#` `int64ToInt#` |
| `(# Word# \| Word8# #)` | `CastShapes.wordW8` | `wordToWord8#` only |

So `int64ToInt#` is unarise-forced when matching `Int#` out of a
Word64Slot (slot canonical `Word64Rep` → `Int#` is
`word64ToInt64#` then `int64ToInt#`, `Casts.hs:82-83` + `174`).
`word8ToWord#` is **not** unarise-forced by matching `Word8#` out of a
WordSlot; matching is `wordToWord8#` (`Casts.hs:156`). Construction of
`Word8#` *into* a WordSlot *does* insert `word8ToWord#`
(`CastShapesMk.mkWordW8B`).

C8Widths as a module therefore shows four tokens; a width-only
*matching* corpus without source converts would show three of them
plus whatever construction it also exports.

---

## 3. Which sum shapes force which cast families

Slot lattice is `GHC.Types.RepType`:

- `primRepSlot` `RepType.hs:309-321`: `Int#`/`Int8#`/`Int16#`/`Int32#`/
  `Word#`/`Word8#`/`Word16#`/`Word32#`/`Addr#`/`Char#` → `WordSlot`;
  `Int64#`/`Word64#` → `Word64Slot`; `Float#` → `FloatSlot`;
  `Double#` → `DoubleSlot`.
- `slotPrimRep` `RepType.hs:327-330`: `WordSlot` → **`WordRep`**,
  `Word64Slot` → **`Word64Rep`**. Never `IntRep` or `Word8Rep`.
- `fitsIn` `RepType.hs:338-348`: equal slots share; word slots merge
  to `max` (`Word64Slot` wins). Float and Double **do not** merge.

Unarise calls `getCasts` at `Unarise.hs:851` (matching, slot → field)
and `Unarise.hs:960` (construction, field → slot). `mkCast` is
`Unarise.hs:895-901`. Note [Casting slot arguments] is
`Unarise.hs:200`.

Families used below:

- **A** same-width Int↔Word: `opNop`, `code_size = 0`
- **B** integer widen/narrow: `MO_SS_Conv` / `MO_UU_Conv`, default
  `code_size = 1`
- **D** Addr↔Int: `opNop`, `code_size = 0`, result/source `Addr#`,
  **UNRESOLVED**
- **none** `getCasts` returns `[]`

### 3.1 Matching (payload kept live; no getCasts in source)

From `dump-CastShapes.log`. Keep-alives `eq*` / `==##` are not
getCasts.

| shape | slot | unarise casts | family |
|---|---|---|---|
| `(# Int# \| Addr# #)` | WordSlot | `word2Int#` ; `word2Int#` `int2Addr#` | A + **D** |
| `(# Addr# \| Word8# #)` | WordSlot | `word2Int#` `int2Addr#` ; `wordToWord8#` | A + B + **D** |
| `(# Int# \| Word# #)` | WordSlot | `word2Int#` on Int# alt; Word# alt nop | A |
| `(# Int# \| Char# #)` | WordSlot | `word2Int#` on Int# alt; Char# is WordRep | A (C5Unar-stg.txt:24) |
| `(# Int# \| Int8# #)` | WordSlot | `word2Int#` ; `word2Int#` `intToInt8#` | A + B |
| `(# Int# \| Int16# #)` | WordSlot | `word2Int#` ; `word2Int#` `intToInt16#` | A + B |
| `(# Int# \| Int32# #)` | WordSlot | `word2Int#` ; `word2Int#` `intToInt32#` | A + B |
| `(# Word# \| Word8# #)` | WordSlot | nop ; `wordToWord8#` | B |
| `(# Word# \| Word16# #)` | WordSlot | nop ; `wordToWord16#` | B |
| `(# Word# \| Word32# #)` | WordSlot | nop ; `wordToWord32#` | B |
| `(# Int8# \| Word8# #)` | WordSlot | `word2Int#` `intToInt8#` ; `wordToWord8#` | A + B |
| `(# Int# \| Int64# #)` | **Word64Slot** | `word64ToInt64#` `int64ToInt#` ; `word64ToInt64#` | A + B |
| `(# Word# \| Word64# #)` | Word64Slot | `word64ToWord#` ; nop | B |
| `(# Int64# \| Word64# #)` | Word64Slot | `word64ToInt64#` ; nop | A |
| `(# Int# \| Float# #)` | WordSlot **and** FloatSlot | `word2Int#` on Int# alt; Float# alt nop | A (no merge; Int# still recast) |
| `(# Float# \| Double# #)` | FloatSlot + DoubleSlot | **none** (`eqFloat#` `==##` only) | none |

### 3.2 Construction (no getCasts in source)

From `dump-CastShapesMk.log`.

| payload → shape | unarise casts | family |
|---|---|---|
| `Int#` → any WordSlot sum | `int2Word#` | A |
| `Addr#` → WordSlot sum | `addr2Int#` `int2Word#` | **D** + A |
| `Word#` → WordSlot | none | none |
| `Char#` → WordSlot | none (Char# is WordRep) | none |
| `Int8#` → WordSlot | `int8ToWord8#` `word8ToWord#` | A + B |
| `Word8#` → WordSlot | `word8ToWord#` | B |
| `Int#` → Word64Slot (`(# Int# \| Int64# #)`) | `int2Word#` `wordToWord64#` | A + B |
| `Int64#` → Word64Slot | `int64ToWord64#` | A |
| `Word#` → Word64Slot | `wordToWord64#` | B |
| `Word64#` → Word64Slot | none | none |
| `Int#` → `(# Int# \| Float# #)` | `int2Word#` (rubbish `0.0#` in FloatSlot) | A |
| `Float#` / `Double#` alts of float/double sums | none (two slots, rubbish fill) | none |
| 3-way `(# Int# \| Word8# \| Addr# #)` Int# | `int2Word#` | A |
| same, Word8# | `word8ToWord#` | B |
| same, Addr# | `addr2Int#` `int2Word#` | **D** + A |

**FACT.** A mixed width+Addr sum is not a width-only module. The Addr
alternative reintroduces Family D.

**FACT.** `(# Int# \| Float# #)` is two slots, not a shared slot, but
matching/constructing the `Int#` alternative still emits Family A
because that field lives in a WordSlot whose canonical rep is
`WordRep`. “No Float/Double merge” ≠ “no casts in the module”.

Word16/Word32 construction was not recompiled this joint. `getCasts`
for `Int16Rep`/`Word16Rep`/`Int32Rep`/`Word32Rep` → `WordRep` is the
same helper (`Casts.hs:154` `wordToMachineWord`, `132-134`
`intToWordRep`). Matching 16/32 *was* compiled (`wordW16`, `wordW32`,
`intI16`, `intI32`).

### 3.3 Tokens no current sum shape emits

Given `slotPrimRep WordSlot = WordRep` and `fitsIn` refusing
Float/Double merge, these `getCasts` helpers are unarise-dead today
(GETCASTS-REPORT already listed them; this lattice reconfirms):

| form | why no shape |
|---|---|
| `double2Float#` / `float2Double#` | FloatSlot ≠ DoubleSlot |
| `word8ToInt8#` / `word16ToInt16#` / `word32ToInt32#` | slot side is never `Word8/16/32Rep` |
| `int8ToInt#` / `int16ToInt#` / `int32ToInt#` | construction uses IntX→WordX→Word#, not IntX→Int# |
| `intToInt64#` | construction of `Int#` into Word64Slot is `int2Word#` `wordToWord64#` |

Appearance in `Casts.hs` is not an observation and is not an allowlist
entry.

---

## 4. Width-conversion forms: grounded ALLOW / DENY

Width-conversion = the sixteen `MO_SS_Conv` / `MO_UU_Conv` integer
casts. Same-width `opNop` forms are *not* in this list; they are
Family A (`word2Int#` already ALLOW; `word64ToInt64#` etc. below).

Each write-up follows the landed `word2Int#` comment in
`refuse.py:160-178`: GHC file:line, what it reaches, not the name.

Default `code_size` is `primOpCodeSizeDefault = 1` at
`GHC/Builtin/PrimOps.hs:722-723`, applied by `primops.txt.pp:143`
unless a primop overrides it. None of the sixteen override it.

**What they reach:** a wider or narrower integer register. Truncation
is real (not a nop). No heap object, no closure payload, no info
table, no `Addr#`. Native Cmm is a convert MachOp, not a load.

**DECISION: ALLOW** all sixteen. Observation is recorded per row.
Not-observed is not ALLOW-by-analogy of a dump token; the verdict is
from the primop. They still must not be added to `ALLOW_FORMS` until
a corpus module that emits them is added (the phase-mismatch lesson,
`refuse.py:189-192`).

### 4.1 Observed this joint (unarise, matching or construction)

`intToInt8#` — **ALLOW**
: `Prim.hs:1277` `IntToInt8Op -> opTranslate (MO_SS_Conv wordWidth W8)`.
  `primops.txt.pp:284` `Int# -> Int8#`, default `code_size = 1`.
  Unarise matching of `Int8#` from WordSlot: `word2Int#` then this
  (`Casts.hs:83` + `183`, `dump-CastShapes.log:57-61` `intI8` alt `2#`).

`intToInt16#` — **ALLOW**
: `Prim.hs:1323` `MO_SS_Conv wordWidth W16`. `primops.txt.pp:395`.
  Same path, `intI16` alt `2#` (`dump-CastShapes.log:77-81`).

`intToInt32#` — **ALLOW**
: `Prim.hs:1369` `MO_SS_Conv wordWidth W32`. `primops.txt.pp:505`.
  `intI32` alt `2#` (`dump-CastShapes.log:97-101`).

`int64ToInt#` — **ALLOW**
: `Prim.hs:1414` `opTranslate64 (MO_SS_Conv W64 wordWidth) MO_I64_ToI`.
  `primops.txt.pp:614`. Unarise matching of `Int#` from Word64Slot:
  `word64ToInt64#` then this (`Casts.hs:82-83` + `174`,
  `dump-CastShapes.log:184-190` `intI64` DEFAULT;
  `dump-C8Widths.log:17-22`). Also present as SOURCE in
  `C8Widths.hs:8` on the Int64# alt.

`wordToWord8#` — **ALLOW**
: `Prim.hs:1299` `MO_UU_Conv wordWidth W8`. `primops.txt.pp:336`.
  Unarise matching of `Word8#` from WordSlot (`Casts.hs:156`,
  `dump-CastShapes.log:114` `wordW8`; `dump-C8Widths.log:38`).

`wordToWord16#` — **ALLOW**
: `Prim.hs:1345` `MO_UU_Conv wordWidth W16`. `primops.txt.pp:446`.
  `wordW16` (`dump-CastShapes.log:132`).

`wordToWord32#` — **ALLOW**
: `Prim.hs:1391` `MO_UU_Conv wordWidth W32`. `primops.txt.pp:556`.
  `wordW32` (`dump-CastShapes.log:150`).

`word8ToWord#` — **ALLOW**
: `Prim.hs:1298` `MO_UU_Conv W8 wordWidth`. `primops.txt.pp:335`.
  Unarise *construction* of `Word8#` into WordSlot (`Casts.hs:154`,
  `dump-CastShapesMk.log:72-75` `mkWordW8B`). Also SOURCE in
  `C8Widths.hs:12`. Not inserted by matching-only `wordW8`.

`wordToWord64#` — **ALLOW**
: `Prim.hs:1441` `opTranslate64 (MO_UU_Conv wordWidth W64) MO_W64_FromW`.
  `primops.txt.pp:661`. Construction of `Int#`/`Word#` into Word64Slot
  (`dump-CastShapesMk.log:103-107` `mkIntI64I`, `:123-126` `mkWordW64W`).

`word64ToWord#` — **ALLOW**
: `Prim.hs:1440` `opTranslate64 (MO_UU_Conv W64 wordWidth) MO_W64_ToW`.
  `primops.txt.pp:660`. Matching of `Word#` from Word64Slot
  (`dump-CastShapes.log:205` `wordW64` DEFAULT).

### 4.2 Not observed from unarise under current `slotPrimRep` / `fitsIn`

These six are still **ALLOW** as operations. A corpus module that only
constructs/matches unboxed sums will not emit them today.

`int8ToInt#` — **ALLOW** (unarise-dead)
: `Prim.hs:1276` `MO_SS_Conv W8 wordWidth`. `primops.txt.pp:283`.
  Lives in `intToMachineInt` (`Casts.hs:171`) for `Int8Rep → IntRep`.
  Construction of `Int8#` uses `int8ToWord8#` then `word8ToWord#`
  (`dump-CastShapesMk.log:55-59`). Matching of `Int8#` uses
  `word2Int#` then `intToInt8#`.

`int16ToInt#` — **ALLOW** (unarise-dead)
: `Prim.hs:1322` `MO_SS_Conv W16 wordWidth`. `primops.txt.pp:394`.
  `Casts.hs:172`. Same reason as `int8ToInt#`.

`int32ToInt#` — **ALLOW** (unarise-dead)
: `Prim.hs:1368` `MO_SS_Conv W32 wordWidth`. `primops.txt.pp:504`.
  `Casts.hs:173`.

`intToInt64#` — **ALLOW** (unarise-dead)
: `Prim.hs:1415` `opTranslate64 (MO_SS_Conv wordWidth W64) MO_I64_FromI`.
  `primops.txt.pp:615`. `Casts.hs:186`. Construction of `Int#` into
  Word64Slot is `int2Word#` then `wordToWord64#`
  (`dump-CastShapesMk.log:103-107`). Matching of `Int#` from
  Word64Slot is `word64ToInt64#` then `int64ToInt#`.

`word16ToWord#` — **ALLOW**
: `Prim.hs:1344` `MO_UU_Conv W16 wordWidth`. `primops.txt.pp:445`.
  `Casts.hs:209`. Not compiled this joint as construction; it is the
  16-bit analogue of measured `word8ToWord#` (`Casts.hs:207-210`).

`word32ToWord#` — **ALLOW**
: `Prim.hs:1390` `MO_UU_Conv W32 wordWidth`. `primops.txt.pp:555`.
  `Casts.hs:210`. Same analogue at 32 bits.

No width-conversion form is **DENY**. None loads an info table or a
closure payload. `unpackClosure#` remains DENY on its own grounds
(`DENY_FORMS`).

---

## 5. Adjacent Family A forms that a width-only module also emits

Not width converts. Listed so an integrator does not treat C8Widths as
“four B-forms”.

| form | Prim.hs | primops.txt.pp | this joint | verdict |
|---|---|---|---|---|
| `word2Int#` | 1159 `opNop` | 953-954 `code_size = 0` | Addr / Int# matching | already **ALLOW** |
| `int2Word#` | 1158 `opNop` | 844-845 `code_size = 0` | every `Int#` construction into Word(64)Slot | **ALLOW** (not in `ALLOW_FORMS`; unexercised on pinned corpus) |
| `word64ToInt64#` | 1157 `opNop` | 697-698 `code_size = 0` | every Int#/Int64# matching from Word64Slot | **ALLOW** |
| `int64ToWord64#` | 1156 `opNop` | 643-644 `code_size = 0` | `Int64#` construction into Word64Slot | **ALLOW** |
| `int8ToWord8#` | 1150 `opNop` | 318-319 `code_size = 0` | `Int8#` construction | **ALLOW** |

Same reachability as landed `word2Int#`: same machine word, no
`Addr#`, no payload, no info table.

---

## 6. Family D remains UNRESOLVED

Unchanged from GETCASTS-REPORT and `refuse.py:194-201`.

| form | Prim.hs | primops.txt.pp | forced by |
|---|---|---|---|
| `int2Addr#` | 1160 `opNop` | 2404-2407 `Int# -> Addr#`, `code_size = 0` | matching a live `Addr#` alt from WordSlot |
| `addr2Int#` | 1161 `opNop` | 2400-2403 `Addr# -> Int#`, `code_size = 0` | constructing an `Addr#` alt into WordSlot; also SOURCE in `C8Casts.addrPair` |

Native `opNop` is `word2Int#`'s argument. The result (or source) type
is `Addr#`, the type `unpackClosure#` uses for an info-table pointer.
That does not make the primop a load. It also does not settle what
JSTG `Addr#` is on a JVM. **Not ALLOW by analogy. Not DENY as
unpackClosure.** Fail-closed REFUSE unclassified is correct.

`plusAddr#` / `readOffAddr#` are not getCasts forms and were not in
these dumps.

---

## 7. What can be added vs what is blocked

**FACT.** A width-only corpus module with no `Addr#` payload is
addable on these grounds. Smallest matching-only shapes that stay
inside A+B:

- `(# Word# \| Word8# #)` → `wordToWord8#` (plus `word8ToWord#` if
  constructed or written in source)
- `(# Int# \| Int64# #)` → `word64ToInt64#` `int64ToInt#` (plus
  `int2Word#` `wordToWord64#` `int64ToWord64#` if constructed)
- `(# Int# \| Int8# #)` → `word2Int#` `intToInt8#`

C8Widths as committed is one such module, but ACCEPT on current
`classify_text` also needs Family A `word64ToInt64#` ALLOW-listed,
not only the three true width converts it contains.

**FACT.** Any module whose unboxed sum includes a live `Addr#`
payload is BLOCKED until Family D is decided. C8Casts is that module.
CastShapes.intAddr / addrW8 and CastShapesMk.mkIntAddrA / mkMixA
confirm the blocker is the payload, not the rest of the file.

`identity.CORPUS_MOD` is still `\b(C[1-7][A-Za-z0-9]*)\.` (FINDINGS
“Not yet wired in”). Wiring is not this joint.

---

## 8. What this slice did not do

- Did not edit `ALLOW_FORMS` / `DENY_FORMS` or any classifier.
- Did not add modules under `oracle/0002/corpus/` or change
  `identity.py`.
- Did not rebuild GHC, run `make ready`, commit, or push.
- Did not re-decide Family D.

Scratch dumps: `{SCRATCH}/dump-C8Casts.log`, `dump-C8Widths.log`,
`dump-CastShapes.log`, `dump-CastShapesMk.log`.
