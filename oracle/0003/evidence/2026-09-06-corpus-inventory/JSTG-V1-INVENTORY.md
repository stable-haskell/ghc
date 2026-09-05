<!-- SPDX-License-Identifier: Apache-2.0 -->
# JSTG v1 inventory from the frozen seven-module corpus

Goal 0003 AC1: the normative spec must describe every v1 node,
representation, ID, edge, safe-point, feature, and error condition
**used by the corpus**. This file is that inventory. It is not a spec.

**FACT.** Corpus is the seven Goal 0002 modules, read-only
(`docs/testing/GOAL-0003-FREEZE.md`). Post-unarise dumps
`patches/ghc/corpus/observed/C{1Prim,2Data,3Clos,4Rec,5Unar,6Xmod,7Reject}-stg.txt`
(`GHC-JVM-ADAPTER-STG:`). Pre-unarise `*-stg-initial.txt` (`Initial STG:`)
are cited only when a construct appears solely there.

Counts below are of the **post-unarise** dump unless a row says PRE.
Each example is `file:line` into a committed dump. Labels: **FACT**
(measured) or **INFERENCE** (reasoned, from what). Specification
verdicts are governor-owned and are not recorded here.

Worktree HEAD at inventory time matches master
`e7c3169209e5c83006a6145c044f449d9f63e4c8`. Classifier files and the
14 dumps were not modified.

---

## 1. Constructs

### 1.1 Binding / lambda forms

| construct | C1 | C2 | C3 | C4 | C5 | C6 | C7 | post Σ | example |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---|
| `\r [` function | 1 | 3 | 5 | 2 | 2 | 1 | 1 | 15 | `C1Prim-stg.txt:18` `{} \r [i d ds ds1]` |
| `\u [` thunk | 0 | 1 | 3 | 8 | 0 | 0 | 0 | 12 | `C3Clos-stg.txt:66` `{} \u [] apply2 add3 …` |
| `\j [` join | 0 | 0 | 0 | 2 | 0 | 0 | 0 | 2 | `C4Rec-stg.txt:41` `{even} \j [k]` |
| `{} \` empty free set | 1 | 3 | 5 | 6 | 2 | 1 | 1 | 19 | `C1Prim-stg.txt:18` |
| `{xs}` / `{x, y}` captured | 0 | 1 | 3 | 6 | 0 | 0 | 0 | 10 | `C3Clos-stg.txt:79` `{x, y} \r [z]` |

**FACT.** Post-unarise function binders print a free-variable set before
the lambda (`{} \r` or `{x, y} \r`). PRE C1Prim/C3Clos print `\r [` with
no `{}` (`C1Prim-stg-initial.txt:10`, `C3Clos-stg-initial.txt:5`).

**FACT.** `\u []` is the updatable thunk: `C3Clos.usePap` CAF
(`C3Clos-stg.txt:64-66`), `C2Data.size` recursive thunk
(`C2Data-stg.txt:146`), and many `C4Rec` `fromInteger` thunks.

**FACT.** Join points exist only in `C4Rec.parity`:
`LclId[JoinId(1)(Nothing)]` + `\j` (`C4Rec-stg.txt:40-41`), two of them
(`odd`, `even`).

### 1.2 let / Rec

| construct | C1 | C2 | C3 | C4 | C5 | C6 | C7 | post Σ | example |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---|
| `let {` | 0 | 2 | 3 | 13 | 0 | 2 | 0 | 20 | `C2Data-stg.txt:143` |
| `let-no-escape {` | 0 | 0 | 0 | 1 | 0 | 0 | 0 | 1 | `C4Rec-stg.txt:36` |
| `Rec {` (incl. indented) | 0 | 1 | 0 | 3 | 0 | 0 | 0 | 4 | `C2Data-stg.txt:135`; nested `C4Rec-stg.txt:37` |

**FACT.** Three Rec *shapes*: self-recursive function (`C2Data.size`
`C2Data-stg.txt:135-154`; `C4Rec.fac` `:120-147`), knot-tied CAF
(`C4Rec.ones` `:15-19` `:! [ones1 C4Rec.ones]`), mutual join Rec inside
`let-no-escape` (`odd`/`even` `:37-117`).

**FACT.** `let-no-escape` occurs once, wrapping that join Rec
(`C4Rec-stg.txt:36` and the same line PRE `C4Rec-stg-initial.txt:36`).

### 1.3 case shapes and alternatives

| construct | C1 | C2 | C3 | C4 | C5 | C6 | C7 | post Σ | example |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---|
| `case` | 6 | 2 | 0 | 4 | 2 | 1 | 0 | 15 | `C1Prim-stg.txt:19` `case ds of {` |
| `__DEFAULT` | 4 | 1 | 0 | 1 | 2 | 0 | 0 | 8 | `C1Prim-stg.txt:24` |
| boxed DataCon alt | | | | | | | | | `C1Prim-stg.txt:20` `I# n [Occ=Once1] ->` |
| user DataCon alts | | 3 | | | | | | | `C2Data-stg.txt:140-142` Nil / One / Cons |
| Bool alts | | | | yes | | | | | `C4Rec-stg.txt:56,75` False / True |
| lit alt `0#` | | | | 1 | | | | | `C4Rec-stg.txt:144` `0# -> I# [1#]` |
| lit alt `2#` | | | | | 1 | | | | `C5Unar-stg.txt:27` `2# -> 0#` |
| scrutinee `wild` | | | | 1 | | | | | `C4Rec-stg.txt:125` `case ds of wild {` |
| `<TagProper>` | 0 | 0 | 0 | 1 | 2 | 0 | 0 | 3 | `C4Rec-stg.txt:127`; `C5Unar-stg.txt:22,25` |

**FACT.** C3Clos and C7Reject have **no** `case` in post (or PRE).

**FACT.** Primop results are bound by `case op# [args] of name { __DEFAULT ->`.
Four such in C1Prim (`+#`, `int2Double#`, two `+##`). One in C5Unar
(`word2Int#` `C5Unar-stg.txt:24`).

**FACT.** Unboxed-sum *constructor* alternatives exist only PRE:
`C5Unar-stg-initial.txt:16` `(# _| #) i [Occ=Once1] -> i;`
and `:17` `(# |_ #) _ [Occ=Dead] -> 0#`. Post rewrites them to tag
dispatch (`__DEFAULT` / `2#`) plus `word2Int#` (`C5Unar-stg.txt:21-27`).

**FACT.** Unboxed-tuple *pattern* exists only PRE:
`C5Unar-stg-initial.txt:8` `case t of { (#,#) a … b … -> (#,#) [b a]; }`.
Post is a trivial swap of two `us` args (`C5Unar-stg.txt:15`).

### 1.4 Literals

| kind | where | example |
|---|---|---|
| `Int#` decimal `N#` | C2, C3, C4, C5, C6 | `C2Data-stg.txt:140` `0#`; `C5Unar-stg.txt:27` `2#`; `C6Xmod-stg.txt:24` `1#` |
| `Double#` `N.N##` | C6 only (post) | `C6Xmod-stg.txt:19` `0.0##`; `:24` `2.0##` |
| Addr# string `"…"#` | all seven (module/tycon names) | `C1Prim-stg.txt:5` `"C1Prim"#;` |
| `N#Word64` | C2Data TyCon fingerprints | `C2Data-stg.txt:72` `18072751748501271534#Word64` |

**FACT.** C1Prim’s post dump has no naked `N#` / `N.N##` literals; its
arithmetic consumes parameters. Double literals appear only in C6Xmod.

### 1.5 Primop and other applications

**FACT.** Primop applications in the seven post dumps, complete list:

| primop | n | example |
|---|---:|---|
| `+#` | 1 | `C1Prim-stg.txt:23` `case +# [i n] of` |
| `+##` | 2 | `C1Prim-stg.txt:27` |
| `int2Double#` | 1 | `C1Prim-stg.txt:25` |
| `word2Int#` | 1 | `C5Unar-stg.txt:24` (unarise-inserted; absent PRE `C5Unar-stg-initial.txt`) |
| `unpackClosure#` | 1 | `C7Reject-stg.txt:17` `unpackClosure# [x]` |

**FACT.** No `__primcall`, `__ffi_*`, `ccall`, or `foreign import` token
in any of the 14 dumps (grep). C7 is a Haskell primop application, not a
foreign-call header.

**FACT.** Non-primop saturated-looking applications of known functions
and dictionaries:

- `GHC.Internal.Num.+ GHC.Internal.Num.$fNumInt …` `C2Data-stg.txt:152`
- `GHC.Internal.Num.-` / `.*` / `fromInteger` `C4Rec-stg.txt:51,73,143`
- `GHC.Internal.Classes.== GHC.Internal.Classes.$fEqInt` `C4Rec-stg.txt:54`
- Unknown function: `f a b` `C3Clos-stg.txt:25` (apply2 body; arity-3
  function applied to two args)
- Oversaturated known apply: `apply2 add3 usePap_sat usePap_sat usePap_sat`
  `C3Clos-stg.txt:66` (`apply2` Arity=3, four arguments)

**INFERENCE** (from C3Clos.hs comments and the dump): `f a b` is the
PAP-shaped unknown-function application the corpus was written to
show. The printer does not emit a `PAP` token (grep `PAP` = 0).

### 1.6 Constructor applications

**FACT.** Saturated DataCon apps are marked `Name! [args]`. Unsaturated
or non-conlike uses print `Name [args]`.

| form | example |
|---|---|
| nullary user con | `C2Data-stg.txt:29` `C2Data.Nil! [];` |
| unary/binary user con | `C2Data-stg.txt:47` `C2Data.Cons [eta eta];` |
| `I#! [1#]` | `C2Data-stg.txt:150`; `C3Clos-stg.txt:54` |
| `I# [0#]` (not bang) | `C2Data-stg.txt:140` |
| `D#! [0.0##]` | `C6Xmod-stg.txt:19` |
| `D# [addPrim_sat]` | `C1Prim-stg.txt:30` |
| list `:` | `C4Rec-stg.txt:18` `:! [ones1 C4Rec.ones];` |
| `True []` / `False []` | `C4Rec-stg.txt:75,115` |
| `Integer.IS! [0#]` | `C4Rec-stg.txt:49` |
| `TrNameS!` | `C1Prim-stg.txt:40` |
| `Module!` | `C1Prim-stg.txt:48` |
| `TyCon!` | `C2Data-stg.txt:72` |
| `KindRepTyConApp!` / `KindRepFun!` | `C2Data-stg.txt:63,99` |
| `krep$*` | `C2Data-stg.txt:77` |
| unboxed 2-tuple app | `C5Unar-stg.txt:15` `(#,#) [us us]` |

**FACT.** `(#,#)` as a **type** also appears (`C5Unar-stg.txt:12`).
Application vs type is the DataCon-name / fields-inside-parens split
already used by the classifier.

### 1.7 Type / kind mentions

**FACT.** `::` types on binders include:

- Unboxed: `Int#` `C1Prim-stg.txt:12`; `Double#` `:13`; `Addr#`
  `$trModule3` `C1Prim-stg.txt:3`; `Char#` in a sum type
  `C5Unar-stg.txt:18`; `ByteArray#` and `Array# b`
  `C7Reject-stg.txt:14-15`.
- Boxed: `Int`, `Double`, `Bool`, `[Int]`, `C2Data.T`, `Module`,
  `TrName`, `TyCon`, `KindRep`.
- Unboxed tuple type: `C5Unar-stg.txt:12`
  `(# Int#, Int# #)`; C7 return `(# Addr#, ByteArray#, Array# b #)`
  `C7Reject-stg.txt:14-15`.
- Unboxed sum type: `C5Unar-stg.txt:18` `(# Int# | Char# #)` — one
  shape, two alternatives.
- Function types with `->`; `forall a.` `C3Clos-stg.txt:11`;
  `forall a b.` `C7Reject-stg.txt:12-13`.
- Multiplicity `%1` on C2Data DataCon types `C2Data-stg.txt:32,41`.

### 1.8 Binder-info annotations

**FACT.** Ids carry `[…]` info lines:

| token | n (post, occurrences) | example |
|---|---:|---|
| `[GblId` | 70 | `C1Prim-stg.txt:4` |
| `[LclId` | 25 | `C2Data-stg.txt:145` |
| `GblId[DataCon]` | 3 | `C2Data-stg.txt:28` (Nil, One, Cons) |
| `[Occ=…]` | 36 | Once1 `C1Prim-stg.txt:20`; LoopBreaker `C2Data-stg.txt:136`; Dead `C2Data-stg.txt:141`; `OnceL1!T[1]` / `LoopBreakerT[1]` `C4Rec-stg.txt:38,78` |
| `Arity=` | 16 | `C1Prim-stg.txt:17` `Arity=4` |
| `Unf=OtherCon []` | (all CAF-like) | `C1Prim-stg.txt:4` |
| `Caf=NoCafRefs` | 3 | DataCon workers `C2Data-stg.txt:28` |
| `InlPrag=CONLIKE` | 3 | `C2Data-stg.txt:27` |
| `Str=<L>` / `<SL>` | C2/C4 | `C2Data-stg.txt:36`; `C4Rec-stg.txt:40` |
| `JoinId(1)(Nothing)` | 2 | `C4Rec-stg.txt:40` |

---

## 2. Representations

What the dumps **name** as types or literal suffixes.

| rep | role in corpus | example |
|---|---|---|
| `Int#` | param, result, case field, literal | `C1Prim-stg.txt:12`; `C5Unar-stg.txt:19` |
| `Double#` | param; `+##`; literal | `C1Prim-stg.txt:13`; `C6Xmod-stg.txt:19` |
| `Addr#` | type of `"mod"#` CAFs; unpackClosure# result field | `C1Prim-stg.txt:3`; `C7Reject-stg.txt:14` |
| `Char#` | **type only**, sum payload | `C5Unar-stg.txt:18` |
| `ByteArray#` | **type only**, unpackClosure# result | `C7Reject-stg.txt:14` |
| `Array# b` | **type only**, unpackClosure# result | `C7Reject-stg.txt:15` |
| boxed `Int` / `Double` / `Bool` / `[Int]` / `T` | heap objects | `C1Prim-stg.txt:14`; `C4Rec-stg.txt:16,33`; `C2Data-stg.txt:27` |
| `(# Int#, Int# #)` | unboxed 2-tuple | `C5Unar-stg.txt:12` |
| `(# Int# \| Char# #)` | unboxed 2-sum | `C5Unar-stg.txt:18` |
| `(# Addr#, ByteArray#, Array# b #)` | unboxed 3-tuple **type** | `C7Reject-stg.txt:14-15` |
| `Word64` literal suffix | TyCon uniques, not a payload | `C2Data-stg.txt:72` `…#Word64` |
| `Integer` / `IS` | C4Rec fromInteger of 0/1 | `C4Rec-stg.txt:47-49` |
| `KindRep` / `TyCon` / `TrName` / `Module` | metadata CAFs | `C2Data-stg.txt:61,70`; `C1Prim-stg.txt:38,46` |

**FACT.** No `Int8#` `Int16#` `Int32#` `Int64#` `Word8#` `Word16#`
`Word32#` `Float#` as a type or primop in the 14 dumps (grep).
`Word64` appears only as `#Word64` on TyCon fingerprint literals.

**FACT.** `Char#` never appears as a live value: PRE alt is
`[Occ=Dead]` (`C5Unar-stg-initial.txt:17`); post alt is `2# -> 0#`
(`C5Unar-stg.txt:27`).

---

## 3. Identifier shapes

| shape | present? | example |
|---|---|---|
| Module-qualified export | yes | `C1Prim.addPrim` `C1Prim-stg.txt:11` |
| Module-qualified DataCon | yes | `C2Data.Nil` `C2Data-stg.txt:27` |
| Module-qualified `$trModule` | yes, all seven | `C1Prim.$trModule` `C1Prim-stg.txt:46` |
| Unqualified local | yes | `keep` `C3Clos-stg.txt:11`; `add3` `:39`; `ones1` `C4Rec-stg.txt:11`; `odd`/`even` `:38,78`; `eta` `C2Data-stg.txt:38`; `cst_sum` `C5Unar-stg.txt:24`; `addPrim_sat` `C1Prim-stg.txt:23` |
| Generated `$tr…` | yes, every module | `C1Prim-stg.txt:3` `$trModule3` |
| Generated `$tc…` / `$tc'…` | C2Data only | `C2Data-stg.txt:3` `$tc'One1`; `:15` `$tcT1` |
| Generated `$krep` | C2Data only | `C2Data-stg.txt:61` |
| Dictionary `$f…` | C2, C3, C4 | `$fNumInt` `C2Data-stg.txt:152`; `$fEqInt` `C4Rec-stg.txt:54` |
| `$w` worker | **no** (grep 0) | — |
| `$c` class method | **no** | — |
| `$d` dictionary name | **no** | — |
| `<TagProper>` | C4, C5 | `C4Rec-stg.txt:127`; `C5Unar-stg.txt:22` |
| Wildcard `_` | C2 DataCon alt | `C2Data-stg.txt:141` `C2Data.One _ [Occ=Dead]` |
| Cross-module qual | C6 → C1, C2 | `C6Xmod-stg.txt:14` `C2Data.size`; `:24` `C1Prim.addPrim` |

**FACT.** `$w` `$c` `$d` do not occur. `$fNumInt` / `$fEqInt` are the
only `$f` dictionary identifiers.

**INFERENCE** (printer): `<TagProper>` is a pretty-printer tag
annotation on an unboxed scrutinee, not a primop (no `TagProper#`
application).

---

## 4. Edges

| kind | where | example |
|---|---|---|
| Cross-module call | C6Xmod only | `C6Xmod-stg.txt:14` `case C2Data.size t of`; `:24` `C1Prim.addPrim 1# 2.0## …` |
| Self-recursive function | C2 size, C4 fac | `C2Data-stg.txt:146` `C2Data.size xs`; `C4Rec-stg.txt:142` `C4Rec.fac fac_sat` |
| Knot-tied CAF | C4 ones | `C4Rec-stg.txt:18` `:! [ones1 C4Rec.ones]` |
| Mutual recursion | C4 odd/even | `C4Rec-stg.txt:74` `even parity_sat`; `:114` `odd parity_sat` |
| Let-bound local captured | C3 capture, C2 size thunk, C4 fac_sat | `C3Clos-stg.txt:75-85` `{x, y}` on inner `\r [z]` and `{x, y} \u []`; `C2Data-stg.txt:146` `{xs} \u []` |
| Join free-var | C4 | `C4Rec-stg.txt:41` `{even} \j [k]` |
| DataCon worker self-app | C2 One | `C2Data-stg.txt:38` `C2Data.One [eta]` |
| Metadata refs | all | `Module! [$trModule2 $trModule4]` `C1Prim-stg.txt:48`; TyCon args include `C2Data.$trModule` `:74` |
| Dictionary / classop | C2, C3, C4 | `$fNumInt` as extra argument to `Num.+` |

**FACT.** No dump other than C6Xmod names `C1Prim.` or `C2Data.` as a
*call* (C2Data names its own module). C3/C4 call `GHC.Internal.*` only.

**FACT.** There is no explicit STG `PAP` node, no `letrec` keyword
(only `Rec {` … `end Rec }`), no `where` in dumps.

---

## 5. Absences

A spec written **only** from these dumps would not be forced to mention
the following. Each line is “never in the 14 dumps” plus **why**.

### 5.1 Unboxed sums / tuples beyond the one shape

| hole | why the seven never produce it |
|---|---|
| 0-tuple `(##)` app | **FACT** grep 0. No module returns `(# #)`. |
| 3+-tuple app `(#,,#)` | **FACT** grep 0. C7 has a 3-tuple **type** on `unpackClosure#` but never constructs `(#,,#) […]`. |
| 3+-alternative sums `(# _\| \| #)` | **FACT** grep 0. C5Unar.hs is `(# Int# \| Char# #)` only. |
| Sum DataCon apps in **post** STG | **FACT** PRE has `(# _\| #)` / `(# \|_ #)`; unarise eliminates them (C5Unar post has none). |
| Width-sharing sums (`Int# \| Int64#`, `Word# \| Word8#`) | **INFERENCE** from C5Unar.hs: the only sum is Int#/Char#, both WordSlot, no width convert. Freeze forbids adding C8. |
| Addr# payload sum | **FACT** no `int2Addr#`/`addr2Int#` (grep 0). No source has `Addr#` as a sum field. |
| Float#/Double# as sum payloads | **FACT** grep `Float#` 0. No such source. |

### 5.2 Primops and FFI

| hole | why |
|---|---|
| `int2Addr#` `addr2Int#` | **FACT** grep 0. No Addr# sum; C7 uses `unpackClosure#` instead. UNRESOLVED for JVM; not exercised. |
| Width converts (`intToInt8#`, `wordToWord8#`, `int64ToInt#`, `word64ToInt64#`, `word8ToWord#`, `wordToWord64#`, `int2Word#`, …) | **FACT** grep 0. Unarise inserts those only for mixed-width slots; C5’s sum is Int#\|Char# (word2Int# only). |
| `float2Double#` / `double2Float#` | **FACT** grep 0. `fitsIn` does not merge Float/Double; no Float# in sources. |
| `__primcall` / `__ffi_*` / `ccall` | **FACT** grep 0. No `foreign import` in the seven `.hs` files. |
| `plusAddr#` `readOffAddr#` `indexArray#` `newByteArray#` | **FACT** grep 0. Addr#/Array# appear as unpackClosure# **result types**, never as operations. |
| `catch#` `raise#` `maskAsyncExceptions#` `fork#` `atomically#` `seq#` `spark#` `noDuplicate#` `unsafeCoerce#` `reallyUnsafePtrEquality##` | **FACT** grep 0. Sources are first-order data/arith/closures/recursion/unarise/cross-module/unpackClosure#. |
| `newMVar#` `takeMVar#` `readMutVar#` `mkWeak#` `makeStableName#` | **FACT** grep 0. No concurrency, mutvars, or weak/stable in sources. |

### 5.3 Sized / float payloads

| hole | why |
|---|---|
| `Int8#` `Int16#` `Int32#` `Int64#` `Word8#` `Word16#` `Word32#` as types | **FACT** grep 0. C1 uses `Int#`/`Double#`; C5 uses `Int#`/`Char#`. |
| `Float#` | **FACT** grep 0. Doubles only (`Double#` / `Double`). |
| `Word64#` **type** | **FACT** no `Word64#` token. `#Word64` is a TyCon-unique literal suffix in C2Data metadata, not a payload. |

### 5.4 Control, heap, and runtime nodes

| hole | why |
|---|---|
| Explicit `PAP` node | **FACT** grep `PAP` 0. C3Clos shows unsaturated `f a b` instead (`C3Clos-stg.txt:25`). |
| `blackhole` / update frame / `upd_frame` | **FACT** grep 0. Dumps are post-unarise bindings, not a running trace. |
| `TSO` / `Stack` / `safepoint` / `SafePoint` | **FACT** grep 0. Printer does not emit safe-point tokens. **INFERENCE:** a spec that only copies dump tokens would omit safe-points even if GHC has them. |
| `$w` `$c` `$d` | **FACT** grep 0. `-O0` corpus; no worker/wrapper split printed; dictionaries are `$fNumInt`/`$fEqInt`. |
| SCC / HPC / tick / static pointer | **FACT** grep 0. No profiling or HPC flags on the frozen dumps. |
| `letrec` keyword | **FACT** printer uses `Rec {` / `end Rec }`, not `letrec`. |
| Second `let-no-escape` / join-point arity ≠ 1 | **FACT** only C4Rec.parity, JoinId(1). |
| Case on empty / 1-constructor types besides I#/D# | **INFERENCE** from sources: C2 has 3 constructors; C1 only I#/D# unwrap. |
| Polymorphic DataCon / GADT / existentials | **INFERENCE** from C2Data.hs: ordinary `data T = Nil \| One !Int \| Cons Int T`. |
| Typeclass **definitions** / `$c` methods | **FACT** uses of `Num`/`Eq` only, no `class` in corpus `.hs`. |
| TH / splices / annotations | **INFERENCE** from sources: none. |
| Bytestring / Text / Vector | **INFERENCE** from sources: none. |

### 5.5 Error conditions the corpus **does** use

These are **not** absences. A spec that ignored them would fail AC1.

| used error / unsupported | dump |
|---|---|
| `unpackClosure#` (info-table pointer + raw payload) | `C7Reject-stg.txt:17` |

**FACT.** That is the only denied primop the frozen dumps apply.

---

## Where the corpus is too thin for a complete v1 spec

**FACT.** Post-unarise, the seven modules together apply **five** primop
names (`+#` `+##` `int2Double#` `word2Int#` `unpackClosure#`), one
unboxed-sum **type** (Int#\|Char#), one unboxed-tuple **application**
(`(#,#)`), one cross-module module (C6Xmod), one `let-no-escape`, and
zero FFI headers.

**INFERENCE** (from that measurement plus Goal 0003 AC1 wording). A
spec that described *only* what these dumps contain would still need
governor text for:

1. **Safe-points, stacks, TSOs, blackholes, PAPs as nodes** — used by
   the architecture (Goal 0001) but **not printed** here.
2. **Width/Addr unarise casts** — real GHC post-unarise forms
   (measured on scratch C8, not this corpus) that a validator will see
   the moment the freeze is lifted.
3. **FFI / `__primcall`** — C7 is a primop, not a foreign call.
4. **Exceptions, STM, asynch, mutvars, weak/stable, threads** — later
   goals; zero tokens.
5. **Unboxed sums/tuples other than 2-sum Int#\|Char# and 2-tuple
   Int#,Int#** — including the 3-tuple **value** of unpackClosure#’s
   result, which is typed but never constructed.
6. **Sized ints/words and Float#** as payloads.
7. **Join points** other than a pair of arity-1 joins under one
   `let-no-escape`.

The freeze correctly treats adding C8 as an invalidating revision: it
would change (2) and (5). Until then, AC1 “used by the corpus” is this
list, not the GHC STG grammar.

**INFERENCE.** Goal 0002 already classified `unpackClosure#` as refuse
and `word2Int#` as allow; v1 must record both as corpus-used, with
opposite treatments, or AC1 is incomplete on error conditions.
