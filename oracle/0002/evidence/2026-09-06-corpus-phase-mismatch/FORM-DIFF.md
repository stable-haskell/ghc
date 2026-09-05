<!-- SPDX-License-Identifier: Apache-2.0 -->
# Post-unarise corpus form-diff

Written report only. Classifier code was not edited.

Worktree: `.worktrees/0002-overlay`
Branch: `agent/grok/0002-overlay`
Worktree HEAD: `d62f1cf095aefcdb6ba0616b6d18e3fe42334901`
(`git log master..HEAD` is empty: no commit)
Observed master while writing: `0becd737b2083b259437e6c0bbbbe1fd58dda8fc`
(the operator named `af89ac50`; master has moved further. This
slice does not rebase.)

Lease: `patches/ghc/` only. No commit. No push. No `make ready`.
No overlay GHC rebuild. `refuse.py`, `test_refuse.py`, and
`observe.py` were not modified after the operator rejected those
edits.

## What this is

The adapter hook exports post-`stg2stg` STG (`GHC-JVM-ADAPTER-STG:`).
The previous corpus dumps were pre-unarise (`Initial STG:`). This
report lists every form that appears in the exported dumps and not
in the pre-unarise dumps, per module, with a reachability
justification and ALLOW / DENY / UNRESOLVED.

INV-TEST-002 labels are used in the body: **FACT**, **INFERENCE**,
**DECISION**. A null is reported UNRESOLVED, not guessed.

Cancelled by the operator (not done here): tests-first harness
edits, `ALLOW_FORMS` code, `rerun_criteria.py`, `ac4_rerun.py`,
new bundle hash. Classification against current master is the
operator's.

## Dump files (deliverable 1)

Produced by the overlay compiler, not rebuilt:

```text
path=.worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc
sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc
size=170974128
mtime_ns=1788626380475970565
version=9.14 (Stable Haskell Edition)
```

Flags: `-O0 -c -fforce-recomp -dsuppress-uniques -ddump-adapter-stg`
`-i.` with a shared `-outputdir` (so C6Xmod sees C1Prim / C2Data).
All seven modules compiled exit 0.

| file | header | role |
|---|---|---|
| `C*-stg.txt` | `GHC-JVM-ADAPTER-STG:` | exported post-`stg2stg` STG (data to keep) |
| `C*-stg-initial.txt` | `Initial STG:` | pre-unarise, kept under a distinct name for AC8 |
| `C5Unar-post.txt` | `Unarised STG:` | immediate post-unarise (AC8 needle pair) |
| `C3Clos-final.txt` | `Final STG:` | codegen-input observation (unchanged role) |

`make dumps` / `counts` / `compare-c5` in this worktree point at
`*-stg-initial.txt` so they do not overwrite the adapter dumps.

### Hashes (FACT)

| file | bytes | sha256 |
|---|---:|---|
| C1Prim-stg-initial.txt | 1375 | `391f75904767ed7fc35ebc5c57725f5e2c7688a14aeebff5eb36bab0f05ee778` |
| C1Prim-stg.txt | 1386 | `90b6edbd725202bccec15d9b46800c0af9712ce8c7946b55994ff7e118d8224c` |
| C2Data-stg-initial.txt | 4720 | `8e3fb34a536897f582326acc831473cdd9fcdb6d3f3da361a6f37598c504b10b` |
| C2Data-stg.txt | 4776 | `c37af52785f874c006327d347d3f962168ed87e9b53586a23fd6fae2969c1303` |
| C3Clos-stg-initial.txt | 2454 | `7c732e13293fbc44d38cc4fcd9a41e50c2b75fc5ed5ae9955910423c8b926260` |
| C3Clos-stg.txt | 2498 | `ee23fdcf0c407329088ad04fe1435ef948695b446f0ca9250d00f88db052500f` |
| C4Rec-stg-initial.txt | 6529 | `e98dc8ab22a38bae418fdcfcf98dc0c5aa68eaef1b44e04b2ed11e616917fb13` |
| C4Rec-stg.txt | 6601 | `a762728e266f1b3fe7d995ee53ce33ace45f163443ef21cc166ca80f4ac7f84c` |
| C5Unar-stg-initial.txt | 1093 | `b8400f9cb9e9dcf97961f21b5309e5aac9cc8476249cf5a9bf881caaa30fab66` |
| C5Unar-stg.txt | 1149 | `5a705c67a8170a12d917f0ab30e63667910ec5fe1346f2836d5a28a57e87a18d` |
| C6Xmod-stg-initial.txt | 1130 | `24d27f91f0ad3be606ce15721a3ffb4dffec4fb04440ec0d6bbe1e2b8a8c8d93` |
| C6Xmod-stg.txt | 1141 | `0094bc628e65cf452774d4c16974d1de091cf60ad1d54c877e0f029e5995d0e5` |
| C7Reject-stg-initial.txt | 795 | `b0fa68c2b6d3675b6ed2ffbc646c93ed17a3b227274b4f7a543349dc27204f2b` |
| C7Reject-stg.txt | 806 | `599f70dbd1a92f4781e7220125d4e87fb7f4015ccbfa28534e3329d43f99afb2` |

## Method (FACT)

Two inventories, both read-only:

1. Current **master** `refuse.forms_in_dump` (not the worktree copy at
   `d62f1cf0`, which still tokenises without `#`). This is the
   classifier the operator will apply. It sees primop/constructor
   applications of the shape `name# [args]`. It does **not** see
   unboxed tuple/sum constructors (`(#,#)`, `(# _| #)`, `(# |_ #)`);
   that is the documented known gap in master `refuse.py`.
2. Textual needles on the dump pairs: `word2Int#`, `<TagProper>`,
   `(#,#)`, `(# _| #)`, `(# |_ #)`, `unpackClosure#`, `{} \r`,
   `{} \u`, `__DEFAULT`, `__primcall`, `__ffi`.

A form is "new" when it occurs in `C*-stg.txt` and not in
`C*-stg-initial.txt` for that module.

HOOK.md: the exporter splice is after `stg2stg` returns. At `-O0`
that is mandatory `StgUnarise`, then dep-sort / free-var annotation,
then `enforceEpt`. So "post-unarise" here means the **exported**
program, not only `-ddump-stg-unarised`. Pass identity for a new
form is checked against `C5Unar-post.txt` and, where needed, a
one-shot overlay `-ddump-stg-unarised` / `-ddump-stg-final` of
C2Data and C4Rec written under `/tmp` (corpus dumps were not
overwritten).

## Classifier-visible primop applications

Master `forms_in_dump`, in order of occurrence:

| module | pre | post | only_post | only_pre |
|---|---|---|---|---|
| C1Prim | `+#` `int2Double#` `+##` `+##` `D#` | same | (none) | (none) |
| C2Data | `I#` `I#` `I#` | same | (none) | (none) |
| C3Clos | `I#` `I#` `I#` | same | (none) | (none) |
| C4Rec | `I#` `I#` `I#` | same | (none) | (none) |
| C5Unar | (empty) | `word2Int#` | **`word2Int#`** | (none) |
| C6Xmod | `D#` `I#` | same | (none) | (none) |
| C7Reject | `unpackClosure#` | same | (none) | (none) |

**FACT:** the only new *classifier-visible application* in the
seven-module corpus is `word2Int#` on C5Unar. Six modules agree
pre vs post on this inventory. That matches
`oracle/0002/evidence/2026-09-06-corpus-phase-mismatch/FINDING.md`.

No `__primcall` / `__ffi_*` / bare `ccall` / `prim` heads appear
in any of the fourteen dumps.

---

## Per-module new forms

### C1Prim

New forms:

| form | where | verdict |
|---|---|---|
| empty free-var set `{} \r [i d ds ds1]` | `C1Prim.addPrim` | **ALLOW** (structural, not an `ALLOW_FORMS` token) |

**FACT:** pre prints `\r [i d ds ds1]`; post prints `{} \r [i d ds ds1]`.
Count of `{} \r`: pre=0, post=1.

**INFERENCE:** this is `stg2stg` free-var annotation
(`HOOK.md`: dep-sort + FV annotation after unarise). Confirmed:
`{} \r` is absent from `-ddump-stg-unarised` on C2Data and C4Rec
and present in `-ddump-stg-final` / adapter dumps.

**What it reaches:** the set of heap names this closure captures.
Here the set is empty. The lambda already existed. The annotation
does not allocate, does not inspect an info table, and does not
read raw closure payload.

**DECISION: ALLOW** as structural STG syntax. Do **not** add `{}`
to `ALLOW_FORMS`. `ALLOW_FORMS` is for primop/constructor
applications.

No new primop. Existing `+#`, `+##`, `int2Double#`, `D#`, `I#`
applications are unchanged.

### C2Data

New forms:

| form | where | verdict |
|---|---|---|
| `{} \r` on `One`, `Cons`, `size` | DataCon wrappers and `size` | **ALLOW** (structural FV) |
| `{xs} \u []` | `size` thunk over the tail | **ALLOW** (structural FV) |
| `case eta of eta { __DEFAULT -> C2Data.One [eta]; }` | `C2Data.One` wrapper | **ALLOW** (existing `case`) |

**FACT:** `C2Data.One` Initial STG is `\r [eta] C2Data.One [eta];`.
Adapter / Final STG is
`{} \r [eta] case eta of eta { __DEFAULT -> C2Data.One [eta]; };`.
`__DEFAULT` count in C2Data: pre=0, post=1.

**FACT:** `-ddump-stg-unarised` of C2Data still has
`\r [eta] C2Data.One [eta];` and `__DEFAULT` count 0. So this case
is **not** unarise. It appears in `-ddump-stg-final`.

**INFERENCE:** `GHC.Stg.EnforceEpt.Rewrite` `mkSeqs` around
`StgConApp`. `C2Data.One` has a strict `!Int` field (`Str=<SL>`).
The rewrite evaluates constructor arguments that are not known
tagged, so the EPT invariant holds.

**What it reaches:** ordinary Haskell evaluation of a boxed `Int`
(enter the value closure if it is not already tagged). It does not
take an info-table pointer and does not expose raw closure
payload. That is the deny reason on `unpackClosure#`, and this
form does not do that.

**DECISION: ALLOW** as existing `case` / `__DEFAULT` syntax.
`__DEFAULT` already occurs in C1Prim and C4Rec Initial STG.
Do not add a new `ALLOW_FORMS` token for it; `refuse.py` does
not tokenise `case`.

`C2Data.Cons` is not wrapped in a seq (lazy fields, `Str=<L><L>`).
That matches "eval only what must be tagged".

### C3Clos

New forms: explicit free-var sets on lambdas that already existed.

| form | where | verdict |
|---|---|---|
| `{} \r [x]`, `{} \r [f a b]`, `{} \r [a b c]`, `{} \r [x y]` | `keep`, `apply2`, `add3`, `capture` | **ALLOW** (structural FV) |
| `{} \u []` | `usePap` | **ALLOW** (structural FV) |
| `{a, b} \u []` | `add3_sat` | **ALLOW** (structural FV) |
| `{x, y} \r [z]` | `capture_sat` PAP lambda | **ALLOW** (structural FV) |
| `{x, y} \u []` | inner `capture_sat` | **ALLOW** (structural FV) |

**What it reaches:** captured heap names of those closures. This
is the Class 3 PAP/capture information, now printed. Same
reachability as the pre-unarise lambdas.

**DECISION: ALLOW** as structural STG. Not an `ALLOW_FORMS` token.

No new primop. `I#! [3#]` / `[2#]` / `[1#]` exist in both phases.

### C4Rec

New forms:

| form | where | verdict |
|---|---|---|
| `{} \r [n]`, `{} \r [ds]` | `parity`, `fac` | **ALLOW** (structural FV) |
| `{} \u []` (four) | `parity_sat` thunks | **ALLOW** (structural FV) |
| `{even} \j [k]`, `{odd} \j [k]` | join points | **ALLOW** (structural FV) |
| `{k} \u []`, `{wild} \u []` | thunks capturing the scrutinee | **ALLOW** (structural FV) |
| `ds1<TagProper>` | `fac` after `I#` unbox | **not an application**; see TagProper |

**FACT:** `<TagProper>` count: pre=0, post=1. The one occurrence is
`case ds1<TagProper> of { __DEFAULT -> …; 0# -> … }`.
`-ddump-stg-unarised` of C4Rec has `case ds1 of` and
`<TagProper>` count 0.

**INFERENCE:** `enforceEpt` tag signature, pretty-printed by
`GHC.Stg.EnforceEpt.TagSig`: `TagProper` = "Heap pointer to
properly-tagged value". Unlifted binders (`Int#`) are assigned
`TagProper` in `EnforceEpt.Types`. The annotation is on the
already-unboxed `Int#` from `I# ds1`.

**What it reaches:** nothing at runtime as an operation. It is
Id metadata for later codegen (skip a tag check). It is not a
primop, not a constructor application, not a foreign head.

**DECISION:** do **not** put `<TagProper>` in `ALLOW_FORMS` or
`DENY_FORMS`. Treat it as binder pretty-printer metadata, same
class as `[Occ=Once1]`. If a later classifier starts tokenising
`<>`, reopen that as a new question (see UNRESOLVED).

No new primop. `I#` applications are unchanged.

### C5Unar

This is the only module whose purpose is unarisation
(`oracle/0002/corpus/MANIFEST.md` class 5).

#### `word2Int#` — ALLOW

| | |
|---|---|
| module | C5Unar |
| site | `C5Unar.pickSum`, adapter dump |
| counts | pre=0, post=1; also present in `C5Unar-post.txt` (`Unarised STG:`) |
| `forms_in_dump` | the sole `only_post` primop in the corpus |

**FACT — source:** `pickSum` cases on `(# Int# | Char# #)` and
returns the `Int#` payload or `0#`. There is no `word2Int#` in
`C5Unar.hs`. `source_location` for this form is line 0; that is
correct (compiler-introduced, no source origin). Do not invent a
line number.

**FACT — dump:**

```text
C5Unar.pickSum = {} \r [us us]
    case us<TagProper> of tag {
      __DEFAULT ->
          case word2Int# [us] of cst_sum {
          __DEFAULT -> cst_sum<TagProper>;
          };
      2# -> 0#;
    };
```

`-dsuppress-uniques` prints both the tag binder and the payload
binder as `us`. `word2Int#` is applied to the **payload** slot,
not the tag: the inner binder is named `cst_sum`, which is
`mkCastVar` in `GHC.Stg.Unarise` (`fsLit "cst_sum"`).

**FACT — why unarise emits it:** `Note [Casting slot arguments]`
and `Note [Translating unboxed sums to unboxed tuples]` in
`GHC.Stg.Unarise`. A sum `(# Int# | Char# #)` shares one
word-sized slot for the field. Reading the `Int#` alternative
casts that slot from `Word#` to `Int#` via `getCasts`
(`GHC.Builtin.PrimOps.Casts`): `WordRep -> IntRep` is
`WordToIntOp`. `mapSumIdBinders` wraps the alt RHS in
`case word2Int# [slot] of cst_sum { __DEFAULT -> rhs }`.

**FACT — what the primop is:**

```text
primop WordToIntOp "word2Int#" GenPrimOp Word# -> Int#
   with code_size = 0
```

(`compiler/GHC/Builtin/primops.txt.pp`). Native lowering in
`GHC.StgToCmm.Prim`: `WordToIntOp -> opNop` (assign the same
register). `Note [PrimRep based casting]`: backends should
compile this sequence as a no-op by relabelling the register.

**What it reaches:** the same machine word, reinterpreted as
signed `Int#`. No heap object, no closure payload, no info table,
no FFI, no `Addr#`.

**DECISION: ALLOW.** This is the written justification for an
`ALLOW_FORMS` entry. It is not an allowlist edit made to restore
a green. Current master already contains this entry with a
matching comment; this report is the evidence, not a patch.

#### `<TagProper>` — not an application

Count: pre=0, post=2 (`us<TagProper>`, `cst_sum<TagProper>`).
Absent from `C5Unar-post.txt` (Unarised STG). Same **DECISION**
as C4Rec: binder pretty-printer metadata from `enforceEpt`. Do
not ALLOW/DENY as a primop.

#### empty FV `{} \r` — ALLOW structural

On `swapTup` and `pickSum`. Same as C1Prim.

#### `2#` LitAlt — ALLOW as existing literal syntax

**FACT:** pre right-hand sum alt is `(# |_ #) _ -> 0#`.
Post is `2# -> 0#`. `2#` is the unboxed-sum DataCon tag
(`dataConTag`, 1-based; the second alternative).

**What it reaches:** an `Int#` literal used as a tag. No heap.

**DECISION: ALLOW** as STG `LitAlt`. `refuse.py` does not match
`2#` (`PRIMOP_TOKEN` does not start with a digit). Do not add
`2#` to `ALLOW_FORMS`.

#### flattened binders `\r [us us]` — ALLOW as unarise of the binders

**FACT:** `swapTup` pre is `\r [t]` then `case t of { (#,#) a b -> (#,#) [b a] }`.
Post is `{} \r [us us] (#,#) [us us]`. The case and the tuple
pattern are gone. The lambda takes two unary args. That is
`Note [Unarisation]` / `Note [Post-unarisation invariants]`
item 2 (no unboxed-tuple binders; tuples only in return
position).

**What it reaches:** two `Int#` registers instead of one unboxed
tuple binder. No extra heap.

**DECISION: ALLOW** as the intended Class 5 rewrite. Not a new
primop token.

#### Eliminated in this module (not new; recorded so AC8 still reads)

| form | pre | post |
|---|---:|---:|
| `(# _| #)` | 1 | 0 |
| `(# |_ #)` | 1 | 0 |
| `(#,#) a` (tuple pattern) | 1 | 0 |
| `(#,#)` (all spellings) | 2 | 1 |

The remaining `(#,#)` is the return-position application
`(#,#) [us us]`. See "Persisting gap" below. It is **not** a
new form.

### C6Xmod

New forms: `{} \r [t]` on `mix` only. **ALLOW** structural FV.

No new primop. `D#!`, `I#!`, `C1Prim.addPrim`, `C2Data.size`
exist in both phases.

### C7Reject

New forms: `{} \r [x]` on `inspect`. **ALLOW** structural FV.

**FACT:** `unpackClosure# [x]` is present in both phases
(pre=1, post=1). Deny reason is unchanged:
`info-table-pointer-and-raw-closure-payload`.

**DECISION: DENY** still. Unarise does not rewrite this primop.
A post-unarise re-base must keep C7 as the negative path.

---

## Persisting classifier gap (not new, still unclassified)

Master `refuse.py` documents that it does not match unboxed
tuple/sum constructor applications. On this corpus:

| form | C5Unar pre | C5Unar post | other modules |
|---|---:|---:|---|
| `(#,#) [… ]` application | 1 (plus 1 pattern) | 1 | 0 |
| `(# _| #)` | 1 | 0 | 0 |
| `(# |_ #)` | 1 | 0 | 0 |

**FACT:** `(#,#) [us us]` appears post-unarise in return position.
That is required by `Note [Post-unarisation invariants]` item 2.

**DECISION for this report: UNRESOLVED** as an `ALLOW_FORMS`
token. The known reason the regex was not widened is that
`(#,#)` also appears in **type** positions (C7Reject's return
type `(# Addr#, ByteArray#, Array# b #)`). Closing the gap needs
type-vs-application context, not a wider token. Guessing ALLOW
from "it looks like a tuple return" would be the allowlist
move this goal has been correcting.

The operator applies that classification on current master. This
slice does not edit `refuse.py`.

---

## UNRESOLVED (not guessed)

1. **`(#,#)` as `ALLOW_FORMS` / `DENY_FORMS`.** Persists
   post-unarise in C5Unar return position. Invisible to
   `forms_in_dump`. Widening the token collides with type
   positions. No confident ALLOW/DENY without a context-sensitive
   scan that this slice was forbidden to write.
2. **`<TagProper>` if a later classifier tokenises `<>`.** Today
   it is not an application and must not enter `ALLOW_FORMS`.
   Whether a future scanner should treat it as a form is not
   decided here.
3. **No other new primop in this corpus was left unnamed.** If a
   later GHC dump printer emits `TagDunno` / `TagTuple[…]` /
   `TagTagged` on this corpus, those are not present now
   (counts are 0) and would need a fresh pass.

Not unresolved: `word2Int#` (ALLOW, evidence above);
`unpackClosure#` (DENY, both phases); FV `{…}` (ALLOW
structural); C2Data.One seq (ALLOW existing `case`); `2#`
LitAlt (ALLOW existing literal).

---

## What this slice did not do

- Did not edit `refuse.py`, `test_refuse.py`, or `observe.py`.
- Did not rebuild the overlay compiler.
- Did not run `make ready`.
- Did not commit or push.
- Did not re-hash a bundle. The slice-5 bundle hash
  `a5f21b43457a4c88046eb99b9fe99bdbd0b3491faa4e1294b8c8a090d439f283`
  is a digest of **pre-unarise** bodies and is dead once AC4 is
  re-based; computing the new hash is the operator's after
  classification.
- Did not weaken a test.

## Recommended application on master (operator)

These are recommendations, not patches:

- `ALLOW_FORMS`: keep / add `word2Int#` with the reachability
  paragraph above. Current master already has this entry.
- `DENY_FORMS`: keep `unpackClosure#`. C7 still exhibits it.
- Do not add `<TagProper>`, `{}`, `__DEFAULT`, or `2#` to
  `ALLOW_FORMS`.
- Leave `(#,#)` UNRESOLVED until a type-vs-application scan
  exists.
- Point the corpus pipeline at `GHC-JVM-ADAPTER-STG:` dumps
  (`C*-stg.txt`) and keep `C*-stg-initial.txt` for AC8.
