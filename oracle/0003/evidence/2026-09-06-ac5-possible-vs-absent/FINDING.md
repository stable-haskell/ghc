<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC5: which of the eight classes are impossible, which are merely absent

Read-only. Worktree `.worktrees/0003-ac5-possible-vs-absent` at
`dbcafe5fc3c794901b2b75dbb301f5f549b4e8c1`. No test was edited. No commit.

AC5, verbatim: *"Referential, arity/application, RuntimeRep, case/tag,
control-flow, safe-point/live-root, trace-descriptor, and FFI-profile errors
are rejected before codegen."*

The freeze (`docs/testing/GOAL-0003-FREEZE.md` item 3): *"'Rejected before
codegen' means the validator refuses, not that downstream happens not to
consume it."* AC5 itself does not say WHERE. That mismatch is the decision,
not a detail of the rows.

Two surfaces:

* **v1 reader** (`canonical.Bundle` → `validate.py`). Records are only
  `stg`/`export`/`ref`/`status`. `stg` is `module` + sha256. Measured on
  `bundle.txt`: 7 stg, 15 export, 3 ref, 7 status. No arity, no RuntimeRep,
  no case, no live set, no trace, no foreign decl.
* **Adapter** (`refuse.py` on a post-unarise dump). Sees the GHC pretty-print.
  Classifies **applied forms** and **foreign heads**. Does not parse arity,
  case tags, or types except as text it scans for `# [` applications.

`docs/architecture/JSTG-V1-DESIGN.md` layers 3–10 are the same eight names.
The shipped encoding is not that design. ADR 0009 parked six corpus-absent
areas as declared features (`safepoints`, `ffi`, `unboxed-shapes`, …).

## Counts

| verdict | n | classes |
|---|---:|---|
| **ALREADY-REJECTED** (validator names the rule) | **1** | referential |
| **ABSENT-BUT-POSSIBLE** (dump carries the fact; check not written) | **4** | arity/application, RuntimeRep, case/tag, control-flow |
| **IMPOSSIBLE** given v1 encoding *and* current dumps (no such metadata) | **2** | safe-point/live-root, trace-descriptor |
| **REJECTED-BUT-NOT-BY-VALIDATOR** (adapter, not `validate.py`) | **1** | FFI-profile (label slice only) |

1 + 4 + 2 + 1 = 8.

The four ABSENT rows are **impossible for the v1 reader** without an encoding
change, and **possible for the adapter** because the dump already prints them.
They are not the same as the two IMPOSSIBLE rows, which neither surface can
see.

## Eight rows

| class | what an instance looks like | information present? | verdict |
|---|---|---|---|
| **referential** | `export ZZZGhost.f` (module not in `modules`); `ref C6Xmod ZZZGhost.x`; `ref C1Prim C7Reject.inspect` (ACCEPT reaching REFUSE). Corpus: three `ref C6Xmod …` edges, all declared | **Yes, in the document.** `export`/`ref`/`status`/`modules` | **ALREADY-REJECTED.** R2.2, R3.3, R5.2. Fixtures: `test_R2_2_module_not_declared`, `test_R3_3_ref_target_module_undeclared`, `test_R5_2_accepted_module_reaches_a_refused_one` (`_assert_only`) |
| **arity/application** | Design layer 5: closure arity vs application length. Corpus dump: `C1Prim.addPrim` prints `[GblId, Arity=4]` and `{} \r [i d ds ds1]` then `+# [i n]` (2 args). A wrong instance would be `+# [i]` or `\r [i d]` against `Arity=4`. `validate.RECORD_ARITY` is `stg`/`export`/`ref` **field counts**, not this | **Not in the document** (`stg` is a digest). **Yes in the dump:** `Arity=` 16 times across all seven modules; binder lists `\r`/`\u`/`\j`; applications `name# [args]` | **ABSENT-BUT-POSSIBLE** at `refuse.py` (compare `Arity=N` / binder length / `forms_in_dump` arg lists). **IMPOSSIBLE for `validate.py`** unless the encoding grows e.g. `arity <identity> <n>` records. Check is not written on either surface |
| **RuntimeRep** | Design layer 4: explicit finite reps. Corpus dump: `C1Prim.addPrim :: Int# -> Double# -> Int -> Double -> Double`; `+#` applied to `i n` (Int#). A wrong instance: `+#` on a Double# binder, or `int2Double#` on a boxed Int. `RuntimeRep` as a word: **0 hits** in seven dumps | **Not in the document.** **Partially in the dump:** GHC prints `::` types (`Int#` 8, `Double#` 2, `Addr#` 19) and applied forms. No RuntimeRep lattice. C7Reject’s return type is a **3-tuple** `(# Addr#, ByteArray#, Array# b #)` — ADR 0009 notes the corpus never *constructs* it; `UNBOXED_CON` yields zero matches on that dump | **ABSENT-BUT-POSSIBLE** at a dump pass that joins printed types with applications. Not verified by writing that parser — bound below. **IMPOSSIBLE for `validate.py`** without encoding reps onto identities or calls. `validate.py` has 0 `RuntimeRep` hits |
| **case/tag** | Design layer 6: case alternatives vs constructor tags. Corpus: `case ` 13 times. Concrete: `C5Unar-stg.txt` `case us<TagProper> of tag { __DEFAULT -> …; 2# -> 0# }`. A wrong instance: tag `3#` on a 2-sum, or a `case` with no alternative | **Not in the document.** **Yes in the dump** as GHC `case` syntax. `refuse.py` does not parse alternatives; its `case` hits are comments about not hiding deny-forms inside case bodies | **ABSENT-BUT-POSSIBLE** at `refuse.py` (parse `case`/`of`/`__DEFAULT`/literal tags). **IMPOSSIBLE for `validate.py`** without encoding cases (the design’s `case` node). R5.1a is the same opacity for *forms* |
| **control-flow** | Design layer 7: termination / reachability of blocks. Corpus: `let ` 20, `let-no-escape` 1 (`C4Rec-stg.txt:36`), `\j` 2. A wrong instance: a `case` whose alternatives do not cover, or a join binder that does not return. R5.2 is *module* reachability, not STG control flow | **Not in the document** as blocks. **Yes in the dump** as `case`/`let`/`let-no-escape`. Adapter admits `\j` (R4.4) and does not check CFG | **ABSENT-BUT-POSSIBLE** at `refuse.py` (CFG over the pretty-print). **IMPOSSIBLE for `validate.py`** without encoding blocks/edges. Do not treat R5.2 as this class |
| **safe-point/live-root** | Design §Safe-point metadata: allocate/block/raise points, live semantic refs, bounce eligibility. Spec §6 feature `safepoints` covers “safe-points, stacks, TSOs, blackholes, PAPs” | **No.** Document: no such record. Seven dumps: `safe`/`Safepoint`/`SRT`/`PAP` = **0**. `\u` is update, not a live-root map. Adapter cannot invent HRP live sets from this pretty-print | **IMPOSSIBLE.** Encoding would have to add per-block live-root records (the design’s safe-point metadata), and the dump pipeline would have to emit them. ADR 0009 already reserved this as feature `safepoints`, refused under R2.6 if `requires=safepoints`. That is a feature refusal, not a live-root check |
| **trace-descriptor** | Design §Trace descriptors: `strong` / `weakKey` / `conditionalValue` / `waitResource` / `waitFiber` / `administrative` / `foreignOwner` on object-bearing closures | **No.** Document: no such record. Seven dumps: `trace`/`ephemeron`/`weakKey` = **0**. GHC STG does not print JSTG edge categories | **IMPOSSIBLE.** Encoding would have to add a descriptor on each closure (design layer 9). Nothing in the current dump to hang a check on. I am not guessing that “every `let` is `strong`” |
| **FFI-profile** | Design layer 10 / module `foreignDecls[]`. Adapter fixture `foreign-prim-real.txt` (not the frozen corpus): `__primcall main stg_unpackClosurezh [ds_szq]` and `__ffi_static_ccall_unsafe main:strlen`. Corpus seven dumps: `__primcall`/`__ffi_`/`foreign`/`ccall` = **0** (ADR 0009: zero FFI tokens) | **Document:** no foreign decl; a hand-written `status … form=foreign:strlen` is invalid under R5.1 (form must be `unpackClosure#`) — that is refusal *shape*, not an FFI check. **Dump:** foreign heads are visible when present. **Profile** (safety, boundness, capability): not a structured field; `__ffi_static_ccall_unsafe` is a printed name, not a profile record | **REJECTED-BUT-NOT-BY-VALIDATOR** for *foreign labels*: `refuse.foreign_heads` + empty `ALLOW_FOREIGN` → `unclassified-foreign-call` / `DENY_FOREIGN`. Tests: `test_unknown_foreign_call_is_refused`, `test_an_allowlisted_foreign_label_would_be_ADMITTED`. AC5 does not say WHERE. **The profile half** (ccall safety, bound threads, lifetimes) is **IMPOSSIBLE** in the v1 document and **not shown to be present** as structured data in the dump. Spec §6 `ffi` is the reserved feature for `__primcall`/`__ffi_*` |

## What the operator is choosing between

Two readings of “rejected before codegen”:

1. **Freeze item 3** — the *validator* refuses. Then the four dump-visible
   classes cannot be closed by writing `refuse.py` checks. They need new
   records (arity, reps, case, CFG) or AC5 must be narrowed. The two
   metadata classes (safe-point, trace) need both a new dump *and* new
   records, which is what ADR 0009 already named as later features. FFI
   labels would still not count, because the validator is not the one
   refusing them (and R5.1 would reject a `form=foreign:…` status for the
   wrong reason).

2. **AC5 as written, no WHERE** — adapter counts. Then the four dump-visible
   classes are **work** in `refuse.py`. FFI labels are already done. Safe-point
   and trace-descriptor remain encoding/feature work, not a weekend check.
   Freeze item 3 would have to be revised, because it currently contradicts
   this reading.

ADR 0009 already chose the narrow spec: v1 is corpus-bounded; safepoints,
ffi, and extra unboxed shapes are declared features, not v1 rules. AC5 was
not revised when that ADR landed. The operator is choosing whether AC5 still
means the design’s eight validator layers, or the corpus-bounded v1 that was
actually built.

Narrowing AC5 to “referential errors in the document, plus adapter form/FFI
classification” is a criterion change. Implementing the four dump-visible
classes in `refuse.py` is work, and it does not satisfy freeze item 3.
Implementing them in `validate.py` is an encoding change (carry the STG, or
project arity/rep/case/CFG into records). The two IMPOSSIBLE classes are not
work on the current artefact; they are a later feature goal.

## Bound

Traced through code, not guessed, for all eight: `canonical.Bundle`,
`bundle.txt` record census, `validate.py` (including `RECORD_ARITY`),
`refuse.py` (`forms_in_dump`, `foreign_heads`, `classify_text`), seven
post-unarise dumps (token counts), `C1Prim-stg.txt` / `C5Unar-stg.txt` /
`C7Reject-stg.txt` / `C3Clos-stg.txt` read in full enough to quote, adapter
fixture `foreign-prim-real.txt`, ADR 0009, spec §6, design layers 3–10,
freeze item 3.

Not done: a prototype dump parser that would prove a RuntimeRep or case/tag
check is *easy*. “Possible” for those two means the pretty-print contains
the tokens a check would need, not that a robust parser exists. If that
parser cannot be built from this pretty-print without GHC internals, those
two rows would move toward IMPOSSIBLE; I did not determine that.
