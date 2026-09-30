<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.8 — Compiler ABI freeze

Freeze of the compiler-facing primop Spec and ownership boundaries for Goal
0024 (and W1.10+). Not an ADR. Does not reopen Goals 0004–0007 acceptance
criteria or alter oracle expectations.

**Status:** frozen for Wave 1 implementers (Spec + Admission + `primop` lanes).  
**Sources:** wave plan W0.8; operator D3 / D6; `coord/drafts/W0.8-compiler-abi/`;
reviews `01-compiler-codegen.md`, `02-admission-primops.md`; ADR 0012 §§2–3;
independent review A8 (tip `e082e0b5` DO-NOT-INTEGRATE) closed by W0.8-r2.

## 1. Scope

| Surface | Path | Role |
|---|---|---|
| `Primops.Spec` | `jvm/compiler/.../Primops.java` | Arity, results, `argReps` / `resultReps`, emitter |
| Admission OpE | `jvm/compiler/.../Admission.java` | PR-3 / PR-7 against Spec |
| `Codegen.primop` | `jvm/compiler/.../Codegen.java` | Lane-aware load/store (Values ABI core) |
| This document | `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` | Ownership + D6 placement + RC-2 compiler half |

**Behaviour change:** additive Spec fields; Admission refuses arity, result-count,
multi-alt binder count, and **exact** operand/result `Rep` mismatches; `primop`
selects word vs reference locals from Spec and skips `VOID` slots. W0.8 pinned
240 word-lane arithmetic emitters (byte-compatible for that corpus). **W1.10
(A8-7)** extended the inventory to **247** production rows (`ghc-jvm-spec-w1.10`),
adding the exception family (`catch#` / `raise#` / `raiseIO#` / mask* /
`getMaskingState#`) with reference and `State#`/`VOID` positions; arithmetic
emitters remain word-only.

**Out of scope for the original freeze tip:** MutVar / MVar / STM / array
emitters (W1.11+); JSTG V3 schema beyond `Rep.VOID` (W0.9); mechanical Codegen
split (**follow-up WP W0.8b** — see §5); oracle / ADR body edits; Makefile
`check` wiring for `CompilerAbiCheck` (**W0.3-r3**, A8-1 — see §6).

## 2. Spec contract

```text
Spec(arity, results, argReps, resultReps, emitter)
  arity / results     include zero-width (State# / Rep.VOID) positions
  argReps / resultReps length == arity / results
  Rep.isRef()         ⇒ reference lane; Rep.isVoid() ⇒ omitted from emitter slots
  Emitter             receives only non-void slots, left to right
  Spec.argSlots() / resultSlots()  == non-void counts
```

- Lane vocabulary: `Jstg.Rep` (ADR 0012), including **`VOID`** for `State#`.
  Empty binder `reps` remain an accepted JSTG encoding of zero-width and are
  equivalent to `VOID` at Admission/Codegen.
- Admitted ≡ implemented: only registered Spec rows are supported.
- Char# is Spec-classified as `WORD` (no separate Char Rep).
- Inventory rule (S4): the production-row inventory is additive, not
  frozen per row. `Primops.SPEC_ABI` and `Primops.SPEC_INVENTORY_DIGEST`
  are retired — no ABI-id literal, no `v<N>` counter. The digest formula
  (SHA-256 over sorted `name|arity|results|argReps|resultReps` lines)
  stays live in `Primops.inventoryDigest()` for emitted-vs-live equality.
  The ratified baseline `primops/baseline/spec-inventory.txt` (385 rows)
  is pinned by full sha256 in `test_normative_documents_frozen.py` and
  re-pinned only at review tags (D12); the baseline guard rejects
  removed/reshaped baseline rows while family-claimed added rows are
  green without a freeze revision.
  Call arity for table↔Spec mapping uses the W0.5/W1.10 **saturation rule**
  (type arity + one `State#` = STG call arity; unboxed-tuple result flattening).

### 2.1 Bridge from W0.5 generated table (A8-8)

| W0.5 / GHC surface | Spec `Rep` |
|---|---|
| `Int#` | `INT` |
| `Word#`, `Char#` | `WORD` |
| `Int64#` / `Word64#` | `INT64` / `WORD64` (matches Spec rows; 64-bit machine model) |
| `Int8#`…`Int32#` / `Word8#`…`Word32#` | sized `INT*` / `WORD*` |
| `Float#` / `Double#` | `FLOAT` / `DOUBLE` |
| `narrowNInt#` / `narrowNWord#` results | **wide** `INT` / `WORD` (matches GHC `Int# -> Int#`) |
| Future reference heap types | one of `LIFTED` / `UNLIFTED` / `BOXED` |
| `State# …` | `VOID` |

W0.5 `primops/generated/table.*` remains the GHC-vocabulary source; Spec is the
compiler's lane view. Goal 0024 family WPs extend Spec rows; they do not invent
a second arity/rep table. A later WP may generate Spec rows from the table; until
then the hand-maintained `Primops` static block is normative for implemented rows.

## 3. PR-3 and PR-7 (by construction)

| Finding | Rule |
|---|---|
| PR-3 | `args.size() == spec.arity()`; `resultReps.size() == spec.results()`; for `case` of `OpE` with `multi` alts, non-void binder count == `spec.resultSlots()` |
| PR-7 | For each arg/result *i*, document `Rep` equals `spec.argReps/resultReps.get(i)` (not merely `isRef()`). Void ↔ empty/`VOID` |

Diagnostics own at **Admission** (exit 3 / link refusal path). Codegen keeps
assert-style lane checks and refuses undersized `multi` value lists as
`Codegen.Failure` (defence in depth).

## 4. Values / Frames ownership (ABI core)

Until **W0.8b** lands the mechanical split, these responsibilities stay
co-located in `Codegen.java` but are **single-owner** for parallel Wave 1 writers:

| Owner slice | Methods / concerns (anchors) |
|---|---|
| **Values** | literals, allocate, `argVal` / `staticVal`, load/store, `writeArgs` /
  `writeResults`, lane counts, capacity, `repOf`, **`primop`**, `deliver` entry |
| **Frames** | `call`, `returnBlock`, `enterReturnBlock`, `enterThenCase`, push/pop /
  APPLY frames, stack observation hooks |

Other planned files (`Closures`, `Cases`, `Calls`, `ClassEmit`, …) must not
invent a second primop Spec or a second register-lane policy. Coordinator owns
Values+Frames until W0.8b's byte-identical corpus gate is green.

## 5. Residuals — W0.8b and D6

**W0.8b** (named follow-up WP; `coord/W0.8b-FOLLOWUP-CODEGEN-SPLIT.md`):
mechanical Codegen split into the planned files. **Gate:** whole-corpus
byte-identity over oracle 0005..0007 corpora through the real conformance
driver. **Not** required to close this freeze.

Operator D6: owner attribution, pre-check budgets, sharding live in the future
`ClassEmit` (today: `Codegen.buildClass` / block emission). Numeric envelope
still **OPEN** (`RESOURCE-BUDGETS.md` has no blocks-per-module row). W0.8 freezes
**placement only**.

## 6. Module gate and A8-1 (W0.3 co-req)

Development / module gate (this worktree):

1. `javac --release 25 -Xlint:all -Werror` over `jvm/rts/src`, `jvm/compiler/src`,
   and `jvm/compiler/test`.
2. `java -cp … ghcjvm.compiler.CompilerAbiCheck` (Spec digest, PR-3/PR-7 plants,
   void slots, reference-lane emit+run).
3. Local recipe: `jvm/compiler/check-abi.sh` (does not wire Makefile `check`).

**A8-1:** `make jvm` / `check` must compile `jvm/compiler/test` and run
`CompilerAbiCheck`. That Makefile wiring is **W0.3-r3**
(`coord/W0.3-OBLIGATION-A8-1-compiler-test.md`). Do not edit the W0.3 Makefile
from this WP; same-batch integrate with W0.8-r2.

## 7. Downstream and `specWordOnlyToday`

Goal 0024 **W1.10** may add Spec rows with reference and zero-width positions and
emitters that use `aload`/`astore`. Admission and `primop` already read Spec
lanes; no second table.

**A8-7:** There is no longer a gate check that every row is word-lane. W1.10
landed the first reference-lane / `VOID` production rows and **revised this
document** with `SPEC_ABI = ghc-jvm-spec-w1.10` and digest
`51d8f8fd…d85dcd00` (247 rows) in the integration commit — the authorised
removal of the old word-only-today / `ghc-jvm-spec-w0.8` / 240-row pin.
Test-only
`__test_*` stubs do not affect the digest.

**W1.17:** `SPEC_ABI = ghc-jvm-spec-w1.17` — 375 production rows (= 367 + 8 MVar
family). Digest re-pinned in the W1.17 Spec commit. AbiCheck AR-6 requires exact
equality (`implemented-names.txt` names == `Primops.names()`); the governor
Spec-union integrate serialises `primops/**` (375 names) and re-pins NORMATIVE
digests so AR-6 is green.

**W1.4:** `SPEC_ABI = ghc-jvm-spec-w1.4` — 382 production rows (= 375 + 7 STM). Spec-union integrate serialises `primops/**` and re-pins NORMATIVE digest `d73853ba824948421b4e54812d9baed2f84fcbc5f4a2d16f86b3e186ba564e56`.

**Revision R2 (S4):** inventory rule — `SPEC_ABI`/`SPEC_INVENTORY_DIGEST` retired (no
ABI id, no version counter); the baseline
`primops/baseline/spec-inventory.txt` (385 rows, sha256
`9847949b0d2e0594c86124759e26feff19195175a997cabe0198d5d2fade3ecd`)
is pinned in `test_normative_documents_frozen.py`, re-pinned only at
review tags (D12). Family-claimed added rows are green without a freeze
revision; removed/reshaped baseline rows are refused by the guard. This
document re-pinned in the same governor commit (OD-A: normative freeze
revision).

**A8-9:** `CompilerAbiCheck.referenceLaneEmitRun` exercises a `__test_*` stub
end-to-end so Wave 1 does not inherit an untested reference path.

## 8. RC-2 compiler half (A8-10) — aligned with W0.7-r2 ResumePoint

W0.7 freezes the RTS `ResumePoint` / `park` SPI (option A: runtime `ReEnter` or
`RETURN_POINT` in `f.next` before `Abi.BLOCK`). This freeze owns the **compiler**
half (option B):

**Before a BLOCK-capable primop call, the compiler emits:**

1. All live Haskell state into Fiber registers / the explicit stack
   (INV-STACK-003) — no unique live state only in Java locals.
2. A resume `Info` of kind `RETURN_POINT` (or W0.7 `ReEnter` until option B
   labels land) installed into `f.next`, describing the continuation **after**
   the blocking primop (sibling resume label / return block), **not** the
   wait-site `FUNCTION` that pushed frames.
3. Then the primop path that may return `Abi.BLOCK` via `Fiber.park` (W0.7 /
   Goal 0023 wires producers through `park`).

**On resume the compiler expects:**

1. Dispatcher re-enters the resume `Info` without re-running the producer block
   that pushed frames (RC-2).
2. Non-void primop results (and any `State#` / `VOID` positions elided) are in
   the agreed register lanes; void/`State#` does not occupy a slot.
3. `framesPushed` / stack depth match a single entry, not a duplicated push.

W1.10 (`catch#` / `raise#` / mask) is the first consumer of both halves together.
Implementing the label emission is Goal 0024 / W1.10 work against this contract;
this freeze only pins the shape so W0.7 and W0.8 no longer each disclaim it.
