<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 step 1 — JVM IR and block ABI, frozen

Implementation sequence item 1: *"Freeze JVM IR and block ABI against JSTG and
Goal 0001 proof obligations."* Frozen before any backend code exists, per
`docs/testing/GOAL-0004-FREEZE.md`.

This document states an **input alphabet and a calling discipline**. It is not
an emitter design and takes no position on bytecode-library choice — AC7
requires the IR be testable independently of concrete library objects, so the
IR is defined without reference to one.

## 1. The input alphabet is closed, and it is JSTG v1's

The IR consumes **validated JSTG v1 only** (AC1). Its node alphabet is
therefore exactly what v1 admits, and nothing else needs lowering:

| | from | members |
|---|---|---|
| applied forms | R4.1, `refuse.ALLOW_FORMS` | `+#`, `+##`, `I#`, `D#`, `(#,#)`, `int2Double#`, `word2Int#` |
| denied | R5.1, `refuse.DENY_FORMS` | `unpackClosure#` — refused, never lowered |
| foreign | `refuse.ALLOW_FOREIGN` | **empty by design**; any `ccall`/`prim` head is refused |
| shapes | R4.2 | the unboxed 2-tuple and the unboxed sum `(# Int# \| Char# #)` |
| join points | R4.4 | `let-no-escape` introduces **join binders** |

**Consequence, stated so no later round grades it as a gap:** the backend has
**no thunk, PAP, exception or scheduler lowering**, because v1 carries no form
that requires one. That is the goal's own non-goal list, and it follows from
the alphabet rather than being an independent decision.

**A form outside this table is a REFUSAL, not a lowering gap.** The adapter
refuses it before a document exists; the backend never sees it.

## 2. Unarisation is part of the alphabet, not a backend concern

R4.3 says unarise MAY introduce forms absent from the source. The measured
consequence, from Goal 0003:

```
C5Unar.swapTup :: (# Int#, Int# #) -> (# Int#, Int# #)
[GblId, Arity=1, …] = {} \r [us us] (#,#) [us us];
```

**`Arity=1` with two parameters.** An unboxed tuple of width *n* occupies *n*
runtime slots while source arity stays 1. The block ABI below counts **slots,
never source arity** — a backend that trusts `Arity=` will mis-lay every
unboxed-tuple argument, and this is the single most likely such error.

## 3. Block ABI

A **block** is the unit of emission: a JSTG binding lowered to one JVM method,
or one shard of it (§4).

* **Parameters are unarised slots**, in unarise order. Width is a property of
  the type, not of `Arity=`.
* **Join binders (R4.4) are block-local.** A `let-no-escape` becomes a jump
  target inside the enclosing method, never a separate method, so no join point
  crosses a shard boundary (§4).
* **Return is by slot bank, not by JVM return type**, so an unboxed sum or
  tuple return needs no boxing. The bank is a runtime deliverable and the IR
  refers to it only by index.
* **No mutable Haskell state in `<clinit>`** (AC6, protected surface). A block
  never emits initialization that evaluates Haskell.

## 4. Budgets are Goal 0001's, and splitting is planned not retried

AC4 requires deterministic splitting **before** emission. The thresholds are
already frozen in `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md`, which wins
over any other document, and are restated here without change:

| budget | value |
|---|---|
| method code max | 65535 |
| constant pool max | 65535 |
| split block max bytes | 8000 |
| Haskell logical stack limit | 10000 |
| direct-call fuel | 64 |

**Splitting is a planning pass over the IR**, computed from these budgets
before any bytecode is produced. AC4's wording — *"deterministically split
without overflow"* — is not satisfied by emitting, catching an overflow, and
retrying: a retry loop is nondeterministic under any input that sits near a
budget, and the freeze forbids it in item 6 of the implementation sequence.

## 4a. Invalidating revision 1 (2026-09-07) — the IR gains strict sequencing

**This revision exists because the freeze was wrong, and a review proved it
against the corpus.**

### What was wrong

§1 said the input alphabet is closed and is JSTG v1's, and listed R4.1's seven
applied forms. It did not say how forms **compose**. The IR built to it made
`Case.scrutinee` a **slot name**, so `case <app> of` cannot be expressed at all.

The corpus writes exactly that. `patches/ghc/corpus/observed/C1Prim-stg.txt:23`:

```
case +# [i n] of addPrim_sat { __DEFAULT ->
case int2Double# [addPrim_sat] of addPrim_sat { __DEFAULT ->
case +## [d x] of addPrim_sat { __DEFAULT -> … }}}
```

That is STG's **strict sequencing**: a `case` with a `__DEFAULT`-only
alternative is how a primop result is bound, not a branch. Of the golden
bundle's fifteen exports, **two** were expressible.

### What is revised

The IR gains a form for `case <expr> of <binder> { __DEFAULT -> <expr> }` —
strict evaluation binding one slot. `Case`'s scrutinee may be an expression,
not only a slot name.

This is **not** a widening of the alphabet: no new applied form is admitted,
R4.1's seven are unchanged, and `unpackClosure#` stays denied. It is the
composition rule that §1 omitted.

### Why it is an invalidating revision and not a patch

The block ABI is frozen and this changes it. Under the 0004 freeze §1 the
defect is a **HIGH by clause 4** — an uncovered dimension nobody declared — and
freeze §2 requires coverage be declared when the instrument lands, not
discovered. It was discovered, so the record says so.

### The measurement this forces

A kernel that cannot lower its own corpus has not been tested against it. Every
adversarial fixture in step 7 is a **hand-built `Block`**, which is why
`test_adversarial_corpus` passes while `C1Prim.addPrim` cannot be lowered.

**The corpus is the fixture.** Lowering all fifteen golden exports is now a
requirement of AC4 and AC1, not an extra: a fixture the pipeline cannot reach
proves nothing about the pipeline.

## 5. What this freeze does NOT decide

Stated in advance, per `GOAL-0004-FREEZE.md` §2, so none of these is later
found as an undeclared gap:

* the bytecode library, and any object model it imposes;
* the class-per-module partitioning function (item 2 of the sequence);
* the dispatcher's shape, beyond that join binders do not reach it;
* the slot bank's representation, beyond that the IR names indices;
* verification mechanics (item 5), beyond that they run **before** execution.

## 6. Proof obligations this freeze inherits

* **Goal 0001's stack and direct-call decisions are a protected surface.** The
  fuel of 64 and the logical stack limit of 10000 are inputs here, not
  redecisions.
* **JSTG v1 semantics and version are a protected surface.** If lowering wants
  a form v1 does not carry, that is a **version bump** under
  `docs/policy/JSTG-VERSION-POLICY.md`, not a backend accommodation.
