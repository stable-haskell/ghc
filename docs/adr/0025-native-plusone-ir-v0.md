<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0025: Native-seam IR v0 — smallest dynamic `plusOne` lowering for Goal 0029

- **Status:** Accepted (2026-10-17, by the integrator on completed
  read-only review; the operator may revise or retract)
- **Date:** 2026-10-17
- **Goal:** 0029 (native Haskell backend baseline; blocked, no activation
  by this record)
- **Proposal:** `out/029-plusone-seam-proposal.md` (RO verdicts folded)
- **Does not cover:** any other function/primop/rep, Force/eval
  machinery, Haskell-owned producer, goal activation

**Labels.** FACT = read from pinned sources or the cited review
evidence. DECISION = this record. INFERENCE is marked.

## Context

FACT (verified Java reference lowering): `+#` binds at
`jvm/compiler/src/ghcjvm/compiler/IntFamily.java:35` to
`EmitterSupport.binary(CodeBuilder::ladd)`; `binary` is
lload/lload/ladd/lstore on long lanes
(`EmitterSupport.java:54-61`). On the 64-bit machine model
(INV-COMP-003) JVM `ladd` two's-complement wrap == GHC `+#` wrap.

FACT (completed read-only review, reviewer terminal): Q1 CONFIRM;
Q2 CONFIRM WITH CORRECTION (type-tag/refusal frozen); Q3/Q4 CORRECT
as insufficient (refusals added, BoxInt/Return removed); one
load-bearing issue (eval/force precondition) folded into the contract.

## Decision (amended: UnboxInt removed, serialization pending)

DECISION: IR v0 is a raw-`Int#` worker of three nodes only
(Param/ConstI64/PrimAddInt). `Param` denotes a raw unboxed `I64`
input -- never a boxed closure -- so no `UnboxInt` node exists in v0:
evaluated-box-to-payload unboxing/forcing stays caller/assembler-owned
under the existing lowering, and the captured JSTG must confirm the
worker shape rather than assuming it from the `plusOne` name.
An `REF`-typed input model is explicitly deferred as the larger
alternative, not smuggled in.

DECISION: only the builder API is frozen now. Byte serialization is
pending a concrete format: the ADR text pins no magic, opcodes,
endianness, or widths, so no byte format is frozen by this record.

Node cap 64; refusal list: over-cap count, non-I64 type, arity
mismatch, operand-range, def/use (forward refs forbidden), duplicate
or non-dense param index, empty function, non-I64 root (covers boxed
result: no rebox node exists), builder-use-after-finish, null/blank
name. Every virtual local carries its I64 tag; the assembler refuses
non-long allocation and any narrowing. IR ends at `PrimAddInt` with a
typed result local; boxing/return stay assembler-owned.
Caller-evaluates precondition: the raw-`I64` input must already be the
evaluated payload (unboxing/forcing happened caller-side); no `Force`
node in v0. Builder API only (no ClassFile/ASM imports in writer
files); serialization explicitly not frozen.

DECISION: the `(+)`-overloading Core/JSTG confirmation is a
refuse-not-widen intake gate: if the simplifier leaves non-`+#`
shape, v0 is refused, never widened silently.

## Consequences

- The builder-only API-writer slice may now be dispatched (NEW files
  only, boundary values `0, 1, -1, maxBound, minBound` differential
  vs native GHC).
- No JNI/Unsafe assumption; no goal activation; no other primop may
  claim this contract.

## Amendment T1: frozen text transport (2026-10-17, integrator)

DECISION: the ONE concrete transport producers and consumers depend
on is a single-line ASCII S-expression, total length at most 4096
bytes, no tabs or newlines:

```
transport := "(irv0 0 " name " " node {" " node} ")"
node      := "(param " uint ")"
           | "(const " int64 ")"
           | "(add " uint " " uint ")"
name      := [A-Za-z_$][A-Za-z0-9_$]*   (1 to 64 chars)
uint      := 0 | [1-9][0-9]*            (value at most 63)
int64     := -?(0 | [1-9][0-9]*)        (value in [-2^63, 2^63-1])
```

Exactly one space between tokens. Nodes define indices 0..n-1 in
order; at most 64 nodes. The parser decodes into the v0 builder (or
its faithful equivalent), so every builder refusal applies after a
successful parse.

Refuse-before-consume on: over-4096 bytes, non-ASCII bytes, wrong
head or version token (head is literally `(irv0 0 `), bad name,
unknown node head, bad `uint`/`int64` syntax or range, wrong spacing,
empty node list, trailing bytes, more than 64 nodes. No byte
serialization is frozen; this text form is the only frozen transport.

Example: `(irv0 0 plusOne (param 0) (const 1) (add 0 1))`

Reference producer: the Haskell worker lowerer (pretty-prints this
form). Reference consumer: the Java API-writer slice (parses, builds,
emits). Both are independently testable against these vectors.
