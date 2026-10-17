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
