<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.17-FIX — MVar non-tail return frame + FIFO/reader observability

Parent tip `4ecc6de3` is **DO-NOT-INTEGRATE** (MV17-1..MV17-3). This tip
closes those blockers on branch `agent/grok/w1.17-mvar-fix` (rebased on
master `b0ac3b1d`).

## MV17-1 HIGH — RED→GREEN

Parent (review harness): blocked `takeMVar#` then `n +# 100#` resumed with
`w[0]=5` (expected 105) at -O0 and -O1.

This tip: `CompilerAbiCheck.mVarBlockingNonTailResume` compiles
`jvm/compiler/test/ghcjvm/compiler/fixtures/mvar-block-cont/Bc{Take,Read,Put}.jstg.json` (moved off evidence at Spec-union integrate), parks on take, wakes via registered
putter, resumes:

```
ok MV17-1: first run BLOCKs
ok MV17-1: put wakes (CONTINUE)
ok MV17-1: resume DONE
ok MV17-1: w[0]=105 (n+#100# after wake)
```

Fix: `Codegen.emitMVarBlocking` pushes a return frame (shared
`pushReturnFrameIfNeeded` with catch#/mask*) before the RTS call for non-tail
continuations; CONTINUE/BLOCK resume through that frame (RC-2 / INV-STACK-003).

## MV17-2 — FIFO / reader order observable

- `MVarCheck.readerWakeOrderLifo` records per-message
  `post MessageHandOffComplete <id>` order (not single-drain READY probes).
- `MVarCheck.takerFifoOrder` — two parked takers, two puts; older gets first value.
- Corpus `MVarFifo` / `MVarReaderOrder` JVM twins call put/take/read primops
  (fingerprint stand-ins; order asserted by OwnershipCheck until fork#).
- CM mutants under `conformance/mutants/mvar/` (MIN=5): invert-isempty,
  takers-LIFO, readers-FIFO, value-hand-off, tryTake-empty — all **RED-ok**.

## MV17-3 — AR-6 exact equality restored

`CompilerAbiCheck` AR-6 again requires `names == Primops.names()` and arity
loop over `fromPrimops` (includes MVar). Hard-coded `mvarDebt` removed.
**Expected RED** on this tip (`file=367` vs `primops=375`) until the governor
serialises `primops/**` at integrate (denylist: no primops/** on this tip).
MVar arity/results remain covered by `mVarFamilyMatchesTable` (18 ok).

## Gates quoted

```
OwnershipCheck → ownership-ok 32; reader-order LIFO + taker-fifo OK
CompilerAbiCheck → MV17-1 105 GREEN; AR-6 names equality RED (pending serialize)
--check-jvm mvar → 12/12 same
conformance-mutation-check --feature mvar → 5 mutants RED-ok
```

## Residuals (non-blocking)

MV17-4 production MVar() unbounded trace; MV17-5 registered fibers in
tryReadAndIsEmpty; MV17-6 clear stale r[0]/r[1]; put/read non-tail harness
twins of BlockCont; AR-6 green at governor serialize.

## Out of tip

Push; self-integrate; primops/**; generate_primops.py; verdicts/; parent tip
`4ecc6de3` unmoved.
