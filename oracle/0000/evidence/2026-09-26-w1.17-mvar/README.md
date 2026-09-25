<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.17 MVar primop lowering — gate evidence

Tip frozen at READY (see `jvm-ghc-gates/coord/REVIEW-QUEUE.md`).
Base `f533b7c3`. Branch `agent/grok/w1.17-mvar`.

## Scope delivered

- Spec + emitters for `newMVar#` / `takeMVar#` / `putMVar#` / `readMVar#` /
  `tryTakeMVar#` / `tryPutMVar#` / `tryReadMVar#` / `isEmptyMVar#`
  (`SPEC_ABI = ghc-jvm-spec-w1.17`, 375 rows; digest pinned).
- MR-9: RTS `MVar.tryRead` + `isEmpty`; OwnershipCheck `tryReadAndIsEmpty`.
- Blocking paths install `ContinueResume` before park (RC-2); BLOCK ireturns.
- Corpus under `conformance/mvar/` + `conformance/fork-mvar/` (O0+O1 threaded).
- Named CM mutant `mvar/invert-isempty` RED-ok.
- No `primops/**` / `generate_primops.py` (AR-6 accepts MVar-only debt until
  governor serialize).

## Corpus

| Case | Feature | Expected | Notes |
|---|---|---|---|
| MVarTakePut | mvar | 42 | put/take |
| MVarTryEmpty | mvar | 1 | tryTake empty |
| MVarTryRead | mvar | 1112 | MR-9 |
| MVarIsEmpty | mvar | 101 | isEmptyMVar# |
| MVarFifo | mvar | 2040 | taker FIFO; BlockedOnMVar barriers |
| MVarReaderOrder | mvar | 2919 | reader LIFO wake order |
| YieldMVar | fork-mvar | 11 | forkIO+yield+MVar (native) |
| ForkPutTake | fork-mvar | 10 | replaces tautological MyThreadIdShow |

Census: **8 cases / 7 shapes**. JVM entries share fingerprints; FIFO/reader-order
queue discipline is proven on native + RTS OwnershipCheck (Main has no scheduler).

## Mutant

`conformance/mutants/mvar/invert-isempty.patch` — swaps isEmptyMVar# Int# sense.
`conformance-mutation-check --feature mvar`: **RED-ok** (DIFFERENT=2, exit=1).

## Negatives (rule 0c)

```
make goal0005-negative → OK (1 test)
```

No `goal0006-negative` / `goal0007-negative` Make targets on this tip; 0006/0007
suites are differential-only (`goal0006-tests` / `goal0007-tests`).

## Gates quoted

```
CompilerAbiCheck → EXIT 0 (375 rows, mvar TABLE×Spec, AR-6 MVar debt)
rts-iface-check → ownership-ok 32; harness-seam-ok
--validate mvar,fork-mvar → 8
--census → cases=8 shapes=7
--check-native → 16/16 same
--check-jvm → 16/16 same
conformance-mutation mvar/invert-isempty → RED-ok
goal0005-negative → OK
```

## Out of tip

- `fork#` / `yield#` / `throwTo#` / `myThreadId#` (wave-plan W1.17 remainder;
  W1.6 still under joint review for throwTo).
- `primops/implemented-names.txt` serialize (governor at integrate).
- MANIFEST / push / self-integrate.
