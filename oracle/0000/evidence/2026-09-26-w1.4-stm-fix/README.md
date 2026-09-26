<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.4-FIX — STM ST4-1..4, ST4-6, ST4-7, ST4-8

**Tip (evidence freeze):** this commit on `agent/grok/w1.4-stm-fix` (quote `git rev-parse --short=8 HEAD` at READY).  
**Code tip under evidence:** `66ac82ca` (AR-6 restore; evidence is the child freeze).  
**Branch:** `agent/grok/w1.4-stm-fix`  
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.4-stm-fix`  
**Base:** master `b0ac3b1d` (ancestor verified)  
**Parent DNI tip (unmoved):** `182c3f5fbd069e77b9738dce6dbda0d76ead1ae9`  
**N05Atomic:** not retired on this tip (W1.GOV-N05ATOMIC integrates immediately before).

## ST4 closures

| Id | Status | Evidence |
|---|---|---|
| **ST4-1** | GREEN | StmCheck `st4-1:*` park→AtomicallyResume→re-enter→`r[0]=42` |
| **ST4-2** | GREEN | `Pap.enterSaturated` + Codegen `enterNullary`; StmTVarInc free-var PAP → 17 |
| **ST4-3** | GREEN | StmCheck `st4-3:*` CONFLICT reenter, not USER |
| **ST4-4** | GREEN | `CatchRetryFrame`/`Stm.orElse` mergeReads; StmCheck `st4-4`; corpus rollback → 0 |
| **ST4-6** | GREEN | census 4; CM `orelse-no-rollback`, `skip-validation`, `skip-tvar-write` RED-ok |
| **ST4-7** | Restored | AR-6 exact equality; **RED** until governor serialises `primops/**` |
| **ST4-8** | GREEN | AsyncUnwind clears `currentTxn` through AtomicallyFrame/CatchRetryFrame |

## Module gates

```
StmCheck → stm-cases 224; ST4-1..4/8 ok
SelfCheck → W1.4 STM allowlist includes AtomicallyResume
CompilerAbiCheck → stmFamilyMatchesTable ok; AR-6 names equality RED (374 vs 367 expected)
--check-jvm stm → 8/8 same (2, 0, 7, 17 × O0/O1)
conformance-mutation-check --feature stm → 3 mutants RED-ok
```

## Out of tip

Push; self-integrate; primops/**; N05Atomic retire; parent `182c3f5f` unmoved.
