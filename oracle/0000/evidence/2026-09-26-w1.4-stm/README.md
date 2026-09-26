<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.4 STM primop Spec + corpus — gate evidence

**Tip:** frozen at READY (see `jvm-ghc-gates/coord/REVIEW-QUEUE.md`).  
**Base:** master `131ef5f6` (includes R-4/R-5).  
**Branch:** `agent/grok/w1.4-stm`  
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.4-stm`

## Shape census vs stm-primops (RO)

| Feature | Cases | Shapes | Notes |
|---|---|---|---|
| `stm` (W1.4) | StmTVarInc, StmOrElse | **2** | TVar commit; `retry` caught by `orElse` |
| `stm-primops` (W1.18, not this tip) | StmCompose, StmRetryOrElse | deferred | StmRetryOrElse ≈ bare retry/orElse; StmCompose needs `modifyTVar'` |

Census (`--features stm`): `total_cases=2 total_shapes=2`.

## Spec surface (7 rows; no `primops/**` regen)

| Primop | Spec | Role |
|---|---|---|
| `atomically#` | (2,2) Codegen / `AtomicallyFrame` | control |
| `retry#` | (1,2) Codegen / `HsException.STM_RETRY` | control |
| `catchRetry#` | (3,2) saturated Codegen / `CatchRetryFrame` | control |
| `newTVar#` | (2,2) | MutVar-like |
| `readTVar#` | (2,2) | via `Fiber.currentTxn` |
| `writeTVar#` | (3,1) | via `Fiber.currentTxn` |
| `readTVarIO#` | (2,2) | `TVar.readRaw` |

`SPEC_ABI = ghc-jvm-spec-w1.4` (374 rows). AR-6 debt = these 7 names until governor serialises `primops/**`.  
Not admitted: `catchSTM#`, `check#` (absent from TABLE), `sameTVar#` (desugars to `reallyUnsafePtrEquality#`).  
R-4 `lockOrderId` / R-5 snapshot **unchanged**.

## Gates

| Gate | Result |
|---|---|
| CompilerAbiCheck | EXIT 0 (374; STM TABLE×Spec; AR-6 STM debt) |
| `--check-native` stm | 4/4 same (17 / 2) |
| `--check-jvm` stm | 4/4 same |
| `conformance-mutation-check FEATURE=stm` | `skip-tvar-write` RED-ok (DIFFERENT=2) |
| `goal0005-negative` | **RED** — N05Atomic stop-refuse (rule 0c) |
| StmCheck | green (R-4/R-5 harness) |

## Rule 0c — N05Atomic stop-refuse

Admitting `atomically#` makes `oracle/0005/corpus/N05Atomic` link and run (exit 0) where EXPECT still demands link refusal status 5. **Retirement is an operator question** (`OPERATOR-DECISION-N05MUTVAR-2026-09-24` standing rule 0c) — not done on this tip.  
`Goal-0005-Category:` trailers on lowering commits are `none` (no Goal 0005 corpus edit).

## Optional SM residual (R-4/R-5 SM-3)

identityHashCode-sort / constant-id RTS mutants are **not** wired into a StmCheck mutation list on this tip; residual named for a follow-up (StmCheck already proves unique `lockOrderId` on tip).

## Capture

Native tool `--capture` at `-O0`/`-O1` with `-threaded` (`rts=threaded` in transcripts).

## Commits (architectural)

Corpus → RTS SPI/frames → Spec/Codegen → Loader allowlist → mutant → evidence.
