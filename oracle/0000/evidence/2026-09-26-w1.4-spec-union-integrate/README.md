<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.4 / N05ATOMIC Spec-union INTEGRATE record

## Verdicts (verbatim)

`coord/verdicts/W1.4-FIX-be5e560d.md`:

> **VERDICT: INTEGRATE-WITH-FOLLOW-UPS, as a batch: N05ATOMIC ee6faed1 first, then W1.4 (182c3f5f + be5e560d), via the governor's re-cut onto current master — after SF-1 below.**

`coord/verdicts/W1.GOV-N05ATOMIC-ee6faed1.md`:

> **VERDICT: INTEGRATE for tip ee6faed1 — ONLY in the same batch as W1.4, immediately before it** (confirmed by diff).

## Commit chain (this finish)

| Step | Tip | Subject |
|---|---|---|
| baseline | `f5c8530a` | W1.4-FIX freeze evidence (N05ATOMIC+W1.4+FIX already on master) |
| SF-1 | `a9722e82` | compiled retry# park+wake AbiCheck; relabel StmRetryWake |
| Spec-union | `ad54d300` | 382 STM names, one frame helper, CatchFv SF-4 |
| hashes | `f8612d1b` | MANIFEST/SHA256SUMS after Spec-union |
| record | *(this commit)* | INTEGRATE quotes for be5e560d + ee6faed1 |
| hashes | *(follows)* | after record |

## Spec-union

- `IMPLEMENTED_COUNT` 375 → **382** (+ 7 STM)
- `SPEC_ABI = ghc-jvm-spec-w1.4`
- Digest: `d73853ba824948421b4e54812d9baed2f84fcbc5f4a2d16f86b3e186ba564e56`
- Single `pushReturnFrameIfNeeded` (catch# / mask* / MVar / STM)
- Makefile `conformance-check` feature union: mvar,fork-mvar,stm

## Follow-ups taken

- **SF-1:** `CompilerAbiCheck.stmRetryParkWake` → `w[0]=105`; `StmRetryWake` relabeled (does not park).
- **SF-4:** `conformance/exception/CatchFv` → 111.

## Residual

- **SF-2:** async abort inside `atomically#` under UPDATE/AP_STACK — must fix before fork#/killThread#/throwTo.

## Quotes (gates on Spec-union tip `ad54d300` / hashes `f8612d1b`)

```
VERDICT: INTEGRATE-WITH-FOLLOW-UPS (be5e560d; batch N05ATOMIC ee6faed1 first)
VERDICT: INTEGRATE for tip ee6faed1 — ONLY in the same batch as W1.4, immediately before it

goal0005-negative: Ran 1 test / OK / G5_RC=0
CompilerAbiCheck: ABI_RC=0; inventory digest pin; 382 rows; AR-6 names;
  SF-1 park+wake+resume w[0]=105
conformance-check: CC_RC=0; exception cases=8 (CatchFv 111);
  stm cases=5 (N05Atomic 8, StmRetryWake 7, …) 10/10 same
conformance-mutation-check: 40 mutants RED-ok / CM_RC=0
  (stm/orelse-no-rollback, skip-tvar-write, skip-validation)
check_primops: 382 implemented names map exactly / PASS
```
