<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-7 INTEGRATE record (R-6 not integrated)

## Verdict (verbatim)

`coord/verdicts/R-7-R-6-recut-8ecec25c.md`:

> **VERDICT: split.** R-7 pair 18da1962 + 480b7d91: INTEGRATE, with MF-7 (black-holed thunks of a faulted fiber: call the owner-death revert, Thunk.java:186-188) recorded as a residual owned by W1.7-blackhole. R-6 part: DO-NOT-INTEGRATE.

## What landed

Cherry-pick onto master `e4785ea9`. Trees of the two commits match the
original pair (`git diff` empty).

| Original | On master | Subject |
|---|---|---|
| `18da1962` | `c8a4ead6` | R-7 failing-first |
| `480b7d91` | `6d20e088` | R-7: catch Exception; DONE+fault; exitStatus=4 |
| — | `5f28bef1` | MANIFEST/SHA256SUMS |

Not cherry-picked: `ba855972`, `8ecec25c` (R-6).

## Gate (quoted)

```
ghc-jvm: fault: java.lang.ArithmeticException: integer overflow
R-7-probe escaped=null faulting.state=DONE fault=java.lang.ArithmeticException: integer overflow sibling.state=DONE exitStatus=4
R-7-carrier-fault ok
EXIT:0
```

## R-6 DO-NOT-INTEGRATE

Blocking (review prefix MG):

- **MG-1:** migrate reads `from` once before its wait loop (two migrates → `[M1,M4,M2,M3]`; 2/5000 threaded). Re-read `caps.get(f.capId)` each pass.
- **MG-3:** no test for the migrate-wait half (wait-disabled mutant passes today); an R-6 patch in `scripts/rts_mutations` must show red.
- **MG-4:** `postToOwner` reads `capId` outside the lock.

Follow-ups MG-5..MG-8 stay with the R-6 re-cut. Do not integrate `8ecec25c`.

## Residual

- **MF-7** (owned by W1.7-blackhole, tip `4bcee1bb` still READY, not integrated): a faulted fiber must call the owner-death revert on black-holed thunks it owns. Not taken in this integrate.
