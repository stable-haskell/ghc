<!-- SPDX-License-Identifier: Apache-2.0 -->
# TL-8 INTEGRATE record

## Verdict

`coord/verdicts/TL8-catch-payload-recut-66bec260.md`: INTEGRATE tip
`66bec260` (confirmed by diff). The module gate was not re-run on the
recut; these quotes are from master after the fast-forward.

## What landed

Fast-forward `1cc0356b`..`66bec260`. No `MANIFEST.json` or `SHA256SUMS`
on the tip. Parent `0c2e2122` was not moved.

| SHA | Subject |
|---|---|
| `d7157a31` | Add a catch# case that returns the thrown Int# plus ten. |
| `66bec260` | Give a USER catch# handler the thrown value. |

## Gate (quoted, integration tip `66bec260`)

`--check-jvm --features exception --no-adapters --jobs 1` exit 0:

```
exception/CatchEvaluate -O0: same (1)
exception/CatchEvaluate -O1: same (1)
exception/CatchFv -O0: same (111)
exception/CatchFv -O1: same (111)
exception/CatchMask -O0: same (210)
exception/CatchMask -O1: same (210)
exception/CatchNested -O0: same (2)
exception/CatchNested -O1: same (2)
exception/CatchPayload -O0: same (15)
exception/CatchPayload -O1: same (15)
exception/CatchThrowIO -O0: same (1)
exception/CatchThrowIO -O1: same (1)
exception/N05Catch -O0: same (8)
exception/N05Catch -O1: same (8)
exception/N05Masking -O0: same (7)
exception/N05Masking -O1: same (7)
exception/N05MaskingObserve -O0: same (9)
exception/N05MaskingObserve -O1: same (9)
```

```
ok catch: unwind delivers the USER payload and restores the mask
ok catch: STM_RETRY propagates and does not install the handler
ok overflow: catch observes the stackOverflow exception object
SELFCHECK rc=0
throwto-delivery-cases 77
THROWTO rc=0
async-cases 110
ASYNC rc=0
```

AR-6 guard `tests.foundation.test_ar6_exact_equality`:

```
Ran 3 tests in 9.927s
OK
```

## Follow-ups

Not this integrate. Work package `coord/tasks/HELLO-rts-exceptions.md`:
CP-2, CP-3, CP-6. CP-4, CP-5, and CP-7 stay recorded and are not that
package's acceptance. `NonTermination` and `BlockedIndefinitelyOnMVar`
wait until W1.7 lands.
