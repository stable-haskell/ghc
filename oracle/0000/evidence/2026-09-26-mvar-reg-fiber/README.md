<!-- SPDX-License-Identifier: Apache-2.0 -->
# Evidence — MVar harness registered-fiber (RF-1..RF-3)

**Date:** 2026-09-26  
**Base:** `131ef5f6`  
**Authority:** `coord/reviews/AUDIT-2026-09-26-MVAR-REGISTERED-FIBER.md` /
`coord/tasks/W1.GOV-MVAR-REG-FIBER.md`

## Closures

| Id | Closure |
|---|---|
| RF-1 | O2T-4 gated on `Scheduler.newFiber` (unqueued) registered fibers; dual bare+registered both null-CONTINUE=0/20000. |
| RF-2 | CONTINUE helpers in hand-off / reader-order / refill / nxn use `newUnqueued(s,…)` — no bare `new Fiber` in those roles. |
| RF-3 | Hand-off cases assert `post MessageHandOffComplete` in scheduler trace **before** `drainInbox` / carrier drain. |

RF-4 (do not gate on `postHandOff` else) untouched — no explore code.

## Logs

| File | Result |
|------|--------|
| `o2t4-dual.log` | bare 0/20000 + registered 0/20000; `o2t4-dual-ok` |
| `ownership-check.log` | `ownership-ok 32`; RF-3 asserts present |
| `rts-iface-check.log` | iface inventory + hand-off / refill posts green |

## Gate quotes

```
o2t4-dual-bare nulls=0/20000
o2t4-dual-registered nulls=0/20000
o2t4-dual-ok
```

```
ok hand-off: posted MessageHandOffComplete before drain
ok refill: posted MessageHandOffComplete before drain
ok reader-order: posted MessageHandOffComplete before drain
ok nxn: posted MessageHandOffComplete before drain
ok O2T-4: no null CONTINUE under RtsLock registered (0/20000)
ownership-ok 32
```
