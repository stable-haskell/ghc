# DEAD-004 thread-handle measurement

Worktree: `.worktrees/0001-dead004-thread-handle`
Branch: `agent/grok/0001-dead004-thread-handle`
HEAD: `c85a4aa43b2c19bb5c426137d2039cd78f4283b3`
No commit, no push. `git log master..HEAD` empty.

Evidence: `oracle/0001/evidence/2026-09-05T002000Z-dead004-thread-handle-probe/`

## Trap

Arms are four separate top-level functions. STG (`Dead004.thr.dump-stg-final`,
summarised in `liveness.txt`):

- A wait continuation free vars include `tid_s26J`.
- B wait continuation free vars are `{box}` only; the `forkIO` `ThreadId` is
  bound as `ds_s27a` and not used after.
- C wait continuation free vars are `{forcedBefore :: Bool, box}`; `tid` is
  only in the `evaluate (show tid)` closure before the wait.

This is not the S3Fixed construction.

## Toolchain

FACT: `bin/ghc` sha256
`4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`
matches the pin. Flags `-O0 -threaded`, default `-I`.

## Counts

N=20 per arm. Bound ~3/20 = 15%.

| Arm | result | n |
|---|---|---:|
| P | BLOCKED, classifiedCount=2 | 20/20 |
| A HELD | TIMEOUT, tidForcedAfterWait=True | 20/20 |
| B DROPPED | BLOCKED, tidDropped | 20/20 |
| C HELD-THEN-DROPPED | BLOCKED, tidForcedBeforeWait=True | 20/20 |

P BLOCKED on every run: not a harness defect.

## License (do not select)

Measured: **A=TIMEOUT, B=BLOCKED, C=BLOCKED**.

This licenses: a user-reachable ThreadId is a true semantic root for its
fiber; a blocked fiber is classified only when the fiber itself is not
semantically reachable — its resource being unreachable is NECESSARY, NOT
SUFFICIENT. DEAD-004's required observation is
`tidLive=true -> blockedDelivered=false`. The current prototype
(`DeadlockPass.java:114`, delivers on `!marked(resource)` alone) is
**FAIL-IMPLEMENTATION**.

No edit to `SELECTED-SEMANTICS.md`. No edit to `oracle/expected/`. No
prototype repair in this slice.

## Porcelain (`git status --porcelain=v1 -uno`)

empty (new evidence directory is untracked; `-uno` hides it).

Untracked: `oracle/0001/evidence/2026-09-05T002000Z-dead004-thread-handle-probe/`
