<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0011-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0011-INTERFACE-MAP.md`. MemOrder inventory:
`docs/architecture/GOAL-0011-MEMORDER.md`.

**Status: ACTIVE.** Implementation landed at `258c8bd6` while briefly active;
goal was parked when Goal 0010 reopened. Re-activated 2026-09-21 after Goal
0010 re-sign (`9060cffe`). Criteria below cite post-reactivation evidence.

## Criteria

| AC | criterion (abridged) | verdict | evidence |
|---|---|---|---|
| 1 | Array/byte-array identity, freeze/shrink; no Java `.length` mutation | **PASS** | MemCheck array/freeze/shrink cases; `oracle/0011/evidence/2026-09-21-memcheck/memcheck.out` mem-cases **163** |
| 2 | Aligned/unaligned/endian + bounds pos/neg | **PASS** | MemCheck endian/bounds cases in same artifact |
| 3 | Atomics functional + JMM modes | **PASS** | MutVar VarHandle CAS; MemOrder table; MemCheck atomic cases |
| 4 | Pinned/native addresses valid for owner scope | **PASS** | NativeSegment + Addr native profile cases |
| 5 | Use-after-close / wrong-profile / misalign fail closed | **PASS** | MemCheck negative cases |
| 6 | StablePtr strong roots; stale reject | **PASS** | `sptr-deref` / `sptr-stale` ok |
| 7 | StableName same-object equality; death→0012 | **PASS** | `sname-*` ok; cleanup deferred |
| 8 | Every mutable op documented VarHandle mode | **PASS** | `GOAL-0011-MEMORDER.md` |
| 9 | No unresolved CRITICAL/HIGH | **PENDING** | signing `make ready` + review |

## Evidence discipline

`mem-cases` count is from a retained post-compile `MemCheck` run under
`oracle/0011/evidence/`. Do not cite pre-activation tallies without artifacts.
