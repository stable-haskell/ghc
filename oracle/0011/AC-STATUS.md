<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0011-FREEZE.md`. Interface map:
`docs/architecture/GOAL-0011-INTERFACE-MAP.md`. MemOrder inventory:
`docs/architecture/GOAL-0011-MEMORDER.md`.

**Status: ACTIVE.** Re-graded 2026-09-22 under operator decision D1 against
`docs/research/review-2026-09-21/05-rts-memory-goal0011.md` (MM-1..MM-15) and
the verified ledger. Prior PASS rows that the review contradicted are withdrawn.
Completion requires compiler wiring and a differential corpus (Goal 0024
families), not harness-only Java checks.

## Criteria

| AC | criterion (abridged) | verdict | evidence |
|---|---|---|---|
| 1 | Array/byte-array identity, freeze/shrink; no Java `.length` mutation | **PARTIAL** | `.length` invariant holds in MemCheck; `freeze()` allocates a new object (MM-8); typed op set incomplete (MM-11) |
| 2 | Aligned/unaligned/endian + bounds pos/neg | **MISSING** | No alignment API; endian not pinned in the profile (MM-2, MM-7) |
| 3 | Atomics functional + JMM modes | **MISSING** | No array atomics; MutVar CAS is not AC3 (MM-2, MM-10) |
| 4 | Pinned/native addresses valid for owner scope; aliases observe migration | **FAIL** | `pin()` copies; migration not aliased (MM-5); NativeSegment confined (MM-6) |
| 5 | Use-after-close / wrong-profile / misalignment fail closed | **PARTIAL** | close/profile covered; misalignment/overflow not (MM-2, MM-12) |
| 6 | StablePtr strong roots; stale reject | **PARTIAL** | Strong field + stale reject; WaitEdge never registered (MM-9) |
| 7 | StableName same-object equality | **FAIL** | Table keyed by `Object.equals` (MM-3) |
| 8 | Every mutable op documented VarHandle mode | **PARTIAL** | MemOrder doc exists for MutVar; array/byte-array atomics absent (MM-10) |
| 9 | No unresolved CRITICAL/HIGH | **FAIL** | MM-1, MM-2 CRITICAL; MM-3..MM-7 HIGH open on master |

## Open findings (must close before sign)

MM-1, MM-2 (CRITICAL); MM-3..MM-7 (HIGH); MM-8..MM-15 as listed in the 2026-09-21
memory review. Owner path: Goal 0024 memory primop families plus RTS fixes in
those WPs.

## Evidence discipline

Do not cite pre-reactivation tallies or harness `ok` loops as differential
evidence. Haskell-semantics criteria need compiled Haskell vs native GHC.
