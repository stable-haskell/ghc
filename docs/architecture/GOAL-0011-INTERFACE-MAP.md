<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — interface and path map

Reconciliation gate step 5. Prerequisite Goal 0010's signing at `9060cffe` is
**void** (operator D1, 2026-09-22); Goal 0010 is active and completes through
Goal 0023 (`oracle/0010/AC-STATUS.md`). The 2026-09-21 SUPERSEDED note
(voided `e9c52b3f`) remains retired. This map changes no acceptance criterion.
`docs/testing/GOAL-0011-FREEZE.md` is the bar.

## 1. Protected

| Surface | Path |
|---|---|
| Goal criteria | `goals/0011-primitive-memory-arrays-atomics-addresses.md` |
| Goal 0010 wait/STM | `docs/testing/GOAL-0010-FREEZE.md`, `jvm/rts/.../{TVar,WaitEdge}.java` |
| ADRs 0003, 0005, 0012, 0013 | `docs/adr/` |
| No Unsafe/JNI without ADR | INV-FFI-001 |
| Earlier oracles | `oracle/0005/**` through `oracle/0010/**` |

Weak#/HRP/finalizer semantics remain Goal 0012. Broad primop completeness is
Goal 0013. Stable-name semantic-death cleanup is Goal 0012.

## 2. Surfaces this goal adds

| Path | Role |
|---|---|
| `MutVar` | Single mutable cell; VarHandle publish |
| `HsArray` (Array / MutableArray / SmallArray) | Object arrays; freeze → immutable view; shrink logical length |
| `ByteArray` / mutable twin | Payload + logical length/capacity; pin/native state |
| `Atomics` | VarHandle CAS/getAndAdd/… with documented modes (`MutVar` / array cells) |
| `NativeSegment` | FFM MemorySegment owner scope; pin migration |
| `Addr` | Native vs pure-profile address; fail-closed cross-profile |
| `StableTable` (StablePtr / StableName) | Tables with root/admin edge classification |
| `MemOrder` inventory | `docs/architecture/GOAL-0011-MEMORDER.md` |
| `MemCheck` | Deterministic corpus for Goal 0011 ACs |

## 3. Ownership

Governor owns the operation inventory and memory-order contracts. Writers may
not introduce `sun.misc.Unsafe`, JNI, or private JVM APIs without an ADR.
