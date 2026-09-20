<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — interface and path map

Reconciliation gate step 5. **SUPERSEDED 2026-09-21:** the prior claim that
Goal 0010 is complete at `e9c52b3f` is voided by adversarial review; Goal 0010
is again `active` under remediation. This map changes no acceptance criterion.
`docs/testing/GOAL-0011-FREEZE.md` is the bar once Goal 0011 is activated.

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
| `Array` / `MutableArray` / `SmallArray` | Object arrays; freeze → immutable view; shrink logical length |
| `ByteArray` / `MutableByteArray` | Payload + logical length/capacity; pin/native state |
| `Atomics` | VarHandle CAS/getAndAdd/… with documented modes |
| `NativeSegment` | FFM MemorySegment owner scope; pin migration |
| `Addr` | Native vs pure-profile address; fail-closed cross-profile |
| `StablePtr` / `StableName` | Tables with root/admin edge classification |
| `MemOrderTable` | Machine-readable inventory (JSON/Markdown) |
| `MemCheck` | Deterministic corpus for Goal 0011 ACs |

## 3. Ownership

Governor owns the operation inventory and memory-order contracts. Writers may
not introduce `sun.misc.Unsafe`, JNI, or private JVM APIs without an ADR.
