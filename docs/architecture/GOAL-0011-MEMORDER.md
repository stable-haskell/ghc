<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — memory-order / lifetime inventory

Machine-readable companion to `MemCheck`. Modes are initially conservative
(acquire/release or volatile CAS). Litmus IDs name the `MemCheck` case.

| Operation | Type | VarHandle mode | Happens-before | Test ID |
|---|---|---|---|---|
| MutVar.read | cell | getAcquire | acquire | mut-read |
| MutVar.write | cell | setRelease | release | mut-write |
| MutVar.cas | cell | compareAndSet | volatile CAS | mut-cas / atomic-cas-loop |
| HsArray.read/write | array slot | plain (single-cap harness) | program order in MemCheck | arr-* |
| ByteArray int access | bytes | plain + explicit endian | program order | be-i32 / le-i32 |
| ByteArray word/32/64 atomic | long[]/FFM + Pin | getVolatile/setVolatile/CX/RMW + monitor | SC total order | BA-L1/2/3/5/6/7/8/S2/S3 |
| ByteArray plain under Pin | bytes/segment | plain inside Pin monitor | monitor-HB strengthened | pin-plain |
| NativeSegment get/set | FFM | segment layout access | arena lifetime | seg-rw |
| StablePtr | table | ConcurrentHashMap | map publication | sptr-* |

Pinned `ByteArray` migration is explicit (`migrateFromPin`); aliases do not
silently diverge after unpin without a test recording the policy.
