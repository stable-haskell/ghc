<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.14 target-defined rows (Addr family)

Recorded here so the tip does not edit `profiles/` or weaken COMPATIBILITY-CONTRACT
without a governor pin. Labels follow INV-TEST-002.

| Edge | Class | Behaviour on this tip | Source |
|---|---|---|---|
| `int2Addr#` | target-defined / UNRESOLVED | Loud `REFUSED:` in `Addr.fromInt` — no silent machine-address emulation | Goal 0003/0004 interface maps; COMPATIBILITY §2 pure-profile Addr# numeric conversion |
| `addr2Int#` | target-defined / UNRESOLVED | Loud `REFUSED:` in `Addr.toInt` | same |
| Pure-profile `Addr#` token arithmetic | target-defined | Deterministic token ± / rem / compare on opaque longs; not a host pointer | Goal 0011 freeze (Pure Addr) |
| Cross-profile Addr ops | unsupported (fail closed) | Loud `REFUSED:` (not quiet false) | Goal 0011 freeze |

Positive differential corpus stays off these edges (ORACLE-POLICY).
