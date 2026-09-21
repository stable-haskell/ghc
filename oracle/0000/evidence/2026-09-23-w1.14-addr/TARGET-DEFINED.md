<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.14 target-defined rows (Addr family)

Recorded here so the tip does not edit `profiles/` or weaken COMPATIBILITY-CONTRACT
without a governor pin. Labels follow INV-TEST-002.

| Edge | Class | Behaviour on this tip | Source / test |
|---|---|---|---|
| `int2Addr#` | target-defined / UNRESOLVED | Loud `REFUSED:` in `Addr.fromInt` — no silent machine-address emulation | Goal 0003/0004; MemCheck `int2Addr-refused` |
| `addr2Int#` | target-defined / UNRESOLVED | Loud `REFUSED:` in `Addr.toInt` | same; MemCheck `addr2Int-refused` |
| Pure-profile `Addr#` token arithmetic | target-defined | Deterministic unsigned token ± / rem / compare on opaque longs; not a host pointer | Goal 0011 freeze (Pure Addr); MemCheck `unsigned-*` |
| Cross-profile Addr ops (`nullAddr#` PURE vs NATIVE) | unsupported (fail closed) | Loud `REFUSED:` (not quiet false) — includes `eqAddr#` / `minusAddr#` of native vs `nullAddr#` | Goal 0011 freeze; MemCheck `eq-native-nullAddr-refused`, `minus-native-nullAddr-refused` |
| Cross-segment `minusAddr#` / ordered compares | unsupported (fail closed) | Loud `REFUSED:` across distinct `NativeSegment` owners | MemCheck `minus-cross-segment-refused`, `gt-cross-segment-refused` |
| Cross-segment `eqAddr#` | GHC answer | Total: compare absolute FFM addresses → usually `0#` / false (not REFUSED) | GHC `eqAddr#`; MemCheck `eq-cross-segment-false` |

Positive differential corpus stays off the REFUSED edges (ORACLE-POLICY).
`AddrUnsignedOrdRem` exercises unsigned `gtAddr#`/`remAddr#` on pure tokens only.
