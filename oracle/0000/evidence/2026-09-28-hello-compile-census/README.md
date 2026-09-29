<!-- SPDX-License-Identifier: Apache-2.0 -->
# HELLO compile census (merged tree 534dc34a, post-X0b)

Per-doc JVM compile over the 207 XB-4 closure docs + Hello Main
(`tests/h0/HelloBytes.hs`, exported `-O1` on the merged tree):
`compile-per-doc.log` (208 sections, 8818 refusal lines). 457 s wall,
host load 106 → 50. `ranked-genuine.md` holds all 449 genuine reasons
(xmod artifact excluded).

## Outcomes

- 165/208 rc=0 (jar written — rc=0 does NOT mean refusal-free:
  per-binding refusals are recorded and the jar still emits; Hello
  Main itself is rc=0 with 3 xmod refusals).
- 20 rc=1: NPE `Map.get→null→intValue()` in `DirectMethodBuilder`,
  all via `Codegen.functionVal(:1166)` — ONE crash site.
- 23 rc=3: 20× `constructor {… void# …} has no descriptor`, 2× class
  emission `Code length … outside the allowed range in <init>`
  (Classes 155911, Ix 66047), 1× representation mismatch
  (`Show.$wintToDigit`: callee `[lifted]`, caller `[word]`).

## Ranked genuine refusals (top; xmod 7291 lines excluded)

| # | Reason | Docs |
|---|---|---|
| 1 | primop `dataToTagSmall#` | 30 |
| 2 | primop `plusAddr#` | 25 |
| 3 | primop `tagToEnum#` | 24 |
| 4 | primop `noDuplicate#` | 19 |
| 5 | primop `readWideCharOffAddr#` | 11 |
| 6 | primop `eqAddr#` | 9 |
| 7 | primop `atomicModifyMutVar2#` | 8 |
| 8 | primop `clz#` / `popCnt#` | 7 |
| 9 | primop `atomicSwapMutVar#` / `mutableByteArrayContents#` / `writeWord8OffAddr#` | 6 |
| 10 | primop `dataToTagLarge#` / `readWord32OffAddr#` / `touch#` / `writeWideCharOffAddr#` | 5 |

dataToTag family total: 35 (30+5) — DATATAG (in flight: fix tip +
DT-4) is confirmed the top integration. Class totals: primop 168,
foreign 130 (top `__word_encodeDouble` 4), primcall 15 (top
`stg_cloneMyStackzh` 2), other 136 singletons.

## Link census: BLOCKED (toolchain, with evidence)

`--link-only` needs one jar per unit. Single-doc jars built for the
165 clean docs, but multi-doc combined compiles crash on
cross-doc interaction (docs clean in isolation):

- 164-doc set: rc=1, same NPE site (`functionVal:1166`).
- A 41-doc subset: rc=3, `void# has no descriptor` (neither 20- nor
  21-half fails alone; 12 void#-users + Prim also passes — needs a
  wider interaction).
- 61-doc Main-closure subset: rc=3, `realWorld# has no descriptor`
  (17 referrers; core link-path modules among them).

Root cause class (all three): codegen attempts emission for a use
that only resolves in combination (missing unboxed-constructor
descriptor / null map entry) and fatals instead of refusing.
Bisect logs: `/tmp/bisect-*.log` (kept outside the repo);
`link-closures.log` (unit-mismatch lesson: Main is unit `main`,
closure is `ghc-internal` — separate jars) and
`closure-combined.log` (the `realWorld#` crash) are committed here.

## Dispatch consequences (governor proposal)

1. Unblocking WP (highest priority, needs a free slot): fail-closed
   codegen for descriptor-less unboxed constructors (`void#`,
   `realWorld#`, audit the rest) + the `functionVal:1166` NPE site —
   refuse with a reason instead of fataling. Unblocks the link census
   and every multi-module program. Minimal repros: the sets above.
2. Primop families in census order under the old Spec block per D13
   with the interim count-pin rule (each row-adding WP moves pins
   exactly in a labelled commit): dataToTag is already in flight;
   next `plusAddr#` (25), `tagToEnum#` (24), `noDuplicate#` (19).
3. The 2 `Code length` fatals (static `<init>` >64KB) and the 1
   representation mismatch are separate small WPs after (1).
