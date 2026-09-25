<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-8 target_defined + R-11 array shrink/pin — evidence

- Branch: `agent/grok/r8-r11-target-array`
- Base: `f533b7c3`
- Authority: `coord/tasks/R-8-R-11-target-array.md` /
  `coord/tasks/REVIEW-2026-09-23-REMEDIATION.md` (R-8, R-11)
- Recorded: 2026-09-26

## R-8 — `primops/target_defined.json`

D5-01..D5-11 left intact. Added:

| id | edge |
|---|---|
| R8-01 | out-of-int size/index (`ArithmeticException` / `toIntExact`) |
| R8-02 | out-of-bounds index |
| R8-03 | negative size |
| R8-04 | OOM / allocation failure |
| R8-05 | sized quot/rem (8/16/32/64) division by zero |

`scripts/generate_primops.py` now requires D5-01..D5-11 present and allows
additional rows (≥11). Regenerated table: `target_defined_count` 12 → **45**.

Gate: `make primops-check` → PASS (see `primops-check.log`).

## R-11 — HsArray / ByteArray

| Obligation | Parent `f533b7c3` | Tip |
|---|---|---|
| shrink refuse grow above logical | ACCEPTED (resurrect) | REFUSED |
| null/zero dropped tail | stale payload retained | nulled / zeroed |
| pin aliases host writes (MM-5) | copy; view stale | `ByteBuffer.wrap` alias |
| pin twice | orphaned second buffer | same array |
| freeze length alias (MM-8) | already shared `Length` on tip parent | retained |
| shared pin (MM-13) | fork on freeze | shared `Pin` |
| migrateFromPin frozen (MM-4) | already guarded on tip parent | retained |
| bounds overflow (MM-12) | already long-end on tip parent | retained + MemCheck |

Parent RED: `parent-red-r11.log` (4 FAILs).
Tip GREEN: `memcheck-green.log` / `memcheck-r11-summary.log` (`mem-cases 231`).

`ByteArrayOps.checkSize` now uses `Math.toIntExact` (R-8 / AR-7 sibling) for
out-of-int sizes → `ArithmeticException`.

## Gates

```
make primops-check          # PASS
java … MemCheck             # mem-cases 231, 0 FAIL
```

## Denylist / scope

No linker/STM. No push. No self-integrate. No D5 row weaken.
Jvm commits: `Goal-0005-Category: none`.
