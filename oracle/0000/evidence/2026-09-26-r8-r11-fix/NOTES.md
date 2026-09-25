<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-8/R-11 fix tip — evidence

- Branch: `agent/grok/r8-r11-fix`
- Base (parent tip, frozen): `f2f054d6` (do not move)
- Authority: `coord/tasks/R-8-R-11-FIX.md` /
  `coord/verdicts/R-8-R-11-f2f054d6.md` (IWFU after fix tip)
- Recorded: 2026-09-26

## TA closure

| Id | Closure |
|---|---|
| TA-1 | Second `pin()` uses `duplicate().order(NATIVE_ORDER)`; `r11-ba-pin-order-native` + `ta-pin-probe.log` |
| TA-2 | `pin()` returns direct/`isNative` true; Haskell R/W route to pinned native; `migrateFromPin` copies back; frozen unpinned `pin()` is ephemeral (no shared Pin mutate) — `r11-ba-pin-native`, `r11-frozen-pin-no-shared-mutate` |
| TA-3 | R8-01..05 name `outcome` + `tests`; R8-04 `tested:false` (OOM not tested); neg-size family IAE vs IOBE recorded; quot/rem div0 in `r8-05-sized-quot-rem-div0` |
| TA-4 | Generator marks `target_defined` only on non-vector rows; Vec*ByteArrayOp `target_defined=false`; count 45→42 |
| TA-6 | `HsArray.rawSlot` removed; MemCheck reflects `payload`; duplicate `r11-freeze-shrink-alias` dropped (MM-8 covered by `endianBounds` `freeze-shrink-alias`) |

## Follow-ups left open (named)

TA-5 generator edit record / D5 content guard; TA-7 stale pin limit after shrink; TA-8 commit split / parent-RED probe source.

## Shrink / MM-13

Parent R-11 shrink refuse-grow + null/zero tail and MM-13 shared unpin stay green
(`r11-arr-*`, `r11-ba-*`, `r11-unpin-shared`).

## Gates

```
make primops-check   # PASS (see primops-check.log)
java … MemCheck      # mem-cases 241 (memcheck-green.log)
```

## Probe

`ta-pin-probe.log`: isNative=true; both pin views LITTLE_ENDIAN; frozen pin does not set isPinned.

## Denylist

No push. No self-INTEGRATE of parent. Parent tip `f2f054d6` unchanged.
Jvm commits: `Goal-0005-Category: none`.
