<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-8/R-11 fix tip #2 — evidence

- Branch: `agent/grok/r8-r11-fix`
- Base (prior fix tip): `b463d3aa` on parent `f2f054d6` (parent unmoved)
- Authority: `coord/tasks/R-8-R-11-FIX2.md` /
  `coord/verdicts/R-8-R-11-FIX-b463d3aa.md` (NOT CONFIRMED) /
  `coord/reviews/R-8-R-11-FIX-b463d3aa-DELTA.md` (TB-*)
- Recorded: 2026-09-26

## TB closure

| Id | Closure |
|---|---|
| TB-1 | Re-cut `compare-signed.patch` onto `load8`; same signed-byte mutation; shared tool RED (`DIFFERENT=2 RED-ok`); full bytearray set 26/26 RED-ok |
| TB-2 | `unpin()` copies native view back before drop; `r11-unpin-keeps-writes`, `r11-migrate-then-unpin` |
| TB-3 | In-place resize after shrink+pin reallocates/widens native view; `r11-shrink-pin-grow-*`, `r11-pin-resize-within-cap` |
| TB-4 | `CompilerAbiCheck.sizedQuotRemDiv0` emit+run sized quot/rem /0; JSON cites it |
| TB-6 | Dropped always-pass `r8-04-oom-not-tested`; R8-04 stays `"tested": false` |
| TB-5 | LOW left open (frozen pinned-no-view ephemeral pin) |

## Gates

```
make primops-check                       # PASS
java … MemCheck                          # mem-cases 245
java … CompilerAbiCheck                  # R8-05 emit+run ok
make conformance-mutation-check FEATURE=bytearray  # 26 mutants RED-ok
make ready                               # see make-ready.log
```

## Denylist

No push. No self-integrate. Parent tip `f2f054d6` unchanged.
Jvm commits: `Goal-0005-Category: none`.
