<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.20 RC-9 / RC-10 failing-first (parent `5e73923e`)

Recorded for L20-6. Parent RTS at `5e73923e`; tip `SelfCheck.java` from
`9cc7ae93` (before L20-2 repair). Method: compile parent `jvm/rts/src` with tip
test harness, run `ghcjvm.rts.SelfCheck`.

## Observed failures (parent RTS)

```
FAIL linker: unknown representation is refused (RC-9): rte: java.lang.IllegalArgumentException: representation NOT-A-REP
FAIL linker: malformed static word is refused (RC-9): rte: java.lang.NumberFormatException: For input string: "not-a-number"
FAIL linker: static_def with unknown constructor is refused (RC-9): linked
FAIL linker: module class outside unit/module namespace is refused (RC-16): linked
FAIL linker: deep module import chain does not overflow (RC-10): soe
```

Then the exit-contract check crashed: RC-9 escape reached an uncaught
`IllegalArgumentException` from `Main.run` (exit 1), so the harness did not
finish the remaining lines.

Source: independent review at
`oracle/0000/evidence/2026-09-22-w1.20-independent-review/REVIEW.md` (L20-6),
scratchpad probe `w120-parent/` against parent `5e73923e`.
