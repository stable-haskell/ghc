<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.13-r4-fix BD-1 / BD-5

Parent tip: `5d5fa556` (not integrated).
Authority: `coord/verdicts/W1.13-r4-5d5fa556.md`.
BD-2 waived by operator for this WP.

## BD-1

Five symmetric patches added:
- word64-be-sym, int-be-sym, word-be-sym, int-width-4-sym, word-width-4-sym

`make conformance-mutation-check FEATURE=bytearray`: **26 mutants RED-ok**
(all DIFFERENT + exit=1). Log: `conformance-mutation-check.log`.

## BD-5

`conformance/mutants/bytearray/MIN` = **26** (committed patch count).
