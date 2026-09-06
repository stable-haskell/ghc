<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check: the sweep is complete, and its key distinction holds

## Class 1 is now a closed population

    module-level constants in 11 production modules      71
    mutated by the first sweep                           30
    mutated by this remainder                            41
    total mutated                                        71 of 71
    fail-OPEN holes found (first sweep, all now closed)   4
    fail-OPEN holes found (remainder)                     0

That is the whole population, not a sample, and it is the first denominator in
this session that reaches its own ceiling. The four holes are re-verified
closed here, each dying in the package that OWNS the constant rather than in a
sibling suite -- `ALLOW_FOREIGN` and `ABSPATH` in adapter, `ALLOWED_GHC_MODULES`
and `SCAN_SUFFIX` in identity.

The eight SURVIVED rows are correctly classified as not fail-open, and the
reasoning is checkable rather than asserted: `SIG_PREFIX` is dead code its own
comment describes as redundant, `ALLOW` is print-only, `DENY_OPTIONAL` is
consulted only when a `runtime/` directory exists and none does. Distinguishing
"survived" from "survived and is a hole" is the judgement this sweep was asked
for and it made it.

## Class 5, and the distinction that matters

    for loops inspected                     109
    loops containing an assertion            54
    candidates (every assert inside a loop)  25
    dismissed, iterator cannot be empty      13
    dismissed on re-read, test-owned data     6
    genuinely emptyable                       6

A false-positive rate of 19 in 25. That number is why the denominator was
asked for: a report of "six findings" without it could equally have meant six
of six or six of six hundred.

Of the six, one is the already-recorded `edges.items()` test. **The other five
pass over an empty collection in isolation and NONE opens a hole in the gate**
-- a sibling test dies in every case.

Verified here on the sharpest of them, which is my own guard. With
`RULE_PHRASES = {}`:

    test_no_phrase_list_is_empty_or_trivial        PASSES in isolation
    test_every_rule_still_states_what_the_code_does PASSES in isolation
    the full four-suite gate                        KILLED
      by test_the_phrase_pins_cover_every_rule_not_already_pinned

So the guard I wrote to catch an emptied phrase table is itself vacuous when
the table is emptied, and the thing that saves it is the sibling I wrote
alongside it. That is worth stating plainly rather than filing as "gate holds":
the pair is sound, either half alone is not, and a future edit that deletes the
sibling would open the hole silently.

## Standing

No new fail-open hole exists in class 1, and no new gate hole in class 5. The
single class-5 gate hole remains the one already awaiting an operator decision.
