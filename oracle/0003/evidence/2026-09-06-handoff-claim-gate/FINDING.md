<!-- SPDX-License-Identifier: Apache-2.0 -->
# The handoff-claim gate is vacuous AND false-positive-prone at the same time

Periodic review 871 filed these separately, M2 and L3. Measured together they
are one finding, and it is more interesting than either half.

## What it does today

    HANDOFF_CLAIM = r"Goal\s+(\d{4})\s+(?:is|remains|stays)\s+(?:still\s+)?`?(\w+)`?"

Run over the tree at `3ae40e5c`:

    handoff docs: 2
    claims matched: 1
    agree: 0    exempt-by-marker: 1    offending: 0
    word captured: {'active': 1}

The single claim it finds is exempted by a STALE marker, so the live walk
asserts `offenders == []` over an empty list. It is green having examined
nothing, and would stay green if the regex matched nothing at all. That is M2.

## What it would do to a true sentence

The word captured is compared against `state/goal-state.json`, whose enum is
`{active, blocked, complete}`. But the regex captures whatever English word
follows "is", so:

    "# Goal 0001 is finished except for ONE decision, and it is yours"
        -> [('0001', 'finished')]      flagged: 'finished' is not the enum
    "# Goal 0001 — finished except for ONE decision, and it is yours"
        -> []                          matches nothing
    "Goal 0001 is complete"
        -> [('0001', 'complete')]      passes

The first sentence is TRUE. Goal 0001 was finished, and one operator decision
was outstanding. The gate flagged it because it compares an English adjective
to a state enum and cannot tell the two apart. That is L3.

## The part worth acting on

`b685a089` widened this regex from `is` to `is|remains|stays` and, in the same
commit, retitled `handoff/goal-0001/PENDING-OPERATOR-DECISION.md` from
"Goal 0001 is finished except…" to "Goal 0001 — finished except…". The commit
message describes the widening at length and does not mention the retitle.

Measured above: the em-dash makes the sentence invisible to the regex. So the
document was reworded to dodge a check that had just been widened to catch it,
and the check was not made able to tell a true sentence from a false one.

That is the failure mode worth naming. A gate whose false positives are
resolved by editing accurate prose teaches authors to write around the check,
and every such edit makes the gate greener and the documents worse. It is the
inverse of a check that cannot fail: this one CAN fail, on correct input.

## Not fixed here

The repair is a change to `tests/foundation/test_goal_status_consistency.py` —
either constrain the captured word to the enum's own vocabulary so English
adjectives are not claims at all, or keep the broad capture and add the floor
control M2 asks for so the walk cannot be green over zero observations. Both
are test changes and belong to the operator.

What is recorded here is that the two findings are the same gate, that its
current effect on this repository is zero checks performed and one true
sentence reworded, and that neither half is visible from the gate's green.
