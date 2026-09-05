# Goal 0002 AC10 — TWELFTH independent review

Read-only review at `c64ef381`, dispatched to check whether that commit
genuinely closed round 11's three findings.

**Verdict: AC10 CAN BE MARKED SATISFIED.** No CRITICAL, no HIGH. Four defects,
all in the record or in comments; none changes classifier behaviour.

## Finding A — MEDIUM. Round 11's finding-2 fix was a NO-OP

`propagate_refusal`'s docstring was byte-identical to `7fb2bfe3`. The sentence
round 11 flagged as absolute — "The refused capability was then reachable from
an accepted module, which is what the refusal exists to prevent" — was still
there, unqualified.

**Three places asserted the fix**: `c64ef381`'s commit message, round 11's filed
FINDINGS.md ("Scope now recorded in the docstring"), and AC-STATUS row `11-2`.
The `replace` anchor had not matched and nothing checked.

Confirmed by the supervisor before repair: the scope text appeared **zero**
times. This is the third no-op repair shipped-as-done in this tree, after
round 9's finding 1 and the `lstrip` claim. Now applied and verified present.

## Finding B — MEDIUM. Ninth status miscount

"All **ten** reviews are filed verbatim" / "**Ten** rounds" while eleven
directories existed and the table already carried `11-1`…`11-3`. Round 11's
finding 3 named this exact sentence; the repair added the rows and left the
sentence.

## Finding C — MEDIUM. The measurement anchor named a commit where the numbers are false

"Measured at `3a438c54`: 76 unit tests (refuse 34…)" — at that commit
`test_refuse.py` had **28** tests; 34 is HEAD's figure, after two later
commits. The file's own preamble promises numbers measured at the time of
writing. Anchor corrected to `c64ef381`.

## Finding D — LOW. The disproved rationale survived in a second place

AC-STATUS still stated the discriminator as self-sufficient — "GHC prints a
constructor NAME as commas/bars with no content" — the premise round 11
disproved with `Proxy (#,#)`. `refuse.py` had been corrected; the status file
had not. Both now carry the real reason.

## What the reviewer verified

**The corrected rationale is TRUE.** `forms_in_dump` runs `PRIMOP_TOKEN` and
`UNBOXED_CON` as two independent `finditer` passes over the same string,
appending and sorting by offset: neither consumes text for the other and no
match is ever removed. `classify_text` iterates the whole list and returns at
the first DENY/unlisted entry, so an inserted entry can change WHICH refusal is
reported, never WHETHER one occurs. Measured exhaustively: every `ALLOW_FORMS`
entry inserted at every position of every form-list up to length 3 over
{allowed, deny, bogus} — **insertions that hid a refusal: 0**. With
`Proxy (#,#) [a b]` in type position the token is suppressed and the
`unpackClosure#` REFUSE still fires.

**The boundary division is real**: `boundary.py:54-56` is what denies
`GHC.Exts.Heap`/`getClosureData`.

**All recorded values reproduce**: refuse 34 / bundle 13 / identity 11 /
boundary 8 / observe 10 = 76; `rerun_criteria` 15/15; `ac4_rerun` three paths
to one hash `9917dd52` with the control differing; `ac8_rerun` PASS;
`ac8_plugin_rerun` `424242#` True/False; `ac8_more_plugins_rerun` `515151#`
True/False. The committed `emit/` regenerated into scratch is **byte-identical**
— no repeat of round 9's stale-artifact finding.

Per instruction it did not re-attack fail-open, the corpus-shapes measurement,
or the AC8 arms, all settled in earlier rounds.

## The reviewer's closing instruction, followed

> Do not close it by asserting the round-12 fixes the way `c64ef381` asserted
> finding 2 — apply A–D and re-read the file.

Each of A, B, C and D was applied and then grepped back out of the tree to
confirm it is present, rather than trusted because the edit ran.
