# Goal 0002 AC10 — ELEVENTH independent review

Read-only review at `7fb2bfe3`. Verdict: **no CRITICAL, no HIGH** — the first
round in eleven where nothing found flips a pinned verdict. Three MEDIUM and
one LOW, all documentation or scope. The reviewer's own summary: fix them and
"the criterion is defensible".

## Finding 1 — MEDIUM. The discriminator's stated premise was false

`7fb2bfe3`'s comment and commit message claimed GHC always spells a
constructor NAME separately from a TYPE, "a type carries content between the
delimiters". Measured on the overlay, that is false:

    T6.foo :: GHC.Internal.Data.Proxy.Proxy (#,#)

An unsaturated unboxed-tuple tycon prints as its bare name. Reproduced by the
supervisor: `T6` classifies ACCEPT with `forms=[]`.

**The pattern is still right, for a different reason than was claimed.**
`_in_type_position` suppresses the token, and `UNBOXED_CON` only ADDS to a list
`classify_text` scans for the first DENY/unlisted entry, so a spurious match
can never HIDE a refusal. The comment is corrected rather than the regex.
Keeping a right answer with a wrong rationale is how the next repair goes
astray.

## Finding 2 — MEDIUM. Propagation scope was stated absolutely

`propagate_refusal`'s docstring said the refused capability "was then reachable
from an accepted module, which is what the refusal exists to prevent". Its
graph is `identity.MODULES` only. Reproduced:

    module CHeap where
    import GHC.Exts.Heap
    peek1 x = getClosureData x
    -> forms=[]  ACCEPT

`getClosureData` reaches the same info-table and raw-payload state as
`unpackClosure#` — it is the F4 module `17a22896` called "the canonical route"
— and produces zero forms. `boundary.py`'s allowlist is what refuses
`GHC.Exts.Heap` under `backend/`; this function does not and should not claim
to. Scope now recorded in the docstring.

## Finding 3 — MEDIUM. The record UNDERSTATED the tree, in four places

Reverse of the seven prior status defects. It still listed `(#,#)` and AC8 as
open work after both were closed, its history table stopped at round 8 while
the text said "all ten reviews", and the unit count was five commits stale.
All corrected; rounds 9, 10 and 11 now have rows.

## Finding 4 — LOW. Eight of fifteen ALLOW_FORMS entries are unexercised

The exercised set across the seven committed adapter dumps is
`+# +## word2Int# D# I# int2Double# (#,#)`. The five sum forms are provably
unreachable in the classified phase — unarise eliminates them, and
`ac8_rerun` measures `pre=1 post=0`. Inert in the risk direction, but this is
the doctrine the same file states for `getCasts`. They are kept for the
`--header 'Initial STG:'` mode and the reason is now written down.

## What the reviewer cleared

  * **Fail-closed edges**: a 5-tuple `(#,,,,#)` and a 4-way sum
    `(# _| | | #)` both REFUSE `unclassified-stg-form`; a 4-way `Int#` sum
    also emits an unclassified `int2Word#`. All over-refusal.
  * **The corpus-shapes measurement is accurate.** Removing the explicit
    `addr2Int#` from the fixture, unarise STILL emits `int2Addr#`/`addr2Int#`
    for an `Int#`/`Addr#` WordSlot. The "BLOCKED, not merely unwritten" claim
    holds, and `C8Widths.hs` reproduced its four width-only forms exactly.
  * **The AC8 frontend arm was mutation-tested.** Making the Core pass a no-op
    gives "FAILED: frontend Core rewrite absent from STG"; putting `515151` in
    the target itself gives "FAILED: rewrite present without --frontend". It
    demonstrates and it can fail.
  * Per round 10's recommendation it did not re-attack `_in_type_position`,
    and found nothing that sweep would have missed.
