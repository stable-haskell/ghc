<!-- SPDX-License-Identifier: Apache-2.0 -->
# review-646 reserved at 45 commits since `review-596`

`AGENTS.md` rule 5: reserve at 45 commits since the last `review-*` tag; at 50,
feature work stops. This reservation is placed **before** activating Goal 0001,
so the review is not taken mid-spike.

## Window

`review-596` → this commit. The window covers the whole Goal 0020 endgame:
the Phase 0 AC6-instrument work, the C3-HOST-LINK slice, its **negative**
delete-and-rebuild, the C3-HOST-ALL route, three realizations and two clean
pairs, the manifest rebind, and the Goal 0020 completion.

## What the review should attack

This window's defects were overwhelmingly **enforcement gaps, not code**, so a
reviewer should weight that:

1. **Green gates that did not mean what they looked like.** Four instances:
   `make check` passing without running the new tests; a background exit code
   taken from `tail` rather than the command; a `skipUnless` regression guard
   that could never fail; and `check`/`ready` reported green from runs that
   predated the commit under test. Look for a fifth.
2. **Snapshot pins.** Three classes were found and generalised (helper SHA
   pins, the review-346 tamper guard, the 0001/0020 lifecycle guards). The
   shape recurs: guards written as "state is exactly X" rather than "X holds
   because Y". Sweep for more.
3. **Records that outran their evidence.** The `Build.o` measurement existed
   only in conversation while three documents cited it; the manifest bound two
   derivations at once with the verifier checking neither. Audit for claims
   whose only source is a summary.
4. **Two retracted root causes.** Link order and the `255000Z` `--check`
   reclassification were both declared and withdrawn. Check whether anything
   still rests on either.
5. **H9 discipline.** Two clean pairs bound a flip rate; they do not establish
   zero. Verify no artifact in this window states or implies otherwise.

## Carry-forwards

Root 2's mechanism (OPEN); Root 1 and the link-order `sortOn` fix unfiled
upstream; the AC6 NAR clause; H7 `ghc-iserv` `-I` leak; `-unit`/`--backpack`
latent exclusion; the unexplained 6673/3258/2913 s wall-time spread; no
peak-RSS/process records for the three realizations.

Feature work may continue until 50 commits. The review must complete before
then.
