<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check of the delegate's matrix

Checked against source at `ce7775e8`, not against the report's prose.

## What was verified, and how

**Anchor uniqueness at current HEAD.** The report was measured on a mirror of
`004ee3d5`, and `features.py` and `cli.py` have both changed since (round 10's
M1, M4 and HIGH repairs). Seven cited anchors were re-counted in the working
tree: R1.1, R1.2, R2.4, R2.5, R2.6, R1.5, R5.2 — each occurs exactly once.
None was invalidated by the repairs.

**Four rows re-run in a mirror of current HEAD**, sentinel products seeded with
`cp -Rp`, `features.py` no-op control SURVIVED first:

    R2.5  unknown_optional.append(key) -> pass          KILLED
    R1.1  if b"\r" in raw: -> if False:                 KILLED
    R2.6  if feat not in SUPPORTED_FEATURES -> if False KILLED
    R1.5  records.append((ln, ())) -> pass              KILLED

All four agree with the report at a tree it did not measure.

**The rule count.** The report claims 24 rules. I first made it 23 by grepping
`^\*\*R\d+\.\d+\*\*`, which misses `R5.1a` — its heading reads
`**R5.1a — SCOPE, and it is a real limit.**`, so the id is not followed
immediately by `**`. The report is right and my check was wrong; 24 stands, and
22/24 covered follows.

## Three defects in the delegate's work, all now corrected in it

1. Five rows were filed SURVIVED carrying `mutation=none`. An unrun row is not
   a survivor. Now relabelled NO-SITE-FOUND, with the distinction stated in the
   report's own verdict table.
2. Its R2.4 anchor was a truncated first line, `        return Verdict(`, which
   occurs three times in `features.py`; `replace(..., 1)` took the magic check
   at L57, so the row scored R1.2 under R2.4's name. The harness now asserts
   uniqueness and refuses the row otherwise, and R2.4 was redone.
3. Its scope was the four `jstg/` modules, so the whole R4 family and R5.1
   looked siteless. They live in `adapter/refuse.py`; those rows are marked
   operator-measured in the report rather than claimed as its own.

## One deviation from its brief, recorded not hidden

It was told to write into its worktree and wrote into the MAIN checkout instead
(`oracle/0003/evidence/2026-09-06-mutation-matrix/`, untracked). No tracked file
was modified — `git status --porcelain=v1 -uno` was empty throughout — so the
deviation is harmless, but it is the kind that stops being harmless the one
time the path collides.

## Standing

Combined with the governor rows in `2026-09-06-governor-mutation-rows/`, no
fail-open mutation of any rule survived on the scored suites. Two rules carry
no fail-open kill: **R4.2**, pinned only as spec text, and **R5.1a**, whose
content is that a v1 reader CANNOT detect the case — there is nothing to
fail open. Neither is a hole; both are stated rather than rounded up.
