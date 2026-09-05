# Goal 0002 AC10 — THIRTEENTH independent review

Confirmation review at `63dd6c82`, dispatched to check whether round 12's
findings A-D actually landed and to give a verdict for the current tree.

**Verdict: YES — AC10 can be marked satisfied.** No CRITICAL, no HIGH.

## What it verified

**Round 12 finding A landed.** `refuse.py:559-572` carries the SCOPE block
inside `propagate_refusal`'s docstring — graph is `identity.MODULES` only,
`GHC.Exts.Heap.getClosureData` classifies ACCEPT with zero forms and is
refused by `boundary.py`'s allowlist, and the absolute paragraph above is
explicitly scoped to the corpus case F3 found. **Read from the working tree,
not the diff**, with `git status --porcelain` empty on the file. The no-op
class that produced finding A is not repeated.

**B, C, D landed.** Twelve review directories and the text now agrees; the
measurement anchor is `c64ef381` and was checked truthful (`git show
c64ef381:...test_refuse.py` has 34 `def test_`, same as HEAD); the
discriminator qualification appears in AC-STATUS as it already did in
`refuse.py`.

**The lowering claim in `63dd6c82` is exact.** In `StgToCmm/Prim.hs`:
`Int8ToWord8Op` 1150, `Int64ToWord64Op` 1156, `Word64ToInt64Op` 1157,
`IntToWordOp` 1158, `WordToIntOp` 1159, `IntToAddrOp` 1160, `AddrToIntOp`
1161 — every one `\args -> opNop args`, matching the cited lines. In
`primops.txt.pp`, all seven (318, 643, 697, 844, 953, 2400, 2404) declare
`with code_size = 0`. So the lowering argument cannot separate the four
ALLOW-able forms from the two UNRESOLVED address casts; only the result type
can. Correctly, none were added to `ALLOW_FORMS`.

**Harnesses at HEAD.** refuse 34 / bundle 13 / identity 11 / boundary 8 /
observe 10 = 76, matching AC-STATUS. `rerun_criteria` `arms=15 failed=0`.
`ac4_rerun` three distinct paths to one hash `9917dd52`, control differs.
`ac8_rerun`, `ac8_plugin_rerun`, `ac8_more_plugins_rerun` all PASS.

## Findings, none blocking

  * **MEDIUM — manifest stale at HEAD.** `63dd6c82` added
    `CORPUS-SHAPES-REPORT.md` and edited a FINDINGS.md without a refresh.
    Record integrity only: two evidence documents, no code and no pinned
    artifact, and every determinism harness reproduces. Fixed by `make hashes`.
  * **LOW — the review table was one round short of its own count.** The text
    said twelve rounds; the table ended at `11-3`.
  * **LOW — a stale section** credited the fail-open negative to reviews 7 and
    8 while another section recorded the five-round, 222-token sweep.
    Understated, not contradictory.

All three are corrected in the commit that records this verdict.
