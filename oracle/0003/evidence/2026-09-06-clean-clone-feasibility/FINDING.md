<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004's gate item 3 is not achievable by retiring the H8 row

Goal 0004's pre-execution gate requires `make doctor`, `review-status`,
`resources`, `check` and `ready` to pass **from a clean `master` checkout**.
The H8 record treated one test as what stands in the way. Round 14 showed that
was the first failure rather than the only one. This measures how deep it goes,
because the answer decides whether that gate item is reachable at all.

## Measured

    tracked test modules referencing `.cache/`        22
    of those, named in the Makefile (inside a gate)    5
    files tracked under `.cache/`                      0
    size of `.cache/` on this machine                179 GB

`.cache/` is gitignored and `make clean` is `rm -rf .cache`. So no clone, and
no `make clean` working tree, has any of it.

`native-ghc-recipe` is one of the affected targets and **is** a prerequisite of
`check` — the sixteenth and last one. `native-ghc-provenance` is affected but
is not in `check`.

## What this means for the decision in front of the operator

`handoff/goal-0003/PENDING-OPERATOR-DECISIONS.md` §1 argues H8 matters because
it blocks Goal 0004's gate. That argument now needs qualifying, and the
qualification is already recorded there: retiring or retargeting
`test_real_evidence_passes` removes the FIRST obstacle and not the last.
`check` would then proceed to `native-ghc-recipe` and fail there, on tests that
read a 179 GB untracked tree.

So gate item 3, as written, is not reachable by any decision about the sentinel
row. Reaching it needs one of:

* **Produce `.cache/` on a clean clone.** That is 179 GB of build artifacts on
  this machine. Whether a smaller reproducible subset would do is unmeasured.
* **Retarget the five gated `.cache/`-dependent tests** the way the sentinel
  row would be retargeted — to build what they need into scratch, as
  `test_a_fresh_disabled_run_passes_on_a_clean_checkout` already does.
* **Change what gate item 3 asks for**, e.g. "from a clean checkout WITH the
  documented local caches present". That is a change to a goal's own criteria
  and is explicitly reserved to the operator by the goal file.

## What is NOT claimed

That the five gated tests are wrong. They verify provenance against real build
products, which is the point of them, and the tree deliberately does not track
179 GB. The finding is narrower: **an entry condition written as "passes from a
clean checkout" cannot be met by a repository whose gate reads untracked
artifacts**, and no decision about one sentinel test changes that.

Bound: 22 modules found by grepping for the literal `.cache/`. A module reading
it through a variable would not be counted, so 22 is a floor. Five gated is
exact for those 22 and a floor for the same reason.

## CORRECTION: it is ONE assertion, not a broad surface

The costing above measured the population — 22 modules read `.cache/`, five
gated, 179 GB untracked — and let that stand as the size of the problem. It is
not. Reproduced on a fresh `git clone --local` with no `.cache/` at all:

    the five gated modules      Ran 35 tests
    result                      FAILED (failures=1, skipped=6)
    the single failure          test_original_copy_tree_preserved
                                (tests.provenance.test_stage1_codesign_repair)

Two of the five pass outright without `.cache/`. Two skip rather than fail.
**One assertion fails**, and after H8 it is the only thing keeping
`native-ghc-recipe` — and therefore `check` — red on a clean clone.

So my framing was wrong in the direction that makes the problem look
unsolvable. The 179 GB is local debris from many Goal 0020 captures, not
something a clone needs; the five named modules want at most one 173 MB binary
and 25 KB of headers.

## What that one assertion needs, and why it is still the hard one

`test_original_copy_tree_preserved` asserts a 173,508,272-byte historical
`ghc` exists under `.cache/forensics/9zx9g6p3…` and hashes to
`f1c6474f…`. Verified here: **that store path is not valid in the nix
database**. It has no deriver, and it is not the current bind — the manifest
binds `yvg3dxx4…`. So `nix build .#native-ghc` cannot reproduce it: a current
build is hours under a 4-hour cap and yields a different hash by construction.

Retargeting it to a live codesign of `yvg`'s stage1 binary would check the
MECHANISM on a different binary. Dropping the `is_file` and trusting the
tracked `hashes.json` would drop "the preserved tree still exists". Either is
hollowing rather than the sentinel-twin pattern, where a three-line tracked
program is recompiled in seconds.

## Revised routes

* **The rev43 pair is cheap and honest.** Their skips need 25 KB of headers
  that are byte-identical today between the forensics copy and the bound
  `yvg` oracle. A sentinel-style copy from `yvg`, fail-closed when the oracle
  is absent, keeps the property. That does NOT turn `check` green — they skip
  rather than fail — but it converts a silent skip into real coverage.
* **The codesign assertion is the whole remaining cost**, and it is a
  provenance claim about a specific historical artifact rather than a
  reproducible property. That is the operator's call, and it is a narrower and
  more answerable question than the one this file originally posed.
