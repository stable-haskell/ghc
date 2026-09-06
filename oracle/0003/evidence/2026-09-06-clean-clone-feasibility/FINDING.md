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
