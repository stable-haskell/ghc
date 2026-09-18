<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005: the gate on a detached clean checkout of the signing pin

- **Date:** 2026-09-18
- **Pin:** `a1fe744e`, Goal 0005's signing pin
- **Host:** aarch64-darwin, the pinned dev shell (`nix develop --impure --offline`)

## Question

Does the gate pass on a fresh clone whose only outside state is the Nix store,
and in particular do Goal 0005's own suites?

## Method

```sh
git clone --no-local REPO clone && git -C clone checkout --detach a1fe744e
cd clone    # git status --short: 0 entries; no .cache, .build, .gcroots,
            # .worktrees, .gate-run, .agent-runs or .claude; 0 tracked symlinks
timeout 7200 nix develop --impure --offline -c make check-report
```

The clone sat outside the repository. `make check-report` runs every target of
`make check` independently and reports each, so one failure does not hide the
targets after it. It was launched detached from the agent harness. It started at
2026-09-18T02:59:39Z and exited 2 at 03:18:43Z: 1,143.48 s wall, 1,138.70 s
user, largest single process 422,920,192 bytes resident. No GHC was built: the
frontend derivation and the oracle were already in the store.

## Result

`check-report: 19/21 passed, 2 failed` (`check-report.log`, exit
`check-report.exit`).

Goal 0005's own suites all pass on the clean checkout:

| Target | Result | Log |
|---|---|---|
| `goal0005-tests` | 202 tests, `OK` | `goal0005-tests.log` |
| `e2e` | 55 tests, `OK` | `e2e.log` |
| `jstg2-tests` | 64 tests, `OK` | `jstg2-tests.log` |

The two failing targets belong to other goals, and each failing test reads a
file that git does not carry:

| Target | Failing test | What it reads |
|---|---|---|
| `adapter-tests` | `patches/ghc/sentinel/test_observe.py` `test_real_evidence_passes` (1 of 18 in that suite) | `patches/ghc/sentinel/build/Sentinel.o` and `.hi`, ignored by that directory's `.gitignore` (`/build/`) |
| `native-ghc-recipe` | `test_cabal_placeholder_residual_114500Z` `test_boundary_check_candidate_preservation_recorded` | `.cache/forensics/rev49-104500Z/…` |
| `native-ghc-recipe` | `test_stage1_codesign_repair` `test_original_copy_tree_preserved` | `.cache/forensics/9zx9g6p3…-ghc-jvm-native-oracle-9.14/…` |
| `native-ghc-recipe` | `test_optp_stage2_rev49_t1b_bootstrap_unique_fix_surface_020000Z` `test_nondet_pair_hub_shas_match_classification` | `oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.o`, ignored by the root `.gitignore` (`*.o`) |

`native-ghc-recipe` ran 632 tests with 3 failures and 7 skips. `adapter-tests`
stops at the first failing directory, so its `patches/ghc/jstg` suite did not
run in the clone; its `adapter` (76) and `identity` (31) suites passed. All four
tests pass in the main tree, where those files exist: in `make ready` at the
same pin, the sentinel suite ran its 18 tests `OK` and each of the three
provenance tests printed `ok`
(`oracle/0005/evidence/2026-09-18-completion-gate/ready.log`).

## Controls

The cause above is measured, not inferred, by running only the four tests in
the clone, three ways:

1. **As cloned:** 1 failure in the sentinel test and 3 in the three provenance
   modules. This reproduces the result.
2. **With the untracked files supplied:** the two `.cache/forensics`
   directories linked in from the main tree, and both `Hub.o` files and the
   sentinel's `build/` copied in. The three provenance modules pass (`OK`). The
   sentinel test **still fails**, with "build products inconsistent with the
   recorded run: Sentinel.o (postdates recorded exit)".
3. **With the sentinel products copied with their original times**
   (`cp -Rp`): the sentinel test passes (`OK`). `observe.check_disabled`
   refuses a build product whose mtime is later than the tracked
   `observed/disabled.exit`, and a checkout stamps that file with the checkout
   time. So that test needs the ignored products **and** file times no later
   than the checkout.

These files and tests predate Goal 0005, and none of them is a Goal 0005 path.
Changing a test to carry or skip what it reads is an existing-test change and
is the operator's decision; this goal records the result and changes nothing.

## Limits

- One host. The Nix store already held the frontend derivation and the oracle;
  a store without them would need network access or a GHC build.
- The two failing targets were not re-run in full with the files supplied; the
  controls ran the four failing tests only.
