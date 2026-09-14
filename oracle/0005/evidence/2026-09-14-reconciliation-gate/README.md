<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 reconciliation gate, 2026-09-14

Recorded before activation, at `b7e1f7f3` on `master` (tracked tree clean;
pre-existing untracked files under `agent-scratch/goal-0001/` and
`oracle/0003/evidence/2026-09-06-ac10-review-1[345]/` only).

## Step 1 — reading

AGENTS.md, GROK_HANDOFF.md, ADRs 0010–0012 (the route this goal widens),
docs/testing/ORACLE-POLICY.md, docs/testing/GOAL-0004-FREEZE.md, the Goal 0022
completion record, the Goal 0021 and Goal 0004 acceptance status files, and
this goal's file and prompt.

## Step 2 — prerequisites

| Goal | `state/goal-state.json` | completion commit | ancestor of `b7e1f7f3` |
|---|---|---|---|
| 0002 | complete | `5336d6a4` | yes |
| 0003 | complete | `e3b741e2` | yes |
| 0004 | complete | `7d0d5362` | yes |
| 0021 | complete | `270c2ba7` | yes |
| 0022 | complete | `7751e09d` | yes |

Artifact hashes: the completion records of Goals 0002, 0003 and 0004 cite
commits and file paths, not SHA-256 digests (no 64-digit hex string occurs in
`oracle/0002/evidence/2026-09-06-completion/COMPLETION-RECORD.md`,
`oracle/0003/AC-STATUS.md` or `oracle/0004/AC-STATUS.md`). Every tracked file,
evidence included, is checked against
`MANIFEST.json` by `make validate`, which is part of `make check` and passed at
`b7e1f7f3`. Spot check of a record's own claim: Goal 0021's
`oracle/0021/evidence/2026-09-10-completion-gate/ready.log` has SHA-256
`00f2276df124ab3e4b69a4c39a0af0f50999205e6947b0fb92fd5440888a0668`, as its
AC-STATUS row 9 states, and `ready.exit` is 0. Goal 0022's recorded JAR hashes
match the JARs `make ready` rebuilt at `b7e1f7f3` (no commit touches `jvm/`
since `2479aa08`): runtime
`31dc402531510815c591cac906ad5974bf240374907225bd64758900f10e10e0`, compiler
`aea3a108373e14bfe7737597384f3930d4a0495f6e0400a62d6f5f37473d4370`.

## Step 3 — gates from the clean checkout

| Command | Exit | Note |
|---|---|---|
| `make doctor` | 0 | |
| `make review-status` | 0 | 11 commits since `review-1222`; not due |
| `make resources` | 0 | 852.6 GiB free |
| `make check` | 0 | at `b7e1f7f3`, the gate of that commit |
| `make ready` | 0 | 608.24 s wall, 1,159,839,744 B peak RSS; "ready: scaffold gates and spike gates passed"; 0 unittest FAILED/FAIL/ERROR lines; `ready.log` SHA-256 `c30b96d3630ff157b669fd325def85c4167abecd84772643b7edf99aa5337827` |

`ready.log` (standard output), `ready.exit`, `ready.head` and
`ready-summary.txt` are kept beside this file. `ready-summary.txt` holds the
`time -l` totals and every unittest summary line from the run's standard
error; that 362 KB stream itself is not kept. Goal 0021's declared mode-1
failure did not fire in this run; one clean run is a sample, not a bound.

## Step 4 — periodic review

Not due: 11 of 50.

## Steps 5–7

Interface map and freeze: committed separately, after a fresh read-only
review of their drafts. Activation follows in its own commit.
