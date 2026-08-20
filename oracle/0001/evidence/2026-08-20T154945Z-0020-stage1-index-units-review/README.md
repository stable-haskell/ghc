<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: P-STAGE1-INDEX-UNITS isolated review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/`, `flake.nix`, and the Makefile
were **not** edited by the proposal commit or by this review.

| Item | Value |
|---|---|
| Valid review | `0020-stage1-index-units-review` |
| Subagent | `01a01fd3-3294-7382-84e1-dc837088690a` |
| Base commit | `ae6a0d49f9297d2e0b9f66bc323442c96fb2bf14` |
| Isolation | committed worktree at that SHA |
| Coordinator `git rev-parse` | `ae6a0d49f9297d2e0b9f66bc323442c96fb2bf14` |

## Coordinator decision

Accept the review.

- **No new high finding** forbids implementing P-STAGE1-INDEX-UNITS after
  a documented Hackage FOD prefetch that **matches** `matrix.json`.
- **F20-IDX-HASH medium (accepted):** host-cache hashes are the next FOD
  requirement, not a verified FOD. Prefetch from Hackage URLs; stop on
  mismatch.
- **F20-IDX-STAGE2MIX medium (accepted):** do not inject stage2
  happy-2.1.5 / alex-3.5.2.0 into stage1.
- Existing highs **not waived:** F13, F20-HAPPY-1, F20-INDEX-NULL,
  F20-HPC-1b.

Do **not** implement in this commit. The next write is the FOD prefetch
plus stage1 packages: injection of happy-2.1.7, happy-lib-2.1.7, and
alex-3.5.4.0, keeping hpc injection and the empty `01-index` stamp.
One offline native-ghc after that. No `oracle/expected/0001/`.
