<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: 50-commit gate review of 5cc7aa8

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No derivation edit. No native GHC
compile. No high finding waived.

| Item | Value |
|---|---|
| Review | `0020-review-50` |
| Subagent | `01a01fba-f311-7380-b930-7b3a10c9b002` |
| Base / reviewed snapshot | `5cc7aa8f7df8136ed9cc4c9cb4cdddba4d6e36b6` (commit 50) |
| Isolation | dedicated worktree at that SHA |
| Reviewer wall | ~536 s |
| Tag | annotated `review-50` on `5cc7aa8` |

## Coordinator checks (independent of the reviewer)

- `git rev-parse HEAD` = `5cc7aa8f7df8136ed9cc4c9cb4cdddba4d6e36b6`
- `git rev-list --count HEAD` = 50
- `git tag -l 'review-*'` empty before this record
- `make review-status` exited `REVIEW REQUIRED: stop feature work`
- Happy-failure log SHA-256 recomputed:
  `d5786a081d9224c178f8ce7e0db5cf1eb3f66c0e4a394b834cb26e7a9f9a965c`
- `sources/manifest.json` SHA-256
  `9183379479166a5cecadd4be13f4828fc87a89535657e9f8db3d58534022b549`
- All 50 commits authored `Moritz Angermann <moritz@zw3rk.com>`
- `oracle/expected/0001/` absent
- `nix/native-ghc.nix` has no `GIT_COMMIT_ID`
- Flake pins match `sources/manifest.json` for ghc-src and cabal-src
- 68 foundation/provenance tests passed (coordinator rerun)

## Coordinator decision

Accept the review. Place annotated tag `review-50` on `5cc7aa8`.

Do **not** waive high findings. They block Goal 0020 completion, not
the counter tag:

- **F13 high:** no `artifacts/native-ghc/` binary bind.
- **F20-HAPPY-1 high:** stage1 unknown `build:ghc:happy:exe.happy`.
- **F20-HPC-1 residual high:** empty `01-index` is not a Hackage bind;
  CI happy-2.1.7 / alex-3.5.4.0 vs stage2 happy-2.1.5 / alex-3.5.2.0
  is decision-needed.
- **F20-INDEX-NULL high:** `cabal-index-state` hashes remain null.

No snapshot-unsafe critical/high (secrets, expected/0001 capture, pin
substitution, network on recorded `--offline` compiler builds).

## After the tag

Feature work may resume **only** on a reviewed happy/alex/offline-solver
plan. Do not start another compiler build, capture `oracle/expected/0001/`,
complete Goal 0020, or unblock Goal 0001 in this commit.
