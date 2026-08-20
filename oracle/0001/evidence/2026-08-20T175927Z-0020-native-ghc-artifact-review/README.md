<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: native GHC artifact bind review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

| Item | Value |
|---|---|
| Valid review | `0020-native-ghc-artifact-review` |
| Subagent | `01a0204e-48b2-78a1-b849-5b3b52c6745c` |
| Base commit | `995f9f99619bad0eda5b7b0fc498371ce5c4e1fa` |
| Isolation | committed worktree at that SHA |
| Coordinator `git rev-parse` | `995f9f99619bad0eda5b7b0fc498371ce5c4e1fa` |

## Coordinator decision

Accept the review. **Do not complete Goal 0020. Do not mark Goal 0001 ready.**

The Nix compiler is hash-bound (src narHash, drv, output NAR, binary
SHA-256). `GIT_COMMIT_ID` is not the only bind. `--info` remains the
placeholder. Remaining highs before completion:

- Oracle runners still default to `.cache/ghc-native/` (F13 host binary).
- No second rebuild / substitution record.
- F20-INDEX-NULL and empty 01-index stamp not waived.

Do not capture `oracle/expected/0001/`. Do not push.
