<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: P-GHCBOOT-GITENV isolated review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/`, `flake.nix`, and the native
GHC recipe were **not** edited by the proposal commit or by this review.

| Item | Value |
|---|---|
| Valid review | `0020-ghc-boot-git-review` |
| Subagent | `01a0201d-e9fe-7cd1-baa6-f833310cc722` |
| Base commit | `39402fb1b84ab15840270d1080935ae168498496` |
| Isolation | committed worktree at that SHA |
| Coordinator `git rev-parse` | `39402fb1b84ab15840270d1080935ae168498496` |

## Coordinator decision

Accept the review.

- **MAY implement P-GHCBOOT-GITENV** only with the review constraints.
- **MUST interpolate** flake `ghc-src.rev` (or Nix-assert equality with
  `sources/manifest.json`). Do not hand-write an unconstrained rev.
- Export the full 40-character pin. Never empty, never this repo HEAD,
  never a git stub, never `pkgs.git` as the only change.
- Invert only the listed `native-ghc.nix` `GIT_COMMIT_ID` occurrence
  bans. Keep placeholder-only identity fail-closed (F13).
- Do **not** patch Setup.hs, Version.hs, or the GHC Makefile.
- Existing highs **not waived:** F13, F20-INDEX-NULL, empty 01-index.

Do **not** implement in this commit. The next write is the constrained
env export, inverted tests, then one offline native-ghc. No
`oracle/expected/0001/`.
