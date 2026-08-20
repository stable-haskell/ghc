<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: cabal-install 3.17.0.1 bootstrap failure review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was not edited.
No second Cabal-tool compile. No native GHC build.

| Item | Value |
|---|---|
| Run | `0020-cabal-317-fail-review` |
| Subagent | `01a01f36-e25c-7f50-bf2a-376170eb7dbb` |
| Report SHA-256 | `afc077d3fbe9981dff8a3e09ccbf0408aa98936900be8fd3a3d4fb7c1ba5a68e` |
| Base commit | `8dffcfbb4e667b5fbe50a57a4e9de3d4bab1db7d` |

## Coordinator decision

Accept the review.

- **Class:** implementation defect, not infrastructure.
- Offline hashed `--bootstrap-sources` path held.
- Failure is alex-3.5.3.0 `Paths_alex` missing `getDataDir` under GHC 9.8.4 Cabal 3.10 Setup.
- A second unstructured `nix build .#cabal-install-317` is **forbidden** until a narrowed experiment is committed.
- Smallest next experiment (not this commit): inspect hashed alex-3.5.3.0 autogen `Paths_alex.hs` from Setup configure only — not a full tool compile and not a GHC Makefile patch.

Do not capture `oracle/expected/0001/`. Do not unblock Goal 0001.
