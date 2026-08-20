<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0020 provenance review after two failed Nix builds

Read-only review of `bf68e72`. Goal 0020 stays **active**. Goal 0001
stays **blocked**. No `oracle/expected/0001/`. No third unstructured
`nix build .#native-ghc`.

| Item | Value |
|---|---|
| Run | `0020-prov-review` |
| Subagent | `01a01ef3-b2b4-7872-9f4b-bdf4d83524d0` |
| Report SHA-256 | `e5436dd13fa8a943780dc81185f3c1d9a9898b8424a1135763c281e2f2ae1ec1` |

## Coordinator decision

Accept the review.

- **F20-1 critical:** SRP rewriter does not match `subdir: Cabal` on
  the same line. Cabal still saw `type: git`.
- **F20-2 high:** Do not add `git` to the Nix sandbox.
- **F20-5 high:** `GIT_COMMIT_ID` env is labeling, not proof.
- Hashed Hackage tarballs are a sound pin of the 31 stage\* sdists,
  not of cabal-install’s dependency closure.

Next narrowed work (not a third `make all`): fixture tests and a
parser that fails closed on leftover git SRPs; then pin cabal-install’s
offline closure before another compiler build.
