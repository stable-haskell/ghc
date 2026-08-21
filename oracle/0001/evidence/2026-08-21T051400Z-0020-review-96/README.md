<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: 50-commit gate review of 9b7a486

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. No E5 recipe edit. No native GHC
compile. No high finding waived.

| Item | Value |
|---|---|
| Review | `0020-review-96` |
| Subagent | `01a022bd-eb28-7de3-b617-6826f9ab63f5` |
| Base / reviewed snapshot | `9b7a4862eb066e28046fc2869ee3db1144d64d2f` (commit 96) |
| Isolation | dedicated worktree at that SHA |
| Reviewer wall | ~438 s |
| Tag | annotated `review-96` on `9b7a486` |

## Coordinator checks (independent of the reviewer)

- `git rev-parse HEAD` = `9b7a4862eb066e28046fc2869ee3db1144d64d2f`
- `git rev-list --count HEAD` = 96
- `git rev-list --count review-50..HEAD` = 46
- `git rev-parse review-50^{commit}` = `5cc7aa8f7df8136ed9cc4c9cb4cdddba4d6e36b6`
- `make review-status`: last tag `review-50`; 46 commits; planning required
- All 46 post-`review-50` commits authored `Moritz Angermann <moritz@zw3rk.com>`; no Co-authored-by
- `oracle/expected/0001/` absent
- Goal 0001 criteria, `oracle/0001/src/`, `oracle/0001/contract.json` unchanged since `review-50`
- ghc-src pin `2c2ebfa8…` / `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=` matches flake.lock
- cabal-index-state classified `not-used` (null hashes by design)
- Live `nix/native-ghc.nix` SHA-256 `45801ec55f78bce5fcf0d56498e87fe8294ff34f5b8b6d3e101a6f80ce21ba38`
- Live wrapper SHA-256 `c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131`
- Frozen E1 fixture SHA-256 `e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1`
- Farm-build log SHA-256 recomputed `df090b580f6abd2bda985438dc7d0a97e8e33977ec201c8b4594dd3407cf1fcc`
- Farm-rebuild log SHA-256 recomputed `43aa30597ad89314a6cdb25d7864e3978934bc079b3f222b70fafb0338c552f0`
- Failed drvs `7kfih24k` / `wbjzpip6` log hashes match measurements
- No `inject_object_determinism`; no `--with-hc-pkg` override; `THREADS=$NIX_BUILD_CORES`; `enableParallelBuilding = true`
- `make check` and `make ready` passed (53 foundation tests)
- `make native-ghc-recipe` passed (134 tests)
- SHA256SUMS match live recipe files
- No leftover `nix build`; leases empty
- No snapshot-unsafe secret / expected-output leak

## Coordinator decision

Accept the review. Place annotated tag `review-96` on `9b7a486`.

Do **not** waive high findings. They block Goal 0020 completion, not
the counter tag:

- **AC6 / I-063 high:** drv `r92vgm4a` first realization `0khy52gh`
  `bin/ghc` `a4c9d794…` vs `--rebuild` `8f23d3ed…`. `Paths_Cabal.hi`
  RelBin offset 13.
- **Stale manifest high:** `artifacts/native-ghc/manifest.json` still
  names pre-E1 `zj7chm3v` / `7152296f`, not farm `r92vgm4a`.
- **F13 residual high:** unreproducible bind still reports
  `GIT_COMMIT_ID` as identity corroboration.

No snapshot-unsafe critical/high (secrets, expected/0001 capture, pin
substitution, network on recorded `--offline` compiler builds).

## After the tag

Feature work may resume **only** on the reviewed E5 `P-DET-THREADS`
slice (`THREADS=1` and `enableParallelBuilding = false` only). Do not
batch E6–E7. Do not capture `oracle/expected/0001/`, complete Goal
0020, or unblock Goal 0001 in this commit. Do not implement E5 here.
