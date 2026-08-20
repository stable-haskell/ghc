<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: cabal-install-317 provenance review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was **not**
edited in this commit. No native GHC build.

| Item | Value |
|---|---|
| Run | `0020-cabal-317-review` |
| Subagent | `01a01f6b-63a7-76f3-8135-7ca92d26d592` |
| Report SHA-256 | `75d7fdd6f82ac2cf92a99f87e2d920cd8691836576ffce57da75f86c5e2d194e` |
| Base commit | `c2f93fb967f0b2eaec7d065d86df61a4a5c7320c` |

## Governor re-check (reviewer had no exec)

After the review returned, the governor re-ran
`python3 scripts/verify_cabal_install_317.py` on master `c2f93fb`.
Exit 0. `oracle/expected/0001/` is absent. `nix/native-ghc.nix` diff
against that commit is empty.

## Coordinator decision

Accept the review.

- **No critical or high finding.**
- **F20-ALEX-1 closed:** `exe:alex` / `exe:hsc2hs` were filtered from
  the built plan; first unit was `lib:Cabal-syntax`.
- **F20-317-VERIFY-1 medium (accepted, not blocking recipe edit):**
  `verify_cabal_install_317.py` does not re-check `flake.lock` or live
  drv src. The Nix drv/output/binary hashes in the committed manifest
  remain the bind.
- **F20-ALEX-4 residual medium (accepted, not blocking recipe edit):**
  `getDataDir` log hits are Cabal-3.10 Paths deprecation warnings.
- **Low findings** (SHAREPLAN, LABEL, PLANVER, ALEXLEX) do not block
  the next write.

The governor **may** edit `nix/native-ghc.nix` and the flake
`callPackage` site so Makefile CABAL is the flake
`cabal-install-317` package. Do **not** hardcode the Darwin store
path `/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1`.
Do not patch the stable-ghc Makefile. Do not start a native GHC
compile in the review commit. Commit inverted native-ghc recipe tests
before any compiler build. Goal 0020 stays incomplete until the
oracle compiler is hash-bound.
