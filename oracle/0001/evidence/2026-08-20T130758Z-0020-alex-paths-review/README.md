<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: P-ALEX-TOOL review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/cabal-install-317.nix` and
`nix/native-ghc.nix` were **not** edited. No Cabal-tool retry. No
native GHC build.

| Item | Value |
|---|---|
| Run | `0020-alex-paths-review` |
| Subagent | `01a01f43-e854-7790-aa25-823a488e72b3` |
| Report SHA-256 | `5b7056a59517def8c3a8ffdfbefd45ee135ab6a7d5842d0cae2c1d2701ac5a6a` |
| Base commit | `3813803185265dbbb0db0a9d61c1d3b51b779b67` |

## Coordinator decision

Accept the review and accept **P-ALEX-TOOL** as the next write slice,
with these constraints:

- **F20-ALEX-1 high (accepted):** adding PATH alex without skipping
  `exe:alex` in the bootstrap plan would repeat GHC-61689. The
  implementation must filter `exe:alex` and `exe:hsc2hs` (or
  equivalent), not only add `nativeBuildInputs`.
- **F20-ALEX-2/3 medium:** record flake-locked `pkgs.alex` numeric
  version in the implementation commit. CI alex-3.5.4.2 is
  corroboration, not a bind.
- **F20-ALEX-4 medium:** P-ALEX-TOOL is the smallest next change for
  the known first-unit failure, not a proof that no later plan unit
  imports `getDataDir`.

Do not patch generated `Paths_alex.hs` or upstream source. Do not
retry the unmodified derivation. The next permitted write (not this
commit) implements P-ALEX-TOOL plus inverted tests, then at most one
supervised `nix build .#cabal-install-317 --offline`.
