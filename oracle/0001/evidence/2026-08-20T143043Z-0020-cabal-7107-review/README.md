<!-- SPDX-License-Identifier: Apache-2.0 -->
# Coordinator decision: P-HPC-INDEX isolated review

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/` and `flake.nix` were **not**
edited. No native GHC compile.

| Item | Value |
|---|---|
| Valid review | `0020-cabal-7107-review` |
| Subagent | `01a01f94-d96a-7881-93fb-90a11a2e27c5` |
| Base commit | `0a981bd181037f923417828dccf059927867d7c5` |
| Worktree | `.worktrees/0020-cabal-7107-review` |
| Isolation | committed worktree at that SHA |
| Report SHA-256 | `e37962c5201c44826dbb46341ad24401d0afd7e0e74881c91a56f9ed083fb521` |
| Invalidated attempt | `01a01f90-5f42-7a62-aa83-fa4075668b61` (uncommitted tree; `isolation=none`; no report) |

## Coordinator decision

Accept the valid review.

- **No critical finding** that forbids a later hashed `hpc-0.7.0.2` bind.
- **F20-HPC-1 high (accepted):** P-HPC-INDEX is not uniquely the
  smallest CI-matching input. Injecting the already-hashed
  `hpc-0.7.0.2` tarball as a stage1 `packages:` path is smaller.
  A full unpinned index is not a Goal 0020 hashed bind.
- **F20-HPC-1b high (accepted):** a synthetic `01-index` with tar
  mtimes after `2025-10-26T19:17:08Z` would still look empty.
- **F20-HPC-2 medium:** empty-index causation is a high-confidence
  inference, not a Nix A/B.
- **F20-HPC-3 medium:** stage2 `hpc-bin` CI line is not in the 142200
  dump; stage1 no-`hpc-bin` still stands.

Do **not** implement in this commit. The next write must pick an
explicit hashed bind: packages: injection **or** a fixed-output index
whose member mtimes are `<= 2025-10-26T19:17:08Z` plus every solver
sdist hashed. Do not add `--allow-newer`, hide installed `hpc`, patch
the GHC Makefile, or start a compiler build.
