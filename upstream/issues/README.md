<!-- SPDX-License-Identifier: Apache-2.0 -->
# Upstream Issues Queue (`upstream/issues/`)

Tracks genuine bugs, undefined behavior, and upstreamable fixes discovered in
upstream repositories (`ghc/ghc`, `ghc/nofib`, Hackage/Stackage packages, etc.)
while building `jvm-ghc`, so we remember to file them cleanly upstream rather
than weakening local invariants or forgetting them.

| # | Target Repo | Title | Status | Upstream Link |
|---|---|---|---|---|
| [1](1.md) | `gitlab.haskell.org/ghc/nofib` | `shootout/fannkuch-redux`: 1-byte out-of-bounds read in `moveArray p (p + 1) n` on terminal permutation | `READY_TO_FILE` | *(pending)* |

## Status Lifecycle
- `DRAFT`: Diagnosis in progress.
- `READY_TO_FILE`: Reproducer, root cause, and suggested fix verified; waiting to be submitted upstream.
- `FILED`: Issue/MR submitted upstream (record URL in table).
- `RESOLVED`: Merged or closed upstream.
