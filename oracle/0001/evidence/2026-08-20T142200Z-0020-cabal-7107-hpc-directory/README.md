<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-7107 investigation: hpc library vs directory, empty index

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. `nix/native-ghc.nix` was **not**
edited. No native GHC compile.

## Result

| Question | Answer |
|---|---|
| CI host hpc | **hpc-0.7.0.2 library**, downloaded from Hackage |
| CI host directory | **directory-1.3.10.0** (stage1 package URL) |
| CI hpc-bin in stage1 | **no** (`hpc-bin-0.69` is stage2 only) |
| Empty 01-index caused Cabal-7107? | **yes** — hid Hackage `hpc-0.7.0.2`, left installed `hpc-0.7.0.0` |
| Smallest offline input | hashed `hpc-0.7.0.2` sdist (already pinned) plus a non-empty `01-index` containing that version |

Proposal: `proposal.md` (**P-HPC-INDEX**, not executed).

## Invalidated review attempt

Subagent `01a01f90-5f42-7a62-aa83-fa4075668b61` (`0020-cabal-7107-review`)
was launched with `isolation=none` against **uncommitted** evidence,
fixtures, tests, and Makefile. It was cancelled. No lease, no worktree,
no report. See `invalidated-review.json`. Do not treat that attempt as
P-HPC-INDEX review evidence.
