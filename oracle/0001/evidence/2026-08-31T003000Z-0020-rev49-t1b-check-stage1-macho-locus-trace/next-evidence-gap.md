<!-- SPDX-License-Identifier: Apache-2.0 -->
# Next evidence gap (after 004000Z review)

Name the **single minimal reviewed fix surface** (or explicitly authorized sequenced levers) that closes both:
1. Message.o SRT `Set.toList` / `Ord Name` / `nonDetCmpUnique` payload order, and
2. NoRegs.o `UniqSM` / `showUnique` / `pprUniqueAlways` label spelling,

under the constraint that bootstrap GHC 9.8.4 rejects `-fobject-determinism`, without broadening Option A / T1b / L1 / AC6 / ADRs.

No nix/compiler edit or Rule-14 until `implementation_permitted=true`.
