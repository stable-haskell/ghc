<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4 host-GHC farm investigation (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe is unchanged.
Failed drvs `7kfih24k` and `wbjzpip6` are preserved. Parent wrap
proposal `9852f9b` / review `7d7a5a1` is preserved.

**Proposal:** `proposal.md` (`P-DET-HOST-GHC-FARM`). Not wired into
`nix/native-ghc.nix`. Do not start E5. Do not run a compiler build
from this slice.
