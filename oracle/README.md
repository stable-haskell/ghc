<!-- SPDX-License-Identifier: Apache-2.0 -->
# Native GHC oracle

`src/` is the smoke corpus. `expected/` is coordinator-owned once captured
from the pinned Stable Haskell GHC (`stable-ghc-9.14`).

Do not generate expected files with the bootstrap compiler (`GHC0` 9.8.4).
Implementation slices may not edit `expected/`.
