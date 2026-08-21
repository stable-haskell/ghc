<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E4 host-GHC wrap review (MUST NOT implement)

Fresh read-only adversarial review at HEAD `9852f9b`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT implement P-DET-HOST-GHC-WRAP after this review.**
Completing Goal 0020 now would waive AC6/I-063. Live recipe is still
the failed `--ghc-options` mapping (`wbjzpip6`). Cabal 3.17 has no
host-only `ghc-options` channel. Case B vs E shows a host wrap *can*
withhold a flag from `build:` units, but this exact mapping is unsafe:
`--with-hc-pkg` without `--with-build-hc-pkg` aliases build `ghc-pkg`
to host `ghc-pkg` (`buildHcPkg` fallback); wrap script/sibling targets
use Makefile `GHC1` (`_build/stage1/store`, a `NIX_BUILD_TOP` symlink),
so `$out/e4-host-ghc` would embed the sandbox nonce. Failed drvs
`7kfih24k` and `wbjzpip6` are preserved. E5 **MUST NOT**.

P-DET-HOST-GHC-WRAP **MUST NOT** proceed after this review. A later
different mapping needs a new isolated review of that exact mapping.
MUST NOT post-process. MUST NOT treat stage2 failure as AC6.
