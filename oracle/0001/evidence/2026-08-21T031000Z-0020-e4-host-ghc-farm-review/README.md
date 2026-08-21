<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E4 host-GHC farm review (MAY proceed)

Fresh read-only adversarial review at HEAD `f7eddcd`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: P-DET-HOST-GHC-FARM MAY proceed after this review** as the
next live-recipe mapping (new drv; two matching realizations of
**that** drv). Parent `P-DET-HOST-GHC-WRAP` (`9852f9b` / `7d7a5a1`)
stays rejected. Live recipe is still the failed `--ghc-options`
mapping. Completing Goal 0020 now would waive AC6/I-063.

Wiring of this exact mapping must `materialize` (fail-closed
`realpath` onto `$out/cabal-store/stage1`) before rewriting
`--with-compiler`, must not add `--with-hc-pkg`, and must not leave
live `--ghc-options -fobject-determinism`. E5 **MUST NOT**. Failed
drvs `7kfih24k` and `wbjzpip6` are preserved.

MUST NOT post-process. MUST NOT treat stage2 failure as AC6.
