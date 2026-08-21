<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E4 GHC 9.14 remap review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `54f9389`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT complete Goal 0020.** E4 `--with-compiler` GHC
9.14 remapping on drv `wbjzpip6` **failed at stage2**: Cabal
`--with-build-compiler` GHC 9.8.4 still received
`-fobject-determinism` (`build:Cabal-syntax`). Stage1 succeeded.
Object falsifier not evaluated. AC6 not run. Completing now would
waive AC6/I-063. Failed drv `7kfih24k` is preserved.

A wrapper gate that withholds the flag whenever
`--with-build-compiler` is GHC 9.8.4 **MUST NOT** proceed after this review:
stage2 always pairs that with GHC 9.14 `--with-compiler`, so E4 would
never inject. Any other mapping needs a new isolated review of that
exact mapping. E5 **MUST NOT**. MUST NOT post-process. MUST NOT treat
this stage2 failure as AC6.
