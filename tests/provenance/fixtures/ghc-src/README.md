<!-- SPDX-License-Identifier: BSD-3-Clause -->
# GHC cabal.project.stage* fixtures from pinned ghc-src 2c2ebfa8 (narHash sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=).

`Makefile.stable-cabal.fragment` and `Makefile.stage1.fragment` are
excerpts of that tree's Makefile. `USE_SYSTEM_CABAL` only skips
building stage0 cabal-install. `STAGE1_CABAL_BUILD` always passes
`--with-build-compiler`.

