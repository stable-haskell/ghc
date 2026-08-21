-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/hadrian/src/Settings/Builders/Cabal.hs lines 176-180
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
ghcVersionH :: Args
ghcVersionH = notStage0 ? do
    let h = "rts/include/ghcversion.h"
    expr $ need [h]
    arg $ "--ghc-option=-ghcversion-file=" <> h
