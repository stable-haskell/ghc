ghcVersionH :: Args
ghcVersionH = notStage0 ? do
    let h = "rts/include/ghcversion.h"
    expr $ need [h]
    arg $ "--ghc-option=-ghcversion-file=" <> h
