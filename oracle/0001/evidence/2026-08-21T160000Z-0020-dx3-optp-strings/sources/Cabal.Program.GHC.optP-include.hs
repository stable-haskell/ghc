-- excerpt /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal/src/Distribution/Simple/Program/GHC.hs 857-863
-- 2c2ebfa8a18a017f023d3681efc98e6731281abd
          ["-I" ++ u dir | dir <- flags ghcOptCppIncludePath]
        , ["-optP" ++ opt | opt <- ghcOptCppOptions opts]
        , ["-optJSP" ++ opt | opt <- ghcOptJSppOptions opts]
        , concat
            [ ["-optP-include", "-optP" ++ u inc]
            | inc <- flags ghcOptCppIncludes
            ]
