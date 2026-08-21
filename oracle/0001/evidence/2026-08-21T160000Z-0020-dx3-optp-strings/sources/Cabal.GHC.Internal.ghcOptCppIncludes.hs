-- excerpt /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal/src/Distribution/Simple/GHC/Internal.hs 534-539
-- 2c2ebfa8a18a017f023d3681efc98e6731281abd
                ++ [autogenPackageModulesDir lbi]
        , ghcOptCppIncludePath = includePaths lbi bi clbi odir
        , ghcOptCppOptions = cppOptions bi
        , ghcOptJSppOptions = jsppOptions bi
        , ghcOptCppIncludes =
            toNubListR [coerceSymbolicPath (autogenComponentModulesDir lbi clbi </> makeRelativePathEx cppHeaderName)]
