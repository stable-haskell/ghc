-- excerpt lines 156-178 ghc.rsp + componentGhcOptions
    mbWorkDir = mbWorkDirLBI lbi
    tempFileOptions = commonSetupTempFileOptions $ buildingWhatCommonFlags what
    runGhcProg =
      runGHCWithResponseFile
        "ghc.rsp"
        Nothing
        tempFileOptions
        verbosity
        ghcProg
        comp
        platform
        mbWorkDir
    platform = hostPlatform lbi

    (hsMains, scriptMains) =
      partition (isHaskell . getSymbolicPath) (maybeToList mbMainFile)

    -- We define the base opts which are shared across different build ways in
    -- 'buildHaskellModules'
    baseOpts way =
      (Internal.componentGhcOptions (verbosityLevel verbosity) lbi bi clbi buildTargetDir)
        `mappend` mempty
          { ghcOptMode = toFlag GhcModeMake
