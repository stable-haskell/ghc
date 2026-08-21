-- SPDX-License-Identifier: BSD-3-Clause
-- cabal-install/src/Distribution/Client/Toolchain.hs:30-102 cabal-src 01d053ac
mkProgramDb
  :: Verbosity
  -> [FilePath]
  -> [(String, FilePath)]
  -> [(String, [ProgArg])]
  -> IO ProgramDb
mkProgramDb verbosity extraSearchPath extraPaths extraArgs = do
  progdb <- prependProgramSearchPath verbosity extraSearchPath [] defaultProgramDb
  -- ProgramDb with directly user specified paths
  return $
    userSpecifyPaths extraPaths $
      userSpecifyArgss extraArgs progdb

-- | Configure the toolchain
configToolchain :: ConfigFlags -> IO Toolchain
configToolchain configFlags@ConfigFlags{..} = do
  programDb <-
    mkProgramDb
      verbosity
      (fromNubList configProgramPathExtra)
      configProgramPaths
      configProgramArgs

  (toolchainCompiler, toolchainPlatform, progdb) <-
    configCompilerEx
      (flagToMaybe configHcFlavor)
      (flagToMaybe configHcPath)
      (flagToMaybe configHcPkg)
      programDb
      verbosity

  -- TODO: Redesign ProgramDB API to prevent such problems as #2241 in the
  -- future.
  toolchainProgramDb <- configureAllKnownPrograms verbosity progdb
  let toolchainPackageDBs = interpretPackageDBStack Nothing $ interpretPackageDbFlags False configPackageDBs

  return Toolchain{..}
  where
    -- FIXME
    verbosity = mkVerbosity defaultVerbosityHandles (fromFlag (configVerbosity configFlags))

configToolchains :: Verbosity -> ConfigFlags -> ConfigExFlags -> IO (Staged Toolchain)
configToolchains verbosity ConfigFlags{..} ConfigExFlags{..} = do
  programDb <-
    mkProgramDb
      verbosity
      (fromNubList configProgramPathExtra)
      configProgramPaths
      configProgramArgs

  hostToolchain <- do
    (toolchainCompiler, toolchainPlatform, toolchainProgramDb) <-
      configCompilerExSafe
        verbosity
        (flagToMaybe configHcFlavor)
        (flagToMaybe configHcPath)
        (flagToMaybe configHcPkg)
        programDb
    let toolchainPackageDBs = interpretPackageDBStack Nothing $ interpretPackageDbFlags False configPackageDBs
    return Toolchain{..}

  buildToolchain <- do
    (toolchainCompiler, toolchainPlatform, toolchainProgramDb) <-
      configCompilerExSafe
        verbosity
        (flagToMaybe configBuildHcFlavor)
        (flagToMaybe configBuildHcPath)
        (flagToMaybe configBuildHcPkg)
        programDb
    let toolchainPackageDBs = interpretPackageDBStack Nothing $ interpretPackageDbFlags False configPackageDBs
    return Toolchain{..}

  return $ Staged (\case Build -> buildToolchain; Host -> hostToolchain)
