-- SPDX-License-Identifier: BSD-3-Clause
-- cabal-install/src/Distribution/Client/ProjectPlanning.hs:432-570 cabal-src 01d053ac
configureToolchains
  :: Verbosity
  -> DistDirLayout
  -> ProjectConfig
  -> Rebuild Toolchains
configureToolchains
  verbosity
  DistDirLayout
    { distProjectCacheFile
    }
  ProjectConfig
    { projectConfigShared =
      ProjectConfigShared
        { projectConfigToolchain =
          ProjectConfigToolchain
            { projectConfigHcFlavor
            , projectConfigHcPath
            , projectConfigHcPkg
            , projectConfigPackageDBs
            , projectConfigBuildHcFlavor
            , projectConfigBuildHcPath
            , projectConfigBuildHcPkg
            , projectConfigBuildPackageDBs
            }
        , projectConfigProgPathExtra
        }
    , projectConfigLocalPackages =
      PackageConfig
        { packageConfigProgramPaths
        , packageConfigProgramPathExtra
        }
    } = do
    let fileMonitorBuildCompiler = newFileMonitor $ distProjectCacheFile "build-compiler"
        fileMonitorHostCompiler = newFileMonitor $ distProjectCacheFile "host-compiler"

    progsearchpath <- liftIO getSystemSearchPath

    (buildHc, buildPlat, buildHcProgDb) <-
      rerunIfChanged
        verbosity
        fileMonitorBuildCompiler
        ( buildHcFlavor
        , buildHcPath
        , buildHcPkg
        , progsearchpath
        , packageConfigProgramPaths
        , packageConfigProgramPathExtra
        )
        $ do
          liftIO $ info verbosity "Compiler settings changed, reconfiguring..."
          progdb <-
            liftIO $
              -- Add paths in the global config
              prependProgramSearchPath verbosity (fromNubList projectConfigProgPathExtra) [] defaultProgramDb
                -- Add paths in the local config
                >>= prependProgramSearchPath verbosity (fromNubList packageConfigProgramPathExtra) []
                >>= pure . userSpecifyPaths (Map.toList (getMapLast packageConfigProgramPaths))
          result@(_, _, progdb') <-
            liftIO $
              Cabal.configCompiler
                buildHcFlavor
                buildHcPath
                progdb
                verbosity
          -- Note that we added the user-supplied program locations and args
          -- for /all/ programs, not just those for the compiler prog and
          -- compiler-related utils. In principle we don't know which programs
          -- the compiler will configure (and it does vary between compilers).
          -- We do know however that the compiler will only configure the
          -- programs it cares about, and those are the ones we monitor here.
          monitorFiles (programsMonitorFiles progdb')
          return result

    (hostHc, hostPlat, hostHcProgDb) <-
      rerunIfChanged
        verbosity
        fileMonitorHostCompiler
        ( hostHcFlavor
        , hostHcPath
        , hostHcPkg
        , progsearchpath
        , packageConfigProgramPaths
        , packageConfigProgramPathExtra
        )
        $ do
          liftIO $ info verbosity "Compiler settings changed, reconfiguring..."
          progdb <-
            liftIO $
              -- Add paths in the global config
              prependProgramSearchPath verbosity (fromNubList projectConfigProgPathExtra) [] defaultProgramDb
                -- Add paths in the local config
                >>= prependProgramSearchPath verbosity (fromNubList packageConfigProgramPathExtra) []
                >>= pure . userSpecifyPaths (Map.toList (getMapLast packageConfigProgramPaths))
          result@(_, _, progdb') <-
            liftIO $
              Cabal.configCompiler
                hostHcFlavor
                hostHcPath
                progdb
                verbosity
          -- Note that we added the user-supplied program locations and args
          -- for /all/ programs, not just those for the compiler prog and
          -- compiler-related utils. In principle we don't know which programs
          -- the compiler will configure (and it does vary between compilers).
          -- We do know however that the compiler will only configure the
          -- programs it cares about, and those are the ones we monitor here.
          monitorFiles (programsMonitorFiles progdb')
          return result

    -- Now, **outside** of the caching logic of 'rerunIfChanged', add on
    -- auxiliary unconfigured programs to the ProgramDb (e.g. hc-pkg, haddock, ar, ld...).
    --
    -- See Note [Caching the result of configuring the compiler]
    finalBuildProgDb <- liftIO $ Cabal.configCompilerProgDb verbosity buildHc buildHcProgDb buildHcPkg
    finalHostProgDb <- liftIO $ Cabal.configCompilerProgDb verbosity hostHc hostHcProgDb hostHcPkg

    return $ Staged $ \case
      Build ->
        Toolchain
          { toolchainCompiler = buildHc
          , toolchainPlatform = buildPlat
          , toolchainProgramDb = finalBuildProgDb
          , toolchainPackageDBs = Cabal.interpretPackageDbFlags False projectConfigBuildPackageDBs
          }
      Host ->
        Toolchain
          { toolchainCompiler = hostHc
          , toolchainPlatform = hostPlat
          , toolchainProgramDb = finalHostProgDb
          , toolchainPackageDBs = Cabal.interpretPackageDbFlags False projectConfigPackageDBs
          }
    where
      hostHcFlavor = flagToMaybe projectConfigHcFlavor
      hostHcPath = flagToMaybe projectConfigHcPath
      hostHcPkg = flagToMaybe projectConfigHcPkg
      -- Use the host compiler if a separate build compiler is not specified
      buildHcFlavor = flagToMaybe projectConfigBuildHcFlavor <|> flagToMaybe projectConfigHcFlavor
      buildHcPath = flagToMaybe projectConfigBuildHcPath <|> flagToMaybe projectConfigHcPath
      buildHcPkg = flagToMaybe projectConfigBuildHcPkg <|> flagToMaybe projectConfigHcPkg
