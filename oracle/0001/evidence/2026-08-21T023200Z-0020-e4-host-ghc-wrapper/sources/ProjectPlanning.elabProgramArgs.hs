-- SPDX-License-Identifier: BSD-3-Clause
-- cabal-install/src/Distribution/Client/ProjectPlanning.hs:2275-2420 cabal-src 01d053ac
            -- Combine the configured compiler prog settings with the user-supplied
            -- config. For the compiler progs any user-supplied config was taken
            -- into account earlier when configuring the compiler so its ok that
            -- our configured settings for the compiler override the user-supplied
            -- config here.
            elabProgramPaths =
              Map.fromList
                [ (programId prog, programPath prog)
                | prog <- configuredPrograms elabProgramDb
                ]
                <> perPkgOptionMapLast srcpkgPackageId packageConfigProgramPaths

            elabProgramArgs =
              Map.unionWith
                (++)
                ( Map.fromList
                    [ (programId prog, args)
                    | prog <- configuredPrograms elabProgramDb
                    , let args = programOverrideArgs $ addHaddockIfDocumentationEnabled prog
                    , not (null args)
                    ]
                )
                (perPkgOptionMapMappend srcpkgPackageId packageConfigProgramArgs)

            elabProgramPathExtra = perPkgOptionNubList srcpkgPackageId packageConfigProgramPathExtra
            elabConfiguredPrograms = configuredPrograms elabProgramDb
            elabConfigureScriptArgs = perPkgOptionList srcpkgPackageId packageConfigConfigureArgs

            elabExtraLibDirs = perPkgOptionList srcpkgPackageId packageConfigExtraLibDirs
            elabExtraLibDirsStatic = perPkgOptionList srcpkgPackageId packageConfigExtraLibDirsStatic
            elabExtraFrameworkDirs = perPkgOptionList srcpkgPackageId packageConfigExtraFrameworkDirs
            elabExtraIncludeDirs = perPkgOptionList srcpkgPackageId packageConfigExtraIncludeDirs

            elabProgPrefix = perPkgOptionMaybe srcpkgPackageId packageConfigProgPrefix
            elabProgSuffix = perPkgOptionMaybe srcpkgPackageId packageConfigProgSuffix

            elabHaddockHoogle = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockHoogle
            elabHaddockHtml = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockHtml
            elabHaddockHtmlLocation = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockHtmlLocation
            elabHaddockForeignLibs = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockForeignLibs
            elabHaddockForHackage = perPkgOptionFlag srcpkgPackageId Cabal.ForDevelopment packageConfigHaddockForHackage
            elabHaddockExecutables = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockExecutables
            elabHaddockTestSuites = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockTestSuites
            elabHaddockBenchmarks = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockBenchmarks
            elabHaddockInternal = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockInternal
            elabHaddockCss = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockCss
            elabHaddockLinkedSource = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockLinkedSource
            elabHaddockQuickJump = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockQuickJump
            elabHaddockHscolourCss = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockHscolourCss
            elabHaddockContents = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockContents
            elabHaddockIndex = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockIndex
            elabHaddockBaseUrl = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockBaseUrl
            elabHaddockResourcesDir = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockResourcesDir
            elabHaddockOutputDir = perPkgOptionMaybe srcpkgPackageId packageConfigHaddockOutputDir
            elabHaddockUseUnicode = perPkgOptionFlag srcpkgPackageId False packageConfigHaddockUseUnicode

            elabTestMachineLog = perPkgOptionMaybe srcpkgPackageId packageConfigTestMachineLog
            elabTestHumanLog = perPkgOptionMaybe srcpkgPackageId packageConfigTestHumanLog
            elabTestShowDetails = perPkgOptionMaybe srcpkgPackageId packageConfigTestShowDetails
            elabTestKeepTix = perPkgOptionFlag srcpkgPackageId False packageConfigTestKeepTix
            elabTestWrapper = perPkgOptionMaybe srcpkgPackageId packageConfigTestWrapper
            elabTestFailWhenNoTestSuites = perPkgOptionFlag srcpkgPackageId False packageConfigTestFailWhenNoTestSuites
            elabTestTestOptions = perPkgOptionList srcpkgPackageId packageConfigTestTestOptions

            elabBenchmarkOptions = perPkgOptionList srcpkgPackageId packageConfigBenchmarkOptions

      --
      -- Per-package options
      --
      -- allPackageConfig applies to all packages
      -- localPackageConfig applies to all project source packages
      -- perPackageConfig applies to specific named packages

      perPkgOptionFlag :: PackageId -> a -> (PackageConfig -> Flag a) -> a
      perPkgOptionFlag pkgid def f = fromFlagOrDefault def (lookupPerPkgOption pkgid f)

      perPkgOptionMaybe :: PackageId -> (PackageConfig -> Flag a) -> Maybe a
      perPkgOptionMaybe pkgid f = flagToMaybe (lookupPerPkgOption pkgid f)

      perPkgOptionList :: PackageId -> (PackageConfig -> [a]) -> [a]
      perPkgOptionList pkgid f = lookupPerPkgOption pkgid f

      perPkgOptionNubList pkgid f = fromNubList (lookupPerPkgOption pkgid f)

      perPkgOptionMapLast pkgid f = getMapLast (lookupPerPkgOption pkgid f)

      perPkgOptionMapMappend pkgid f = getMapMappend (lookupPerPkgOption pkgid f)

      perPkgOptionLibExeFlag pkgid def fboth flib = (exe, lib)
        where
          exe = fromFlagOrDefault def bothflag
          lib = fromFlagOrDefault def (bothflag <> libflag)
          bothflag = lookupPerPkgOption pkgid fboth
          libflag = lookupPerPkgOption pkgid flib

      lookupPerPkgOption
        :: (Package pkg, Monoid m)
        => pkg
        -> (PackageConfig -> m)
        -> m
      lookupPerPkgOption pkg f =
        -- This is where we merge the options from the project config that
        -- apply to all packages, all project local packages, and to specific
        -- named packages
        global `mappend` local `mappend` perpkg
        where
          global = f allPackagesConfig
          local
            | isProjectSourcePackage pkg =
                f localPackagesConfig
            | otherwise =
                mempty
          perpkg = foldMap f (Map.lookup (packageName pkg) perPackageConfig)


      --
      -- Project source packages and their closure
      --

      -- Test if a solver package belongs to the closure of project source packages.
      inProjectSourcePackagesClosure :: SolverPackage loc -> Bool
      inProjectSourcePackagesClosure pkg =
        Set.member
          (solverId (ResolverPackage.Configured pkg))
          projectSourcePackagesClosure

      -- The set of all packages that are either local source packages,
      -- or depend (directly or indirectly) on such packages.
      -- This is a set of SolverIds, which are obtained from the packages in the solver plan
      -- and checking if their package id or one of their dependencies' package ids
      -- is in the set of project source packages.
      projectSourcePackagesClosure :: Set SolverId
      projectSourcePackagesClosure =
        Set.fromList
          [ solverId pkg
          | spkg <- SolverInstallPlan.toList solverPlan
          , packageId spkg `elem` projectSourcePackages
          , pkg <- SolverInstallPlan.reverseDependencyClosure solverPlan [solverId spkg]
          ]

      -- Test if a generic package belongs to the set of project source packages.
      isProjectSourcePackage :: Package pkg => pkg -> Bool
      isProjectSourcePackage pkg =
        Set.member
          (packageId pkg)
          projectSourcePackages
