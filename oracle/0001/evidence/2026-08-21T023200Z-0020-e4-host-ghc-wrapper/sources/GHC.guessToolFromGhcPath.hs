-- SPDX-License-Identifier: BSD-3-Clause
-- Cabal/src/Distribution/Simple/GHC.hs:173-432 cabal-src 01d053ac
-- | Configure GHC.
configureCompiler
  :: Verbosity
  -> Maybe FilePath
  -- ^ user-specified @ghc@ path (optional)
  -> ProgramDb
  -> IO (Compiler, Maybe Platform, ProgramDb)
configureCompiler verbosity hcPath conf0 = do
  (ghcProg, ghcVersion, progdb1) <-
    requireProgramVersion
      verbosity
      ghcProgram
      (orLaterVersion (mkVersion [7, 0, 1]))
      (userMaybeSpecifyPath "ghc" hcPath conf0)

  -- Cabal currently supports GHC less than `maxGhcVersion`
  let maxGhcVersion = mkVersion [9, 16]
  unless (ghcVersion < maxGhcVersion) $
    info verbosity $
      "Unknown/unsupported 'ghc' version detected "
        ++ "(Cabal "
        ++ prettyShow cabalVersion
        ++ " supports 'ghc' version < "
        ++ prettyShow maxGhcVersion
        ++ "): "
        ++ programPath ghcProg
        ++ " is version "
        ++ prettyShow ghcVersion

  let implInfo = ghcVersionImplInfo ghcVersion
  languages <- Internal.getLanguages implInfo
  extensions0 <- Internal.getExtensions verbosity ghcProg

  ghcInfo <- Internal.getGhcInfo verbosity implInfo ghcProg

  let ghcInfoMap = Map.fromList ghcInfo
      filterJS = if ghcVersion < mkVersion [9, 8] then filterExt JavaScriptFFI else id
      extensions =
        -- workaround https://gitlab.haskell.org/ghc/ghc/-/issues/11214
        -- see 'filterExtTH' comment below
        filterJS $ filterExtTH extensions0

      -- starting with GHC 8.0, `TemplateHaskell` will be omitted from
      -- `--supported-extensions` when it's not available.
      -- for older GHCs we can use the "Have interpreter" property to
      -- filter out `TemplateHaskell`
      filterExtTH
        | ghcVersion < mkVersion [8]
        , Just "NO" <- Map.lookup "Have interpreter" ghcInfoMap =
            filterExt TemplateHaskell
        | otherwise = id

      filterExt ext = filter ((/= EnableExtension ext) . fst)

      compilerId :: CompilerId
      compilerId = CompilerId GHC ghcVersion

      projectUnitId :: Maybe String
      projectUnitId = Map.lookup "Project Unit Id" ghcInfoMap

      -- The @AbiTag@ is the @Project Unit Id@ but with redundant information from the compiler version removed.
      -- For development versions of the compiler these look like:
      -- @Project Unit Id@: "ghc-9.13-inplace"
      -- @compilerId@: "ghc-9.13.20250413"
      -- So, we need to be careful to only strip the /common/ prefix.
      -- In this example, @AbiTag@ is "inplace".
      compilerAbiTag :: AbiTag
      compilerAbiTag =
        case Map.lookup "Project Unit Id" ghcInfoMap of
          Nothing -> NoAbiTag
          Just "" -> NoAbiTag
          Just projectUnitId' ->
            case dropWhile (== '-') $ stripCommonPrefix (prettyShow compilerId) projectUnitId' of
              "" -> NoAbiTag
              tag -> AbiTag tag

      -- GHC reports "<unavailable>" (or an empty string) for a wired-in unit
      -- id it doesn't know, e.g. an in-tree stage1 compiler that reports
      -- @ghc-internal Unit Id: <unavailable>@. Treat those as absent rather
      -- than as a real unit id, so we don't manufacture bogus wired-in entries.
      validUnitId :: String -> Maybe UnitId
      validUnitId s
        | s == "" || s == "<unavailable>" = Nothing
        | otherwise = Just (mkUnitId s)

      wiredInUnitIds = do
        ghcUnitId <- validUnitId =<< projectUnitId
        ghcInternalUnitId <- validUnitId =<< Map.lookup "ghc-internal Unit Id" ghcInfoMap
        pure
          [ (mkPackageName "ghc", ghcUnitId)
          , (mkPackageName "ghc-internal", ghcInternalUnitId)
          ]

  let comp =
        Compiler
          { compilerId
          , compilerAbiTag
          , compilerCompat = []
          , compilerLanguages = languages
          , compilerExtensions = extensions
          , compilerProperties = ghcInfoMap
          , compilerWiredInUnitIds = wiredInUnitIds
          }
      compPlatform = Internal.targetPlatform ghcInfo
  return (comp, compPlatform, progdb1)

-- | Given a configured @ghc@ program, configure auxiliary programs such
-- as @ghc-pkg@ or @haddock@, as well as toolchain programs such as @ar@, @ld@,
-- based on:
--
--  - the location of the @ghc@ executable,
--  - toolchain information in the GHC settings file.
compilerProgramDb
  :: Verbosity
  -> Compiler
  -> ProgramDb
  -> Maybe FilePath
  -- ^ user-specified @ghc-pkg@ path (optional)
  -> IO ProgramDb
compilerProgramDb verbosity comp progdb1 hcPkgPath = do
  -- Likewise we try to find the matching hsc2hs and haddock programs.
  let hsc2hsProgram' =
        hsc2hsProgram
          { programFindLocation = guessHsc2hsFromGhcPath ghcProg
          }
      haddockProgram' =
        haddockProgram
          { programFindLocation = guessHaddockFromGhcPath ghcProg
          }
      hpcProgram' =
        hpcProgram
          { programFindLocation = guessHpcFromGhcPath ghcProg
          }
      runghcProgram' =
        runghcProgram
          { programFindLocation = guessRunghcFromGhcPath ghcProg
          }
      ghcPkgProgram' =
        ghcPkgProgram
          { programFindLocation = guessGhcPkgFromGhcPath ghcProg
          }
      progdb2 =
        -- The knownPrograms are populated before userMaybeSpecifyPath
        -- in the case that ProgramDb has been restored from a cache and is empty
        -- See #11373 for where this went wrong before
        userMaybeSpecifyPath "ghc-pkg" hcPkgPath $
          addKnownProgram haddockProgram' $
            addKnownProgram hsc2hsProgram' $
              addKnownProgram hpcProgram' $
                addKnownProgram runghcProgram' $
                  addKnownProgram
                    ghcPkgProgram'
                    progdb1

      ghcProg = fromJust $ lookupProgram ghcProgram progdb1
      ghcVersion = compilerVersion comp

  -- configure gcc, ld, ar etc... based on the paths stored in the GHC settings file
  progdb3 <- Internal.configureToolchain verbosity (ghcVersionImplInfo ghcVersion) ghcProg (compilerProperties comp) progdb2

  -- This is slightly tricky, we have to configure ghc first, then we use the
  -- location of ghc to help find ghc-pkg in the case that the user did not
  -- specify the location of ghc-pkg directly:
  (ghcPkgProg, ghcPkgVersion, progdb4) <-
    requireProgramVersion
      verbosity
      ghcPkgProgram'
      anyVersion
      progdb3

  when (ghcVersion /= ghcPkgVersion) $
    dieWithException verbosity $
      VersionMismatchGHC (programPath ghcProg) ghcVersion (programPath ghcPkgProg) ghcPkgVersion

  return progdb4

-- | Given something like /usr/local/bin/ghc-6.6.1(.exe) we try and find
-- the corresponding tool; e.g. if the tool is ghc-pkg, we try looking
-- for a versioned or unversioned ghc-pkg in the same dir, that is:
--
-- > /usr/local/bin/ghc-pkg-ghc-6.6.1(.exe)
-- > /usr/local/bin/ghc-pkg-6.6.1(.exe)
-- > /usr/local/bin/ghc-pkg(.exe)
guessToolFromGhcPath
  :: Program
  -> ConfiguredProgram
  -> Verbosity
  -> ProgramSearchPath
  -> IO (Maybe (FilePath, [FilePath]))
guessToolFromGhcPath tool ghcProg verbosity searchpath =
  do
    let toolname = programName tool
        given_path = programPath ghcProg
        given_dir = takeDirectory given_path
    real_path <- canonicalizePath given_path
    let real_dir = takeDirectory real_path
        versionSuffix path = takeVersionSuffix (dropExeExtension path)
        given_suf = versionSuffix given_path
        real_suf = versionSuffix real_path
        guessNormal dir = dir </> toolname <.> exeExtension buildPlatform
        guessGhcVersioned dir suf =
          dir
            </> (toolname ++ "-ghc" ++ suf)
              <.> exeExtension buildPlatform
        guessVersioned dir suf =
          dir
            </> (toolname ++ suf)
              <.> exeExtension buildPlatform
        mkGuesses dir suf
          | null suf = [guessNormal dir]
          | otherwise =
              [ guessGhcVersioned dir suf
              , guessVersioned dir suf
              , guessNormal dir
              ]
        -- order matters here, see https://github.com/haskell/cabal/issues/7390
        guesses =
          ( if real_path == given_path
              then []
              else mkGuesses real_dir real_suf
          )
            ++ mkGuesses given_dir given_suf
    info verbosity $
      "looking for tool "
        ++ toolname
        ++ " near compiler in "
        ++ given_dir
    debug verbosity $ "candidate locations: " ++ show guesses
    exists <- traverse doesFileExist guesses
    case [file | (file, True) <- zip guesses exists] of
      -- If we can't find it near ghc, fall back to the usual
      -- method.
      [] -> programFindLocation tool verbosity searchpath
      (fp : _) -> do
        info verbosity $ "found " ++ toolname ++ " in " ++ fp
        let lookedAt =
              map fst
                . takeWhile (\(_file, exist) -> not exist)
                $ zip guesses exists
        return (Just (fp, lookedAt))
  where
    takeVersionSuffix :: FilePath -> String
    takeVersionSuffix = takeWhileEndLE isSuffixChar

    isSuffixChar :: Char -> Bool
    isSuffixChar c = isDigit c || c == '.' || c == '-'

-- | Given something like /usr/local/bin/ghc-6.6.1(.exe) we try and find a
-- corresponding ghc-pkg, we try looking for both a versioned and unversioned
-- ghc-pkg in the same dir, that is:
--
-- > /usr/local/bin/ghc-pkg-ghc-6.6.1(.exe)
-- > /usr/local/bin/ghc-pkg-6.6.1(.exe)
-- > /usr/local/bin/ghc-pkg(.exe)
guessGhcPkgFromGhcPath
  :: ConfiguredProgram
  -> Verbosity
  -> ProgramSearchPath
  -> IO (Maybe (FilePath, [FilePath]))
guessGhcPkgFromGhcPath = guessToolFromGhcPath ghcPkgProgram
