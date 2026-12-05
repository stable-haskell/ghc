-- SPDX-License-Identifier: Apache-2.0
-- | Wave builder: unpack real Hackage sdists into isolated scratch dirs,
-- preprocess, generate @Paths_\<pkg\>@, compile libraries and test mains
-- with the native oracle GHC, and probe the JVM target backend when its
-- artifacts are present (never faked: absence is an explicit failure
-- bucket).
module StackageBuilder
  ( Toolchain (..)
  , detectToolchain
  , BuildArtifacts (..)
  , BuildOutcome (..)
  , LinkEnv (..)
  , TargetProbe (..)
  , probeJvmTarget
  , unpackSdist
  , findCabalFile
  , listHsSources
  , hasCodegenNeed
  , wavePkgDb
  , pkgDbFlag
  , unitConfText
  , dependsUnitIds
  , initPkgDb
  , registerUnit
  , sanitizedGhcOptions
  , stanzaExtensions
  , libSrcDirsOf
  , libModuleSources
  , libModuleFiles
  , libraryStanzas
  , libModuleFilesAll
  , libCodegenNeedAll
  , libCodegenNeed
  , stanzaIncludeDirs
  , stanzaCSources
  , stanzaCmmSources
  , stanzaCppOptions
  , stanzaCcOptions
  , stanzaLinkOpts
  , hasReexports
  , writeCabalMacros
  , macrosIncludeArgs
  , ghcPathsCppOptions
  , ghcGlobalDb
  , bootPackageVersions
  , bootUnitIds
  , ghcIncludeDir
  , nativeCodeSkip
  , resolveUnlit
  , runConfigureScript
  , packageBuildType
  , unlitArgs
  , unlitArgsFor
  , ghciLoadOpts
  , waveUnitFlags
  , generatePathsModule
  , collectObjects
  , splitBucket
  , classifyGhcError
  , archiveObjects
  , pkgArchivePath
  , safeWarningFlags
  , firstExistingFile
  , targetProbeStatus
  , graalProbeStatus
  , compileLibrary
  , compileTestMain
  , linkTestMain
  , bootOracleLibs
  , jvmPreemittedBootLibs
  , jvmFromSourceBootLibs
  , linkBootLibs
  , linkPackageFlags
  , installedBootLibs
  , packageFlags
  , suiteMainEntry
  , runJvmLeg
  , runJvmLegOn
  , runJvmGraalLeg
  , pkgModuleName
  , docModuleOf
  ) where

import Control.Exception (SomeException, try)
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sort, stripPrefix)
import qualified Data.Set as Set
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist
  , getDirectoryContents, makeAbsolute, removeDirectoryRecursive
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), dropExtension, makeRelative, takeDirectory, takeFileName)
import StackageTestRunner (LegResult (..), parseFrameworkSummary)
import StackageCabalParser
  ( CabalFile (..), RawStanza (..), cabalBuildType, stanzaDepNames
  , stanzaField, stanzaFieldList, stanzaModules
  )
import StackageProcess (ProcResult (..), runBounded)
import StackageSnapshotModel (TargetProfile (..))

data Toolchain = Toolchain
  { tcGhc :: FilePath
  , tcHsc2hs :: FilePath
  , tcAlex :: Maybe FilePath
  , tcHappy :: Maybe FilePath
  , tcCc :: Maybe FilePath
  } deriving (Eq, Show)

data TargetProbe
  = TargetAvailable
      { tpFrontend :: FilePath
      , tpCompilerJar :: FilePath
      , tpRtsJar :: FilePath
      , tpBootDocs :: FilePath
      , tpClosureDocs :: Maybe FilePath
      , tpJava :: FilePath
      , tpJavaGraal :: Maybe FilePath
      }
  | TargetUnavailable String
  deriving (Eq, Show)

data BuildArtifacts = BuildArtifacts
  { baName :: String
  , baVersion :: String
  , baSrcDir :: FilePath
  , baBuildDir :: FilePath
  , baSrcDirs :: [FilePath]
  , baObjects :: [FilePath]
  , baArchive :: Maybe FilePath
  , baTestExes :: [(String, FilePath)]
  } deriving (Eq, Show)

data BuildOutcome
  = Built BuildArtifacts
  | BuildFailed String String
  deriving (Eq, Show)

-- | How a test-suite\/driver executable links against already-built
-- libraries: built @.hi@ dirs for typechecking (no from-source
-- recompilation, hence no duplicate symbols), unpacked source dirs of
-- still-unbuilt dependencies as a compile fallback, prebuilt @.o@ files
-- and stanza link options for the final link.
-- | Note: there is deliberately no raw @.o@ list here. Links consume
-- one @libpkg.a@ archive per built library ('leArchives'); the
-- per-package object lists live on 'BuildArtifacts'\/'BuiltLib' only
-- for archive creation and receipts.
data LinkEnv = LinkEnv
  { leHiDirs :: [FilePath]
  , leFallbackSrcs :: [FilePath]
  , leArchives :: [FilePath]
  , leLinkOpts :: [String]
  , leDepVersions :: [(String, String)]
  , lePackages :: [String]
  , lePkgDb :: Maybe FilePath
  , leWaveUnits :: [String]
  -- | Installed boot libraries exposed at LINK time. The link must see
  -- the whole installed boot set (transitive boot references live in
  -- linked objects), but only units the toolchain global DB actually
  -- provides: @file-io@ exists on the 9.14 oracle, not on older GHCs,
  -- and @-package@ of a missing unit fails the link. Filtered from
  -- 'linkBootLibs' by 'installedBootLibs' at construction.
  , leLinkBoots :: [String]
  } deriving (Eq, Show)

-- | Boot libraries provided by the oracle global package DB (no build
-- needed, but tier members that shadow them are still built from sdists for
-- the wave). Single source of truth: both the wave planner (which treats
-- these as prebuilt) and the link phase (which must expose every one of
-- them so transitive boot references such as @libHStext@\'s
-- @__hs_text_measure_off@ or @libHSdirectory@ resolve at @ld@ time) use
-- this list.
bootOracleLibs :: [String]
bootOracleLibs =
  [ "array", "base", "binary", "bytestring", "Cabal", "Cabal-syntax"
  , "containers", "deepseq", "directory", "exceptions", "file-io"
  , "filepath", "ghc", "ghc-bignum", "ghc-boot", "ghc-boot-th", "ghc-compact"
  , "ghc-experimental", "ghc-heap", "ghc-internal", "ghc-platform"
  , "ghc-prim", "ghc-toolchain", "ghci", "haddock-api", "haddock-library"
  , "haskeline", "hpc", "integer-gmp", "mtl", "os-string", "parsec"
  , "pretty", "process", "rts", "semaphore-compat", "stm", "template-haskell"
  , "template-haskell-lift", "template-haskell-quasiquoter", "terminfo"
  , "text", "time", "transformers", "unix", "xhtml"
  ]

-- | Boot libraries with pre-emitted JVM docs (boot-archive @docs@ plus
-- the testsuite closure): the JVM leg resolves these to installed units
-- at emission and prebuilt docs at link time, never emitting their
-- unpacked sources as home modules. Installed oracle units WITHOUT
-- pre-emitted docs (@pretty@, @parsec@: absent from both doc sets) are
-- deliberately excluded: the JVM leg emits their unpacked wave sources
-- as home modules instead, otherwise the link refuses with
-- @call of ... from unit <pkg>-<ver>, which is not in the program@.
jvmPreemittedBootLibs :: [String]
jvmPreemittedBootLibs =
  [ "array", "base", "binary", "bytestring", "containers", "deepseq"
  , "filepath", "ghc-bignum", "ghc-boot", "ghc-internal", "ghc-prim"
  , "mtl", "os-string", "stm", "text", "transformers"
  ]

-- | Installed boot libraries with NO pre-emitted JVM docs whose unpacked
-- wave sources the JVM leg emits as home modules (hiding the installed
-- unit). Kept explicit rather than derived as the list difference so a
-- newly-added boot unit keeps resolving to its installed unit until its
-- docs are proven pre-emitted (e.g. @xhtml@ passes today via installed
-- unit plus closure docs and must not be rerouted).
jvmFromSourceBootLibs :: [String]
jvmFromSourceBootLibs = ["pretty", "parsec"]

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every dedup below ('ordNub') is one 'Set' insertion pass that
-- preserves first-occurrence order exactly like 'nub': the old
-- pairwise-comparison spelling was quadratic in the input length
-- (package lists, module inventories, extension sets, unit id
-- tables). Order and contents are unchanged at every call site.
--
-- | Order-preserving dedup: exactly the old 'nub' result, decided
-- by one set-insertion pass instead of pairwise comparison.
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | @-package <p>@ flags exposing installed (boot) libraries explicitly, so
-- suite\/driver compiles and the JVM frontend resolve boot imports to the
-- oracle global package DB instead of recompiling unpacked boot sources as
-- home modules.
packageFlags :: [String] -> [String]
packageFlags ps = concatMap (\p -> ["-package", p]) (ordNub ps)

-- | Boot libraries that are safe to expose at link time. This is the
-- whole installed boot set minus @terminfo@: @terminfo@\'s package record
-- carries @extra-libraries: tinfo@ and @libtinfo@ is absent on the
-- campaign host, so exposing it breaks every link with
-- @ld: library \'tinfo\' not found@. Nothing the tier links against
-- references @terminfo@ symbols (this oracle\'s @haskeline@ does not
-- depend on @terminfo@), so dropping it loses no symbol resolution.
linkBootLibs :: [String]
linkBootLibs = filter (/= "terminfo") bootOracleLibs

-- | @-package@ flags for the native link phase. A suite\/driver executable
-- links prebuilt @.o@ files from every built library, whose transitive
-- references (e.g. @Prettyprinter.Internal.o@ needing @libHStext@\'s
-- @__hs_text_measure_off@, or parsec objects needing @libHSdirectory@)
-- reach far beyond the suite\'s direct dependencies, so the link must
-- expose the whole installed boot set ('linkBootLibs'), not just the
-- direct @-package@ flags the compile used.
linkPackageFlags :: [String]
linkPackageFlags = packageFlags linkBootLibs

-- | Installed subset of 'linkBootLibs': the oracle boot list minus
-- whatever the toolchain global DB does not provide. @file-io@ joined
-- the boot set with GHC 9.14; passing @-package file-io@ to an older
-- GHC fails the link with @cannot satisfy -package file-io@ even
-- though nothing links against it. The table is the global package
-- listing ('bootPackageVersions' keys); names outside it are dropped.
installedBootLibs :: [(String, String)] -> [String]
installedBootLibs globalVers =
  [b | b <- linkBootLibs, b `elem` map fst globalVers]

-- | Locate oracle GHC and preprocessing tools on PATH. Bare SSH
-- environments often lack the oracle GHC on @PATH@, so a missing @ghc@
-- falls back to the pinned nix store path when it exists.
detectToolchain :: IO Toolchain
detectToolchain = do
  ghc0 <- which "ghc"
  ghc <-
    if ghc0 /= "ghc"
      then return ghc0
      else do
        let pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
        e <- doesFileExist pin
        return (if e then pin else ghc0)
  hsc <- which "hsc2hs"
  alex <- whichOpt "alex"
  happy <- whichOpt "happy"
  cc <- whichOpt "cc"
  return
    Toolchain
      { tcGhc = ghc
      , tcHsc2hs = hsc
      , tcAlex = alex
      , tcHappy = happy
      , tcCc = cc
      }
  where
    which cmd = do
      r <- runBounded 10 "sh" ["-c", "command -v " ++ cmd] Nothing []
      case prExit r of
        ExitSuccess -> return (takeWhile (/= '\n') (prStdout r))
        _ -> return cmd
    whichOpt cmd = do
      r <- runBounded 10 "sh" ["-c", "command -v " ++ cmd] Nothing []
      case prExit r of
        ExitSuccess ->
          let p = takeWhile (/= '\n') (prStdout r)
           in return (if null p then Nothing else Just p)
        _ -> return Nothing

-- | Probe the JVM target backend. The frontend, compiler/RTS jars, boot
-- JSTG docs and a Temurin 25 @java@ must all resolve, otherwise the leg is
-- explicitly unavailable (never silently skipped, never faked).
-- Resolution order: explicit env (@GHC_JVM_FRONTEND@, @GHC_JVM_JARS@,
-- @JAVA_BIN@\/@JAVA_HOME@, @JVM_GHC_BUILD_ROOT@\/@GHC_JVM_BUILD_ROOT@), then
-- the read-only bench build root, then relative @.build@ fallbacks.
probeJvmTarget :: IO TargetProbe
probeJvmTarget = do
  env <- getEnvironment
  let roots =
        [e | Just e <- [lookup "JVM_GHC_BUILD_ROOT" env, lookup "GHC_JVM_BUILD_ROOT" env]]
          ++ ["/private/tmp/jvm-ghc-bench/.build", ".build", "/tmp/jvm-ghc/.build"]
      frontendCands =
        [e | Just e <- [lookup "GHC_JVM_FRONTEND" env]]
          ++ [r </> "frontend/bin/ghc-jvm-frontend" | r <- roots]
      jarDirs =
        [e | Just e <- [lookup "GHC_JVM_JARS" env]]
          ++ [r </> "jvm" | r <- roots]
      bootDocCands = [r </> "boot-archive/docs" | r <- roots]
      -- Pre-emitted JSTG docs for testsuite-closure packages (parsec,
      -- pretty, containers, binary, ...). Optional: environments without
      -- a closure archive still run with boot docs alone. Both the
      -- @testsuite-closure/docs@ layout and the flat @testsuite-closure@
      -- layout are accepted.
      closureDocCands =
        [r </> "testsuite-closure/docs" | r <- roots]
          ++ [r </> "testsuite-closure" | r <- roots]
  fe <- firstExisting frontendCands
  cj <- firstExisting [j </> "ghc-jvm-compiler.jar" | j <- jarDirs]
  rj <- firstExisting [j </> "ghc-jvm-rts.jar" | j <- jarDirs]
  bd <- firstExistingDir bootDocCands
  cd <- firstExistingDir closureDocCands
  jv <- resolveJava env
  jg <- resolveJavaGraal env
  case (fe, cj, rj, bd, jv) of
    (Just f, Just c, Just r, Just b, Just j) ->
      return (TargetAvailable f c r b cd j jg)
    _ ->
      return
        (TargetUnavailable
           ("missing JVM backend artifacts (frontend=" ++ show fe
              ++ ", compilerJar=" ++ show cj
              ++ ", rtsJar=" ++ show rj
              ++ ", bootDocs=" ++ show bd
              ++ ", closureDocs=" ++ show cd
              ++ ", java=" ++ show jv ++ "); "
              ++ "build with: make frontend, host javac jars under .build/jvm; "
              ++ "set JVM_GHC_BUILD_ROOT=/private/tmp/jvm-ghc-bench/.build; "
              ++ "native legs still fully executed"))
  where
    firstExisting [] = return Nothing
    firstExisting (p:ps) = do
      e <- doesFileExist p
      if e then return (Just p) else firstExisting ps
    firstExistingDir [] = return Nothing
    firstExistingDir (p:ps) = do
      e <- doesDirectoryExist p
      if e then return (Just p) else firstExistingDir ps
    -- Temurin 25 first (explicit env, then the pinned nix path); a PATH
    -- @java@ is accepted only when it actually runs. The macOS
    -- @\/usr\/bin\/java@ stub is never a backend.
    resolveJava env =
      case [e | Just e <- [lookup "JAVA_BIN" env]]
            ++ [h </> "bin/java" | Just h <- [lookup "JAVA_HOME" env]]
            ++ ["/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"] of
        (p:_) -> do
          e <- doesFileExist p
          if e then return (Just p) else probePathJava
        [] -> probePathJava
    probePathJava = do
      r <- runBounded 10 "sh" ["-c", "command -v java"] Nothing []
      case prExit r of
        ExitSuccess -> do
          let p = takeWhile (/= '\n') (prStdout r)
          if null p || p == "/usr/bin/java"
            then return Nothing
            else do
              v <- runBounded 30 p ["-version"] Nothing []
              case prExit v of
                ExitSuccess -> return (Just p)
                _ -> return Nothing
        _ -> return Nothing
    -- GraalVM 25 looks first at explicit env, then the pinned nix store
    -- path, then PATH (accepted only when @-version@ names GraalVM, so a
    -- Temurin-\/stock-JDK @java@ can never masquerade as the GraalVM leg).
    resolveJavaGraal env =
      case [e | Just e <- [lookup "GRAALVM_JAVA_BIN" env]]
            ++ [h </> "bin/java" | Just h <- [lookup "JAVA_GRAALVM_HOME" env]]
            ++ ["/nix/store/416qkgy5pfvs520nmgnzsqa3b7v20r94-graalvm-ce-25.0.2/bin/java"] of
        (p:_) -> do
          e <- doesFileExist p
          if e then checkGraal p else pathProbe
        [] -> pathProbe
    pathProbe = do
      r <- runBounded 10 "sh" ["-c", "command -v java"] Nothing []
      case prExit r of
        ExitSuccess -> do
          let p = takeWhile (/= '\n') (prStdout r)
          if null p || p == "/usr/bin/java" then return Nothing else checkGraal p
        _ -> return Nothing
    checkGraal p = do
      v <- runBounded 30 p ["-version"] Nothing []
      case prExit v of
        ExitSuccess
          | "GraalVM" `isInfixOf` prStdout v
              || "GraalVM" `isInfixOf` prStderr v ->
              return (Just p)
        _ -> return Nothing
      where
        -- Note [B3 Native Driver Boot Perf]: the two streams are
        -- scanned separately with no @(++)@ copy and stdout-first
        -- short-circuit. The verdict matches the old
        -- @(stdout ++ "\n" ++ stderr)@ scan: the @"GraalVM"@ needle
        -- carries no newline, so no match can span the joined
        -- boundary.
        isInfixOf q s = any (q `isPrefixOf`) (tails s)
        tails [] = []
        tails x@(_ : xs) = x : tails xs

-- | Parse the @module@ header of a test main for the RTS entry point
-- (@Module.main@, defaulting to @Main.main@).
suiteMainEntry :: FilePath -> IO String
suiteMainEntry mainAbs = do
  r <- try (readFile mainAbs >>= \c -> length c `seq` return c) :: IO (Either SomeException String)
  case r of
    Left _ -> return "Main.main"
    Right content ->
      case [m | l <- lines content, ("module":m:_) <- [words l]] of
        (m:_) -> return (m ++ ".main")
        [] -> return "Main.main"

-- | All @.jstg.json@ documents directly inside a directory.
listJstgDocs :: FilePath -> IO [FilePath]
listJstgDocs dir = do
  entries <- getDirectoryContents dir
  return (sort [dir </> e | e <- entries, ".jstg.json" `isSuffixOf` e])

-- | The module a @.jstg.json@ doc defines, derived from its file name.
-- Verified against all 378 boot + testsuite-closure docs (zero
-- mismatches against each doc's top-level @"module":{"name":...}@): the
-- stem is either @<Module.Dotted>@ (fresh frontend emission, e.g.
-- @Main.jstg.json@) or @<unit>_<Module.Dotted>@ (pre-emitted archives,
-- e.g. @binary-0.8.9.3_Data.Binary.jstg.json@). Module names never
-- contain @_@, so the first @_@ (when present) separates the unit
-- prefix. Pure filename parsing needs no file reads: the top-level
-- module header sits past megabytes of bindings, and a byte-prefix scan
-- would instead catch binder-level @"module":"X"@ import references and
-- misidentify the doc.
docModuleOf :: FilePath -> String
docModuleOf p =
  let base = takeFileName p
      stem =
        if ".jstg.json" `isSuffixOf` base
          then take (length base - length (".jstg.json" :: String)) base
          else base
   in case break (== '_') stem of
        (_, _:rest) -> rest
        _ -> stem

-- | Native POSIX signal shim next to the boot archive, when present.
posiLibPath :: FilePath -> IO (Maybe FilePath)
posiLibPath bootDocs = firstPresent cands
  where
    root = takeDirectory (takeDirectory bootDocs)
    cands =
      [ root </> "boot-archive/native/native/darwin64/libposixsignal.dylib"
      , root </> "boot-archive/native/native/linux64/libposixsignal.so"
      ]

-- | First existing path, if any.
firstPresent :: [FilePath] -> IO (Maybe FilePath)
firstPresent [] = return Nothing
firstPresent (p:ps) = do
  e <- doesFileExist p
  if e then return (Just p) else firstPresent ps

-- | Candidate @unlit@ (literate-Haskell preprocessor) locations. The
-- pinned oracle ships it next to the host GHC; the wrapper @bin@ dir may
-- not carry one, so every @ghc@ and @ghc-jvm-frontend@ invocation passes
-- the resolved path explicitly via @-pgml@ (a missing literate
-- preprocessor is otherwise an environment-dependent failure).
unlitCandidates :: [FilePath]
unlitCandidates =
  [ "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/e4-host-ghc/bin/unlit"
  , "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/cabal-store/stage2/host/aarch64-apple-darwin/bin/unlit"
  ]

-- | Resolve @unlit@ against the live toolchain first, then the pinned
-- candidates plus the toolchain's own @bin@ dir. The oracle keeps @unlit@
-- next to its host GHC (@\<store\>\/e4-host-ghc\/bin\/unlit@) while the
-- wrapper @bin@ dir carries only @ghc@: a refreshed store hash (as seen on
-- the Wave-5A campaign, where the detected toolchain no longer matches the
-- pinned hash) resolves via the derived candidate, and the pins stay as
-- fallback for older layouts. Without this, literate suites (HUnit's
-- @HUnitTestBase.lhs@) fail with GHC's own derived lookup.
resolveUnlit :: Toolchain -> IO (Maybe FilePath)
resolveUnlit tc =
  firstPresent (derivedCandidates ++ unlitCandidates ++ [takeDirectory (tcGhc tc) </> "unlit"])
  where
    storeRoot = takeDirectory (takeDirectory (tcGhc tc))
    derivedCandidates =
      [storeRoot </> "e4-host-ghc" </> "bin" </> "unlit"]

-- | Link flags the compile-time (GHCi\/TH) loader needs, drawn from the
-- link environment: @-l@\/@-L@ entries and @-framework@ pairs. Suite and
-- driver compiles run @--make -no-link@, but Template-Haskell splices still
-- evaluate at compile time inside GHCi, which must resolve FFI symbols then
-- (splitmix's @splitmix-th-test@ evaluates @newSMGen@, needing the
-- dependency archive's C object plus @-framework Security@ for
-- @SecRandomCopyBytes@). Only these loader flags are passed at compile
-- time: raw @ld-options@ words ride the link line alone, where a stray
-- linker-only word can never break compilation.
ghciLoadOpts :: LinkEnv -> [String]
ghciLoadOpts lenv = go (leLinkOpts lenv)
  where
    go [] = []
    go ("-framework":f:rest) = "-framework" : f : go rest
    go (f:rest)
      | "-l" `isPrefixOf` f = f : go rest
      | "-L" `isPrefixOf` f = f : go rest
      | otherwise = go rest

-- | @-pgmL@ args for one @ghc@ invocation (empty when @unlit@ resolves
-- nowhere, in which case GHC falls back to its own lookup). The flag
-- spelling is load-bearing: GHC accepts the lowercase @-pgml@ silently
-- but ignores it for literate preprocessing (the live Wave-5A campaign
-- toolchain failed every @.lhs@ suite with its own derived lookup while
-- @-pgml@ was passed), while the capital-@L@ @-pgmL@ form drives @unlit@.
unlitArgs :: Toolchain -> IO [String]
unlitArgs tc = do
  m <- resolveUnlit tc
  return (case m of Just p -> ["-pgmL", p]; Nothing -> [])

-- | @-pgmL@ args for one @ghc@ invocation over the given EXPLICIT source
-- files, passed ONLY when a literate source (@.lhs@) is listed. An
-- explicitly pinned @-pgmL@ program is observed to leak into the C
-- compiler probe that GHC runs after Template-Haskell bytecode linking
-- (@phase `gcc`: @--print-file-name libiconv.dylib@ executed via
-- @unlit@, which only accepts literate input): every TH-using library
-- (QuickCheck's @Test.QuickCheck.All@, generic-random, ...) then fails
-- with @`unlit' failed in phase `gcc'@ even though @-pgmL@ is meaningless
-- for plain @.hs@ files. Omitting it for @.hs@-only compiles removes the
-- hazard; @.lhs@ compiles keep the pin (a missing literate preprocessor
-- is otherwise an environment-dependent failure).
unlitArgsFor :: Toolchain -> [FilePath] -> IO [String]
unlitArgsFor tc srcs
  | any (".lhs" `isSuffixOf`) srcs = unlitArgs tc
  | otherwise = return []

-- | Frontend-side @unlit@ probe without a 'Toolchain' (the JVM leg only
-- knows the frontend path).
resolveUnlitPath :: IO (Maybe FilePath)
resolveUnlitPath = firstPresent unlitCandidates

-- | Upstream @ghc-options@ for one stanza with every @-Werror@ spelling
-- stripped, so a third-party @.cabal@ can never escalate its own warnings
-- (e.g. newer-GHC warnings such as @[GHC-98887]@) into build failures.
-- The caller appends a single trailing @-Wwarn@, last on the command
-- line, so warnings stay warnings.
sanitizedGhcOptions :: RawStanza -> [String]
sanitizedGhcOptions rs =
  [ w
  | line <- stanzaField rs "ghc-options"
  , w <- words line
  , w /= "-Werror"
  , not ("-Werror=" `isPrefixOf` w)
  ]

-- | @-X@ extensions a stanza enables (@default-extensions@ and the
-- legacy @extensions@ field), passed through so third-party sources see
-- the same language the upstream build used. @other-extensions@ is
-- informational only upstream (Hackage tracking; GHC never enables it),
-- so it is NOT passed: enabling it globally miscompiles stanzas that
-- list several modes there (text-short-0.1.6.1 lists both @Trustworthy@
-- and @Unsafe@) with @Incompatible Safe Haskell flags@ against the
-- per-module pragmas. Safe-Haskell modes (@Safe@, @Trustworthy@,
-- @InferredSafe@) from the active fields are dropped: they are a
-- compile-time restriction, never a language semantic, and a global mode
-- flag collides with per-module pragmas from other stanzas or needlessly
-- disables generalizations the modules rely on. Per-file pragmas apply.
-- See Note [Stanza extensions are not all active] in StackageCabalParser.
stanzaExtensions :: RawStanza -> [String]
stanzaExtensions rs =
  ["-X" ++ e | e <- stanzaFieldList rs "default-extensions"
    ++ stanzaFieldList rs "extensions"
  , e `notElem` ["Safe", "Trustworthy", "InferredSafe"]]

-- | @hs-source-dirs@ of a library stanza, defaulting to @["."]@.
libSrcDirsOf :: RawStanza -> [String]
libSrcDirsOf lib =
  let ds = stanzaFieldList lib "hs-source-dirs"
   in if null ds then ["."] else ds

-- | Source file of one module under the stanza dirs: @.hs@ first, then
-- @.lhs@ and @.hsc@. Returns the absolute path when present.
findModuleFile :: FilePath -> [String] -> String -> IO (Maybe FilePath)
findModuleFile srcDir dirs modName = go dirs
  where
    rel = map dotSlash modName
    dotSlash '.' = '/'
    dotSlash c = c
    go [] = return Nothing
    go (d:ds) = do
      hit <-
        firstPresent
          [srcDir </> d </> rel ++ ext | ext <- [".hs", ".lhs", ".hsc"]]
      case hit of
        Just p -> return (Just p)
        Nothing -> go ds

-- | Library source files restricted to the modules the stanza actually
-- names (@exposed-modules@ + @other-modules@ + @signatures@). Walking
-- the whole source tree instead sweeps benchmark\/test\/example @Main@
-- modules into the library and fails with @[GHC-29235] module
-- 'main:Main' is defined in multiple files@. Autogenerated modules
-- (@Paths_\<pkg\>@) resolve via @-i@ on the build dir at compile time
-- and are not listed here; a 'Left' names genuinely missing files.
-- Implemented via 'libModuleFiles' (defined alongside 'compileLibrary').
libModuleSources :: FilePath -> RawStanza -> IO (Either String [FilePath])
libModuleSources srcDir lib =
  fmap (fmap (map snd)) (libModuleFiles srcDir lib)

-- | Lexer\/parser generators needed by the named library modules: @.x@,
-- @.y@ and literate Happy @.ly@ files sitting next to the mapped
-- sources (e.g. haskell-src-exts' @InternalParser.ly@, declared via
-- @Build-Tools: happy@).
libCodegenNeed :: FilePath -> RawStanza -> IO [String]
libCodegenNeed srcDir lib = do
  let dirs = libSrcDirsOf lib
      rels = [map dotSlash m | m <- stanzaModules lib]
      dotSlash '.' = '/'
      dotSlash c = c
  have <-
    mapM
      (\rel ->
        firstPresent
          [ srcDir </> d </> rel ++ ext
          | d <- dirs
          , ext <- [".x", ".y", ".ly"]
          ])
      rels
  return (ordNub [takeExt p | Just p <- have])
  where
    takeExt f =
      let e = dropExtension f
       in drop (length e) f

-- Note [Internal sublibraries share one build unit]
-- A package may split its library across several stanzas: a main
-- @library@ plus named internal sublibraries (attoparsec-0.14.4 ships
-- @library attoparsec-internal@ with @hs-source-dirs: internal@ under
-- the main @library@, which build-depends on it). The driver builds,
-- registers and links ONE unit per package (single @name-ver@ wave
-- package-DB entry), so every library stanza's modules, sources and
-- options belong to the same GHC invocation. The parser establishes
-- that invariant ('StackageCabalParser.mergeLibraryStanzas' folds all
-- library stanzas into one, dropping same-package sublibrary
-- self-references), but the builder never assumes it: everything below
-- unions across 'libraryStanzas', so a multi-stanza 'CabalFile'
-- reaching 'compileLibrary' directly still compiles every stanza.
-- Taking only the head stanza (as before) compiled just the internal
-- sublibrary for attoparsec, reported @built@, registered a unit
-- exposing only 6 internal modules, and left the 16 real public
-- modules (and every downstream importer, starting with aeson)
-- failing with @missing-module-dep@.

-- | Every @library@ stanza of a package: the main stanza plus any
-- named internal sublibraries. The parser usually merges these into
-- one ('StackageCabalParser.mergeLibraryStanzas'); the union below
-- keeps direct callers correct regardless.
libraryStanzas :: CabalFile -> [RawStanza]
libraryStanzas cf = [s | s <- cfStanzas cf, rsKind s == "library"]

-- | Named library modules with their source files across ALL library
-- stanzas (deduplicated by module name, first stanza wins, exactly as
-- 'libModuleFiles' resolves one stanza). 'Left' names genuinely
-- missing module files (autogenerated @Paths_@ modules excluded).
libModuleFilesAll
  :: FilePath -> [RawStanza] -> IO (Either String [(String, FilePath)])
libModuleFilesAll srcDir libs = do
  let mods =
        ordNub
          [ m
          | s <- libs
          , m <- stanzaModules s
          , not ("Paths_" `isPrefixOf` m)
          ]
      dirs = ordNub (concatMap libSrcDirsOf libs)
  found <- mapM (findModuleFile srcDir (if null dirs then ["."] else dirs)) mods
  let missing = [m | (m, Nothing) <- zip mods found]
  if null missing
    then return (Right [(m, p) | (m, Just p) <- zip mods found])
    else return (Left ("missing-module-source: " ++ unwords (take 5 missing)))

-- | Lexer\/parser generators needed by ALL library stanzas' modules
-- (union of per-stanza 'libCodegenNeed').
libCodegenNeedAll :: FilePath -> [RawStanza] -> IO [String]
libCodegenNeedAll srcDir libs =
  fmap ordNub (fmap concat (mapM (libCodegenNeed srcDir) libs))

-- | @include-dirs@ of a stanza, rooted at the package dir.
stanzaIncludeDirs :: FilePath -> RawStanza -> [FilePath]
stanzaIncludeDirs srcDir rs =
  [srcDir </> d | d <- stanzaFieldList rs "include-dirs"]

-- | @c-sources@ of a stanza, rooted at the package dir.
stanzaCSources :: FilePath -> RawStanza -> [FilePath]
stanzaCSources srcDir rs =
  [srcDir </> c | c <- stanzaFieldList rs "c-sources"]

-- | @cmm-sources@ of a stanza, rooted at the package dir (hand-written
-- C-- implementing @foreign import prim@ stubs, e.g. @atomic-counter@\'s
-- @Counter.cmm@ providing @stg_atomicAddCounterzh@).
stanzaCmmSources :: FilePath -> RawStanza -> [FilePath]
stanzaCmmSources srcDir rs =
  [srcDir </> c | c <- stanzaFieldList rs "cmm-sources"]

-- | Raw @cpp-options@ tokens of a stanza (C preprocessor flags such as
-- @-DCOMPILER_GHC@). Passed to GHC via @-optP@ (uniform single-token
-- prefixing keeps multi-token options like @-include f@ intact), to
-- @hsc2hs@ via @--cflag=@ and to the C compiler raw.
stanzaCppOptions :: RawStanza -> [String]
stanzaCppOptions rs = concatMap words (stanzaField rs "cpp-options")

-- | Raw @cc-options@ tokens of a stanza, passed to the C compiler raw.
stanzaCcOptions :: RawStanza -> [String]
stanzaCcOptions rs = concatMap words (stanzaField rs "cc-options")

-- Note [ghc-paths configure defines]
-- @ghc-paths@ is a @Custom@-setup package: its @Setup.hs@ @postConf@
-- hook probes the configuring GHC (@ghc --print-libdir@, the @ghc@ and
-- @ghc-pkg@ program paths, and @base@'s haddock-html for the doc dir)
-- and generates @-DGHC_PATHS_GHC@, @-DGHC_PATHS_GHC_PKG@,
-- @-DGHC_PATHS_LIBDIR@ and @-DGHC_PATHS_DOCDIR@ @cpp-options@, which
-- @GHC\/Paths.hs@ needs to compile (its @.cabal@ carries no such
-- options). The driver never runs @Setup@\/@configure@ scripts, so
-- without synthesis the library fails deterministically with
-- @Data constructor not in scope: GHC_PATHS_LIBDIR@. For the package
-- named @ghc-paths@ (and only it) the four defines are synthesized
-- from the live toolchain exactly as the @Setup.hs@ hook derives
-- them; every other package keeps its stanza options alone.
--
-- | @-D@ defines standing in for @ghc-paths@' @Setup.hs@ configure
-- step (See Note [ghc-paths configure defines]). Total: every probe
-- has a deterministic fallback (empty lib\/doc dir), so a degraded
-- toolchain still yields a compiling module rather than an exception.
ghcPathsCppOptions :: Toolchain -> IO [String]
ghcPathsCppOptions tc = do
  libdir <- ghcPathsLibDir tc
  docdir <- ghcPathsDocDir tc
  ghcAbs <- makeAbsolute (tcGhc tc)
  pkgAbs <- makeAbsolute =<< resolveGhcPkg tc
  return
    [ "-DGHC_PATHS_GHC=" ++ show ghcAbs
    , "-DGHC_PATHS_GHC_PKG=" ++ show pkgAbs
    , "-DGHC_PATHS_LIBDIR=" ++ show libdir
    , "-DGHC_PATHS_DOCDIR=" ++ show docdir
    ]
  where
    ghcPathsLibDir :: Toolchain -> IO String
    ghcPathsLibDir tc0 = do
      r <- runBounded 30 (tcGhc tc0) ["--print-libdir"] Nothing []
      case prExit r of
        ExitSuccess -> return (takeWhile (/= '\n') (prStdout r))
        _ -> return ""
    -- Mirror the @Setup.hs@ hook: the doc dir is @base@'s haddock-html
    -- entry with a trailing @\/libraries\/base@ stripped, or @""@ when
    -- the package DB carries no such entry.
    ghcPathsDocDir :: Toolchain -> IO String
    ghcPathsDocDir tc0 = do
      mDb <- ghcGlobalDb tc0
      ghcPkg <- resolveGhcPkg tc0
      let dbArgs = case mDb of
            Just d -> ["--global-package-db=" ++ d]
            Nothing -> []
      r <- runBounded 60 ghcPkg (dbArgs ++ ["field", "base", "haddock-html"]) Nothing []
      case prExit r of
        ExitSuccess ->
          -- @ghc-pkg field@ prints the @haddock-html:@ label first;
          -- the doc dir is the first remaining word.
          case [w | w <- words (prStdout r), w /= "haddock-html:"] of
            (h:_) -> return (stripLibrariesBase h)
            [] -> return ""
        _ -> return ""
    stripLibrariesBase :: String -> String
    stripLibrariesBase h =
      let suf = "/libraries/base"
       in if suf `isSuffixOf` h
            then take (length h - length suf) h
            else h

-- | Whether a stanza re-exports modules from another package
-- (@reexported-modules:@, e.g. the @tar@ shim over @tar-internal@). Such
-- a library owns no sources of its own.
hasReexports :: RawStanza -> Bool
hasReexports rs = not (null (stanzaField rs "reexported-modules"))

-- | C macro name for a package: @-@ becomes @_@ (@MIN_VERSION_foo_bar@).
macroPkgName :: String -> String
macroPkgName = map (\c -> if c == '-' then '_' else c)

-- | A @MIN_VERSION_@ comparison for one @major1.major2.minor@ triple, in
-- the shape Cabal's own @cabal_macros.h@ uses.
minVersionMacro :: String -> String -> String
minVersionMacro name ver =
  "#ifndef MIN_VERSION_" ++ m ++ "\n"
    ++ "#define MIN_VERSION_" ++ m ++ "(major1,major2,minor) ( \\\n"
    ++ "  (major1) <  " ++ show x ++ " || \\\n"
    ++ "  (major1) == " ++ show x ++ " && (major2) <  " ++ show y ++ " || \\\n"
    ++ "  (major1) == " ++ show x ++ " && (major2) == " ++ show y ++ " && (minor) <= " ++ show z ++ ")\n"
    ++ "#endif\n"
  where
    m = macroPkgName name
    (x, y, z) = verTriple ver
    verTriple v = case parseInts v of
      (a:b:c:_) -> (a, b, c)
      (a:b:_) -> (a, b, 0)
      (a:_) -> (a, 0, 0)
      _ -> (0, 0, 0)
    parseInts s = [readNum w | w <- splitDot s]
    splitDot s = case break (== '.') s of
      (a, '.':b) -> a : splitDot b
      (a, _) -> [a]
    readNum w = case reads (takeWhile isDigit w) of
      [(n, _)] -> n :: Int
      _ -> 0

-- | Write a Cabal-style @cabal_macros.h@ into a directory: the package's
-- own @VERSION_@\/@PACKAGE_VERSION@ plus @MIN_VERSION_@ for every listed
-- dependency. Third-party sources (and test mains) use these pervasively
-- (@#if MIN_VERSION_...@); without the header the preprocessor fails with
-- @function-like macro used without args@.
writeCabalMacros :: FilePath -> String -> String -> [(String, String)] -> IO ()
writeCabalMacros outDir name ver deps = do
  createDirectoryIfMissing True outDir
  writeFile (outDir </> "cabal_macros.h") content
  where
    m = macroPkgName name
    content =
      unlines
        ( [ "/* package " ++ name ++ "-" ++ ver ++ " (generated) */"
          , "#ifndef VERSION_" ++ m
          , "#define VERSION_" ++ m ++ " \"" ++ ver ++ "\""
          , "#endif"
          , "#ifndef PACKAGE_VERSION"
          , "#define PACKAGE_VERSION \"" ++ ver ++ "\""
          , "#endif"
          ]
            ++ [minVersionMacro d v | (d, v) <- nubDeps deps]
        )
    -- First occurrence wins per dependency name, in one 'Set'
    -- insertion pass (see Note [B3 Native Driver Boot Perf]): the
    -- old @elem@-on-@seen@-list spelling re-scanned the seen names
    -- per entry.
    nubDeps = go Set.empty
      where
        go _ [] = []
        go seen ((d, v):rest)
          | d `Set.member` seen = go seen rest
          | otherwise = (d, v) : go (Set.insert d seen) rest

-- | GHC flags auto-including a generated @cabal_macros.h@, mirroring what
-- Cabal itself passes (@-optP-include -optP<path>@). Without these,
-- third-party sources using @#if MIN_VERSION_...@ guards (tasty,
-- QuickCheck, HUnit, ...) fail with @function-like macro used without
-- args@ even though 'writeCabalMacros' generated the header: @-I@ alone
-- only covers explicit @#include@s, never Cabal's auto-include.
macrosIncludeArgs :: FilePath -> [String]
macrosIncludeArgs macrosHeader = ["-optP-include", "-optP" ++ macrosHeader]

-- | Wave package database holding one registered unit per from-source
-- built library (@work\/pkgdb@). GHC resolves cross-package imports
-- through installed units' @.hi@ files: @-i@ upstream @.hi@ dirs alone
-- are NOT enough, because @ghc --make@ only treats a module as a home
-- module (and consults any @.hi@) once its SOURCE is found on @-i@, and
-- recompiles it downstream otherwise. Registering each built library as
-- a proper unit (with @-this-unit-id@ stamped at its own compile) gives
-- downstream libraries, suites and drivers single-instance units with
-- no recompilation, no duplicate objects and no mixed-flag ABI hazard.
wavePkgDb :: FilePath -> FilePath
wavePkgDb work = work </> "pkgdb"

-- | @-package-db@ flag for one ghc invocation (empty when no wave DB).
pkgDbFlag :: Maybe FilePath -> [String]
pkgDbFlag Nothing = []
pkgDbFlag (Just db) = ["-package-db", db]

-- | Compile-time wave-unit exposure: the wave package DB plus one
-- @-package \<unit\>@ flag per registered from-source built library
-- ('leWaveUnits'). GHC resolves imports of built wave libraries (the
-- depending package's own library included) through installed @.hi@
-- files in the wave DB. Upstream @.hi@ dirs on @-i@ alone are NOT
-- enough: @ghc --make@ only treats a module as a home module (and
-- consults any @.hi@) once its SOURCE is found on @-i@, so a bare
-- @-i@ build dir yields @Could not find module@ for every unit whose
-- sources live under a stanza @hs-source-dirs@ subdir (e.g. Diff's
-- @src\/Data\/Algorithm\/Diff.hs@, Wave-2 @driver-compile:
-- missing-module-dep@). Boot libraries never appear here (they resolve
-- to the oracle global DB via @-package@ 'packageFlags'); the wave map
-- only ever holds non-boot packages, so no boot\/wave unit can collide.
waveUnitFlags :: LinkEnv -> [String]
waveUnitFlags lenv =
  pkgDbFlag (lePkgDb lenv)
    ++ concatMap (\u -> ["-package", u]) (leWaveUnits lenv)

-- | Exact installed unit ids for a stanza's direct library
-- dependencies, drawn from the installed-ID table (boot packages first,
-- then built libraries). The table maps a dependency NAME to the FULL
-- installed unit id (see 'bootUnitIds'): GHC resolves @-package@ and
-- @depends:@ by exact unit id, so @name-ver@ guessing is wrong on
-- toolchains whose installed ids carry an ABI hash suffix (nixpkgs GHC
-- installs @base-4.19.2.0-89e1@). Unknown names are omitted rather than
-- guessed; @ghc-pkg register --force@ proceeds and GHC resolves the
-- rest from the global DB at use time.
-- See Note [Wave depends name exact installed unit ids].
dependsUnitIds :: [(String, String)] -> [String] -> [String]
dependsUnitIds unitIds deps =
  ordNub [u | d <- deps, Just u <- [lookup d unitIds]]

-- Note [Wave depends name exact installed unit ids]
-- A wave unit's @depends:@ field must name the EXACT installed unit
-- ids visible to downstream compiles: GHC matches @depends:@ entries
-- against installed unit ids, so @base-4.19.2.0@ never satisfies a
-- toolchain whose installed id is @base-4.19.2.0-89e1@ (nixpkgs hashes
-- every installed id; the oracle uses unhashed @name-ver@). The macro
-- version table ('bootPackageVersions', plain versions for
-- @MIN_VERSION_@) therefore can NOT feed @depends:@. Boot entries come
-- from 'bootUnitIds' (exact ids from one @ghc-pkg dump@) and wave-built
-- entries are the units' own @name-ver@ ids (minted by 'unitConfText',
-- always unhashed). Both hashed and unhashed toolchains then resolve.

-- | InstalledPackageInfo registration text for one built library unit.
-- Exposed modules are the stanza's modules plus the generated
-- @Paths_\<pkg\>@ (compiled into the build dir and importable by
-- downstream suites); @abi@ carries the campaign content build key so a
-- stale unit can never masquerade as a fresh one.
unitConfText :: String -> String -> [String] -> [String] -> FilePath -> String -> String
unitConfText name ver mods depends buildDir abi =
  unlines
    [ "name: " ++ name
    , "version: " ++ ver
    , "id: " ++ name ++ "-" ++ ver
    , "key: " ++ name ++ "-" ++ ver
    , "exposed: True"
    , "exposed-modules: " ++ unwords (ordNub (mods ++ ["Paths_" ++ map fix name]))
    , "import-dirs: " ++ buildDir
    , "library-dirs: " ++ buildDir
    , "hs-libraries: pkg"
    , "depends: " ++ unwords depends
    , "abi: " ++ abi
    ]
  where
    fix '-' = '_'
    fix c = c

-- | Create the wave package DB unless it already exists (resume keeps the
-- registered units of a previous run).
initPkgDb :: Toolchain -> FilePath -> IO (Either String ())
initPkgDb tc db = do
  e <- doesDirectoryExist db
  if e
    then return (Right ())
    else do
      ghcPkg <- resolveGhcPkg tc
      r <- runBounded 60 ghcPkg ["init", db] Nothing []
      case prExit r of
        ExitSuccess -> return (Right ())
        _ ->
          return
            (Left
               ("pkgdb-init-failure: "
                  ++ take 300 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Register (idempotently: unregister-then-register, both forced) one
-- built library unit into the wave DB stacked over the oracle global DB,
-- so boot-unit dependencies check cleanly. A registration failure is an
-- honest campaign error, never a silent reuse of a stale unit.
registerUnit :: Toolchain -> FilePath -> FilePath -> String -> FilePath -> IO (Either String ())
registerUnit tc globalDb db unitId confPath = do
  ghcPkg <- resolveGhcPkg tc
  let stack = ["--package-db=" ++ globalDb, "--package-db=" ++ db]
  _ <- runBounded 60 ghcPkg (stack ++ ["unregister", "--force", unitId]) Nothing []
  r <- runBounded 60 ghcPkg (stack ++ ["register", "--force", confPath]) Nothing []
  case prExit r of
    ExitSuccess -> return (Right ())
    _ ->
      return
        (Left
           ("pkgdb-register-failure: "
              ++ take 500 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | @ghc --print-global-package-db@: the oracle package database holding
-- the pre-installed boot libraries.
ghcGlobalDb :: Toolchain -> IO (Maybe FilePath)
ghcGlobalDb tc = do
  r <- runBounded 30 (tcGhc tc) ["--print-global-package-db"] Nothing []
  case prExit r of
    ExitSuccess ->
      let db = takeWhile (/= '\n') (prStdout r)
       in return (if null db then Nothing else Just db)
    _ -> return Nothing

-- | Include dirs carrying the RTS headers (home of @HsFFI.h@), for C
-- compiles of third-party @c-sources@. The classic @libdir\/include@
-- layout is tried first; the pinned oracle splits per-package includes
-- (its @rts@ @include-dirs@ live outside @--print-libdir@), so the RTS
-- dirs are additionally resolved from the oracle global package DB via
-- the same explicit-DB plumbing as 'bootPackageVersions'. Only existing
-- dirs are returned, so a stale candidate never breaks the C compile.
ghcIncludeDir :: Toolchain -> IO [FilePath]
ghcIncludeDir tc = do
  r <- runBounded 30 (tcGhc tc) ["--print-libdir"] Nothing []
  let libInc = case prExit r of
        ExitSuccess ->
          let libdir = takeWhile (/= '\n') (prStdout r)
           in [libdir </> "include" | not (null libdir)]
        _ -> []
  ghcPkg <- resolveGhcPkg tc
  mDb <- ghcGlobalDb tc
  let dbArgs = case mDb of
        Just d -> ["--global-package-db=" ++ d]
        Nothing -> []
  rr <- runBounded 60 ghcPkg (dbArgs ++ ["field", "rts", "include-dirs"]) Nothing []
  let rtsInc = case prExit rr of
        ExitSuccess -> words (unwords (map stripField (lines (prStdout rr))))
        _ -> []
      stripField l = case stripPrefix "include-dirs:" l of
        Just rest -> rest
        Nothing -> l
      cands = ordNub (libInc ++ rtsInc)
  have <- mapM doesDirectoryExist cands
  return [d | (d, True) <- zip cands have]

-- | @ghc-pkg@ binary next to the toolchain GHC (oracle layout aware).
resolveGhcPkg :: Toolchain -> IO FilePath
resolveGhcPkg tc = do
  let cands =
        [takeDirectory (tcGhc tc) </> "ghc-pkg"]
          ++ [takeDirectory u </> "ghc-pkg" | u <- unlitCandidates]
  m <- firstPresent cands
  return (case m of Just p -> p; Nothing -> "ghc-pkg")

-- | Exact installed unit ids (@base-4.19.2.0-89e1@ on nixpkgs GHC,
-- @base-4.22.0.0@ on the unhashed oracle) via one @ghc-pkg dump@
-- against the toolchain global package DB, for wave unit @depends:@
-- fields. One call keeps campaign startup cheap; the first record wins
-- per name (the global DB carries one unit per boot library).
-- See Note [Wave depends name exact installed unit ids].
bootUnitIds :: Toolchain -> IO [(String, String)]
bootUnitIds tc = do
  ghcPkg <- resolveGhcPkg tc
  mDb <- ghcGlobalDb tc
  let dbArgs = case mDb of Just d -> ["--global-package-db=" ++ d]; Nothing -> []
  r <- runBounded 60 ghcPkg (dbArgs ++ ["dump"]) Nothing []
  case prExit r of
    ExitSuccess -> return (ordNub (parseDump (lines (prStdout r))))
    _ -> return []
  where
    parseDump = go Nothing []
    go _ acc [] = reverse acc
    go cur acc (l:ls) =
      case (stripField "name:" l, stripField "id:" l, cur) of
        (Just n, _, _) -> go (Just (trim n)) acc ls
        (_, Just i, Just n)
          | n `notElem` map fst acc -> go Nothing ((n, trim i) : acc) ls
        (_, Just _, _) -> go Nothing acc ls
        _ -> go cur acc ls
    stripField tag l =
      let t = dropWhile isSpace l
       in case stripPrefix tag t of
            Just rest -> Just rest
            Nothing -> Nothing
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Globally installed package versions (@base-4.22.0.0@, ...) via
-- @ghc-pkg list@ against the oracle global package DB, for @MIN_VERSION_@
-- macros of boot dependencies. The bare @ghc-pkg list@ (no explicit DB)
-- resolves the tool's own default DB, which is empty for the pinned oracle
-- layout, so the DB is always passed explicitly.
bootPackageVersions :: Toolchain -> IO [(String, String)]
bootPackageVersions tc = do
  ghcPkg <- resolveGhcPkg tc
  mDb <- ghcGlobalDb tc
  let dbArgs = case mDb of Just d -> ["--global-package-db=" ++ d]; Nothing -> []
  r <- runBounded 60 ghcPkg (dbArgs ++ ["list", "--simple-output"]) Nothing []
  case prExit r of
    ExitSuccess -> return (concatMap splitVers (words (prStdout r)))
    _ -> return []
  where
    splitVers w = case splitNameVer w of Just nv -> [nv]; Nothing -> []
    splitNameVer s =
      let (vrev, rest) = break (== '-') (reverse s)
       in case rest of
            ('-':nrev)
              | not (null vrev) && all (\c -> isDigit c || c == '.') vrev ->
                  Just (reverse nrev, reverse vrev)
            _ -> Nothing

-- | Link options a library stanza contributes to final test\/driver
-- executables: @-l@\/@-L@ from @extra-libraries@\/@extra-lib-dirs@,
-- macOS @-framework@ entries and raw @ld-options@.
stanzaLinkOpts :: RawStanza -> [String]
stanzaLinkOpts rs =
  ["-l" ++ l | l <- stanzaFieldList rs "extra-libraries"]
    ++ ["-L" ++ d | d <- stanzaFieldList rs "extra-lib-dirs"]
    ++ concatMap (\f -> ["-framework", f]) (stanzaFieldList rs "frameworks")
    ++ concatMap words (stanzaField rs "ld-options")

-- | Whether the JVM differential leg applies to a package: native-code
-- modules (@c-sources@, @.hsc@ files, @foreign import@s) have no JVM
-- semantics in this campaign, so the leg is skipped up front with an
-- explicit @compile-failure:jvm-native-code-unsupported@ bucket rather
-- than risking a divergence verdict. Pure-Haskell packages return
-- 'Nothing' (the leg runs). This is a principled applicability rule,
-- decided before either leg runs.
nativeCodeSkip :: CabalFile -> FilePath -> IO (Maybe String)
nativeCodeSkip cf srcDir = do
  -- All library stanzas
  -- (See Note [Internal sublibraries share one build unit]): native
  -- code in ANY stanza rules the JVM leg out.
  let libs = libraryStanzas cf
  case [s | s <- libs, not (null (stanzaCSources srcDir s))] of
    (s:_) ->
      return
        (Just ("jvm-native-code-unsupported:c-sources:" ++ rsName s))
    [] -> do
      eFiles <-
        if null libs
          then return (Right [])
          else libModuleFilesAll srcDir libs
      let files = either (const []) (map snd) eFiles
      hscd <-
        mapM
          (\p -> do
            e <- doesFileExist p
            return (e && ".hsc" `isSuffixOf` p))
          files
      if or hscd
        then return (Just "jvm-native-code-unsupported:hsc")
        else do
          ffis <- mapM hasForeign files
          if or ffis
            then return (Just "jvm-native-code-unsupported:foreign-import")
            else return Nothing
  where
    hasForeign p = do
      r <- try (readFile p >>= \c -> length c `seq` return c) :: IO (Either SomeException String)
      case r of
        Left _ -> return False
        Right c -> return ("foreign import" `isInfixOf'` c)
    isInfixOf' q s = any (q `isPrefixOf`) (tailsOf s)
    tailsOf [] = []
    tailsOf x@(_:xs) = x : tailsOf xs

-- | Split a @\"bucket: detail\"@ failure string into a clean taxonomy
-- slug and raw detail. Buckets may contain bare colons (e.g.
-- @codegen-tool-missing:alex@) but never colon+space; the split is on
-- the FIRST colon+space, so raw compiler chatter stays in the detail.
-- Verdicts render only the slug; the detail rides in @srDetail@.
splitBucket :: String -> (String, String)
splitBucket s
  -- Applicability pre-refusals carry bare-colon details with no
  -- colon+space separator (e.g.
  -- @jvm-native-code-unsupported:c-sources:lib@); without this clause
  -- they collapse to @unknown-compile-failure@ instead of their honest
  -- @compile-failure:jvm-native-code-unsupported@ verdict.
  | tag `isPrefixOf` s =
      (tag, dropWhile (== ':') (drop (length tag) s))
  | otherwise = go "" s
  where
    tag = "jvm-native-code-unsupported"
    go acc (':':' ':rest) = (acc, rest)
    go acc (c:cs) = go (acc ++ [c]) cs
    go acc [] = ("unknown-compile-failure", acc)

-- | Warning flags silencing the Safe-Haskell inference group. GHC warns
-- (e.g. @[GHC-98887]@, @-XGeneralizedNewtypeDeriving is not allowed in
-- Safe Haskell@) when a per-module @Safe@ pragma meets a globally active
-- generalization; the trailing @-Wwarn@ already keeps those non-fatal and
-- these flags silence the noise outright.
safeWarningFlags :: [String]
safeWarningFlags = ["-Wno-safe", "-Wno-trustworthy-safe", "-Wno-unsafe"]

-- | First existing path, if any.
firstExistingFile :: [FilePath] -> IO (Maybe FilePath)
firstExistingFile [] = return Nothing
firstExistingFile (p:ps) = do
  e <- doesFileExist p
  if e then return (Just p) else firstExistingFile ps

-- | Report-header status for the JVM target legs, from the live probe:
-- @available (temurin+graalvm)@ when the frontend, compiler\/RTS jars,
-- boot docs, Temurin 25 and GraalVM 25 @java@s all resolved;
-- @available (temurin-only; graalvm: <reason>)@ when only Temurin
-- resolved; otherwise the probe's short reason. Headers render this
-- status instead of hardcoding a blocked message.
targetProbeStatus :: TargetProbe -> String
targetProbeStatus (TargetAvailable _ _ _ _ _ _ jg) =
  case jg of
    Just _ -> "available (temurin+graalvm)"
    Nothing ->
      "available (temurin-only; graalvm: no GraalVM 25 java: "
        ++ "set GRAALVM_JAVA_BIN or install the pinned nix store path)"
targetProbeStatus (TargetUnavailable why) = "blocked: " ++ take 100 (oneLine why)
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Short GraalVM-leg status for the report header.
graalProbeStatus :: TargetProbe -> String
graalProbeStatus (TargetAvailable _ _ _ _ _ _ (Just _)) = "available"
graalProbeStatus (TargetAvailable {}) = "unavailable: no GraalVM 25 java"
graalProbeStatus (TargetUnavailable why) = "unavailable: " ++ take 100 why

-- | Static archive holding one built library's objects
-- (@\<pkgBuildDir\>/libpkg.a@). Linking archives instead of hundreds of
-- per-module @.o@ paths keeps suite\/driver link lines far below
-- @ARG_MAX@ (GHC's @cc@ spawn otherwise dies with @posix_spawnp:
-- resource exhausted@) and stops @ld@ from pulling in unreferenced
-- objects carrying unused FFI symbols.
pkgArchivePath :: FilePath -> FilePath
pkgArchivePath buildDir = buildDir </> "libpkg.a"

-- | Pack collected objects into the package archive via @\/usr\/bin\/ar
-- rcs@. Runs with @cwd = buildDir@ over paths relative to it, so @ar@
-- itself never approaches @ARG_MAX@. Empty object lists (re-export
-- shims) yield no archive.
archiveObjects :: FilePath -> [FilePath] -> IO (Either String (Maybe FilePath))
archiveObjects buildDir objs
  | null objs = return (Right Nothing)
  | otherwise = do
      let out = pkgArchivePath buildDir
          rels = map (makeRelative buildDir) objs
      r <- runBounded 300 "/usr/bin/ar" (["rcs", out] ++ rels) (Just buildDir) []
      case prExit r of
        ExitSuccess -> do
          ok <- doesFileExist out
          if ok
            then return (Right (Just out))
            else return (Left ("ar-failure: archive missing after ar rcs: " ++ out))
        _ ->
          return
            (Left
               ("ar-failure: "
                  ++ take 400 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Attempt a JVM differential leg for already-emitted test sources:
-- frontend JSTG emission, @ghcjvm.compiler.Main@ compilation against the
-- boot docs, then @ghcjvm.rts.Main@ execution under Temurin 25.
-- Any stage failure yields @(Nothing, reason)@: absence or breakage is an
-- explicit compile-failure bucket, never an implicit skip or a fake pass.
-- Boot imports resolve to the pre-emitted boot docs at link time and to the
-- installed boot packages at emission time (@-package@ flags); unpacked
-- boot sources must stay out of @idirs@ (callers filter them) so the
-- frontend never ingests raw boot sources as home modules. The two
-- exceptions are 'jvmFromSourceBootLibs' (@pretty@, @parsec@), which have
-- no pre-emitted docs: callers keep their unpacked sources on @idirs@
-- and pass @-hide-package@\/@-XCPP@ via @feExtra@ so the frontend emits
-- them as home modules. When the probe boot dir ships a sibling
-- @boot-links-stored.jar@, it is passed via @--cp@ so statically-linked
-- cross-JAR workers (e.g. the @memcmp@ worker behind
-- @Data.ByteString.Internal.Type.$wcompareBytes@) resolve at compile time
-- instead of refusing at guest startup.
runJvmLeg
  :: TargetProbe
  -> String
  -> FilePath
  -> String
  -> [FilePath]
  -> [FilePath]
  -> [String]
  -> [String]
  -> IO (Maybe LegResult, String)
runJvmLeg probe seed work entry targets idirs boots feExtra =
  case probe of
    TargetUnavailable why ->
      return (Nothing, "target-backend-unavailable: " ++ take 120 why)
    TargetAvailable fe cj rj bd mcd jv _ -> runJvmLegOn fe cj rj bd mcd jv "jvm" seed work entry targets idirs boots feExtra

-- | GraalVM 25 differential leg: same jars and docs as the Temurin leg,
-- only the @java@ launcher differs. A missing GraalVM @java@ is an
-- explicit @graal-backend-unavailable@ bucket, never a skip or a fake.
runJvmGraalLeg
  :: TargetProbe
  -> String
  -> FilePath
  -> String
  -> [FilePath]
  -> [FilePath]
  -> [String]
  -> [String]
  -> IO (Maybe LegResult, String)
runJvmGraalLeg probe seed work entry targets idirs boots feExtra =
  case probe of
    TargetUnavailable why ->
      return (Nothing, "target-backend-unavailable: " ++ take 120 why)
    TargetAvailable fe cj rj bd mcd _ jg ->
      case jg of
        Nothing ->
          return (Nothing, "graal-backend-unavailable: no GraalVM 25 java")
        Just j -> runJvmLegOn fe cj rj bd mcd j "graal" seed work entry targets idirs boots feExtra

-- | Shared JVM-leg engine over an explicit @java@ launcher. The @label@
-- tags failure buckets with the launching backend.
runJvmLegOn
  :: FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> Maybe FilePath
  -> FilePath
  -> String
  -> String
  -> FilePath
  -> String
  -> [FilePath]
  -> [FilePath]
  -> [String]
  -> [String]
  -> IO (Maybe LegResult, String)
runJvmLegOn fe cj rj bd mcd jv label seed work entry targets idirs boots feExtra = do
      let jstgDir = work </> "jstg"
          objDir = work </> "obj"
          runDir = work </> "run"
          guestJar = work </> "guest.jar"
      createDirectoryIfMissing True jstgDir
      createDirectoryIfMissing True objDir
      createDirectoryIfMissing True runDir
      unlit <- resolveUnlitPath
      -- Capital-@L@ @-pgmL@: the lowercase @-pgml@ spelling is silently
      -- ignored (same defect as the native-leg pin; see 'unlitArgs').
      let unlitFlags = case unlit of Just p -> ["-pgmL", p]; Nothing -> []
      fr <-
        runBounded 300 fe
          (unlitFlags
              ++ ["--jstg-out", jstgDir, "-O1", "-no-link", "-XHaskell2010"]
              ++ packageFlags boots
              ++ feExtra
              ++ ["-i" ++ d | d <- idirs]
              ++ ["-outputdir", objDir]
              ++ targets
          )
          (Just work)
          []
      docs <- listJstgDocs jstgDir
      if null docs
        then
          return
            (Nothing, "jvm-frontend-no-docs: " ++ label ++ " " ++ take 200 (oneLine (prStderr fr)))
        else do
          boot <- listJstgDocs bd
          closure <- case mcd of
            Just cd -> listJstgDocs cd
            Nothing -> return []
          -- Home-unit docs win: drop any boot/closure doc whose module
          -- the frontend just emitted, avoiding duplicate-module
          -- refusal while linking the full dependency closure
          -- (testsuite-closure docs supply parsec/pretty/containers/
          -- binary/... units missing from the boot archive).
          let homeMods = ordNub (map docModuleOf docs)
              extra = [p | p <- boot ++ closure, docModuleOf p `notElem` homeMods]
              -- Stored cross-JAR worker index: the compiler falls back to
              -- <cwd>/.build/boot-archive, but the campaign work dir is not
              -- the repo root, so pass the probe boot dir's sibling jar
              -- explicitly when present.
              storedJar = takeDirectory bd </> "boot-links-stored.jar"
          haveStored <- doesFileExist storedJar
          let cpArgs = if haveStored then ["--cp", storedJar] else []
          cr <-
            runBounded 600 jv
              ( [ "-Xmx2g", "-cp", cj ++ ":" ++ rj
                , "ghcjvm.compiler.Main", "--jar", guestJar
                ]
                  ++ cpArgs
                  ++ docs
                  ++ extra
              )
              (Just work)
              []
          jarOk <- doesFileExist guestJar
          case prExit cr of
            ExitSuccess | jarOk -> runRtsPhase jv rj bd runDir guestJar entry seed
            _ ->
              return
                ( Nothing
                , "jvm-compile-failure: " ++ label ++ " "
                    ++ take 200 (oneLine (prStdout cr ++ "\n" ++ prStderr cr))
                )
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Execute a linked guest jar under the JVM RTS with hermetic seed env.
runRtsPhase
  :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> String -> String
  -> IO (Maybe LegResult, String)
runRtsPhase jv rj bootDocs runDir guestJar entry seed = do
  posi <- posiLibPath bootDocs
  let tmpd = runDir </> "tmp"
  createDirectoryIfMissing True tmpd
  rr <-
    runBounded 180 jv
      ( ["--enable-native-access=ALL-UNNAMED"]
          ++ ["-Dghcjvm.posi.lib=" ++ p | Just p <- [posi]]
          ++ [ "-Xmx1g", "-cp", rj, "ghcjvm.rts.Main"
             , "--profile", "native", "--io", guestJar, entry
             ]
      )
      (Just runDir)
      (("TMPDIR", tmpd) : seedEnv seed)
  let code =
        case prExit rr of
          ExitSuccess -> 0
          ExitFailure n -> n
  return
    ( Just
        LegResult
          { lrExit = code
          , lrTimedOut = prTimedOut rr
          , lrStdout = prStdout rr
          , lrStderr = prStderr rr
          , lrSummary =
              parseFrameworkSummary code (prStdout rr ++ "\n" ++ prStderr rr)
          }
    , ""
    )
  where
    seedEnv s =
      [ ("QUICKCHECK_SEED", s)
      , ("TASTY_QUICKCHECK_SEED", s)
      , ("HSPEC_SEED", s)
      , ("HUNIT_SEED", s)
      , ("GHC_RTS_SEED", s)
      ]

-- | Unpack an @.tar.gz@ sdist into @scratch\/unpacked-\<pkgId\>@.
unpackSdist :: FilePath -> String -> FilePath -> IO (Either String FilePath)
unpackSdist scratch pkgId tarball = do
  createDirectoryIfMissing True scratch
  r <- runBounded 120 "tar" ["xzf", tarball, "-C", scratch] Nothing []
  case prExit r of
    ExitSuccess -> do
      top <- topDir scratch pkgId
      case top of
        Just d -> return (Right d)
        Nothing -> return (Left ("no top dir after unpack in " ++ scratch))
    _ -> return (Left ("tar failed: " ++ take 500 (prStderr r)))
  where
    -- The expected top dir (@scratch\/pkgId@) wins outright: scanning the
    -- whole scratch for the first directory holding any @.cabal@ file
    -- resolves every package to whichever unpacked first (e.g. all suites
    -- running @parsec-tests@ sources).
    topDir dir pkg = do
      let direct = dir </> pkg
      isD <- doesDirectoryExist direct
      if isD
        then do
          cf <- findCabalFile direct
          case cf of
            Just _ -> return (Just direct)
            Nothing -> scanTop dir pkg
        else scanTop dir pkg
    scanTop dir pkg = do
      entries <- getDirectoryContents dir
      let cands = [dir </> e | e <- entries, e /= "." && e /= ".."]
      pickTop cands pkg
    pickTop [] _ = return Nothing
    pickTop (c:cs) pkg = do
      isD <- doesDirectoryExist c
      cf <- if isD then findCabalFile c else return Nothing
      case cf of
        Just _ -> return (Just c)
        Nothing ->
          if isD && takeFileName c == pkg
            then return (Just c)
            else pickTop cs pkg

-- | Find the @.cabal@ file directly inside a directory.
findCabalFile :: FilePath -> IO (Maybe FilePath)
findCabalFile dir = do
  entries <- getDirectoryContents dir
  let cands = [dir </> e | e <- entries, ".cabal" `isSuffixOf` e]
  case cands of
    (c:_) -> return (Just c)
    [] -> return Nothing

-- | All @.hs@\/@.hsc@\/@.lhs@ files under source dirs (relative to root).
listHsSources :: FilePath -> [FilePath] -> IO [FilePath]
listHsSources root dirs = do
  found <- mapM (walk (root </> "")) rels
  return (sort (ordNub (concat found)))
  where
    rels = if null dirs then ["."] else dirs
    walk base rel = do
      let dir = if rel == "." then base else base </> rel
      isD <- doesDirectoryExist dir
      if not isD
        then return []
        else do
          entries <- getDirectoryContents dir
          let proper = [e | e <- entries, e /= "." && e /= ".."]
          fmap concat
            (mapM
               (\e -> do
                  let p = dir </> e
                      rp = if rel == "." then e else rel </> e
                  isSub <- doesDirectoryExist p
                  if isSub
                    then walk base rp
                    else
                      return
                        [ rp
                        | any (`isSuffixOf` e) [".hs", ".hsc", ".lhs"]
                        , not (isSetupShim rel e)
                        ])
               proper)

-- | A package-root @Setup.hs@\/@Setup.lhs@ shim is a build script, never a
-- library module: with @hs-source-dirs: .@ it would otherwise collide with
-- the library as a duplicate @Main@.
isSetupShim :: FilePath -> FilePath -> Bool
isSetupShim rel e = rel == "." && (e == "Setup.hs" || e == "Setup.lhs")

-- | Codegen tools needed by library sources (@.x@\/@.y@ files).
hasCodegenNeed :: FilePath -> [FilePath] -> IO [String]
hasCodegenNeed root dirs = do
  files <- walkAll root rels
  return (ordNub [ext | f <- files, ext <- [takeExt f], ext == ".x" || ext == ".y"])
  where
    rels = if null dirs then ["."] else dirs
    takeExt f =
      let e = dropExtension f
       in drop (length e) f
    walkAll base rs = fmap concat (mapM (walk base) rs)
    walk base rel = do
      let dir = if rel == "." then base else base </> rel
      isD <- doesDirectoryExist dir
      if not isD
        then return []
        else do
          entries <- getDirectoryContents dir
          let proper = [e | e <- entries, e /= "." && e /= ".."]
          fmap concat
            (mapM
               (\e -> do
                  let p = dir </> e
                      rp = if rel == "." then e else rel </> e
                  isSub <- doesDirectoryExist p
                  if isSub then walk base rp else return [rp])
               proper)

-- | Valid Haskell module name for @Paths_\<pkg\>@.
pkgModuleName :: String -> String
pkgModuleName pkg = "Paths_" ++ map fix pkg
  where
    fix '-' = '_'
    fix c
      | isAlphaNum c || c == '_' = c
      | otherwise = '_'

-- | Generate @Paths_\<pkg\>.hs@ (version + data-dir accessors pointing at the
-- unpacked dir so golden/data-file tests work).
generatePathsModule :: String -> String -> FilePath -> FilePath -> IO FilePath
generatePathsModule pkg ver unpackedDir outDir = do
  let modName = pkgModuleName pkg
      out = outDir </> modName ++ ".hs"
      content =
        unlines
          -- Explicit @Prelude@ imports: the generated module must stay
          -- clean under @NoImplicitPrelude@ (e.g. regex-base), mirroring
          -- Cabal's own autogen modules which never rely on an implicit
          -- Prelude.
          [ "module " ++ modName ++ " (version, getDataDir, getBinDir, getLibDir, getDataFileName) where"
          , "import Data.Version (Version (..))"
          , "import Prelude (FilePath, IO, return)"
          , "import System.FilePath ((</>))"
          , "version :: Version"
          , "version = Version " ++ show (map parseInt (splitDot ver)) ++ " []"
          , "getDataDir, getBinDir, getLibDir :: IO FilePath"
          , "getDataDir = return " ++ show unpackedDir
          , "getBinDir = return " ++ show unpackedDir
          , "getLibDir = return " ++ show unpackedDir
          , "getDataFileName :: FilePath -> IO FilePath"
          , "getDataFileName f = return (" ++ show unpackedDir ++ " </> f)"
          ]
  createDirectoryIfMissing True outDir
  writeFile out content
  return out
  where
    splitDot s = case break (== '.') s of
      (a, '.':b) -> a : splitDot b
      (a, _) -> [a]
    parseInt :: String -> Int
    parseInt w = case reads w of
      [(n, _)] -> n
      _ -> 0

-- Note [Configure packages run their own configure script]
-- Packages with top-level @build-type: Configure@ (e.g. network-3.2.14.0)
-- generate build inputs with the package's own @configure@ script before
-- any compiler runs: @AC_CONFIG_HEADERS@ materializes headers such as
-- @include\/HsNetworkConfig.h@ (probed from the live C toolchain), which
-- shipped headers (@include\/HsNetDef.h@) and every @.hsc@ including
-- them unconditionally @#include@. The driver never ran that script, so
-- the whole class died deterministically at the first @.hsc@ with
-- @fatal error: 'HsNetworkConfig.h' file not found@ (live Wave-5B probe:
-- @build-failed:hsc2hs-failure@ on @Network.Socket.ByteString.IO@),
-- blocking every downstream package (http-client\/http-conduit\/...).
-- Cabal runs @configure@ for exactly this class (@Setup configure@), so
-- the driver does the same: when the package's build type (see
-- 'StackageCabalParser.cabalBuildType') is @Configure@ (case-insensitive)
-- AND a @configure@ script ships in the unpacked sources, it runs via
-- @sh@ with the unpacked dir as cwd (no exec bit required), the
-- toolchain C compiler pinned via @CC@, and a bounded wall clock. A
-- failing script is an honest @configure-failure@ bucket, never a crash.
-- Narrow by construction: @Simple@\/other-typed packages never execute
-- the script (many ship an inert file named @configure@), and a
-- @Configure@ package shipping no script keeps the old path (later
-- stages fail honestly if generated inputs were truly needed).
-- @Custom@-setup packages (@Setup.hs@ hooks such as ghc-paths' defines)
-- stay out of scope: their hooks run Haskell, not a script
-- (See Note [ghc-paths configure defines] for the synthesis
-- precedent).
--
-- | The package's @build-type:@ read from its @.cabal@ file (@""@ when
-- the file is missing or unreadable, i.e. Simple semantics).
packageBuildType :: FilePath -> IO String
packageBuildType srcDir = do
  mCabal <- findCabalFile srcDir
  case mCabal of
    Nothing -> return ""
    Just p -> do
      r <- try (readFile p >>= \c -> length c `seq` return c) :: IO (Either SomeException String)
      case r of
        Left _ -> return ""
        Right content -> return (cabalBuildType content)

-- | Run a @Configure@-type package's own @configure@ script
-- (See Note [Configure packages run their own configure script]).
-- Non-Configure packages and Configure packages shipping no script
-- are a no-op success.
runConfigureScript :: Toolchain -> FilePath -> String -> IO (Either String ())
runConfigureScript tc srcDir buildType
  | map toLower (trimAscii buildType) /= "configure" = return (Right ())
  | otherwise = do
      have <- doesFileExist (srcDir </> "configure")
      if not have
        then return (Right ())
        else do
          r <- runBounded 300 "sh" ["configure"] (Just srcDir) ccEnv
          case prExit r of
            ExitSuccess -> return (Right ())
            _ ->
              return
                (Left
                   ("configure-failure: "
                      ++ take 400 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
  where
    ccEnv = case tcCc tc of Just c -> [("CC", c)]; Nothing -> []
    trimAscii = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Run @hsc2hs@ on one @.hsc@ source into the generated tree, preserving
-- the module's relative path so @--make@ attributes the output @.o@ to
-- the right module. Include dirs ride along as @-I@\/@--cflag@.
runHsc2hsFor
  :: Toolchain -> FilePath -> [FilePath] -> [String] -> (String, FilePath)
  -> IO (Either String FilePath)
runHsc2hsFor tc genRoot incDirs cppOpts (modName, hscAbs) = do
  hsc2hs <- resolveHsc2hs tc
  -- The generated @cabal_macros.h@ is auto-included into @.hsc@
  -- preprocessing too, exactly like the GHC leg's @-optP-include@:
  -- real-world @.hsc@ files guard on @MIN_VERSION_@ (clock's
  -- @System.Clock@ on @MIN_VERSION_base@), and without the header the C
  -- preprocessor fails every version-guarded @.hsc@ deterministically.
  -- Absolute path: the preprocessor runs with the source dir as cwd, so
  -- a build-tree-relative header path would miss.
  absMacros <- makeAbsolute (takeDirectory genRoot </> "cabal_macros.h")
  let out = genRoot </> map dotSlash modName ++ ".hs"
      dotSlash '.' = '/'
      dotSlash c = c
  createDirectoryIfMissing True (takeDirectory out)
  r <-
    runBounded 300 hsc2hs
      (concatMap (\d -> ["-I" ++ d, "--cflag=-I" ++ d]) incDirs
        ++ map ("--cflag=" ++) cppOpts
        ++ ["--cflag=-include", "--cflag=" ++ absMacros]
        ++ ["-o", out, hscAbs])
      (Just (takeDirectory hscAbs))
      []
  case prExit r of
    ExitSuccess -> do
      e <- doesFileExist out
      if e
        then return (Right out)
        else return (Left ("hsc2hs-failure: no output for " ++ modName))
    _ ->
      return
        (Left
           ("hsc2hs-failure: " ++ modName ++ ": "
              ++ take 400 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
  where
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Resolve the @hsc2hs@ binary: explicit toolchain path wins, then the
-- oracle layout next to the pinned @unlit@, then the toolchain @bin@ dir.
resolveHsc2hs :: Toolchain -> IO FilePath
resolveHsc2hs tc = do
  let cands =
        [tcHsc2hs tc]
          ++ [takeDirectory u </> "hsc2hs" | u <- unlitCandidates]
          ++ [takeDirectory (tcGhc tc) </> "hsc2hs"]
  m <- firstPresent cands
  return (case m of Just p -> p; Nothing -> "hsc2hs")

-- | Compile C sources with the toolchain C compiler into the package
-- @cbits@ objdir, with the stanza @cc-options@ raw and GHC's own include
-- dir (home of @HsFFI.h@) on the search path. Returns the produced @.o@
-- files (empty when there are no C sources).
compileCSources
  :: Toolchain -> FilePath -> [FilePath] -> [FilePath] -> [String]
  -> IO (Either String [FilePath])
compileCSources tc objDir incDirs cSrcs ccOpts = do
  haveDir <- doesDirectoryExist objDir
  if haveDir then removeDirectoryRecursive objDir else return ()
  createDirectoryIfMissing True objDir
  ghcInc <- ghcIncludeDir tc
  let allInc = ordNub (incDirs ++ ghcInc)
      cc = case tcCc tc of Just c -> c; Nothing -> "cc"
  go allInc cc (zip [0 :: Int ..] cSrcs)
  where
    go _ _ [] = fmap Right (collectObjects objDir)
    go ai cc ((n, c):cs) = do
      let out = objDir </> ("cbits_" ++ show n ++ ".o")
      r <-
        runBounded 300 cc
          (concatMap (\d -> ["-I" ++ d]) ai ++ ccOpts ++ ["-c", c, "-o", out])
          Nothing
          []
      case prExit r of
        ExitSuccess -> go ai cc cs
        _ ->
          return
            (Left
               ("c-compile-failure: "
                  ++ take 400 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Compile hand-written C-- sources with GHC itself into the package
-- @cmm@ objdir. These implement @foreign import prim@ stubs (e.g.
-- @atomic-counter@\'s @Counter.cmm@ defining @stg_atomicAddCounterzh@);
-- without them every downstream link fails with undefined Cmm symbols.
-- Returns the produced @.o@ files (empty when there are no Cmm sources).
compileCmmSources
  :: Toolchain -> FilePath -> [FilePath] -> [FilePath] -> [String]
  -> IO (Either String [FilePath])
compileCmmSources tc objDir incDirs cmmSrcs cppOpts = do
  haveDir <- doesDirectoryExist objDir
  if haveDir then removeDirectoryRecursive objDir else return ()
  createDirectoryIfMissing True objDir
  go (zip [0 :: Int ..] cmmSrcs)
  where
    go [] = fmap Right (collectObjects objDir)
    go ((n, c):cs) = do
      let out = objDir </> ("cmm_" ++ show n ++ ".o")
      r <-
        runBounded 300 (tcGhc tc)
          (concatMap (\d -> ["-I" ++ d]) incDirs
            ++ map ("-optP" ++) cppOpts
            ++ ["-c", c, "-o", out])
          Nothing
          []
      case prExit r of
        ExitSuccess -> go cs
        _ ->
          return
            (Left
               ("cmm-compile-failure: "
                  ++ take 400 (oneLine (prStdout r ++ "\n" ++ prStderr r))))
    oneLine = map (\c -> if c == '\n' then ' ' else c)

-- | Named library modules with their source files. 'Left' names genuinely
-- missing module files (autogenerated @Paths_@ modules excluded).
libModuleFiles
  :: FilePath -> RawStanza -> IO (Either String [(String, FilePath)])
libModuleFiles srcDir lib = do
  let mods =
        [m | m <- stanzaModules lib, not ("Paths_" `isPrefixOf` m)]
  found <- mapM (findModuleFile srcDir (libSrcDirsOf lib)) mods
  let missing = [m | (m, Nothing) <- zip mods found]
  if null missing
    then return (Right [(m, p) | (m, Just p) <- zip mods found])
    else return (Left ("missing-module-source: " ++ unwords (take 5 missing)))

-- | Compile a library stanza to @.o@\/@.hi@ in the build dir. Only the
-- modules the stanza names are compiled (benchmark\/test\/example
-- @Main@s never enter the library, fixing @[GHC-29235]@); upstream @.hi@
-- dirs typecheck imports without recompiling upstream sources (fixing
-- duplicate-symbol links); C sources ride along via the toolchain C
-- compiler and @.hsc@ via @hsc2hs@. Upstream @ghc-options@ pass through
-- with @-Werror@ stripped and a single trailing @-Wwarn@ last on the
-- command line, and the resolved @unlit@ is fixed via @-pgml@, so
-- third-party builds never depend on ambient warning\/tool state. The
-- build dir is wiped first so stale objects from older globs can never
-- leak into the collected link set.
compileLibrary
  :: Toolchain
  -> TargetProfile
  -> CabalFile
  -> FilePath
  -> FilePath
  -> [FilePath]
  -> [FilePath]
  -> [(String, String)]
  -> [String]
  -> Maybe FilePath
  -> IO BuildOutcome
compileLibrary tc _tp cf srcDir buildDir upstreamHiDirs upstreamIncDirs depVers builtUnits mPkgDb = do
  r <- try (buildIt :: IO BuildOutcome)
  case r of
    Right o -> return o
    Left e -> return (BuildFailed "compile-exception" (show (e :: SomeException)))
  where
    buildIt = do
      -- Every library stanza (main plus internal sublibraries, if any;
      -- See Note [Internal sublibraries share one build unit]) compiles
      -- into the single package unit. Head-only selection silently
      -- dropped whole stanzas (attoparsec's main library).
      let libs = libraryStanzas cf
      case libs of
        [] -> return (BuildFailed "no-library-stanza" "no library stanza to build")
        _ -> do
          buildType <- packageBuildType srcDir
          conf <- runConfigureScript tc srcDir buildType
          case conf of
            Left err -> return (BuildFailed "configure-failure" err)
            Right () -> do
              codegen <- libCodegenNeedAll srcDir libs
              case checkCodegen codegen of
                Just b -> return (BuildFailed b ("needs codegen: " ++ show codegen))
                Nothing -> do
                  srcs <- libModuleFilesAll srcDir libs
                  case srcs of
                    Left err -> return (BuildFailed "missing-module-source" err)
                    Right modFiles -> do
                      -- Wipe first: generated trees (@hscgen@) and stale
                      -- objects from older globs must never leak into the
                      -- collected link set.
                      haveDir <- doesDirectoryExist buildDir
                      if haveDir then removeDirectoryRecursive buildDir else return ()
                      _ <- generatePathsModule (cfName cf) (cfVersion cf) srcDir buildDir
                      writeCabalMacros buildDir (cfName cf) (cfVersion cf) depVers
                      createDirectoryIfMissing True buildDir
                      -- Configure-step defines for @ghc-paths@ (only that
                      -- package; See Note [ghc-paths configure defines]).
                      -- Every other package keeps its stanza options alone.
                      extraCppOpts <-
                        if cfName cf == "ghc-paths"
                          then ghcPathsCppOptions tc
                          else return []
                      let isHsc (_, p) = ".hsc" `isSuffixOf` p
                          (hscFiles, hsFiles) =
                            (filter isHsc modFiles, [p | (_, p) <- filter (not . isHsc) modFiles])
                          -- The generated @cabal_macros.h@ lives in the build
                          -- dir, so it is always on the preprocessor path.
                          -- All stanzas' dirs and defines ride along (file
                          -- order); options stay un-deduplicated because flag
                          -- order is significant to GHC and the C compiler.
                          incDirs =
                            ordNub
                              (buildDir
                                : concatMap (stanzaIncludeDirs srcDir) libs
                                  ++ upstreamIncDirs)
                          cppOpts = concatMap stanzaCppOptions libs ++ extraCppOpts
                      hscRes <- mapM (runHsc2hsFor tc (buildDir </> "hscgen") incDirs cppOpts) hscFiles
                      case sequence hscRes of
                        Left err -> return (BuildFailed "hsc2hs-failure" err)
                        Right genHs -> do
                          cRes <-
                            compileCSources tc (buildDir </> "cbits") incDirs
                              (concatMap (stanzaCSources srcDir) libs)
                              (concatMap stanzaCcOptions libs)
                          case cRes of
                            Left err -> return (BuildFailed "c-compile-failure" err)
                            Right _ -> do
                              cmmRes <-
                                compileCmmSources tc (buildDir </> "cmm") incDirs
                                  (concatMap (stanzaCmmSources srcDir) libs)
                                  cppOpts
                              case cmmRes of
                                Left err -> return (BuildFailed "cmm-compile-failure" err)
                                Right _ -> do
                                  unlit <- unlitArgsFor tc (hsFiles ++ genHs)
                                  let srcDirs =
                                        ordNub
                                          (concatMap
                                             (\s -> map (srcDir </>) (libSrcDirsOf s))
                                             libs)
                                      -- Installed boot units the library
                                      -- stanzas name directly, minus units
                                      -- already shadowed by a from-source wave
                                      -- build (exposed by unit id above).
                                      bootExpose =
                                        [ d
                                        | d <- ordNub (concatMap stanzaDepNames libs)
                                        , d `elem` bootOracleLibs
                                        , not (isWaveShadow d)
                                        ]
                                      isWaveShadow d =
                                        case lookup d depVers of
                                          Just v -> (d ++ "-" ++ v) `elem` builtUnits
                                          Nothing -> False
                                      -- Pack the collected objects into
                                      -- @libpkg.a@: suite\/driver links use
                                      -- the archive, never the raw @.o@
                                      -- list, so link lines stay far below
                                      -- @ARG_MAX@.
                                      mkArts objs = do
                                        ae <- archiveObjects buildDir objs
                                        case ae of
                                          Left err ->
                                            let (b, d) = splitBucket err
                                             in return (BuildFailed b d)
                                          Right ma ->
                                            return
                                              (Built
                                                 BuildArtifacts
                                                   { baName = cfName cf
                                                   , baVersion = cfVersion cf
                                                   , baSrcDir = srcDir
                                                   , baBuildDir = buildDir
                                                   , baSrcDirs = srcDirs
                                                   , baObjects = objs
                                                   , baArchive = ma
                                                   , baTestExes = []
                                                   })
                                  if null hsFiles && null genHs
                                    then do
                                      -- Re-export shim (e.g. @tar@ over
                                      -- @tar-internal@): no sources of its own;
                                      -- downstream links the dependency objects.
                                      -- Anything else with zero modules is a bug.
                                      if any hasReexports libs
                                        then collectObjects buildDir >>= mkArts
                                        else
                                          return
                                            (BuildFailed
                                               "no-library-modules"
                                               "library names no modules and has no reexports")
                                    else do
                                      let iFlags =
                                            concatMap (\d -> ["-i" ++ d])
                                              (srcDirs ++ [buildDir] ++ upstreamHiDirs)
                                          incFlags =
                                            concatMap (\d -> ["-I" ++ d]) incDirs
                                          args =
                                            unlit ++ ["--make"]
                                              ++ [ "-outputdir", buildDir
                                                 , "-hidir", buildDir
                                                 , "-odir", buildDir
                                                 , "-O1", "-Wall"
                                                 -- Stamp the campaign unit id on
                                                 -- the library's own @.hi@
                                                 -- files so downstream units
                                                 -- resolve them through the
                                                 -- wave package DB instead of
                                                 -- recompiling sources.
                                                 , "-this-unit-id"
                                                 , cfName cf ++ "-" ++ cfVersion cf
                                                 ]
                                              ++ pkgDbFlag mPkgDb
                                              -- Expose already-built upstream
                                              -- wave units (registered in the
                                              -- wave DB by earlier waves) so
                                              -- cross-package imports resolve
                                              -- to installed units instead of
                                              -- recompiling unpacked sources.
                                              ++ concatMap
                                                   (\u -> ["-package", u])
                                                   (ordNub builtUnits)
                                              -- Expose installed boot libraries
                                              -- this stanza directly depends on
                                              -- (e.g. @ghc@ for
                                              -- inspection-testing's GHC-API
                                              -- imports): the oracle hides some
                                              -- boot packages by default (the
                                              -- @ghc@ unit is hidden), so
                                              -- default exposure misses them
                                              -- with @Could not load module ...
                                              -- hidden package@. Units already
                                              -- shadowed by a from-source wave
                                              -- build stay unexposed by bare
                                              -- name (their wave unit id above
                                              -- is the single resolution).
                                              ++ packageFlags bootExpose
                                              ++ incFlags ++ iFlags
                                              ++ ordNub (concatMap stanzaExtensions libs)
                                              ++ concatMap sanitizedGhcOptions libs
                                              ++ map ("-optP" ++) cppOpts
                                              ++ macrosIncludeArgs (buildDir </> "cabal_macros.h")
                                              ++ hsFiles ++ genHs
                                              ++ safeWarningFlags
                                              ++ ["-Wwarn"]
                                      res <- runBounded 600 (tcGhc tc) args (Just srcDir) []
                                      case prExit res of
                                        ExitSuccess -> collectObjects buildDir >>= mkArts
                                        _ ->
                                          return
                                            (BuildFailed
                                               (classifyGhcError (prStderr res))
                                               (take 2000 (prStdout res ++ "\n" ++ prStderr res)))
    checkCodegen needs
      | ".x" `elem` needs && tcAlex tc == Nothing = Just "codegen-tool-missing:alex"
      | ".y" `elem` needs && tcHappy tc == Nothing = Just "codegen-tool-missing:happy"
      -- Literate Happy grammars (@.ly@) need happy too.
      | ".ly" `elem` needs && tcHappy tc == Nothing = Just "codegen-tool-missing:happy"
      | otherwise = Nothing

-- | Glob produced @.o@ files under a build tree. Total: a missing
-- tree (e.g. an early-failure receipt resumed with @--resume@: the
-- codegen\/no-source refusal fires before the build dir is created)
-- glob-matches nothing instead of throwing @openDirStream@ and aborting
-- the whole campaign with an uncaught exception. Every existing caller
-- either guarantees the dir or treats @[]@ as the honest empty set
-- (resume rebuild, unit registration skip, empty archive).
collectObjects :: FilePath -> IO [FilePath]
collectObjects dir = do
  haveDir <- doesDirectoryExist dir
  if not haveDir
    then return []
    else do
      entries <- getDirectoryContents dir
      let proper = [dir </> e | e <- entries, e /= "." && e /= ".."]
      fmap concat
        (mapM
           (\p -> do
              isD <- doesDirectoryExist p
              if isD
                then collectObjects p
                else return [p | ".o" `isSuffixOf` p])
           proper)

-- | Compile a test-suite main against built upstream artifacts: upstream
-- @.hi@ dirs on @-i@ (no from-source recompilation, hence no duplicate
-- symbols), upstream static archives on the link line (never hundreds of
-- raw @.o@ paths, so GHC's @cc@ spawn stays far below @ARG_MAX@), the
-- suite stanza's @include-dirs@ on @-I@ (for @#include@s in test
-- sources), a per-suite @-outputdir@ sibling so suite @Main.o@ files
-- never collide, @-main-is@ for the real entry point, sanitized suite
-- @ghc-options@ with a single trailing @-Wwarn@ last on the command
-- line, @-package@ for installed boot dependencies, and @-pgml unlit@
-- for literate mains. The compile runs with the objdir as cwd (never
-- the unpacked source root): GHC always searches the cwd implicitly, so
-- compiling from the source root would expose colocated library sources
-- as home modules and force their recompilation with suite flags.
-- Compilation and linking run as two GHC invocations: the oracle
-- @-pgml@ pin also redirects the link phase through @unlit@ (which then
-- fails), so the link reruns without @-pgml@ over the freshly built
-- objdir objects plus upstream archives. Failures are always
-- @\"bucket: detail\"@ with a clean, space-free bucket slug.
compileTestMain
  :: Toolchain
  -> CabalFile
  -> RawStanza
  -> FilePath
  -> FilePath
  -> LinkEnv
  -> IO (Either String FilePath)
compileTestMain tc cf suite srcDir buildDir lenv = do
  r <- try (buildIt :: IO (Either String FilePath))
  case r of
    Right o -> return o
    Left e -> return (Left ("compile-exception: " ++ show (e :: SomeException)))
  where
    buildIt = do
      let testDirs = map (srcDir </>) (suiteSrcDirs suite)
          stem = map toLower (filter (/= ' ') (rsName suite))
          objDir = buildDir ++ "-tobj-" ++ stem
          iFlags =
            concatMap (\d -> ["-i" ++ d])
              (testDirs ++ [buildDir] ++ leHiDirs lenv ++ leFallbackSrcs lenv)
          mains = stanzaField suite "main-is"
      case mains of
        [] -> return (Left "test-suite-without-main-is: test-suite stanza has no main-is field")
        (m:_) -> do
          -- Several stanzas list multiple @hs-source-dirs@ (e.g. os-string
          -- @tests tests\/bytestring-tests@) with @main-is@ living in only
          -- one of them: resolve the first EXISTING candidate, not blindly
          -- the first.
          let mainCands = [srcDir </> d </> m | d <- suiteSrcDirs suite]
          foundMain <- firstExistingFile (mainCands ++ [srcDir </> m])
          case foundMain of
            Nothing ->
              return
                (Left
                   ("main-is-missing: "
                      ++ intercalate "," (take 3 mainCands)))
            Just mainAbs -> do
              otherMods <- suiteOtherSources suite
              unlit <- unlitArgsFor tc ([mainAbs] ++ otherMods)
              entry <- suiteMainEntry mainAbs
              -- Fresh objdir: the link phase below globs its objects, so
              -- stale outputs from older runs must never leak in.
              haveObj <- doesDirectoryExist objDir
              if haveObj then removeDirectoryRecursive objDir else return ()
              createDirectoryIfMissing True objDir
              -- Test mains use @MIN_VERSION_@ guards too (e.g. QuickCheck's
              -- own suites); the objdir carries this suite's macro header.
              writeCabalMacros objDir (cfName cf) (cfVersion cf) (leDepVersions lenv)
              let outExe = buildDir </> ("t-" ++ stem)
                  pkgFlags = packageFlags (lePackages lenv)
                  compileArgs =
                    unlit ++ ["--make", "-no-link", "-O1"]
                      ++ ["-outputdir", objDir, "-hidir", objDir, "-odir", objDir]
                      ++ ["-I" ++ objDir]
                      ++ ["-I" ++ d | d <- stanzaIncludeDirs srcDir suite]
                      ++ iFlags
                      ++ pkgFlags
                      ++ stanzaExtensions suite
                      ++ sanitizedGhcOptions suite
                      ++ map ("-optP" ++) (stanzaCppOptions suite)
                      ++ macrosIncludeArgs (objDir </> "cabal_macros.h")
                      -- Wave package DB plus one @-package@ per
                      -- registered built library (own library included):
                      -- suite imports resolve to installed units even
                      -- when the module sources live under a stanza
                      -- @hs-source-dirs@ subdir invisible to @-i@.
                      ++ waveUnitFlags lenv
                      -- Dependency link flags for the compile-time
                      -- (GHCi\/TH) loader: archive C objects and
                      -- frameworks must resolve while splices evaluate.
                      ++ ghciLoadOpts lenv
                      ++ [mainAbs] ++ otherMods
                      ++ safeWarningFlags
                      ++ ["-main-is", entry, "-Wwarn"]
              res <- runBounded 600 (tcGhc tc) compileArgs (Just objDir) []
              case prExit res of
                ExitSuccess ->
                  linkTestMain tc objDir outExe entry (leArchives lenv) (leLinkOpts lenv) (leLinkBoots lenv) (lePkgDb lenv)
                _ ->
                  return
                    (Left
                       (classifyGhcError (prStderr res) ++ ": "
                          ++ take 1500 (prStdout res ++ "\n" ++ prStderr res)))
    suiteSrcDirs s =
      let ds = stanzaFieldList s "hs-source-dirs"
       in if null ds then ["."] else ds
    suiteOtherSources s = do
      let mods = stanzaFieldList s "other-modules"
      fmap concat
        (mapM
           (\m -> do
              let rel = map dotSlash m
              found <-
                mapM
                  (\d -> do
                     let cands = [srcDir </> d </> rel ++ ext | ext <- [".hs", ".lhs"]]
                     existing <- filterM doesFileExist cands
                     return existing)
                  (suiteSrcDirs s)
              return (concat found))
           mods)
    dotSlash '.' = '/'
    dotSlash c = c
    filterM _ [] = return []
    filterM p (x:xs) = do
      b <- p x
      rest <- filterM p xs
      return (if b then x : rest else rest)

-- | Link phase for suite\/driver executables, run WITHOUT @-pgmL@: the
-- oracle @-pgmL@ pin also redirects GHC's link phase through @unlit@
-- (which then fails), so linking reruns over the freshly built objdir
-- objects plus upstream static archives, installed boot units and stanza
-- link options. Archives (one @libpkg.a@ per built library) replace the
-- raw upstream @.o@ list: the link line stays far below @ARG_MAX@ (no
-- @posix_spawnp: resource exhausted@ from GHC's @cc@ spawn) and @ld@
-- pulls in only referenced members (no unreferenced objects with unused
-- FFI symbols). The objdir must have been wiped before compilation so
-- the object glob below cannot pick up stale outputs. The link exposes
-- the whole installed boot set ('leLinkBoots'), never just the
-- direct compile-time @-package@ flags: linked upstream objects carry
-- transitive boot references (@libHStext@, @libHSdirectory@, ...) that
-- @ld@ must resolve. Failures are always @\"bucket: detail\"@ with a
-- clean, space-free bucket slug.
linkTestMain
  :: Toolchain -> FilePath -> FilePath -> String -> [FilePath] -> [String]
  -> [String]
  -> Maybe FilePath
  -> IO (Either String FilePath)
linkTestMain tc objDir outExe entry linkArchives linkOpts linkBoots mPkgDb = do
  r <- try (linkIt :: IO (Either String FilePath))
  case r of
    Right o -> return o
    Left e -> return (Left ("link-exception: " ++ show (e :: SomeException)))
  where
    linkIt = do
      objs <- collectObjects objDir
      let args =
            objs ++ linkArchives ++ packageFlags linkBoots ++ linkOpts
              ++ pkgDbFlag mPkgDb
              ++ ["-o", outExe, "-main-is", entry]
      res <- runBounded 300 (tcGhc tc) args (Just objDir) []
      case prExit res of
        ExitSuccess -> return (Right outExe)
        _ ->
          return
            (Left
               (classifyGhcError (prStderr res) ++ ": "
                  ++ take 1500 (prStdout res ++ "\n" ++ prStderr res)))

-- | Root-cause bucket for a GHC failure log. Matching runs over
-- leading-whitespace-stripped lines: real GHC diagnostics indent the
-- message body (@    Could not find module ...@ under the
-- @file:line:col: error: [GHC-...]@ header), and an unstripped match
-- misbuckets library missing-module failures as @ghc-compile-failure@.
classifyGhcError :: String -> String
classifyGhcError msg
  | "Could not find module" `isPrefixOf'` msg = "missing-module-dep"
  | "Could not load module" `isPrefixOf'` msg = "missing-module-dep"
  | "hsc2hs" `isInfixOf'` msg = "hsc2hs-failure"
  | "alex" `isInfixOf'` msg = "codegen-tool-missing:alex"
  | "happy" `isInfixOf'` msg = "codegen-tool-missing:happy"
  | "cc failed" `isInfixOf'` msg = "c-compiler-failure"
  | "C compiler" `isInfixOf'` msg = "c-compiler-failure"
  | otherwise = "ghc-compile-failure"
  where
    isPrefixOf' p s = any (p `isPrefixOf`) (map (dropWhile isSpace) (lines s))
    isInfixOf' p s = any (contains p) (lines s)
    contains p l = any (p `isPrefixOf`) (tails' l)
    tails' [] = []
    tails' x@(_:xs) = x : tails' xs
