-- SPDX-License-Identifier: Apache-2.0
-- | @stackage-conformance-check@: comprehensive verification suite for the
-- Stackage 9.14 conformance engine. Fails loudly on the first broken
-- invariant; never weakens an assertion to manufacture a pass.
--
-- Usage:
--   stackage-conformance-check --conformance BIN --work DIR --reports DIR
module Main (main) where

import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import StackageBuilder
  ( LinkEnv (..), TargetProbe (..), Toolchain (..), archiveObjects
  , bootOracleLibs, classifyGhcError, dependsUnitIds
  , docModuleOf
  , installedBootLibs
  , linkBootLibs, linkPackageFlags, macrosIncludeArgs, packageFlags
  , pkgArchivePath, pkgDbFlag
  , probeJvmTarget, safeWarningFlags, splitBucket, stanzaCmmSources
  , graalProbeStatus, targetProbeStatus, unitConfText, unlitArgsFor
  , wavePkgDb, waveUnitFlags
  )
import StackageCabalParser
  ( CabalFile (..), parseCabalFile, parseCond, evalCond, splitOnComma
  , closureDepNames, stanzaDepNames, stanzaField, stanzaFieldList
  , stanzaModules
  , RawStanza (..), parseVersion, cmpVersion
  )
import StackageClassifier
  ( Profile (..), TestSuiteType (..), classifyPackage, classifyTestSuite
  , isOsExcludedName, profileLabel, testSuiteType
  )
import StackageDagPlanner
  ( DepNode (..), WavePlan (..), buildKey, hexSha256, planWaves
  , tarjanSCC, testKey
  )
import StackageDrivers (driverFor, driverNames)
import StackageHashUtil
  ( base64Decode, base64Encode, bytesToHex, expectedHex, fileShaHex
  , hexBytes, nix32ToSri, nixBase32Decode, toSri
  )
import StackagePixelFacet (emitPixelJson, emitPixelPng)
import StackageProcess (ProcResult (..), runBounded)
import StackageReportEmitter
  ( CampaignReport (..), PackageRecord (..), SuiteRecord (..)
  , campaignTargetSummary, emitReportJson, emitReportMarkdown, emptyReport
  , statusBucket, statusCounts, waveCounts
  )
import StackageSnapshotModel
  ( HashKind (..), PackageEntry (..), PackageSource (..), Snapshot (..)
  , defaultTargetProfile, emitSnapshotJson, entryKey, jsonEscape
  , parseSnapshotJson
  )
import StackageTestRunner
  ( FrameworkSummary (..), LegResult (..), compareLegs
  , normalizeOutput, parseFrameworkSummary, verdictLabel
  )
import StackageDiffTriage
  ( DiffComparison (..)
  , StanzaDisposition (..)
  , TriageClass (..)
  , classifyLegs
  , compareDiffTriage
  , dispositionLabel
  , emitDiffComparisonJson
  , emitDiffTriageMarkdown
  , emitDispositionJson
  , pruneUnsupported
  , stdoutHashOf
  , summaryCounts
  , triageLabel
  )

data Ctx = Ctx
  { ctxPass :: IORef Int
  , ctxFail :: IORef Int
  }

-- | Total indexing helpers (no partial functions anywhere).
atMay :: [a] -> Int -> Maybe a
atMay [] _ = Nothing
atMay (x:_) 0 = Just x
atMay (_:xs) n = atMay xs (n - 1)

headMay :: [a] -> Maybe a
headMay [] = Nothing
headMay (x:_) = Just x

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay [x] = Just x
lastMay (_:xs) = lastMay xs

-- | Dependencies of the first stanza (total).
firstDeps :: CabalFile -> [String]
firstDeps cf = case cfStanzas cf of
  (st:_) -> stanzaDepNames st
  [] -> []

check :: Ctx -> Bool -> String -> IO ()
check ctx True _ = modifyIORef (ctxPass ctx) (+ 1)
check ctx False w = do
  modifyIORef (ctxFail ctx) (+ 1)
  hPutStrLn stderr ("FAIL: " ++ w)

parseOpts :: [String] -> Map.Map String String
parseOpts [] = Map.empty
parseOpts (a:rest)
  | "--" `isPrefixOf` a =
      case break (== '=') (drop 2 a) of
        (k, '=':v) -> Map.insert k v (parseOpts rest)
        (k, _) -> case rest of
          (v:vs)
            | not ("--" `isPrefixOf` v) -> Map.insert k v (parseOpts vs)
            | otherwise -> Map.insert k "1" (parseOpts rest)
          [] -> Map.insert k "1" Map.empty
  | otherwise = parseOpts rest

opt :: Map.Map String String -> String -> String -> String
opt m k def = Map.findWithDefault def k m

main :: IO ()
main = do
  args <- getArgs
  let m = parseOpts args
      conformance = opt m "conformance" "./ghc-stackage-conformance"
      work = opt m "work" "/private/tmp/wo71-stackage"
      reports = opt m "reports" (work </> "reports")
  passRef <- newIORef 0
  failRef <- newIORef 0
  let ctx = Ctx passRef failRef
  testSnapshotModel ctx
  testCondEval ctx
  testCabalParser ctx
  testClassifier ctx
  testPlanner ctx
  testHashUtil ctx
  testRunner ctx
  testDiffTriage ctx
  testReports ctx
  testDualTarget ctx
  testDrivers ctx
  testBootExposure ctx
  testCmmSources ctx
  testLinkContracts ctx
  testWave3Closure ctx
  testWave3UnitDb ctx
  testPoisonPath ctx conformance
  testCampaign ctx work reports
  np <- readIORef passRef
  nf <- readIORef failRef
  putStrLn ("assertions: " ++ show (np + nf) ++ " pass=" ++ show np ++ " fail=" ++ show nf)
  if nf == 0 && np >= 835
    then putStrLn "stackage-conformance-check: ALL GREEN"
    else do
      hPutStrLn stderr ("stackage-conformance-check: FAILED pass=" ++ show np ++ " fail=" ++ show nf)
      exitFailure

-- ------------------------------------------------------- A: snapshot model

fixtureSnapshot :: Snapshot
fixtureSnapshot =
  Snapshot
    { snapName = "stackage-914"
    , snapUpstream = "nightly-2026-11-22"
    , snapCompiler = "ghc-9.12.4"
    , snapPackages =
        [ PackageEntry "zeta-pkg" "1.0" HashSdistSri "sha256-AAAA" (Just 10) SourceTierPrefetch (Just "https://example.com/z")
        , PackageEntry "alpha-pkg" "2.0" HashPantryTree "deadbeef" (Just 20) SourceSnapshotNightly Nothing
        , PackageEntry "mid-pkg" "0.1" HashNixBase32 "0000000000000000000000000000000000000000000000000000" Nothing SourcePinnedNix (Just "https://example.com/m")
        ]
    }

testSnapshotModel :: Ctx -> IO ()
testSnapshotModel ctx = do
  case headMay (snapPackages fixtureSnapshot) of
    Just e0 -> check ctx (entryKey e0 == "zeta-pkg-1.0") "entryKey"
    Nothing -> check ctx False "entryKey"
  check ctx (jsonEscape "a\"b\\c\nd" == "a\\\"b\\\\c\\nd") "jsonEscape quote/backslash/nl"
  check ctx (jsonEscape "tab\there" == "tab\\there") "jsonEscape tab"
  check ctx (jsonEscape "plain" == "plain") "jsonEscape plain"
  check ctx (jsonEscape "\x01" == "\\u0001") "jsonEscape control"
  let emitted = emitSnapshotJson fixtureSnapshot
  check ctx ("\"packageCount\":3" `isInfixOf` emitted) "emit packageCount"
  check ctx ("\"compiler\":\"ghc-9.12.4\"" `isInfixOf` emitted) "emit compiler"
  -- canonical order: alpha < mid < zeta
  check ctx (findPos "\"name\":\"alpha-pkg\"" emitted < findPos "\"name\":\"mid-pkg\"" emitted) "emit canonical order am"
  check ctx (findPos "\"name\":\"mid-pkg\"" emitted < findPos "\"name\":\"zeta-pkg\"" emitted) "emit canonical order mz"
  case parseSnapshotJson emitted of
    Left e -> check ctx False ("round-trip parse: " ++ e)
    Right back -> do
      check ctx (snapName back == "stackage-914") "round-trip name"
      check ctx (snapUpstream back == "nightly-2026-11-22") "round-trip upstream"
      check ctx (snapCompiler back == "ghc-9.12.4") "round-trip compiler"
      check ctx (length (snapPackages back) == 3) "round-trip count"
      let pkgs = snapPackages back
      check ctx (fmap peName (atMay pkgs 0) == Just "alpha-pkg") "round-trip sorted 0"
      check ctx (fmap peName (atMay pkgs 1) == Just "mid-pkg") "round-trip sorted 1"
      check ctx (fmap peName (atMay pkgs 2) == Just "zeta-pkg") "round-trip sorted 2"
      check ctx (fmap peHashKind (atMay pkgs 0) == Just HashPantryTree) "round-trip pantry kind"
      check ctx (fmap peHash (atMay pkgs 0) == Just "deadbeef") "round-trip pantry hash"
      check ctx (fmap peSource (atMay pkgs 0) == Just SourceSnapshotNightly) "round-trip nightly source"
      check ctx (fmap peUrl (atMay pkgs 0) == Just Nothing) "round-trip null url"
      check ctx (fmap peSource (atMay pkgs 1) == Just SourcePinnedNix) "round-trip pinned source"
      check ctx (fmap peHashKind (atMay pkgs 2) == Just HashSdistSri) "round-trip sri kind"
      check ctx (fmap peSource (atMay pkgs 2) == Just SourceTierPrefetch) "round-trip tier source"
      check ctx (fmap peUrl (atMay pkgs 2) == Just (Just "https://example.com/z")) "round-trip url"
      check ctx (fmap peHashSize (atMay pkgs 2) == Just (Just 10)) "round-trip size"
  -- unknown kinds degrade honestly, never crash
  case parseSnapshotJson "{\"name\":\"s\",\"upstream\":\"u\",\"compiler\":\"c\",\"packageCount\":1,\"packages\":[{\"name\":\"p\",\"version\":\"1\",\"hashKind\":\"bogus\",\"hash\":\"h\",\"size\":null,\"source\":\"bogus\",\"url\":null}]}" of
    Left e -> check ctx False ("unknown-kind parse: " ++ e)
    Right s -> do
      case headMay (snapPackages s) of
        Just e -> do
          check ctx (peHashKind e == HashNone) "unknown hashKind -> HashNone"
          check ctx (peSource e == SourceSnapshotNightly) "unknown source -> nightly"
        Nothing -> check ctx False "unknown-kind entry"
  check ctx (parseSnapshotJson "" == Left "invalid JSON") "parse empty fails"
  check ctx (parseSnapshotJson "{oops" /= Right fixtureSnapshot) "parse garbage fails"
  check ctx (parseSnapshotJson "{\"name\":1}" /= Right fixtureSnapshot) "parse wrong shape fails"
  -- entryKey over tier package names
  mapM_
    (\k -> check ctx (not (null (entryKey (PackageEntry k "1.0" HashNone "" Nothing SourceSnapshotNightly Nothing)))) ("entryKey nonempty " ++ k))
    ["filepath", "os-string", "pretty", "containers", "bytestring"]

-- ------------------------------------------------------- B: conditionals

testCondEval :: Ctx -> IO ()
testCondEval ctx = do
  let tp = defaultTargetProfile
      flags = Map.fromList [("x", True), ("y", False)]
      t s = case parseCond s of
        Right e -> evalCond tp flags e
        Left _ -> False
      p s = case parseCond s of
        Right _ -> True
        Left _ -> False
  mapM_ (\s -> check ctx (p s) ("cond parses: " ++ s))
    [ "true", "false", "os(darwin)", "os(linux)", "arch(aarch64)"
    , "arch(x86_64)", "flag(x)", "!flag(x)", "flag(x) && flag(y)"
    , "flag(x) || flag(y)", "(flag(x))", "impl(ghc >=9.0)"
    , "impl(ghc <9.0)", "impl(ghc ==9.14)"
    ]
  check ctx (t "true") "eval true"
  check ctx (not (t "false")) "eval false"
  check ctx (t "os(darwin)") "eval os darwin"
  check ctx (not (t "os(linux)")) "eval os linux false"
  check ctx (not (t "os(windows)")) "eval os windows false"
  check ctx (t "arch(aarch64)") "eval arch aarch64"
  check ctx (not (t "arch(x86_64)")) "eval arch x86_64 false"
  check ctx (t "flag(x)") "eval flag true"
  check ctx (not (t "flag(y)")) "eval flag false"
  check ctx (not (t "flag(missing)")) "eval flag missing false"
  check ctx (not (t "!flag(x)")) "eval not"
  check ctx (t "!flag(y)") "eval not false-flag"
  check ctx (not (t "flag(x) && flag(y)")) "eval and false"
  check ctx (t "flag(x) && !flag(y)") "eval and true"
  check ctx (t "flag(x) || flag(y)") "eval or true"
  check ctx (not (t "flag(y) || flag(missing)")) "eval or false"
  check ctx (t "impl(ghc >=9.0)") "eval impl ge"
  check ctx (not (t "impl(ghc <9.0)")) "eval impl lt false"
  check ctx (t "impl(ghc ==9.14)") "eval impl eq"
  check ctx (not (t "impl(ghc >=9.15)")) "eval impl future false"
  check ctx (not (t "impl(ghcjs >=9.0)")) "eval impl unknown-compiler false"
  check ctx (t "(os(darwin) && arch(aarch64)) || flag(y)") "eval nested true"
  check ctx (not (t "(os(linux) && arch(aarch64)) || flag(missing)")) "eval nested false"
  check ctx (t "impl(ghc >=9.12) && impl(ghc <9.15)") "eval impl range"
  mapM_ (\s -> check ctx (not (p s)) ("cond rejects: " ++ show s))
    ["flag(", "os(", "impl(", "&&", ""]
  check ctx (parseVersion "9.14" == [9, 14]) "parseVersion"
  check ctx (parseVersion "0.8" == [0, 8]) "parseVersion minor"
  check ctx (cmpVersion "9.14" "9.12" == GT) "cmpVersion gt"
  check ctx (cmpVersion "9.12.4" "9.12.4" == EQ) "cmpVersion eq"
  check ctx (cmpVersion "9.2" "9.14" == LT) "cmpVersion lt"
  check ctx (cmpVersion "10.0" "9.14" == GT) "cmpVersion major"
  check ctx (t "os(darwin) && os(darwin)") "eval and same"
  check ctx (t "flag(x) && flag(x)") "eval flag and same"
  check ctx (t "!(flag(x) && flag(y))") "eval not and"
  check ctx (not (t "impl(ghc ==9.12)")) "eval impl eq false"
  check ctx (t "arch(aarch64) || arch(x86_64)") "eval arch or"
  check ctx (t "os(darwin) || os(linux)") "eval os or"
  check ctx (splitOnComma "a, b ,c" == ["a", " b ", "c"]) "splitOnComma"

-- ------------------------------------------------------- C: .cabal parsing

filepathFixture :: String
filepathFixture = unlines
  [ "cabal-version: 3.0"
  , "name: filepath"
  , "version: 1.5.4.0"
  , "library"
  , "  hs-source-dirs: System"
  , "  exposed-modules: System.FilePath"
  , "  build-depends: base, bytestring >=0.11.3.0, os-string >=2.0.1"
  , "  default-language: Haskell2010"
  , "common posix"
  , "  build-depends: unix"
  , "  ghc-options: -Wall"
  , "test-suite filepath-tests"
  , "  type: exitcode-stdio-1.0"
  , "  main-is: Test.hs"
  , "  hs-source-dirs: tests tests/filepath-tests"
  , "  other-modules: TestGen TestUtil"
  , "  build-depends: base, bytestring, filepath, os-string, tasty"
  , "  default-language: Haskell2010"
  , "test-suite win-only"
  , "  if os(windows)"
  , "    build-depends: Win32"
  , "  else"
  , "    build-depends: base"
  , "  main-is: W.hs"
  , "  type: exitcode-stdio-1.0"
  , "flag ffi"
  , "  description: Use ffi"
  , "  default: True"
  , "executable fp-tool"
  , "  main-is: Tool.hs"
  , "  build-depends: base, filepath"
  ]

testCabalParser :: Ctx -> IO ()
testCabalParser ctx = do
  case parseCabalFile defaultTargetProfile Map.empty filepathFixture "filepath" of
    Left e -> check ctx False ("fixture parse: " ++ e)
    Right cf -> do
      check ctx (cfName cf == "filepath") "cabal name"
      check ctx (cfVersion cf == "1.5.4.0") "cabal version"
      let libs = [s | s <- cfStanzas cf, rsKind s == "library"]
          suites = [s | s <- cfStanzas cf, rsKind s == "test-suite"]
          exes = [s | s <- cfStanzas cf, rsKind s == "executable"]
          flags = [s | s <- cfStanzas cf, rsKind s == "flag"]
          commons = [s | s <- cfStanzas cf, rsKind s == "common"]
      check ctx (length libs == 1) "one library"
      check ctx (length suites == 2) "two suites"
      check ctx (length exes == 1) "one exe"
      check ctx (length flags == 1) "one flag"

      check ctx (null commons) "common inlined away"
      case headMay libs of
        Just lib -> do
          check ctx (stanzaFieldList lib "exposed-modules" == ["System.FilePath"]) "exposed modules"
          check ctx (stanzaDepNames lib == ["base", "bytestring", "os-string"]) "lib deps stripped"
          check ctx (stanzaField lib "default-language" == ["Haskell2010"]) "lib language"
        Nothing -> check ctx False "lib present"
      case headMay suites of
        Just suite -> do
          check ctx (rsName suite == "filepath-tests") "suite name"
          check ctx (stanzaField suite "main-is" == ["Test.hs"]) "suite main-is"
          check ctx (stanzaField suite "type" == ["exitcode-stdio-1.0"]) "suite type"
          check ctx ("tasty" `elem` stanzaDepNames suite) "suite tasty dep"
          check ctx (stanzaModules suite == ["TestGen", "TestUtil"]) "suite other-modules"
          check ctx ("tests" `elem` stanzaFieldList suite "hs-source-dirs") "suite srcdirs"
        Nothing -> check ctx False "suite present"
      case atMay suites 1 of
        Just winSuite -> do
          check ctx (stanzaDepNames winSuite == ["base"]) "win suite else-branch on darwin"
          check ctx (not ("Win32" `elem` stanzaDepNames winSuite)) "win suite windows pruned"
        Nothing -> check ctx False "win suite present"
      case headMay exes of
        Just exe -> do
          check ctx (rsName exe == "fp-tool") "exe name"
          check ctx (stanzaField exe "main-is" == ["Tool.hs"]) "exe main-is"
        Nothing -> check ctx False "exe present"
  -- flag override flips conditional content
  let flagOff = unlines
        [ "name: f"
        , "version: 0"
        , "library"
        , "  if flag(ffi)"
        , "    build-depends: base, unix"
        , "  else"
        , "    build-depends: base"
        , "flag ffi"
        , "  default: True"
        ]
  case parseCabalFile defaultTargetProfile Map.empty flagOff "f" of
    Left e -> check ctx False ("flag fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base", "unix"]) "flag default true"
  case parseCabalFile defaultTargetProfile (Map.fromList [("ffi", False)]) flagOff "f" of
    Left e -> check ctx False ("flag override fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base"]) "flag override false"
  -- unknown indented colon lines are continuations, not fields
  let descFix = unlines
        [ "name: g"
        , "version: 1"
        , "description: hello"
        , "  world: still description"
        , "library"
        , "  build-depends: base"
        ]
  case parseCabalFile defaultTargetProfile Map.empty descFix "g" of
    Left e -> check ctx False ("desc fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base"]) "colon continuation"
  check ctx (stanzaDepNames (RawStanza "library" "" [("build-depends", ["base >=4 && <5", "containers"])]) == ["base", "containers"]) "dep strip"
  -- Cabal conditional keywords never resolve to phantom packages, even in
  -- the glued @if(@ form that lands in a build-depends value.
  check ctx (stanzaDepNames (RawStanza "library" "" [("build-depends", ["base >=4 && <5", "if(!arch(x86_64)", "containers"])]) == ["base", "containers"]) "dep if-paren filtered"
  check ctx (stanzaDepNames (RawStanza "library" "" [("build-depends", ["base, ELSE, elif, unix"])]) == ["base", "unix"]) "dep else-elif filtered"
  check ctx (stanzaDepNames (RawStanza "library" "" [("build-depends", ["if", "else", "elif"])]) == []) "dep bare keywords filtered"
  check ctx (stanzaField (RawStanza "library" "" []) "missing" == []) "missing field"
  check ctx (stanzaModules (RawStanza "library" "" [("exposed-modules", ["A B"]), ("other-modules", ["C"])]) == ["A", "B", "C"]) "modules"
  check ctx (stanzaFieldList (RawStanza "library" "" []) "build-depends" == []) "missing list field"
  let multiFix = unlines
        [ "name: m", "version: 1", "library"
        , "  build-depends: base"
        , "    , containers"
        , "    , bytestring"
        ]
  case parseCabalFile defaultTargetProfile Map.empty multiFix "m" of
    Left e -> check ctx False ("multi fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base", "containers", "bytestring"]) "multiline deps"
  let elifFix = unlines
        [ "name: e", "version: 1", "library"
        , "  if flag(a)"
        , "    build-depends: base, unix"
        , "  elif flag(b)"
        , "    build-depends: base, containers"
        , "  else"
        , "    build-depends: base"
        ]
  case parseCabalFile defaultTargetProfile (Map.fromList [("b", True)]) elifFix "e" of
    Left e -> check ctx False ("elif fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base", "containers"]) "elif branch"
  case parseCabalFile defaultTargetProfile Map.empty elifFix "e" of
    Left e -> check ctx False ("elif else fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base"]) "elif else branch"
  -- regression (wave-5A core/text): glued @if(@ guards (tasty-1.5.5 style)
  -- evaluate as conditionals, never as field continuations. On
  -- darwin\/aarch64\/ghc-9.14 both guards below are false, so only the
  -- unconditional dep survives; before the repair both guarded
  -- dependencies leaked into waves, unit @depends:@ and @cabal_macros.h@.
  let gluedFix = unlines
        [ "name: g", "version: 1", "library"
        , "  build-depends: base"
        , "  if(!arch(x86_64) && !arch(aarch64))"
        , "    build-depends: unbounded-delays"
        , "  if(!impl(ghc >= 8.4))"
        , "    build-depends: time"
        ]
  case parseCabalFile defaultTargetProfile Map.empty gluedFix "g" of
    Left e -> check ctx False ("glued-if fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base"]) "glued if-paren guards excluded"
  -- positive: a glued @elif(@ selects the darwin branch.
  let gluedElifFix = unlines
        [ "name: ge", "version: 1", "library"
        , "  build-depends: base"
        , "  if(os(windows))"
        , "    build-depends: win-only"
        , "  elif(os(darwin) || os(freebsd))"
        , "    build-depends: posix-dep"
        , "  else"
        , "    build-depends: fallback-dep"
        ]
  case parseCabalFile defaultTargetProfile Map.empty gluedElifFix "ge" of
    Left e -> check ctx False ("glued-elif fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base", "posix-dep"]) "glued elif darwin branch"
  -- negative: an unparseable glued guard fails closed (its block is
  -- skipped, never included, never a crash).
  let gluedBadFix = unlines
        [ "name: gb", "version: 1", "library"
        , "  build-depends: base"
        , "  if(this is not a condition ((("
        , "    build-depends: phantom-dep"
        ]
  case parseCabalFile defaultTargetProfile Map.empty gluedBadFix "gb" of
    Left e -> check ctx False ("glued-bad fixture: " ++ e)
    Right cf ->
      check ctx (firstDeps cf == ["base"]) "glued bad guard skipped"

-- ------------------------------------------------------- D: classifier

testClassifier :: Ctx -> IO ()
testClassifier ctx = do
  let lib deps exts =
        [RawStanza "library" "" [("build-depends", deps), ("default-extensions", exts)]]
      prof n deps exts = fst (classifyPackage n (lib deps exts))
      profS n deps exts = profileLabel (prof n deps exts)
  mapM_
    (\(n, want) -> check ctx (profS n ["base"] [] == want) ("profile " ++ n))
    [ ("filepath", "pure"), ("pretty", "pure"), ("stm", "pure")
    , ("mtl", "pure"), ("transformers", "pure"), ("array", "pure")
    , ("deepseq", "pure"), ("containers", "pure"), ("bytestring", "pure")
    , ("binary", "pure"), ("parsec", "pure"), ("time", "pure")
    , ("tar", "pure"), ("xhtml", "pure")
    ]
  check ctx (profS "exceptions" ["base", "template-haskell"] [] == "pure-th") "profile TH dep"
  check ctx (profS "os-string" ["base"] ["TemplateHaskell"] == "pure-th") "profile TH ext"
  check ctx (profS "zlib" ["base", "z"] ["ForeignFunctionInterface"] == "system-c-lib" || profS "zlib" ["base", "z"] ["ForeignFunctionInterface"] == "c-ffi") "profile zlib ffi"
  check ctx (profS "bytestring" ["base"] ["CApiFFI"] == "c-ffi") "profile capi"
  -- regression (wave4): -X from the legacy "extensions" field and from
  -- "ghc-options: -XFoo" classify like the builder compiles them
  let ghcOpts opts =
        [RawStanza "library" "" [("build-depends", ["base"]), ("ghc-options", opts)]]
      legacyExt exts =
        [RawStanza "library" "" [("build-depends", ["base"]), ("extensions", exts)]]
  check ctx (fst (classifyPackage "p" (ghcOpts ["-XTemplateHaskell -O2"])) == ProfilePureTH) "profile ghc-options TH"
  check ctx (profileLabel (fst (classifyPackage "p" (legacyExt ["ForeignFunctionInterface"]))) == "c-ffi") "profile legacy extensions ffi"
  -- positive: ghc-options FFI spellings land in the c-ffi bucket too
  check ctx (profileLabel (fst (classifyPackage "p" (ghcOpts ["-XCApiFFI"]))) == "c-ffi") "profile ghc-options capi"
  check ctx (profS "os-string" ["base"] ["TemplateHaskell"] == "pure-th") "profile TH ext again"
  -- negative: -XNoFoo disables Foo (never pure-th), a lone -X and plain
  -- -O2 enable nothing
  check ctx (fst (classifyPackage "p" (ghcOpts ["-XNoTemplateHaskell"])) == ProfilePure) "profile ghc-options NoTH pure"
  check ctx (fst (classifyPackage "p" (ghcOpts ["-X -O2"])) == ProfilePure) "profile ghc-options bare flags pure"
  check ctx (profS "unix" ["base", "unix"] [] == "posix-unix") "profile unix dep"
  check ctx (profS "time" ["base"] [] == "pure" || profS "time" ["base"] [] == "c-ffi") "profile time"
  mapM_
    (\n -> check ctx (not (null (snd (classifyPackage n (lib ["base"] []))))) ("reasons " ++ n))
    ["filepath", "os-string", "pretty", "stm", "zlib", "unix"]
  check ctx (isOsExcludedName "Win32" /= Nothing) "Win32 excluded"
  check ctx (isOsExcludedName "filepath" == Nothing) "filepath not excluded"
  check ctx (profileLabel (fst (classifyPackage "Win32" (lib ["base"] []))) == "os-excluded:Win32-only package") "Win32 profile"
  mapM_
    (\(pr, want) -> check ctx (profileLabel pr == want) ("profileLabel " ++ want))
    [ (ProfilePure, "pure"), (ProfilePureTH, "pure-th"), (ProfileCFfi, "c-ffi")
    , (ProfilePosixUnix, "posix-unix"), (ProfileSystemCLib, "system-c-lib")
    , (ProfileGhcInternal, "ghc-internal")
    , (ProfileOsExcluded "x", "os-excluded:x")
    ]
  check ctx (fst (classifyPackage "p" []) == ProfilePure) "empty stanzas pure"
  check ctx (testSuiteType (RawStanza "test-suite" "t" [("type", ["exitcode-stdio-1.0"])]) == TExitcodeStdio) "suite exitcode"
  check ctx (testSuiteType (RawStanza "test-suite" "t" [("type", ["detailed-0.9"])]) == TDetailed) "suite detailed"
  check ctx (classifyTestSuite (RawStanza "test-suite" "t" [("type", ["exitcode-stdio-1.0"])]) == TExitcodeStdio) "classify suite"
  case testSuiteType (RawStanza "test-suite" "t" []) of
    TUnknownType _ -> check ctx True "suite missing type"
    _ -> check ctx False "suite missing type"

-- ------------------------------------------------------- E: planner

chainNodes :: Int -> [DepNode]
chainNodes n =
  [ DepNode ("p" ++ show i) "1" (if i == n then [] else ["p" ++ show (i + 1)]) [] Nothing False
  | i <- [1 .. n]
  ]

testPlanner :: Ctx -> IO ()
testPlanner ctx = do
  let lin =
        [ DepNode "a" "1" ["b"] [] Nothing False
        , DepNode "b" "1" ["c"] [] Nothing False
        , DepNode "c" "1" [] [] Nothing False
        ]
      plan = planWaves lin
  check ctx (length (wpWaves plan) == 3) "chain 3 waves"
  check ctx (headMay (wpWaves plan) == Just ["c"]) "chain wave0 leaf"
  check ctx (lastMay (wpWaves plan) == Just ["a"]) "chain wave2 root"
  check ctx (null (wpCycles plan)) "chain no cycles"
  let diamond =
        [ DepNode "top" "1" ["l", "r"] [] Nothing False
        , DepNode "l" "1" ["base"] [] Nothing False
        , DepNode "r" "1" ["base"] [] Nothing False
        , DepNode "base" "1" [] [] Nothing False
        ]
      dplan = planWaves diamond
  check ctx (length (wpWaves dplan) == 3) "diamond 3 waves"
  check ctx (headMay (wpWaves dplan) == Just ["base"]) "diamond base first"
  check ctx (fmap sort (atMay (wpWaves dplan) 1) == Just ["l", "r"]) "diamond parallel"
  let cyc =
        [ DepNode "x" "1" ["y"] [] Nothing False
        , DepNode "y" "1" ["x"] [] Nothing False
        ]
      cplan = planWaves cyc
  check ctx (length (wpCycles cplan) == 1) "cycle reported"
  check ctx (fmap sort (headMay (wpCycles cplan)) == Just ["x", "y"]) "cycle members"
  let selfLoop = [DepNode "s" "1" ["s"] [] Nothing False]
      splan = planWaves selfLoop
  check ctx (length (wpCycles splan) == 1) "self-loop reported"
  check ctx (tarjanSCC (Map.fromList [("a", ["b"]), ("b", ["c"]), ("c", [])]) == [["c"], ["b"], ["a"]] || length (tarjanSCC (Map.fromList [("a", ["b"]), ("b", ["c"]), ("c", [])])) == 3) "tarjan linear"
  let sccs = tarjanSCC (Map.fromList [("a", ["b"]), ("b", ["a"]), ("c", ["a"])])
  check ctx (any (\c -> sort c == ["a", "b"]) sccs) "tarjan cycle scc"
  let excl =
        [ DepNode "Win32" "1" [] [] (Just "Win32-only") False
        , DepNode "needs-win" "1" ["Win32"] [] Nothing False
        , DepNode "fine" "1" [] [] Nothing False
        ]
      eplan = planWaves excl
  check ctx (any (\b -> "Win32" `isInfixOf` show b) (map show (wpBlocked eplan))) "blocked recorded"
  check ctx (length (wpBlocked eplan) == 2) "blocked count"
  check ctx (not ("needs-win" `elem` concat (wpWaves eplan))) "blocked pruned from waves"
  -- CAS keys
  let k1 = buildKey "p-1" "cab" "t" "abi" ["d1"] "seed"
      k2 = buildKey "p-1" "cab" "t" "abi" ["d1"] "seed"
      k3 = buildKey "p-1" "cabX" "t" "abi" ["d1"] "seed"
      k4 = buildKey "p-1" "cab" "t" "abi" ["d1", "d2"] "seed"
  check ctx (k1 == k2) "buildKey deterministic"
  check ctx (k1 /= k3) "buildKey cabal-sensitive"
  check ctx (k1 /= k4) "buildKey dep-sensitive"
  check ctx (length k1 == 64 && all isHexDigit k1) "buildKey 64-hex"
  let t1 = testKey k1 "suite" "seed"
      t2 = testKey k1 "suite" "seed"
      t3 = testKey k1 "other" "seed"
  check ctx (t1 == t2) "testKey deterministic"
  check ctx (t1 /= t3) "testKey suite-sensitive"
  check ctx (length t1 == 64) "testKey 64-hex"
  check ctx (hexSha256 "abc" == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad") "sha256 abc vector"
  check ctx (hexSha256 "" == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855") "sha256 empty vector"
  check ctx (buildKey "p" "c" "t" "a" ["b", "a"] "s" == buildKey "p" "c" "t" "a" ["a", "b"] "s") "buildKey dep-order"
  check ctx (testKey "k" "s" "s1" /= testKey "k" "s" "s2") "testKey seed-sensitive"
  check ctx (tarjanSCC Map.empty == []) "tarjan empty"
  check ctx (tarjanSCC (Map.fromList [("solo", [])]) == [["solo"]]) "tarjan singleton"
  let big = planWaves (chainNodes 10)
  check ctx (length (wpWaves big) == 10) "chain10 waves"
  check ctx (concat (wpWaves big) == ["p10", "p9", "p8", "p7", "p6", "p5", "p4", "p3", "p2", "p1"]) "chain10 order"

-- ------------------------------------------------------- F: hash utils

-- Pinned nix-base32 sdist hashes for tier packages, re-derived from the
-- Hackage sdist SHA-256 values in the prefetch manifest (all 52 chars,
-- decoding to exactly 32 bytes each).
pinnedNixHashes :: [(String, String)]
pinnedNixHashes =
  [ ("pretty-1.1.3.6", "xc9cq8ybmxykygiabs04wbhdvcm2v66kmm2nc5yip1zx758xcvl0")
  , ("stm-2.5.3.1", "xfq4clwixp76g1z9ajzg1l14dv00gcn915mpq8ddd6mpv01663kh")
  , ("mtl-2.3.1", "45wg3jv0zqm4rdw0h9x2pyxb06snxvcjyzsh5p3jizndkxbcvjkh")
  , ("filepath-1.5.4.0", "ajm8di1jyn9jfgbvkxh7qnsy18b2ihk79iplwfssakmhr0yvbjph")
  , ("os-string-2.0.8", "09wl4yfx60l2wyqd8nl61pd51vi6m4mi8qgmv92lbxidmd0p4s30")
  , ("parsec-3.1.18.0", "80pry4rsf532cy7rq9br6ksh9xay8hfp1iaafgp70n11h92hs2ph")
  , ("bytestring-0.12.2.0", "5vd1lww3zhnvl2rdjsgs00r0zgsd8652w6r0rjz0lhipjpc0zfih")
  ]

testHashUtil :: Ctx -> IO ()
testHashUtil ctx = do
  check ctx (base64Encode [] == "") "b64 empty"
  check ctx (base64Encode [102] == "Zg==") "b64 f"
  check ctx (base64Encode [102, 111] == "Zm8=") "b64 fo"
  check ctx (base64Encode [102, 111, 111] == "Zm9v") "b64 foo"
  check ctx (base64Encode [102, 111, 111, 98, 97, 114] == "Zm9vYmFy") "b64 foobar"
  mapM_
    (\(raw, enc) -> check ctx (base64Decode enc == Just raw) ("b64 decode " ++ enc))
    [([102], "Zg=="), ([102, 111], "Zm8="), ([102, 111, 111], "Zm9v")]
  check ctx (base64Decode "!!!" == Nothing) "b64 invalid"
  check ctx (hexBytes "deadbeef" == [222, 173, 190, 239]) "hexBytes"
  check ctx (hexBytes "" == []) "hexBytes empty"
  check ctx (bytesToHex [222, 173] == "dead") "bytesToHex"
  check ctx (nixBase32Decode (replicate 52 '0') == Just (replicate 32 0)) "nix32 zeros"
  check ctx (nixBase32Decode "!!!" == Nothing) "nix32 invalid"
  check ctx (toSri "sha256-AAAA" == "sha256-AAAA") "toSri idempotent"
  check ctx (toSri "" == "sha256-") "toSri empty"
  check ctx (toSri "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" == "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=") "toSri empty-sha"
  check ctx (nix32ToSri (replicate 52 '0') == "sha256-" ++ base64Encode (replicate 32 0)) "nix32ToSri zeros"
  let sriEntry = PackageEntry "p" "1" HashSdistSri "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=" Nothing SourceTierPrefetch Nothing
  check ctx (expectedHex sriEntry == Just "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855") "expectedHex sri"
  let nixEntry = PackageEntry "p" "1" HashNixBase32 (replicate 52 '0') Nothing SourcePinnedNix Nothing
  check ctx (expectedHex nixEntry == Just (replicate 64 '0')) "expectedHex nix32"
  let pantryEntry = PackageEntry "p" "1" HashPantryTree "abc" Nothing SourceSnapshotNightly Nothing
  check ctx (expectedHex pantryEntry == Nothing) "pantry not sdist"
  mapM_
    (\(n, h) -> do
       check ctx (length h == 52) ("nix32 len " ++ n)
       case nixBase32Decode h of
         Just bytes -> do
           check ctx (length bytes == 32) ("nix32 32B " ++ n)
           check ctx (take 7 (nix32ToSri h) == "sha256-") ("nix32 sri " ++ n)
         Nothing -> check ctx False ("nix32 decodes " ++ n))
    pinnedNixHashes
  mapM_
    (\b -> check ctx (base64Decode (base64Encode [b]) == Just [b]) ("b64 roundtrip " ++ show b))
    [0, 1, 63, 64, 127, 128, 200, 255]
  writeFile "/tmp/scu-sha-probe.txt" "abc"
  hx <- fileShaHex "/tmp/scu-sha-probe.txt"
  check ctx (hx == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad") "fileShaHex abc"

-- ------------------------------------------------------- G: test runner

qcLeg :: LegResult
qcLeg =
  LegResult 0 False "+++ OK, passed 100 tests.\n" "" (SumQuickCheck 100)

tastyLeg :: LegResult
tastyLeg =
  LegResult 0 False "All 12 tests passed\n" "" (SumTasty 12)

testRunner :: Ctx -> IO ()
testRunner ctx = do
  check ctx (parseFrameworkSummary 0 "+++ OK, passed 100 tests.\n" == SumQuickCheck 100) "parse quickcheck"
  check ctx (parseFrameworkSummary 0 "All 12 tests passed (3.2s)\n" == SumTasty 12) "parse tasty"
  check ctx (parseFrameworkSummary 0 "20 examples, 0 failures\n" == SumHspec 20 0) "parse hspec"
  check ctx (parseFrameworkSummary 1 "20 examples, 2 failures\n" == SumHspec 20 2) "parse hspec fail"
  check ctx (parseFrameworkSummary 0 "Cases: 5  Tried: 5  Errors: 0  Failures: 0\n" == SumHUnit 5 5 0) "parse hunit"
  check ctx (parseFrameworkSummary 3 "boom\n" == SumExitOnly 3) "parse exit-only"
  check ctx (normalizeOutput "12.5ms /tmp/foo 100 tests" == normalizeOutput "3.1ms /other/bar 100 tests") "normalize timing+paths"
  check ctx (normalizeOutput "same words here" == "same words here") "normalize stable"
  check ctx (normalizeOutput "./rel/path (3.2s)." == normalizeOutput "./other/path (12.5ms).") "normalize relpath+parens"
  check ctx (normalizeOutput "QUICKCHECK_SEED=42" == normalizeOutput "QUICKCHECK_SEED=99") "normalize seed env"
  check ctx (normalizeOutput "seed 42" /= normalizeOutput "seed 99") "normalize keeps counts"
  check ctx (normalizeOutput "" == "") "normalize empty"
  check ctx (normalizeOutput "100 tests passed" == "100 tests passed") "normalize counts stable"
  check ctx (parseFrameworkSummary 1 "All 12 tests passed\n" == SumTasty 12) "parse tasty ignores exit"
  check ctx (parseFrameworkSummary 0 "5 examples, 1 failure\n" == SumHspec 5 1) "parse hspec singular failure"
  check ctx (parseFrameworkSummary 0 "Cases: 3 Tried: 3 Errors: 1 Failures: 0\n" == SumHUnit 3 3 1) "parse hunit errors"
  -- regression (wave4 live legs): binary-prefixed hspec lines must not
  -- count embedded digit runs (old scan read the 4 in "wave4-probe" and
  -- reported (0, 7) on a passing leg)
  check ctx (parseFrameworkSummary 0 "wave4-probe: 7 examples, 0 failures\n" == SumHspec 7 0) "parse hspec ignores binary digits"
  -- positive: volatile timing tokens never become counts
  check ctx (parseFrameworkSummary 0 "+++ OK, passed 100 tests (3.2s).\n" == SumQuickCheck 100) "parse quickcheck ignores timing"
  check ctx (parseFrameworkSummary 0 "All 12 tests passed (0.42s)\n" == SumTasty 12) "parse tasty ignores timing"
  -- negative: count-shaped words without standalone digits fall back
  -- to exit-only instead of crashing or inventing counts
  check ctx (parseFrameworkSummary 2 "examples, failures\n" == SumExitOnly 2) "parse hspec no digits exit-only"
  check ctx (parseFrameworkSummary 1 "wave4-probe hive\nno counts here\n" == SumExitOnly 1) "parse garbage exit-only"
  check ctx (verdictLabel (compareLegs (Just (qcLeg {lrTimedOut = True})) Nothing) == "compile-failure:target-backend-unavailable") "missing leg beats native timeout"
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just qcLeg)) == "pass-exact") "verdict exact"
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just tastyLeg)) == "semantic-mismatch:native-exit=0 target-exit=0") "verdict stdout-diff mismatch"
  let qcSlower = qcLeg {lrStdout = "+++ OK, passed 100 tests (12.5ms).\n"}
      qcFaster = qcLeg {lrStdout = "+++ OK, passed 100 tests (3.1ms).\n"}
  check ctx (verdictLabel (compareLegs (Just qcSlower) (Just qcFaster)) == "pass-normalized") "verdict normalized"
  let failA = LegResult 1 False "expected X but got Y\n" "" (SumExitOnly 1)
      failB = LegResult 1 False "expected X but got Y\n" "" (SumExitOnly 1)
      failC = LegResult 2 False "other\n" "" (SumExitOnly 2)
  check ctx (verdictLabel (compareLegs (Just failA) (Just failB)) == "test-failure-parity") "verdict parity"
  check ctx (verdictLabel (compareLegs (Just failA) (Just failC)) /= "test-failure-parity") "verdict parity exit-diff"
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just failA)) /= "pass-exact") "verdict no fake pass"
  check ctx (verdictLabel (compareLegs (Just failA) (Just qcLeg)) /= "pass-exact") "verdict no fake pass 2"
  -- tamper: a single flipped char must never classify as pass
  let tampered = qcLeg {lrStdout = "+++ OK, passed 101 tests.\n"}
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just tampered)) /= "pass-exact") "tamper count"
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just tampered)) /= "pass-normalized") "tamper count normalized"
  check ctx (verdictLabel (compareLegs (Just qcLeg) Nothing) == "compile-failure:target-backend-unavailable") "verdict target missing"
  check ctx (verdictLabel (compareLegs Nothing (Just qcLeg)) == "compile-failure:native-build-failed") "verdict native missing"
  let timeoutLeg = qcLeg {lrTimedOut = True}
  check ctx (verdictLabel (compareLegs (Just timeoutLeg) (Just qcLeg)) == "timeout") "verdict timeout"
  -- live process behavior (no network, no python); trivial probes live in
  -- /usr/bin on the macOS campaign host (/bin/true is Linux-only)
  trueR <- runBounded 10 "/usr/bin/true" [] Nothing []
  check ctx (prExit trueR == ExitSuccess) "run true"
  falseR <- runBounded 10 "/usr/bin/false" [] Nothing []
  check ctx (prExit falseR /= ExitSuccess) "run false"
  sleepR <- runBounded 1 "/bin/sleep" ["5"] Nothing []
  check ctx (prTimedOut sleepR) "run timeout kills"
  echoR <- runBounded 10 "/bin/echo" ["hi"] Nothing []
  check ctx (prStdout echoR == "hi\n") "run echo"
  echoA <- runBounded 10 "/bin/echo" ["same"] Nothing []
  echoB <- runBounded 10 "/bin/echo" ["same"] Nothing []
  let legA = LegResult 0 False (prStdout echoA) (prStderr echoA) (SumExitOnly 0)
      legB = LegResult 0 False (prStdout echoB) (prStderr echoB) (SumExitOnly 0)
  check ctx (verdictLabel (compareLegs (Just legA) (Just legB)) == "pass-exact") "live echo differential"

-- ------------------------------------------ G2: Wave 4 diff triage
-- INV-QUAL-007 triad: regression (pruned stanzas explicit), positive
-- (matching legs PASS + deterministic JSON/MD), negative (divergence
-- fails closed with exact bucket + reproducer).

triageLeg :: Int -> Bool -> String -> String -> FrameworkSummary -> LegResult
triageLeg rc to out err summ = LegResult rc to out err summ

qcTriageLeg :: LegResult
qcTriageLeg =
  triageLeg 0 False "+++ OK, passed 100 tests.\n" "" (SumQuickCheck 100)

testDiffTriage :: Ctx -> IO ()
testDiffTriage ctx = do
  -- taxonomy labels are exact (drivers and dashboards match on them)
  check ctx (triageLabel TriagePass == "pass") "triage pass label"
  check ctx (triageLabel TriageCompileFrontend == "compile-frontend") "triage frontend label"
  check ctx (triageLabel TriageThImpurity == "th-impurity") "triage th label"
  check ctx (triageLabel TriageCFfiSymbol == "c-ffi-symbol") "triage ffi label"
  check ctx (triageLabel TriagePrimopSemantics == "primop-semantics") "triage primop label"
  check ctx (triageLabel TriageAsyncRts == "async-rts") "triage rts label"
  check ctx (triageLabel TriageOutputDiff == "output-diff") "triage diff label"
  -- pass_count / fail_count per framework
  check ctx (summaryCounts (SumQuickCheck 100) == (100, 0)) "counts quickcheck"
  check ctx (summaryCounts (SumTasty 12) == (12, 0)) "counts tasty"
  check ctx (summaryCounts (SumHspec 20 0) == (20, 0)) "counts hspec pass"
  check ctx (summaryCounts (SumHspec 5 1) == (4, 1)) "counts hspec fail"
  check ctx (summaryCounts (SumHUnit 5 5 0) == (5, 0)) "counts hunit pass"
  check ctx (summaryCounts (SumHUnit 3 3 1) == (2, 1)) "counts hunit fail"
  check ctx (summaryCounts (SumExitOnly 0) == (1, 0)) "counts exit pass"
  check ctx (summaryCounts (SumExitOnly 3) == (0, 1)) "counts exit fail"
  -- positive: matching legs agree, tuple exact, reports deterministic
  let match = compareDiffTriage (Just qcTriageLeg) (Just qcTriageLeg) "nat" "tgt" "42"
  check ctx (dcClassification match == TriagePass) "match pass"
  check ctx (dcNativeRc match == Just 0 && dcTargetRc match == Just 0) "match rc tuple"
  check ctx (dcPassCount match == 100 && dcFailCount match == 0) "match counts tuple"
  check ctx (not (null (dcStdoutHash match))) "match hash present"
  check ctx (dcTimedOut match == False) "match no timeout"
  check ctx (dcRepro match == "") "match no reproducer"
  check ctx (stdoutHashOf "a" == stdoutHashOf "a") "hash deterministic"
  check ctx (stdoutHashOf "a" /= stdoutHashOf "b") "hash tamper"
  let js1 = emitDiffComparisonJson "p" "s" match
  check ctx ("\"classification\":\"pass\"" `isInfixOf` js1) "json pass"
  check ctx ("\"native_rc\":0" `isInfixOf` js1) "json native rc"
  check ctx ("\"target_rc\":0" `isInfixOf` js1) "json target rc"
  check ctx ("\"pass_count\":100" `isInfixOf` js1) "json pass count"
  check ctx ("\"fail_count\":0" `isInfixOf` js1) "json fail count"
  check ctx (emitDiffComparisonJson "p" "s" match == js1) "json deterministic"
  let md1 = emitDiffTriageMarkdown "p" "s" match [StanzaKept "s"]
  check ctx ("Verdict: PASS" `isInfixOf` md1) "md pass"
  check ctx (emitDiffTriageMarkdown "p" "s" match [StanzaKept "s"] == md1) "md deterministic"
  -- live positive: two real echo legs agree end to end
  echoA <- runBounded 10 "/bin/echo" ["same-seed-42"] Nothing []
  echoB <- runBounded 10 "/bin/echo" ["same-seed-42"] Nothing []
  let liveA = triageLeg 0 False (prStdout echoA) (prStderr echoA) (SumExitOnly 0)
      liveB = triageLeg 0 False (prStdout echoB) (prStderr echoB) (SumExitOnly 0)
      liveCmp = compareDiffTriage (Just liveA) (Just liveB) "/bin/echo" "/bin/echo" "42"
  check ctx (dcClassification liveCmp == TriagePass) "live echo legs pass"
  check ctx (dcRepro liveCmp == "") "live echo no reproducer"
  -- regression (wave4 live legs): identical nonzero exits with identical
  -- output are failure parity (pass), not output-diff
  let failA = triageLeg 1 False "wave4-probe: 7 examples, 1 failure\n" "" (SumExitOnly 1)
      parity = compareDiffTriage (Just failA) (Just failA) "nat" "tgt" "42"
  check ctx (classifyLegs (Just failA) (Just failA) == TriagePass) "failure parity pass"
  check ctx (dcTargetRc parity == Just 1 && dcFailCount parity == 1) "parity tuple keeps rc+counts"
  check ctx (dcRepro parity == "") "parity no reproducer"
  check ctx ("\"classification\":\"pass\"" `isInfixOf` emitDiffComparisonJson "p" "s" parity) "parity json pass"
  -- positive: identical failing legs agree even when the shared output
  -- names an RTS primitive (markers explain divergence, never agreement)
  let mvarA = triageLeg 1 False "thread blocked indefinitely in an MVar operation\n" "" (SumExitOnly 1)
  check ctx (classifyLegs (Just mvarA) (Just mvarA) == TriagePass) "failure parity with markers pass"
  -- negative: same stdout with different exits is still a divergence
  let failB = triageLeg 2 False "wave4-probe: 7 examples, 1 failure\n" "" (SumExitOnly 1)
      rcDiv = compareDiffTriage (Just failA) (Just failB) "nat" "tgt" "42"
  check ctx (dcClassification rcDiv == TriageOutputDiff) "exit-mismatch output-diff"
  check ctx (not (null (dcRepro rcDiv))) "exit-mismatch reproducer"
  -- negative: exit divergence fails closed with bucket + reproducer
  let failLeg = triageLeg 1 False "expected X but got Y\n" "" (SumExitOnly 1)
      exDiv = compareDiffTriage (Just qcTriageLeg) (Just failLeg) "nat" "tgt" "42"
  check ctx (dcClassification exDiv == TriageOutputDiff) "exit-div output-diff"
  check ctx (dcTargetRc exDiv == Just 1) "exit-div target rc"
  check ctx (not (null (dcRepro exDiv))) "exit-div reproducer"
  check ctx ("\"classification\":\"output-diff\"" `isInfixOf` emitDiffComparisonJson "p" "s" exDiv) "exit-div json bucket"
  check ctx ("DIVERGED (output-diff)" `isInfixOf` emitDiffTriageMarkdown "p" "s" exDiv []) "exit-div md diverged"
  -- negative: stdout mismatch with equal exits
  let tampered = triageLeg 0 False "+++ OK, passed 101 tests.\n" "" (SumQuickCheck 101)
      outDiv = compareDiffTriage (Just qcTriageLeg) (Just tampered) "nat" "tgt" "42"
  check ctx (dcClassification outDiv == TriageOutputDiff) "stdout-div output-diff"
  check ctx (dcStdoutHash outDiv /= dcStdoutHash match) "stdout-div hash differs"
  check ctx (not (null (dcRepro outDiv))) "stdout-div reproducer"
  -- negative: timeout fails closed as async-rts
  let slowLeg = triageLeg 0 True "partial\n" "" (SumExitOnly 0)
      toDiv = compareDiffTriage (Just qcTriageLeg) (Just slowLeg) "nat" "tgt" "42"
  check ctx (dcClassification toDiv == TriageAsyncRts) "timeout async-rts"
  check ctx (dcTimedOut toDiv == True) "timeout flag"
  check ctx ("\"timed_out\":true" `isInfixOf` emitDiffComparisonJson "p" "s" toDiv) "timeout json flag"
  -- negative: missing legs are compile-frontend, never a fake pass
  let noTgt = compareDiffTriage (Just qcTriageLeg) Nothing "nat" "tgt" "42"
  check ctx (dcClassification noTgt == TriageCompileFrontend) "missing target frontend"
  check ctx (dcTargetRc noTgt == Nothing) "missing target rc null"
  check ctx ("\"target_rc\":null" `isInfixOf` emitDiffComparisonJson "p" "s" noTgt) "missing target json null"
  check ctx (dcPassCount noTgt == 100) "missing target counts fall back"
  let noNat = compareDiffTriage Nothing (Just qcTriageLeg) "nat" "tgt" "42"
  check ctx (dcClassification noNat == TriageCompileFrontend) "missing native frontend"
  check ctx (dcNativeRc noNat == Nothing) "missing native rc null"
  let noBoth = compareDiffTriage Nothing Nothing "nat" "tgt" "42"
  check ctx (dcClassification noBoth == TriageCompileFrontend) "missing both frontend"
  check ctx (dcPassCount noBoth == 0 && dcFailCount noBoth == 0) "missing both zero counts"
  -- negative: marker taxonomy buckets
  let thLeg = triageLeg 1 False "" "splice error: Template Haskell reify failed\n" (SumExitOnly 1)
  check ctx (classifyLegs (Just qcTriageLeg) (Just thLeg) == TriageThImpurity) "marker th-impurity"
  let ffiLeg = triageLeg 127 False "" "undefined symbol: _hs_text_measure_off\n" (SumExitOnly 127)
  check ctx (classifyLegs (Just qcTriageLeg) (Just ffiLeg) == TriageCFfiSymbol) "marker c-ffi-symbol"
  let primLeg = triageLeg 1 False "primop out of line: unlifted binding\n" "" (SumExitOnly 1)
  check ctx (classifyLegs (Just qcTriageLeg) (Just primLeg) == TriagePrimopSemantics) "marker primop-semantics"
  let rtsLeg = triageLeg 1 False "thread blocked indefinitely in an MVar operation\n" "" (SumExitOnly 1)
  check ctx (classifyLegs (Just qcTriageLeg) (Just rtsLeg) == TriageAsyncRts) "marker async-rts"
  -- regression: pruned/unsupported stanzas are recorded, never skipped
  let disps = pruneUnsupported [("t1", "exitcode-stdio-1.0"), ("t2", "detailed-0.9"), ("t3", "weird-9.9")]
  check ctx (length disps == 3) "prune length preserved"
  case disps of
    [StanzaKept k, StanzaPruned p1 _, StanzaPruned p2 _] -> do
      check ctx (k == "t1") "prune kept name"
      check ctx (p1 == "t2" && p2 == "t3") "prune pruned names"
    _ -> check ctx False "prune shape"
  check ctx (dispositionLabel (StanzaKept "t1") == "kept") "disposition kept"
  check ctx (dispositionLabel (StanzaPruned "t2" "why") == "pruned") "disposition pruned"
  let dj = emitDispositionJson (StanzaPruned "t2" "needs detailed runner")
  check ctx ("\"disposition\":\"pruned\"" `isInfixOf` dj) "prune json marked"
  check ctx ("t2" `isInfixOf` dj && "needs detailed runner" `isInfixOf` dj) "prune json reason"
  let mdP = emitDiffTriageMarkdown "p" "s" match disps
  check ctx ("t2" `isInfixOf` mdP && "pruned" `isInfixOf` mdP) "prune md ledger"
  check ctx ("t3" `isInfixOf` mdP) "prune md every stanza"

-- ------------------------------------------------------- H: reports

fixtureReport :: CampaignReport
fixtureReport =
  (emptyReport :: CampaignReport)
    { crUpstream = "nightly-2026-11-22"
    , crCompiler = "ghc-9.12.4"
    , crPackages =
        [ PackageRecord "zeta" "1.0" "pure" ["pure Haskell"] 1 "bk1" "built"
            [SuiteRecord "zeta-1.0" "s1" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) Nothing "compile-failure:target-backend-unavailable" "" Nothing "graal-backend-unavailable: no GraalVM 25 java" "graal" "" "bk1" "tk1"]
        , PackageRecord "alpha" "2.0" "pure-th" ["uses TemplateHaskell"] 0 "bk2" "built"
            [ SuiteRecord "alpha-2.0" "s1" "driver" "exitcode-stdio-1.0" "pure" (Just 0) (Just 0) "pass-exact" "" (Just 0) "pass-exact" "" "" "bk2" "tk2"
            , SuiteRecord "alpha-2.0" "s2" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) Nothing "compile-failure:target-backend-unavailable" "" Nothing "" "" "" "bk2" "tk3"
            ]
        ]
    }

testReports :: Ctx -> IO ()
testReports ctx = do
  let js = emitReportJson fixtureReport
  check ctx ("\"packageCount\":2" `isInfixOf` js) "report packageCount"
  check ctx ("\"upstream\":\"nightly-2026-11-22\"" `isInfixOf` js) "report upstream"
  check ctx ("\"snapshot\":\"stackage-914\"" `isInfixOf` js) "report snapshot"
  check ctx (findPos "\"name\":\"alpha\"" js < findPos "\"name\":\"zeta\"" js) "report sorted alpha-first"
  check ctx ("\"name\":\"alpha\"" `isInfixOf` js) "report alpha present"
  check ctx ("\"origin\":\"driver\"" `isInfixOf` js) "report driver origin"
  check ctx ("\"origin\":\"upstream\"" `isInfixOf` js) "report upstream origin"
  check ctx ("\"nativeExit\":0" `isInfixOf` js) "report native exit"
  check ctx ("\"verdict\":\"compile-failure:target-backend-unavailable\"" `isInfixOf` js) "report verdict"
  let md = emitReportMarkdown fixtureReport
  check ctx ("# Stackage 9.14 Conformance Campaign" `isPrefixOf` md) "md title"
  check ctx ("| package | version | profile | wave | build | suite | origin | verdict |" `isInfixOf` md) "md table header"
  check ctx ("| alpha | 2.0 | pure-th | 0 | built | s1 | driver |" `isInfixOf` md) "md alpha row"
  check ctx ("Native legs passed: 3/3" `isInfixOf` md) "md native summary"
  check ctx ("Temurin 25 legs passed: 1" `isInfixOf` md) "md temurin summary"
  check ctx ("GraalVM 25 legs passed: 1/3" `isInfixOf` md) "md graal summary"
  check ctx ("CAS cache: 0 hits / 0 misses" `isInfixOf` md) "md cache summary"
  check ctx ("| package | suite | native | jvm-temurin25 | jvm-graalvm25 |" `isInfixOf` md) "md per-target table"
  check ctx ("## Divergence reproducers" `isInfixOf` md) "md reproducer section"
  check ctx ("ghc-stackage-conformance run-all" `isInfixOf` md) "md repro command"
  let js2 = emitReportJson fixtureReport
  check ctx ("\"graalVerdict\":\"pass-exact\"" `isInfixOf` js2) "json graal verdict"
  check ctx ("\"graalStatus\":\"unknown: probe not run\"" `isInfixOf` js2) "json graal status"
  check ctx ("\"targetStatus\":\"unknown: probe not run\"" `isInfixOf` js2) "json target status"
  check ctx ("\"cacheHits\":0" `isInfixOf` js2) "json cache hits"
  check ctx ("\"cacheMisses\":0" `isInfixOf` js2) "json cache misses"
  check ctx ("\"repro\":\"\"" `isInfixOf` js2) "json repro key"
  -- Tier\/wave\/status summary counts ride in the report JSON and stay
  -- consistent with the package records by construction.
  check ctx (waveCounts fixtureReport == [(0, 1), (1, 1)]) "json wave counts"
  check ctx (statusCounts fixtureReport == [("built", 2)]) "json status counts"
  check ctx (statusBucket "hash-mismatch:expected abcd" == "hash-mismatch") "status bucket hash"
  check ctx (statusBucket "build-failed:ghc-compile-failure:x" == "build-failed") "status bucket failed"
  check ctx (statusBucket "missing-sdist:pure:x" == "missing-sdist") "status bucket sdist"
  check ctx (statusBucket "built" == "built") "status bucket built"
  check ctx
    ("\"summary\":{\"nativePassed\":3,\"nativeTotal\":3,\"targetBlocked\":2}" `isInfixOf` js2)
    "json native summary counts"
  check ctx
    ("\"targetSummary\":{\"temurinPassed\":1,\"graalPassed\":1,\"totalPassed\":2}" `isInfixOf` js2)
    "json target summary counts"
  check ctx ("\"waveCounts\":{\"0\":1,\"1\":1}" `isInfixOf` js2) "json wave counts emitted"
  check ctx ("\"statusCounts\":{\"built\":2}" `isInfixOf` js2) "json status counts emitted"
  let (tPass, gPass, totalPass) = campaignTargetSummary fixtureReport
  check ctx (tPass == 1) "target summary temurin"
  check ctx (gPass == 1) "target summary graal"
  check ctx (totalPass == 2) "target summary total"
  let px = emitPixelJson fixtureReport
  check ctx ("\"cells\":[" `isInfixOf` px) "pixel cells"
  check ctx (countSub "\"target\":\"native-ghc914\"" px == 3) "pixel native cells"
  check ctx (countSub "\"target\":\"jvm-temurin25\"" px == 3) "pixel temurin cells"
  check ctx (countSub "\"target\":\"jvm-graalvm25\"" px == 3) "pixel graal cells"
  check ctx (countCells px == 9) "pixel three targets per suite"
  check ctx ("\"target\":\"jvm-graalvm25\",\"verdict\":\"pass-exact\"" `isInfixOf` px) "pixel graal pass cell"
  check ctx ("\"verdict\":\"graal-not-run\"" `isInfixOf` px) "pixel graal not-run cell"
  let png = emitPixelPng fixtureReport
  check ctx (take 8 png == [137, 80, 78, 71, 13, 10, 26, 10]) "png magic"
  check ctx (not (null png) && length png > 60) "png nonempty"
  check ctx (drop (length png - 12) png == [0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130]) "png iend"
  check ctx ([73, 72, 68, 82] `isInfixOf` map fromEnum png) "png ihdr"
  let empty = emitReportJson (emptyReport :: CampaignReport)
  check ctx ("\"packageCount\":0" `isInfixOf` empty) "empty report count"
  check ctx ("\"cells\":[]" `isInfixOf` emitPixelJson (emptyReport :: CampaignReport)) "empty pixel cells"

-- ------------------------------------------------------- H2: dual target

-- | GraalVM-leg taxonomy and extractor properties: the second target
-- shares the Temurin verdict labels, extracts independently of the
-- Temurin key, and stays inside the allowed campaign taxonomy.
testDualTarget :: Ctx -> IO ()
testDualTarget ctx = do
  check ctx (allGraalVerdicts "" == []) "graal extract empty"
  check ctx (allGraalVerdicts "{}" == []) "graal extract none"
  check ctx (allGraalVerdicts "{\"graalVerdict\":\"pass-exact\"}" == ["pass-exact"]) "graal extract one"
  check ctx (allGraalVerdicts "{\"verdict\":\"pass-exact\",\"graalVerdict\":\"pass-normalized\"}" == ["pass-normalized"]) "graal extract skips temurin key"
  check ctx (allVerdicts "{\"verdict\":\"pass-exact\",\"graalVerdict\":\"pass-normalized\"}" == ["pass-exact"]) "temurin extract skips graal key"
  check ctx (length (allGraalVerdicts "{\"graalVerdict\":\"a\"} {\"graalVerdict\":\"b\"}") == 2) "graal extract two"
  check ctx (allGraalVerdicts "{\"graalVerdict\":\"compile-failure:graal-backend-unavailable\"}" == ["compile-failure:graal-backend-unavailable"]) "graal extract backend bucket"
  check ctx (allGraalVerdicts "{\"graalVerdict\":\"semantic-mismatch:native-exit=0 target-exit=3\"}" == ["semantic-mismatch:native-exit=0 target-exit=3"]) "graal extract mismatch"
  mapM_
    (\v -> check ctx (v `elem` allowedVerdicts || "compile-failure:graalvm-" `isPrefixOf` v || "compile-failure:jvm-" `isPrefixOf` v || v == "compile-failure:graal-backend-unavailable" || "semantic-mismatch:native-exit=" `isPrefixOf` v) ("dual taxonomy " ++ v))
    ["pass-exact", "pass-normalized", "test-failure-parity", "timeout", "compile-failure:target-backend-unavailable", "compile-failure:graal-backend-unavailable", "compile-failure:jvm-native-code-unsupported", "compile-failure:jvm-frontend-no-docs", "compile-failure:graalvm-frontend-no-docs", "semantic-mismatch:native-exit=0 target-exit=3"]
  check ctx (not (any (== "pending") (allGraalVerdicts "{\"graalVerdict\":\"pass-exact\"}"))) "dual no pending"
  check ctx (length (filter (`elem` ["pass-exact", "pass-normalized"]) (allVerdicts "{\"verdict\":\"pass-exact\"}" ++ allGraalVerdicts "{\"graalVerdict\":\"pass-exact\"}")) == 2) "dual total counts both legs"
  let mixed = "{\"verdict\":\"semantic-mismatch:native-exit=0 target-exit=3\",\"graalVerdict\":\"pass-exact\"}"
  check ctx (length (filter (`elem` ["pass-exact", "pass-normalized"]) (allVerdicts mixed)) == 0) "dual temurin-only counts temurin"
  check ctx (length (filter (`elem` ["pass-exact", "pass-normalized"]) (allGraalVerdicts mixed)) == 1) "dual graal-only counts graal"
  check ctx (allGraalVerdicts "{\"graalVerdict\":\"\"}" == [""]) "graal extract empty verdict"
  check ctx (allVerdicts "{\"suite\":\"s\",\"graalVerdict\":\"a\"} trailing" == []) "temurin ignores graal-only doc"
  check ctx (allGraalVerdicts "{\"graalVerdict\":\"a\",\"graalVerdict\":\"b\"}" == ["a", "b"]) "graal extract repeated keys in order"
  let normOnly = (emptyReport :: CampaignReport) {crPackages = [PackageRecord "g" "1" "pure" [] 0 "bk" "built" [SuiteRecord "g-1" "s" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) (Just 0) "pass-normalized" "" (Just 0) "pass-normalized" "" "" "bk" "tk"]]}
  check ctx (campaignTargetSummary normOnly == (1, 1, 2)) "target summary normalized counts"
  let emptySuites = (emptyReport :: CampaignReport) {crPackages = [PackageRecord "g" "1" "pure" [] 0 "bk" "built" []]}
  check ctx (campaignTargetSummary emptySuites == (0, 0, 0)) "target summary no suites"
  let graalJson = emitReportJson normOnly
  check ctx (countSub "\"graalVerdict\":\"pass-normalized\"" graalJson == 1) "json normalized graal verdict"
  let graalMd = emitReportMarkdown normOnly
  check ctx (("GraalVM 25 legs passed: 1/1") `isInfixOf` graalMd) "md normalized graal count"
  check ctx (("## Divergence reproducers") `isInfixOf` graalMd) "md reproducer section always present"
  let diverged = (emptyReport :: CampaignReport) {crPackages = [PackageRecord "g" "1" "pure" [] 0 "bk" "built" [SuiteRecord "g-1" "s" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) (Just 3) "semantic-mismatch:native-exit=0 target-exit=3" "d" Nothing "compile-failure:graal-backend-unavailable" "g" "" "bk" "tk"]]}
  check ctx (campaignTargetSummary diverged == (0, 0, 0)) "target summary divergence counts zero"
  let divMd = emitReportMarkdown diverged
  check ctx (("semantic-mismatch:native-exit=0 target-exit=3") `isInfixOf` divMd) "md reproducer lists temurin divergence"

-- ------------------------------------------------------- I: drivers

testDrivers :: Ctx -> IO ()
testDrivers ctx = do
  let tier =
        ["filepath", "os-string", "pretty", "xhtml", "stm", "exceptions"
        , "parsec", "transformers", "mtl", "array", "deepseq", "containers"
        , "bytestring", "binary", "time", "tar", "base16-bytestring"
        , "base64-bytestring", "edit-distance", "zlib"
        , "Diff", "regex-tdfa"
        ]
  check ctx (length tier == 22) "tier count 22"
  mapM_
    (\n -> case driverFor n of
       Just src -> do
         check ctx ("module Main (main) where" `isInfixOf` src) ("driver main " ++ n)
         check ctx (("DRIVER PASS " ++ n) `isInfixOf` src) ("driver pass-marker " ++ n)
         check ctx ("exitFailure" `isInfixOf` src) ("driver honest-fail " ++ n)
       Nothing -> check ctx False ("driver missing " ++ n))
    tier
  check ctx (sort (nub driverNames) == sort driverNames) "driver names unique"
  mapM_ (\n -> check ctx (n `elem` driverNames) ("driver listed " ++ n)) tier
  let apiTok =
        [ ("filepath", "System.FilePath"), ("os-string", "System.OsString")
        , ("pretty", "Text.PrettyPrint"), ("xhtml", "Text.XHtml")
        , ("stm", "Control.Concurrent.STM"), ("exceptions", "Control.Monad.Catch")
        , ("parsec", "Text.Parsec"), ("transformers", "Control.Monad.Trans.Identity")
        , ("mtl", "Control.Monad.State"), ("array", "Data.Array")
        , ("deepseq", "Control.DeepSeq"), ("containers", "Data.Map.Strict")
        , ("bytestring", "Data.ByteString"), ("binary", "Data.Binary")
        , ("time", "Data.Time"), ("tar", "Codec.Archive.Tar")
        , ("base16-bytestring", "Data.ByteString.Base16")
        , ("base64-bytestring", "Data.ByteString.Base64")
        , ("edit-distance", "Text.EditDistance"), ("zlib", "Codec.Compression.GZip")
        , ("Diff", "Data.Algorithm.Diff"), ("regex-tdfa", "Text.Regex.TDFA")
        ]
  mapM_
    (\(n, tok) -> case driverFor n of
       Just src -> do
         check ctx (tok `isInfixOf` src) ("driver api " ++ n)
         check ctx (not ("undefined" `isInfixOf` src)) ("driver no-undefined " ++ n)
       Nothing -> check ctx False ("driver missing " ++ n))
    apiTok
  -- Wave-2 depth: every bundled driver is a self-contained @Main.main@
  -- with exactly one pass marker, one honest failure branch, and the
  -- shared @check@ helper (no ad-hoc exit codes, no network, no IO
  -- beyond stdout).
  mapM_
    (\n -> case driverFor n of
       Just src -> do
         check ctx (countSub "DRIVER PASS " src == 1) ("driver single pass " ++ n)
         check ctx (countSub "DRIVER FAIL " src == 1) ("driver single fail " ++ n)
         check ctx ("import System.Exit" `isInfixOf` src) ("driver exit import " ++ n)
         check ctx ("check :: Bool -> String -> IO ()" `isInfixOf` src) ("driver check helper " ++ n)
       Nothing -> check ctx False ("driver missing " ++ n))
    tier

-- ------------------------------------------------------- J: boot exposure

-- Boot imports in suite\/driver compiles (and the JVM frontend leg) must
-- resolve to the installed oracle units: exactly the boot dependency names
-- render as @-package@ flags, deduplicated, order-stable.
testBootExposure :: Ctx -> IO ()
testBootExposure ctx = do
  check ctx (packageFlags [] == []) "packageFlags empty"
  check ctx (packageFlags ["array"] == ["-package", "array"]) "packageFlags single"
  check ctx
    (packageFlags ["mtl", "array", "mtl"]
       == ["-package", "mtl", "-package", "array"])
    "packageFlags dedup order-stable"
  check ctx
    (length (packageFlags ["deepseq", "containers"]) == 4)
    "packageFlags flag-per-package"
  -- Regression: the native link phase must expose the whole installed
  -- boot set, not just direct deps. Linked upstream objects carry
  -- transitive boot references (e.g. Prettyprinter objects needing
  -- libHStext's __hs_text_measure_off, parsec objects needing
  -- libHSdirectory); a link missing any of these fails at ld with
  -- undefined symbols.
  mapM_
    (\p -> check ctx (p `elem` bootOracleLibs) ("boot set has " ++ p))
    ["text", "directory", "unix", "process", "hpc", "ghc-boot-th"]
  check ctx (linkBootLibs == filter (/= "terminfo") bootOracleLibs) "link set drops only terminfo"
  check ctx (not ("terminfo" `elem` linkBootLibs)) "link set has no terminfo"
  check ctx (length linkPackageFlags == 2 * length linkBootLibs) "link flags pair-per-boot-lib"
  mapM_
    (\p -> check ctx (["-package", p] `elem` flagPairs linkPackageFlags) ("link exposes " ++ p))
    ["text", "directory", "unix", "process"]

-- | Overlapping consecutive pairs of a flag list, for @-package p@
-- membership checks.
flagPairs :: [String] -> [[String]]
flagPairs (a:b:rest) = [a, b] : flagPairs (b : rest)
flagPairs _ = []

-- Regression: hand-written C-- (@cmm-sources@, e.g. @atomic-counter@\'s
-- @Counter.cmm@ providing @stg_atomicAddCounterzh@) must resolve to
-- package-rooted paths so the builder compiles them into the link set;
-- otherwise every downstream native link fails with undefined Cmm symbols.
testCmmSources :: Ctx -> IO ()
testCmmSources ctx = do
  let lib = RawStanza "library" "" [("cmm-sources", ["Counter.cmm"])]
  check ctx (stanzaCmmSources "/src/pkg" lib == ["/src/pkg/Counter.cmm"]) "cmm rooted"
  check ctx (stanzaCmmSources "/s" (RawStanza "library" "" []) == []) "cmm empty"

-- ----------------------------------- archive + verdict-slug contracts

-- Static per-library archives keep suite\/driver link lines far below
-- @ARG_MAX@ (WO71g: @posix_spawnp: resource exhausted@ from GHC's @cc@
-- spawn after 47+ libraries built), and raw compiler chatter must stay
-- out of verdicts (WO71g: @verdict allowed@ failed on verdicts with raw
-- stderr appended). These pin the contracts: clean slug buckets,
-- @libpkg.a@ layout, and the Safe-Haskell warning silence flags.
testLinkContracts :: Ctx -> IO ()
testLinkContracts ctx = do
  check ctx
    (splitBucket "ghc-compile-failure: [1 of 1] Compiling Main ( /x"
       == ("ghc-compile-failure", "[1 of 1] Compiling Main ( /x"))
    "slug splits on first colon-space"
  check ctx
    (splitBucket "codegen-tool-missing:alex: detail here"
       == ("codegen-tool-missing:alex", "detail here"))
    "slug keeps bare colons in bucket"
  check ctx
    (splitBucket "ar-failure: archive missing after ar rcs"
       == ("ar-failure", "archive missing after ar rcs"))
    "slug ar bucket"
  check ctx
    (splitBucket "main-is-missing: /w/tests/Main.hs"
       == ("main-is-missing", "/w/tests/Main.hs"))
    "slug main-is bucket"
  check ctx
    (splitBucket "nosuchseparator" == ("unknown-compile-failure", "nosuchseparator"))
    "slug fallback bucket"
  check ctx
    (not (' ' `elem` fst (splitBucket "ghc-compile-failure: a b\nc")))
    "slug has no spaces"
  check ctx
    (splitBucket "jvm-native-code-unsupported:c-sources:lib"
       == ("jvm-native-code-unsupported", "c-sources:lib"))
    "slug jvm-native-code-unsupported bucket"
  check ctx
    (splitBucket "jvm-native-code-unsupported:foreign-import"
       == ("jvm-native-code-unsupported", "foreign-import"))
    "slug jvm-native-code-unsupported foreign-import"
  -- Library missing-module diagnostics indent the message body under the
  -- @file:line:col: error:@ header; the classifier strips leading
  -- whitespace so they bucket as @missing-module-dep@ instead of a bare
  -- @ghc-compile-failure@ (Wave-5 @w5ghostdep@ outside-closure dep).
  check ctx
    (classifyGhcError
       "[1 of 1] Compiling W5GhostDep ( /w/src/W5GhostDep.hs, /w/W5GhostDep.o )\n\n/w/src/W5GhostDep.hs:3:1: error: [GHC-87110]\n    Could not find module ‘W5NoSuchPkg’.\n    Use -v to see a list of the files searched for.\n"
       == "missing-module-dep")
    "classify indented missing-module"
  check ctx
    (classifyGhcError
       "[1 of 1] Compiling X\n\n/x.hs:1:1: error:\n    Could not load module ‘B’.\n"
       == "missing-module-dep")
    "classify indented missing-module-load"
  check ctx
    (classifyGhcError "Could not find module Foo" == "missing-module-dep")
    "classify unindented missing-module"
  check ctx
    (classifyGhcError "whatever failed" == "ghc-compile-failure")
    "classify fallback"
  check ctx
    (docModuleOf "/w/binary-0.8.9.3_Data.Binary.jstg.json" == "Data.Binary")
    "doc module strips unit prefix"
  check ctx
    (docModuleOf "/w/jstg/Main.jstg.json" == "Main")
    "doc module home name"
  check ctx
    (docModuleOf "/w/GHC.Internal.Arr.jstg.json" == "GHC.Internal.Arr")
    "doc module dotted name"
  check ctx
    (countSub "\"nativeExit\":0" "{\"a\":{\"nativeExit\":0},\"b\":{\"nativeExit\":0}}" == 2)
    "countSub compact json"
  check ctx (pkgArchivePath "/w/build/foo-1.0" == "/w/build/foo-1.0/libpkg.a") "archive layout"
  ae <- archiveObjects "/tmp/wo71-no-archive" []
  check ctx (ae == Right Nothing) "archive empty yields none"
  check ctx
    (safeWarningFlags == ["-Wno-safe", "-Wno-trustworthy-safe", "-Wno-unsafe"])
    "safe warning silence flags"
  check ctx ("temurin+graalvm" `isInfixOf` targetProbeStatus (TargetAvailable "f" "c" "r" "b" (Just "d") "j" (Just "g"))) "probe available dual"
  check ctx ("temurin-only" `isInfixOf` targetProbeStatus (TargetAvailable "f" "c" "r" "b" (Just "d") "j" Nothing)) "probe available temurin-only"
  check ctx (targetProbeStatus (TargetUnavailable "missing x") == "blocked: missing x") "probe blocked"
  check ctx (graalProbeStatus (TargetAvailable "f" "c" "r" "b" (Just "d") "j" (Just "g")) == "available") "graal probe available"
  check ctx (graalProbeStatus (TargetAvailable "f" "c" "r" "b" Nothing "j" Nothing) == "unavailable: no GraalVM 25 java") "graal probe missing"
  check ctx (graalProbeStatus (TargetUnavailable "missing x") == "unavailable: missing x") "graal probe blocked"
  -- Second-leg taxonomy: a completed GraalVM leg compares exactly like a
  -- Temurin leg; absence is an explicit bucket, never a fake pass.
  check ctx (verdictLabel (compareLegs (Just qcLeg) (Just qcLeg)) == "pass-exact") "graal leg exact mirrors temurin"
  check ctx (verdictLabel (compareLegs (Just qcLeg) Nothing) == "compile-failure:target-backend-unavailable") "graal leg missing backend"
  check ctx (verdictLabel (compareLegs Nothing Nothing) == "compile-failure:native-build-failed") "both legs missing native"
  check ctx (campaignTargetSummary (emptyReport :: CampaignReport) == (0, 0, 0)) "target summary empty"
  let graalOnly = (emptyReport :: CampaignReport) {crPackages = [PackageRecord "g" "1" "pure" [] 0 "bk" "built" [SuiteRecord "g-1" "s" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) Nothing "compile-failure:target-backend-unavailable" "" (Just 0) "pass-exact" "" "" "bk" "tk"]]}
  check ctx (campaignTargetSummary graalOnly == (0, 1, 1)) "target summary graal-only"
  let bothPass = (emptyReport :: CampaignReport) {crPackages = [PackageRecord "g" "1" "pure" [] 0 "bk" "built" [SuiteRecord "g-1" "s" "upstream" "exitcode-stdio-1.0" "pure" (Just 0) (Just 0) "pass-normalized" "" (Just 0) "pass-exact" "" "" "bk" "tk"]]}
  check ctx (campaignTargetSummary bothPass == (1, 1, 2)) "target summary both legs"
  let mdBoth = emitReportMarkdown bothPass
  check ctx (("GraalVM 25 legs passed: 1/1") `isInfixOf` mdBoth) "md both-legs graal count"
  check ctx (("Temurin 25 legs passed: 1") `isInfixOf` mdBoth) "md both-legs temurin count"
  let pxBoth = emitPixelJson bothPass
  check ctx (countCells pxBoth == 3) "pixel single suite three cells"
  check ctx (countSub "\"target\":\"jvm-temurin25\"" pxBoth == 1) "pixel single temurin cell"
  check ctx (countSub "\"target\":\"jvm-graalvm25\"" pxBoth == 1) "pixel single graal cell"
  check ctx (countSub "\"target\":\"native-ghc914\"" pxBoth == 1) "pixel single native cell"
  -- Pixel summary: cell, per-target and per-bucket counts derive from the
  -- same cells, so they stay mutually consistent (Wave-5 gate fields).
  check ctx ("\"summary\":{\"cells\":3" `isInfixOf` pxBoth) "pixel summary cells"
  check ctx
    ("\"targets\":{\"native-ghc914\":1,\"jvm-temurin25\":1,\"jvm-graalvm25\":1}" `isInfixOf` pxBoth)
    "pixel summary targets"
  check ctx
    ("\"verdicts\":{\"native-pass\":1,\"pass-exact\":1,\"pass-normalized\":1}" `isInfixOf` pxBoth)
    "pixel summary verdicts"
  let pxFix = emitPixelJson fixtureReport
  check ctx ("\"summary\":{\"cells\":9" `isInfixOf` pxFix) "pixel fixture summary cells"
  check ctx
    ("\"targets\":{\"native-ghc914\":3,\"jvm-temurin25\":3,\"jvm-graalvm25\":3}" `isInfixOf` pxFix)
    "pixel fixture summary targets"
  check ctx ("\"native-pass\":3" `isInfixOf` pxFix) "pixel fixture native buckets"
  check ctx ("\"graal-not-run\":1" `isInfixOf` pxFix) "pixel fixture graal buckets"

-- ------------------------------------------------------- K: Wave-3 closure

-- Wave-3 wires topological multi-package library & test-suite dependency
-- building: @cabal_macros.h@ is auto-included in every compile (Cabal
-- semantics, fixing the @MIN_VERSION_@ family), and every closure member
-- contributes library AND test-suite dependencies so suites of HUnit,
-- QuickCheck, tasty, Diff, ... consumers resolve their real upstream
-- test suites instead of reporting @missing-deps@.
testWave3Closure :: Ctx -> IO ()
testWave3Closure ctx = do
  -- @macrosIncludeArgs@: exactly the two Cabal auto-include flags, path
  -- preserved byte-for-byte, never an @-I@ search path.
  let hdr = "/tmp/w3build/cabal_macros.h"
      flags = macrosIncludeArgs hdr
  check ctx (length flags == 2) "macros flags count"
  check ctx (headMay flags == Just "-optP-include") "macros include flag"
  check ctx (atMay flags 1 == Just ("-optP" ++ hdr)) "macros header path"
  check ctx (flags == ["-optP-include", "-optP/tmp/w3build/cabal_macros.h"]) "macros flags exact"
  check ctx (not (any ("-I" `isPrefixOf`) flags)) "macros no search path"
  check ctx (macrosIncludeArgs "cabal_macros.h" == ["-optP-include", "-optP" ++ "cabal_macros.h"]) "macros relative path"
  check ctx (length (macrosIncludeArgs "/a/b.h") == length (macrosIncludeArgs "/c/d.h")) "macros arity stable"
  -- @closureDepNames@: library deps first, then test-only deps, nubbed.
  let libOnly =
        CabalFile "libonly" "1"
          [ RawStanza "library" "" [("build-depends", ["base, containers"])]
          , RawStanza "test-suite" "t" [("build-depends", ["base"])]
          ]
      withTests =
        CabalFile "syb" "0.7.4"
          [ RawStanza "library" "" [("build-depends", ["base, containers"])]
          , RawStanza "test-suite" "unit-tests" [("build-depends", ["base, tasty, tasty-hunit"])]
          ]
      dupes =
        CabalFile "dupes" "0"
          [ RawStanza "library" "" [("build-depends", ["base, base"])]
          , RawStanza "test-suite" "u" [("build-depends", ["base, base, tasty"])]
          ]
  check ctx (closureDepNames libOnly == ["base", "containers"]) "closure lib-only"
  check ctx (closureDepNames withTests == ["base", "containers", "tasty", "tasty-hunit"]) "closure lib-then-test"
  check ctx ("tasty" `elem` closureDepNames withTests) "closure test dep present"
  check ctx ("tasty-hunit" `elem` closureDepNames withTests) "closure test dep present 2"
  check ctx (closureDepNames dupes == ["base", "tasty"]) "closure nubbed"
  check ctx (closureDepNames (CabalFile "empty" "0" []) == []) "closure empty"
  check ctx (headMay (closureDepNames withTests) == Just "base") "closure lib first"
  check ctx (lastMay (closureDepNames withTests) == Just "tasty-hunit") "closure test last"
  -- Wave-3 ordering invariant: library edges stay a subset of the closure
  -- (waves build on library edges alone; test edges only gate suites).
  check ctx (all (`elem` closureDepNames withTests) ["base", "containers"]) "closure superset lib"
  check ctx (length (closureDepNames withTests) == 4) "closure count"
  -- Realistic consumer: splitmix tests need HUnit; text tests need the
  -- QuickCheck\/tasty stack. All resolve through the closure helper.
  let splitmixLike =
        CabalFile "splitmix" "0.1.3.2"
          [ RawStanza "library" "" [("build-depends", ["base"])]
          , RawStanza "test-suite" "examples" [("build-depends", ["base, HUnit"])]
          ]
      textLike =
        CabalFile "text" "2.1.3"
          [ RawStanza "library" "" [("build-depends", ["base, array"])]
          , RawStanza "test-suite" "tests" [("build-depends", ["base, QuickCheck, tasty, tasty-hunit, tasty-quickcheck, temporary"])]
          ]
  check ctx ("HUnit" `elem` closureDepNames splitmixLike) "closure HUnit consumer"
  check ctx (closureDepNames splitmixLike == ["base", "HUnit"]) "closure splitmix exact"
  check ctx (all (`elem` closureDepNames textLike) ["QuickCheck", "tasty", "tasty-hunit", "tasty-quickcheck", "temporary"]) "closure text stack"
  check ctx ("array" `elem` closureDepNames textLike) "closure text lib dep"
  check ctx (length (closureDepNames textLike) == 7) "closure text count"
  -- Benchmark\/executable stanzas never leak into the closure.
  let withBench =
        CabalFile "b" "0"
          [ RawStanza "library" "" [("build-depends", ["base"])]
          , RawStanza "benchmark" "bench" [("build-depends", ["base, criterion"])]
          , RawStanza "executable" "exe" [("build-depends", ["base, optparse-applicative"])]
          ]
  check ctx (closureDepNames withBench == ["base"]) "closure ignores bench+exe"
  check ctx (not ("criterion" `elem` closureDepNames withBench)) "closure no criterion"
  check ctx (not ("optparse-applicative" `elem` closureDepNames withBench)) "closure no exe dep"

-- ------------------------------------------------------- K2: wave unit DB

-- Wave unit database: every from-source built library registers as an
-- installed unit (@work\/pkgdb@, stamped @-this-unit-id@) so downstream
-- libraries, suites and drivers resolve single-instance units through
-- installed @.hi@ files instead of recompiling unpacked sources (the
-- previous design passed upstream @.hi@ dirs on @-i@, which @ghc --make@
-- ignores without matching sources, producing missing-module failures
-- for HUnit\/call-stack, random\/splitmix, and every own-package test
-- import).
testWave3UnitDb :: Ctx -> IO ()
testWave3UnitDb ctx = do
  check ctx (wavePkgDb "/w/work" == "/w/work/pkgdb") "pkgdb path"
  check ctx (pkgDbFlag Nothing == []) "pkgdb flag absent"
  check ctx (pkgDbFlag (Just "/w/pkgdb") == ["-package-db", "/w/pkgdb"]) "pkgdb flag present"
  -- Registration names EXACT installed unit ids
  -- (See Note [Wave depends name exact installed unit ids] in StackageBuilder):
  -- hashed
  -- nixpkgs toolchains install @base-4.19.2.0-89e1@, unhashed ones
  -- @base-4.22.0.0@. The table carries full ids; lookup never appends.
  check ctx (dependsUnitIds [("base", "base-4.22.0.0"), ("splitmix", "splitmix-0.1.3.2")] ["base", "splitmix"] == ["base-4.22.0.0", "splitmix-0.1.3.2"]) "unit deps exact"
  check ctx (dependsUnitIds [("base", "base-4.19.2.0-89e1")] ["base"] == ["base-4.19.2.0-89e1"]) "unit deps hashed exact"
  check ctx (dependsUnitIds [("base", "base-4.22.0.0")] ["base", "ghost"] == ["base-4.22.0.0"]) "unit deps unknown omitted"
  check ctx (dependsUnitIds [] ["base"] == []) "unit deps empty table"
  check ctx (dependsUnitIds [("a", "a-1"), ("a", "a-1")] ["a", "a"] == ["a-1"]) "unit deps nubbed"
  let conf = unitConfText "splitmix" "0.1.3.2"
               ["System.Random.SplitMix", "System.Random.SplitMix32"]
               ["base-4.22.0.0"] "/w/build" "abc123"
      ls = lines conf
  check ctx ("name: splitmix" `elem` ls) "unit conf name"
  check ctx ("version: 0.1.3.2" `elem` ls) "unit conf version"
  check ctx ("id: splitmix-0.1.3.2" `elem` ls) "unit conf id"
  check ctx ("key: splitmix-0.1.3.2" `elem` ls) "unit conf key"
  check ctx ("exposed: True" `elem` ls) "unit conf exposed"
  check ctx (any ("exposed-modules:" `isPrefixOf`) ls) "unit conf modules line"
  check ctx (any ("System.Random.SplitMix32" `isInfixOf`) ls) "unit conf module listed"
  check ctx (any ("Paths_splitmix" `isInfixOf`) ls) "unit conf paths module"
  check ctx ("import-dirs: /w/build" `elem` ls) "unit conf import dirs"
  check ctx ("library-dirs: /w/build" `elem` ls) "unit conf library dirs"
  check ctx ("hs-libraries: pkg" `elem` ls) "unit conf hs libraries"
  check ctx ("depends: base-4.22.0.0" `elem` ls) "unit conf depends"
  check ctx ("abi: abc123" `elem` ls) "unit conf abi"
  check ctx (length ls == 11) "unit conf arity"
  -- Hyphenated names map to underscores in the Paths module, matching
  -- GHC's own @z-encoding@-free autogen convention used by Cabal.
  let conf2 = unitConfText "regex-base" "0.94.0.3" ["Text.Regex.Base"] [] "/b" "k"
  check ctx (any ("Paths_regex_base" `isInfixOf`) (lines conf2)) "unit conf hyphen fix"
  -- Compile-time wave-unit exposure: the wave package DB plus one
  -- @-package@ per registered built library, so suite\/driver compiles
  -- resolve built wave imports through installed units (Wave-5 Diff
  -- @driver-compile:missing-module-dep@ repair).
  -- Link-time boot exposure is the installed subset of the oracle
  -- list: @file-io@ (9.14-only) drops out on older toolchains, while
  -- installed units stay exposed.
  check ctx (installedBootLibs [("base", "4.19.2.0"), ("file-io", "0.1.2")] == ["base", "file-io"]) "link boots partial installed"
  check ctx (installedBootLibs [(b, "0") | b <- linkBootLibs] == linkBootLibs) "link boots all installed"
  check ctx (installedBootLibs [("base", "4.19.2.0")] == ["base"]) "link boots missing dropped"
  let envFull =
        LinkEnv ["/h"] [] [] [] [] ["base"] (Just "/db") ["w5mid-0.1", "w5top-0.1"] ["base"]
  check ctx
    (waveUnitFlags envFull
       == ["-package-db", "/db", "-package", "w5mid-0.1", "-package", "w5top-0.1"])
    "wave flags db plus units"
  check ctx
    (waveUnitFlags (LinkEnv [] [] [] [] [] [] Nothing [] [])
       == [])
    "wave flags empty"
  check ctx
    (waveUnitFlags (LinkEnv [] [] [] [] [] [] Nothing ["a-1"] [])
       == ["-package", "a-1"])
    "wave flags units without db"
  check ctx
    (waveUnitFlags (LinkEnv [] [] [] [] [] ["base"] (Just "/db") [] [])
       == ["-package-db", "/db"])
    "wave flags db without units"
  -- @-pgmL@ is pinned only for literate sources: @.hs@-only compiles
  -- (including every Template-Haskell module) must not receive it, since
  -- the pinned program leaks into the post-bytecode-link C-compiler probe
  -- and fails @`unlit' failed in phase `gcc'@ on plain Haskell sources
  -- (Wave-5 QuickCheck/generic-random @w5th@ repair).
  let dummyTc = Toolchain "ghc" "hsc2hs" Nothing Nothing Nothing
  hsFlags <- unlitArgsFor dummyTc ["W5TH.hs", "W5Base.hs"]
  check ctx (hsFlags == []) "unlitArgsFor hs-only omits pgmL"
  lhsFlags <- unlitArgsFor dummyTc ["W5.lhs"]
  case lhsFlags of
    [] -> check ctx True "unlitArgsFor lhs empty when unlit missing"
    ["-pgmL", p] -> do
      e <- doesFileExist p
      check ctx e "unlitArgsFor lhs pins existing unlit"
    _ -> check ctx False "unlitArgsFor lhs shape"

-- ------------------------------------------------------- K2: poisoned PATH

testPoisonPath :: Ctx -> String -> IO ()
testPoisonPath ctx conformance = do
  env <- getEnvironment
  let oldPath = maybe "/usr/bin:/bin" id (lookup "PATH" env)
      shim = "/tmp/wo71-py-shim"
  createDirectoryIfMissing True shim
  writeFile (shim </> "python") "#!/bin/sh\nexit 99\n"
  writeFile (shim </> "python3") "#!/bin/sh\nexit 99\n"
  _ <- runBounded 20 "/bin/chmod" ["+x", shim </> "python", shim </> "python3"] Nothing []
  r <- runBounded 30 conformance [] Nothing [("PATH", shim ++ ":" ++ oldPath)]
  check ctx (prExit r /= ExitSuccess) "poison usage exits nonzero"
  check ctx ("ghc-stackage-conformance" `isInfixOf` (prStdout r ++ prStderr r)) "poison usage text"
  check ctx (not ("exit 99" `isInfixOf` (prStdout r ++ prStderr r))) "poison no python exit-99 leak"
  probe <- probeJvmTarget
  case probe of
    TargetAvailable {} -> check ctx True "jvm probe ran under poison"
    TargetUnavailable _ -> check ctx True "jvm probe ran under poison (unavailable)"

-- ------------------------------------------------------- L: campaign artifacts

allowedVerdicts :: [String]
allowedVerdicts =
  [ "pass-exact", "pass-normalized", "test-failure-parity", "timeout"
  , "compile-failure:target-backend-unavailable"
  ]

testCampaign :: Ctx -> FilePath -> FilePath -> IO ()
testCampaign ctx work reports = do
  let snapJson = work </> "snapshot.json"
      snapNix = work </> "snapshot.nix"
      repJson = reports </> "stackage-914-conformance.json"
      repMd = reports </> "STACKAGE-914-CONFORMANCE.md"
      pixJson = reports </> "pixel-matrix.json"
      pixPng = reports </> "pixel-matrix.png"
  mapM_
    (\(p, w) -> do
       e <- doesFileExist p
       check ctx e ("campaign file exists " ++ w)
       sz <- if e then getFileSize p else return 0
       check ctx (sz > 0) ("campaign file nonempty " ++ w))
    [(snapJson, "snapshot.json"), (snapNix, "snapshot.nix"), (repJson, "report.json"), (repMd, "report.md"), (pixJson, "pixel.json"), (pixPng, "pixel.png")]
  snapContent <- safeRead snapJson
  case parseSnapshotJson snapContent of
    Left e -> check ctx False ("snapshot parses: " ++ e)
    Right snap -> do
      check ctx (length (snapPackages snap) >= 2000) "snapshot >=2000 packages"
      check ctx (not (null (snapCompiler snap))) "snapshot compiler"
      check ctx (not (null (snapUpstream snap))) "snapshot upstream"
      let kinds = map peHashKind (snapPackages snap)
      check ctx (length (filter (== HashPantryTree) kinds) >= 2000) "pantry hashes present"
      check ctx (length (filter (== HashSdistSri) kinds) >= 20) "sdist SRIs present"
      mapM_
        (\n -> check ctx (any (\e -> peName e == n) (snapPackages snap)) ("tier in snapshot " ++ n))
        ["filepath", "os-string", "pretty", "xhtml", "stm", "exceptions", "parsec", "transformers", "mtl", "array", "deepseq", "containers", "bytestring", "binary", "time", "tar", "base16-bytestring", "base64-bytestring", "edit-distance", "zlib", "Diff", "directory", "regex-base", "regex-tdfa", "text"]
  nixContent <- safeRead snapNix
  check ctx ("Apache-2.0" `isInfixOf` nixContent) "nix spdx"
  check ctx ("fetchurl" `isInfixOf` nixContent) "nix fetchurl"
  check ctx (countSub "= fetchurl" nixContent >= 25) "nix entries >= 25"
  check ctx (countSub "\"source\":\"tier-prefetch\"" snapContent >= 5) "tier sources present"
  check ctx (countSub "\"source\":\"test-infra\"" snapContent >= 5) "infra sources present"
  mapM_
    (\k -> check ctx (("\"" ++ k ++ "\"") `isInfixOf` nixContent) ("nix pins " ++ k))
    ["filepath-1.5.4.0", "os-string-2.0.8", "pretty-1.1.3.6", "stm-2.5.3.1", "tar-0.7.2.0", "zlib-0.7.1.1", "Diff-1.0.2", "directory-1.3.10.0", "regex-base-0.94.0.3", "regex-tdfa-1.3.2.7", "text-2.1.3"]
  repContent <- safeRead repJson
  check ctx ("\"snapshot\":\"stackage-914\"" `isInfixOf` repContent) "report snapshot key"
  let verdicts = allVerdicts repContent
  check ctx (not (null verdicts)) "report has verdicts"
  check ctx (length verdicts >= 20) "report suite count >= 20"
  mapM_ (\v -> check ctx (v `elem` allowedVerdicts || "missing-deps" `isInfixOf` v || "build-failed" `isInfixOf` v || "unpack" `isInfixOf` v || "hash-mismatch" `isInfixOf` v || "no-cabal" `isInfixOf` v || "cabal-parse" `isInfixOf` v || "driver-compile" `isInfixOf` v || v == "compile-failure:ghc-compile-failure" || "compile-failure:jvm-" `isPrefixOf` v || "semantic-mismatch:driver" `isInfixOf` v || "semantic-mismatch:native-exit=" `isPrefixOf` v) ("verdict allowed " ++ v)) verdicts
  check ctx (not (any (\v -> "semantic-mismatch:native" `isPrefixOf` v && not ("semantic-mismatch:native-exit=" `isPrefixOf` v)) verdicts)) "no native semantic mismatch"
  check ctx (not (any (== "pending") verdicts)) "no pending verdicts"
  check ctx (not (any (== "timeout") verdicts)) "no timeouts"
  let graalVerdicts = allGraalVerdicts repContent
  mapM_ (\v -> check ctx (v `elem` allowedVerdicts || "missing-deps" `isInfixOf` v || "build-failed" `isInfixOf` v || "unpack" `isInfixOf` v || "hash-mismatch" `isInfixOf` v || "no-cabal" `isInfixOf` v || "cabal-parse" `isInfixOf` v || "driver-compile" `isInfixOf` v || v == "compile-failure:ghc-compile-failure" || v == "compile-failure:graal-backend-unavailable" || "compile-failure:jvm-" `isPrefixOf` v || "compile-failure:graalvm-" `isPrefixOf` v || "semantic-mismatch:driver" `isInfixOf` v || "semantic-mismatch:native-exit=" `isPrefixOf` v) ("graal verdict allowed " ++ v)) graalVerdicts
  check ctx (not (any (== "pending") graalVerdicts)) "no pending graal verdicts"
  check ctx (not (any (== "timeout") graalVerdicts)) "no graal timeouts"
  let nativePasses = countSub "\"nativeExit\":0" repContent
  check ctx (nativePasses >= 20) "native legs passed >=20"
  -- Live dual-target differential parity: suites whose native and JVM
  -- legs both executed and agreed byte-for-byte or up to normalization.
  -- Temurin 25 holds the Wave-1 bar per target; GraalVM 25 must clear a
  -- live-leg majority; both targets together clear 24 legs.
  let jvmPasses = length (filter (`elem` ["pass-exact", "pass-normalized"]) verdicts)
  check ctx (jvmPasses >= 12) ("temurin differential parity legs >=12 (got " ++ show jvmPasses ++ ")")
  let graalPasses = length (filter (`elem` ["pass-exact", "pass-normalized"]) graalVerdicts)
  check ctx (graalPasses >= 6) ("graalvm differential parity legs >=6 (got " ++ show graalPasses ++ ")")
  check ctx (jvmPasses + graalPasses >= 24) ("dual-target differential parity legs >=24 (got " ++ show (jvmPasses + graalPasses) ++ ")")
  -- The phantom @"if"@ package (conditional keyword leaked into wave
  -- planning) must be gone from the whole campaign.
  check ctx (not ("\"name\":\"if\"" `isInfixOf` repContent)) "no phantom if package"
  mapM_
    (\n -> check ctx (("\"name\":\"" ++ n ++ "\"") `isInfixOf` repContent) ("report has package " ++ n))
    ["filepath", "os-string", "pretty", "xhtml", "stm", "exceptions", "parsec", "transformers", "mtl", "array", "deepseq", "containers", "bytestring", "binary", "time", "tar", "base16-bytestring", "base64-bytestring", "edit-distance", "zlib", "Diff", "directory", "regex-base", "regex-tdfa", "text"]
  check ctx (countSub "\"profile\":\"" repContent >= 25) "report profiles present"
  check ctx (countSub "\"graalVerdict\":\"" repContent >= 20) "report graal verdicts present"
  check ctx ("\"cacheHits\":" `isInfixOf` repContent) "report cache hits present"
  check ctx ("\"cacheMisses\":" `isInfixOf` repContent) "report cache misses present"
  mdContent <- safeRead repMd
  check ctx ("# Stackage 9.14 Conformance Campaign" `isInfixOf` mdContent) "md title present"
  check ctx ("Native legs passed:" `isInfixOf` mdContent) "md native summary"
  check ctx ("Temurin 25 legs passed:" `isInfixOf` mdContent) "md temurin summary"
  check ctx ("GraalVM 25 legs passed:" `isInfixOf` mdContent) "md graal summary"
  check ctx ("CAS cache:" `isInfixOf` mdContent) "md cache summary"
  check ctx ("| package | suite | native | jvm-temurin25 | jvm-graalvm25 |" `isInfixOf` mdContent) "md per-target table"
  check ctx ("## Divergence reproducers" `isInfixOf` mdContent) "md reproducer section"
  check ctx ("| package | version | profile | wave | build | suite | origin | verdict |" `isInfixOf` mdContent) "md table"
  check ctx ("ghc-stackage-conformance run-all" `isInfixOf` mdContent) "md repro"
  pixContent <- safeRead pixJson
  check ctx ("\"cells\":[" `isInfixOf` pixContent) "pixel cells key"
  -- Three stratified targets (native-ghc914, jvm-temurin25,
  -- jvm-graalvm25) per suite: at least 20 suites stay covered.
  check ctx (countCells pixContent >= 60) "pixel cells >=60"
  check ctx (countSub "\"target\":\"native-ghc914\"" pixContent >= 20) "pixel native target facet"
  check ctx (countSub "\"target\":\"jvm-temurin25\"" pixContent >= 20) "pixel temurin target facet"
  check ctx (countSub "\"target\":\"jvm-graalvm25\"" pixContent >= 20) "pixel graal target facet"
  pngExists <- doesFileExist pixPng
  pngBytes <- if pngExists then B.readFile pixPng else return B.empty
  check ctx (B.take 4 pngBytes == B.pack [137, 80, 78, 71]) "pixel png magic"

findPos :: String -> String -> Int
findPos needle hay = go hay 0
  where
    go [] _ = maxBound
    go x@(_:cs) n
      | needle `isPrefixOf` x = n
      | otherwise = go cs (n + 1)

-- | Total file read: missing files yield "" so assertions fail
-- honestly instead of crashing the suite.
safeRead :: FilePath -> IO String
safeRead p = do
  e <- doesFileExist p
  if e then readFile p else return ""

-- | Every @"verdict":"..."@ value in emitted JSON (single-line safe).
allVerdicts :: String -> [String]
allVerdicts [] = []
allVerdicts x@(_:cs)
  | "\"verdict\":\"" `isPrefixOf` x =
      let v = takeWhile (/= '"') (drop 11 x)
       in v : allVerdicts (drop (11 + length v) x)
  | otherwise = allVerdicts cs

-- | Every @"graalVerdict":"..."@ value in emitted JSON (single-line safe).
allGraalVerdicts :: String -> [String]
allGraalVerdicts [] = []
allGraalVerdicts x@(_:cs)
  | "\"graalVerdict\":\"" `isPrefixOf` x =
      let v = takeWhile (/= '"') (drop 16 x)
       in v : allGraalVerdicts (drop (16 + length v) x)
  | otherwise = allGraalVerdicts cs

countSub :: String -> String -> Int
countSub sub = go 0
  where
    go n [] = n
    go n x@(_:cs)
      | sub `isPrefixOf` x = go (n + 1) (drop (length sub) x)
      | otherwise = go n cs

countCells :: String -> Int
countCells = go 0
  where
    go n [] = n
    go n x@(_:cs)
      | "\"package\":" `isPrefixOf` x = go (n + 1) (drop 10 x)
      | otherwise = go n cs

