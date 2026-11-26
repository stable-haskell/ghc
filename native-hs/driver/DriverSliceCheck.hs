-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'DriverSlice' pure slice (base only),
-- plus read-only discovery checks against owned /tmp fixture trees
-- built at check time (the discovery under test performs no writes,
-- spawns no processes, and never throws). Vectors cover identity
-- constants, help/version precedence, -o/-O/timeout spellings,
-- prune/timings selectors, exhaustive exit codes, install-tree layout,
-- refusal explicitness, and fixture-observed read-only behavior.
-- Atomic publication (staging dir plus rename in the Python driver)
-- is covered here as executed pure contract: staging-path
-- computation, hash-before-publish ordering, failure cleanup, and
-- previous-artifact preservation. The real mkdtemp\/rename\/sha I\/O
-- seam stays unimplemented by design (see the proposal at
-- 'stagingDirFor'); nothing invented, nothing written.
module Main (main) where

import DriverSlice
import Control.Exception (SomeException, try)
import Data.List (isInfixOf, sort)
import System.Directory (Permissions (..), createDirectoryIfMissing, getPermissions, listDirectory, setPermissions)
import System.Exit (exitFailure)

-- | Pinned toolchain identity: GHC 9.14 with provisioned boot packages
-- base-4.22.0.0, directory-1.3.10.0 and unix-2.8.8.0 (product probes
-- use unix @fileAccess@; fixture setup uses directory calls; no cabal,
-- no extra packages, no handwritten FFI anywhere in slice or checks).

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _        = False

refusalMentions :: String -> Either ResourceRefusal a -> Bool
refusalMentions needle (Left (ResourceDiscoveryUnimplemented detail)) =
  needle `isInfixOf` detail
refusalMentions _ _ = False

isToolsWithFrontend :: Either ResourceRefusal (Maybe ResolvedTools) -> FilePath -> Bool
isToolsWithFrontend (Right (Just tools)) frontend =
  toolFrontend tools == frontend
isToolsWithFrontend _ _ = False

mkDir :: FilePath -> IO ()
mkDir = createDirectoryIfMissing True

setMode :: FilePath -> Bool -> IO ()
setMode path wantExec = do
  perms <- getPermissions path
  setPermissions path perms { executable = wantExec }

-- | Owned fixture root (this binary is the only writer).
fixtureRoot :: FilePath
fixtureRoot = "/tmp/ghc-jvm-driver-slice-fixture"

-- | Build a fake install tree: jdk-home record, boot-library index,
-- and frontend binary are created exactly when the corresponding
-- flag is set; the frontend is executable only when execFront holds.
setupTree :: FilePath -> Bool -> Bool -> Bool -> Bool -> IO ()
setupTree root wantJdk wantBoot wantFront execFront = do
  mapM_ mkDir
    [ root
    , root ++ "/libexec"
    , root ++ "/libexec/ghc-jvm"
    , root ++ "/libexec/ghc-jvm/frontend"
    , root ++ "/libexec/ghc-jvm/frontend/bin"
    , root ++ "/share"
    , root ++ "/share/ghc-jvm"
    ]
  if wantJdk
    then writeFile (root ++ "/libexec/ghc-jvm/jdk-home.txt") "/tmp/fake-jdk\n"
    else return ()
  if wantBoot
    then writeFile (root ++ "/share/ghc-jvm/bootlib.index.json") "{\"schema\":1,\"docs\":[]}\n"
    else return ()
  if wantFront
    then do
      writeFile (root ++ "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend") "#!/bin/sh\nexit 0\n"
      setMode (root ++ "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend") execFront
    else return ()

setupFixtures :: IO ()
setupFixtures = do
  mkDir fixtureRoot
  setupTree (fixtureRoot ++ "/full") True True True True
  setupTree (fixtureRoot ++ "/no-jdk") False True True True
  setupTree (fixtureRoot ++ "/no-boot") True False True True
  setupTree (fixtureRoot ++ "/no-front") True True False True
  setupTree (fixtureRoot ++ "/no-exec") True True True False

compileReq :: Maybe FilePath -> DriverRequest
compileReq home = Compile
  (CompileRequest "Main.hs" "Main.jar" OptO1 1800 home False False)

main :: IO ()
main = do
  check "help-long" (parseArgs ["--help"] == Right ShowHelp)
  check "help-short-wins-over-version" (parseArgs ["--version", "-h"] == Right ShowHelp)
  check "version" (parseArgs ["--version"] == Right ShowVersion)
  check "minimal-compile-defaults" (parseArgs ["Main.hs"] == Right (Compile
    (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False)))
  check "full-flags" (parseArgs
    ["-O0", "-o", "Out.jar", "--timeout", "60", "--timings", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO0 60 Nothing False True)))
  -- @--home@/@--home=@/@--prune-metadata@ are inner-parser extras,
  -- not public CLI surface: the parser rejects them as unknown.
  check "home-not-public" (parseArgs ["--home", "/hx", "Main.hs"]
    == Left (UnknownOption "--home"))
  check "home-equals-not-public" (parseArgs ["--home=/hx", "Main.hs"]
    == Left (UnknownOption "--home=/hx"))
  check "prune-metadata-not-public" (parseArgs ["--prune-metadata", "Main.hs"]
    == Left (UnknownOption "--prune-metadata"))
  check "attached-and-equals-forms" (parseArgs
    ["-oOut.jar", "--timeout=30", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO1 30 Nothing False False)))
  check "exclusive-opt-levels" (parseArgs ["-O0", "-O1", "Main.hs"] == Left MutuallyExclusiveOpt)
  check "missing-source" (parseArgs [] == Left MissingSource)
  check "too-many-sources" (parseArgs ["A.hs", "B.hs"] == Left (TooManySources ["A.hs", "B.hs"]))
  check "non-hs-source" (parseArgs ["Main.jar"] == Left (NonHsSource "Main.jar"))
  check "bad-timeout" (parseArgs ["--timeout", "soon", "Main.hs"] == Left (BadTimeout "soon"))
  check "missing-value" (parseArgs ["-o"] == Left (MissingOptionValue "-o"))
  check "unknown-option" (parseArgs ["--beam", "Main.hs"] == Left (UnknownOption "--beam"))
  check "double-dash" (parseArgs ["--", "-O1"] == Left (NonHsSource "-O1"))
  check "discovery-refuses-compile" $
    isLeft (discoverResources (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False)))
  check "discovery-spares-help" (discoverResources ShowHelp == Right Nothing)
  check "discovery-spares-version" (discoverResources ShowVersion == Right Nothing)
  check "exit-codes" (parseErrorExitCode (UnknownOption "x") == 2
    && refusalExitCode (ResourceDiscoveryUnimplemented "d") == 2)
  setupResult <- try setupFixtures :: IO (Either SomeException ())
  case setupResult of
    Left _ -> check "fixture-setup" False
    Right () -> check "fixture-setup" True
  let full = fixtureRoot ++ "/full"
      noJdk = fixtureRoot ++ "/no-jdk"
      noBoot = fixtureRoot ++ "/no-boot"
      noFront = fixtureRoot ++ "/no-front"
      noExec = fixtureRoot ++ "/no-exec"
      missing = "/tmp/ghc-jvm-driver-slice-fixture-absent"
      frontRel = "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
  check "home-resolution-order" $
    resolveInstallHome (Just "/hx") (Just "/env") "/prefix" == Right "/hx"
    && resolveInstallHome Nothing (Just "/env") "/prefix" == Right "/env"
    && resolveInstallHome Nothing Nothing "/prefix" == Right "/prefix"
    && resolveInstallHome (Just "") (Just "") "/prefix" == Right "/prefix"
    && isLeft (resolveInstallHome Nothing Nothing "")
    && refusalMentions "no install home"
         (resolveInstallHome Nothing Nothing "")
  rFull <- discoverResourcesAt missing Nothing (compileReq (Just full))
  check "discovery-full-tree" (isToolsWithFrontend rFull (full ++ frontRel))
  rHomeWins <- discoverResourcesAt missing (Just missing) (compileReq (Just full))
  check "discovery-home-wins" (isToolsWithFrontend rHomeWins (full ++ frontRel))
  rEnv <- discoverResourcesAt missing (Just full) (compileReq Nothing)
  check "discovery-env-fallback" (isToolsWithFrontend rEnv (full ++ frontRel))
  rPrefix <- discoverResourcesAt full Nothing (compileReq Nothing)
  check "discovery-prefix-fallback" (isToolsWithFrontend rPrefix (full ++ frontRel))
  rHelp <- discoverResourcesAt missing Nothing ShowHelp
  rVersion <- discoverResourcesAt missing Nothing ShowVersion
  check "discovery-io-spares-help-version" $
    rHelp == Right Nothing && rVersion == Right Nothing
  rNoJdk <- discoverResourcesAt missing Nothing (compileReq (Just noJdk))
  check "discovery-missing-jdk-record" $
    isLeft rNoJdk && refusalMentions "jdk-home record" rNoJdk
  rNoBoot <- discoverResourcesAt missing Nothing (compileReq (Just noBoot))
  check "discovery-missing-bootlib-index" $
    isLeft rNoBoot && refusalMentions "bootlib index" rNoBoot
  rNoFront <- discoverResourcesAt missing Nothing (compileReq (Just noFront))
  check "discovery-missing-frontend" $
    isLeft rNoFront && refusalMentions "frontend binary" rNoFront
  rNoExec <- discoverResourcesAt missing Nothing (compileReq (Just noExec))
  check "discovery-non-executable-frontend" $
    isLeft rNoExec && refusalMentions "non-executable" rNoExec
  rAbsent <- discoverResourcesAt missing Nothing (compileReq Nothing)
  check "discovery-absent-prefix-refuses" $
    isLeft rAbsent && refusalExitCode
      (case rAbsent of
        Left refusal -> refusal
        Right _ -> ResourceDiscoveryUnimplemented "unreachable") == 2
  rNoHome <- discoverResourcesAt "" Nothing (compileReq Nothing)
  check "discovery-no-home-refuses" $
    isLeft rNoHome && refusalMentions "no install home" rNoHome
  -- Identity constants mirror the reference driver surface
  -- (scripts/jvm_unknown_java25_ghc.py PROG/TARGET/DRIVER_VERSION/TIMEOUT
  -- and scripts/ghc_jvm.py DEMO_PROG/DEMO_VERSION/TIMEOUT).
  check "identity-constants" $
    progName == "jvm-unknown-java25-ghc"
    && targetName == "jvm-unknown-java25"
    && driverVersion == "jvm-unknown-java25-ghc 0.1 (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"
    && defaultTimeoutSecs == 1800
    && defaultOutputJar == "Main.jar"
    && defaultOptLevel == OptO1
  -- --help/--version precedence mirrors the wrapper check order
  -- (-h/--help first, then --version), regardless of position.
  check "help-short" (parseArgs ["-h"] == Right ShowHelp)
  check "help-wins-with-source" (parseArgs ["--help", "--version", "Main.hs"] == Right ShowHelp)
  check "version-wins-over-compile" (parseArgs ["--version", "Main.hs"] == Right ShowVersion)
  check "render-parse-error" (renderParseError (UnknownOption "--beam")
    == "jvm-unknown-java25-ghc: unsupported option: --beam")
  -- -o spellings: separate, --output, and --output= forms.
  check "output-long" (parseArgs ["--output", "Out.jar", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO1 1800 Nothing False False)))
  check "output-equals" (parseArgs ["--output=Out.jar", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO1 1800 Nothing False False)))
  check "missing-output-value" (parseArgs ["--output"] == Left (MissingOptionValue "--output"))
  check "empty-output-equals" (parseArgs ["--output=", "Main.hs"] == Left (MissingOptionValue "--output"))
  check "missing-timeout-value" (parseArgs ["--timeout"] == Left (MissingOptionValue "--timeout"))
  -- -O1 alone is accepted; bare-source defaults stay -O1/Main.jar/1800s.
  check "opt-O1-alone" (parseArgs ["-O1", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False)))
  check "compile-defaults-match-constants" (case parseArgs ["Main.hs"] of
    Right (Compile req) -> crOutput req == defaultOutputJar
      && crOptLevel req == defaultOptLevel
      && crTimeoutSecs req == defaultTimeoutSecs
      && not (crShowTimings req)
      && not (crPruneMetadata req)
    _ -> False)
  -- --timeout spellings and rejections (driver type=float, exit 2).
  check "timeout-fractional" (parseArgs ["--timeout", "0.5", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 0.5 Nothing False False)))
  check "timeout-equals-bad" (parseArgs ["--timeout=soon", "Main.hs"] == Left (BadTimeout "soon"))
  check "timeout-equals-empty" (parseArgs ["--timeout=", "Main.hs"] == Left (BadTimeout ""))
  -- --timings is public CLI surface; --prune-metadata/--home stay
  -- programmatic-only experimental selectors (UnknownOption on argv).
  check "timings-alone" (parseArgs ["--timings", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False True)))
  -- Every parse failure exits 2 (usage), like the driver's argparse
  -- errors and explicit usage refusals.
  check "all-parse-errors-exit-2" (all (== 2)
    [ parseErrorExitCode (UnknownOption "x")
    , parseErrorExitCode (MissingOptionValue "-o")
    , parseErrorExitCode MutuallyExclusiveOpt
    , parseErrorExitCode MissingSource
    , parseErrorExitCode (TooManySources ["A.hs", "B.hs"])
    , parseErrorExitCode (BadTimeout "soon")
    , parseErrorExitCode (NonHsSource "Main.jar")
    ])
  -- Pure install-tree layout mirrors discover_executable_tools
  -- (source PREFIX layout: jars under libexec/ghc-jvm/jvm/,
  -- boot-library index under share/ghc-jvm/).
  check "install-layout" $
    let tools = installToolsFor "/hx"
    in toolFrontend tools == "/hx/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
    && toolCompilerJar tools == "/hx/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
    && toolRtsJar tools == "/hx/libexec/ghc-jvm/jvm/ghc-jvm-rts.jar"
    && toolValidatorHome tools == "/hx/libexec/ghc-jvm"
    && toolBootlibIndex tools == "/hx/share/ghc-jvm/bootlib.index.json"
    && toolJdkRecord tools == "/hx/libexec/ghc-jvm/jdk-home.txt"
    && toolFrontendTools tools == "/hx/libexec/ghc-jvm/frontend-tools-path.txt"
  check "install-layout-trailing-slash" (installToolsFor "/hx/" == installToolsFor "/hx")
  -- Refusal explicitness: the pure stub names what was not attempted
  -- and where it lives in the accepted driver.
  let stubRef = discoverResources (Compile
        (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False))
  check "refusal-names-driver-seam" $
    refusalMentions "scripts/ghc_jvm.py" stubRef
    && refusalMentions "executable_command" stubRef
    && refusalMentions "Java 25 probe" stubRef
    && refusalMentions "GHC_JVM_HOME" stubRef
    && refusalMentions "boot-library" stubRef
    && refusalMentions "install-home" stubRef
  check "refusal-exit-2" (case stubRef of
    Left refusal -> refusalExitCode refusal == 2
    Right _ -> False)
  -- Experimental selectors flow through the same discovery unchanged.
  rPrune <- discoverResourcesAt missing Nothing (Compile
    (CompileRequest "Main.hs" "Main.jar" OptO1 1800 (Just full) True True))
  check "discovery-prune-timings-selectors" (isToolsWithFrontend rPrune (full ++ frontRel))
  -- Trailing-slash home normalizes; empty GHC_JVM_HOME falls through.
  rSlash <- discoverResourcesAt missing Nothing (compileReq (Just (full ++ "/")))
  check "discovery-trailing-slash-home" (isToolsWithFrontend rSlash (full ++ frontRel))
  rEnvEmpty <- discoverResourcesAt full (Just "") (compileReq Nothing)
  check "discovery-empty-env-falls-through" (isToolsWithFrontend rEnvEmpty (full ++ frontRel))
  -- Atomic-publication limitation: scripts/ghc_jvm.py executable_build
  -- publishes through a unique owned staging dir on the output
  -- filesystem plus os.replace; DriverSlice has NO native seam for
  -- that (no writes, no rename, no output/staging paths anywhere in
  -- ResolvedTools). Recorded here, nothing invented. The read-only
  -- contract is pinned by observing the fixture tree is untouched.
  preList <- fmap sort (listDirectory fixtureRoot)
  jdkBefore <- readFile (full ++ "/libexec/ghc-jvm/jdk-home.txt")
  length jdkBefore `seq` return ()
  rFullAgain <- discoverResourcesAt missing Nothing (compileReq (Just full))
  jdkAfter <- readFile (full ++ "/libexec/ghc-jvm/jdk-home.txt")
  postList <- fmap sort (listDirectory fixtureRoot)
  check "discovery-performs-no-writes" $
    preList == postList
    && jdkBefore == jdkAfter
    && isToolsWithFrontend rFullAgain (full ++ frontRel)
  -- Atomic-output contract (pure model of executable_build staging
  -- plus publish; executable, no I/O, no rename primitive).
  -- Staging-path computation: <base>.staging-<uniq> beside OUT.
  check "staging-absolute" $
    stagingDirFor "/a/b/Out.jar" "ABC" == "/a/b/Out.jar.staging-ABC"
  check "staging-bare-name" $
    stagingDirFor "Main.jar" "u1" == "./Main.jar.staging-u1"
  check "staging-root-level" $
    stagingDirFor "/Out.jar" "u2" == "/Out.jar.staging-u2"
  check "staging-unique-deterministic" $
    stagingDirFor "/a/b/Out.jar" "X" /= stagingDirFor "/a/b/Out.jar" "Y"
    && stagingDirFor "/a/b/Out.jar" "X" == stagingDirFor "/a/b/Out.jar" "X"
  check "building-path" $
    buildingPathFor (stagingDirFor "/a/b/Out.jar" "X")
      == "/a/b/Out.jar.staging-X/out.jar"
  -- Hash-before-publish ordering: publish only attested exact bytes.
  check "publish-canonical-order" $
    publishOrderOk [EvAssembled, EvValidated, EvPublished]
  check "publish-bare-rejected" (not (publishOrderOk [EvPublished]))
  check "publish-unattested-bytes-rejected" $
    not (publishOrderOk [EvAssembled, EvPublished])
  check "publish-stale-attestation-rejected" $
    not (publishOrderOk [EvValidated, EvAssembled, EvPublished])
  check "publish-failure-clears-attestation" $
    not (publishOrderOk [EvValidated, EvFailed, EvPublished])
    && not (publishOrderOk [EvFailed, EvPublished])
  check "publish-retry-reattests" $
    publishOrderOk [EvAssembled, EvValidated, EvFailed, EvAssembled, EvValidated, EvPublished]
  check "publish-double-publish-attested" $
    publishOrderOk [EvAssembled, EvValidated, EvPublished, EvPublished]
  -- Failure cleanup and previous-artifact preservation.
  check "visible-success-publishes-staged" $
    resolveVisibleArtifact (Just "old-bytes") "new-bytes" True == Just "new-bytes"
  check "visible-failure-keeps-previous" $
    resolveVisibleArtifact (Just "old-bytes") "new-bytes" False == Just "old-bytes"
  check "visible-first-build-failure-leaves-no-out" $
    resolveVisibleArtifact Nothing "new-bytes" False == Nothing
  check "visible-first-build-success" $
    resolveVisibleArtifact Nothing "new-bytes" True == Just "new-bytes"
  putStrLn "ALL CHECKS PASSED"
