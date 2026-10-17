-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'DriverSlice' pure slice (base only),
-- plus read-only discovery checks against owned /tmp fixture trees
-- built at check time (the discovery under test performs no writes,
-- spawns no processes, and never throws).
module Main (main) where

import DriverSlice
import Control.Exception (SomeException, try)
import Data.List (isInfixOf)
import System.Directory (Permissions (..), createDirectoryIfMissing, getPermissions, setPermissions)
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
  putStrLn "ALL CHECKS PASSED"
