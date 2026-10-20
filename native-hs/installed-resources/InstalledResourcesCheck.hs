-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, bounded real-IO checks. Compile with provisioned GHC 9.14:
-- ghc -Wall -Werror -hide-all-packages -package base -package directory
--     -package filepath -package unix -inative-hs/jstg-reader
--     -inative-hs/installed-resources -outputdir OWNED_DIR
--     native-hs/installed-resources/InstalledResourcesCheck.hs -o OWNED_DIR/check
-- Run: check /tmp/jvm-ghc-null-install-ef4a3343-bcofix-20261016
-- The optional argument is a READ-ONLY real install. Fixtures are unique,
-- owned and removed with bracket even on check failure. No subprocesses.
module Main (main) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM_)
import Data.List (isSuffixOf)
import InstalledResources
import System.Directory
  ( canonicalizePath, createDirectory, createDirectoryIfMissing, createDirectoryLink, createFileLink
  , getCurrentDirectory, getPermissions, getTemporaryDirectory
  , executable, removeDirectoryRecursive, removeFile, setPermissions, withCurrentDirectory )
import System.Environment (getArgs)
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory)
import System.IO (hClose, openTempFile)
import System.Posix.Files (setFileMode)

check :: String -> Bool -> IO ()
check label ok = if ok then putStrLn ("PASS " ++ label)
  else throwIO (userError ("FAIL " ++ label))

expectCode :: String -> RefusalCode -> Either ResourceRefusal a -> IO ()
expectCode label code result = check label $ case result of
  Left refusal -> refusalCode refusal == code && refusalExitCode refusal == 2
  Right _ -> False

need :: String -> Either ResourceRefusal a -> IO a
need label result = case result of
  Left refusal -> throwIO (userError (label ++ ": " ++ show refusal))
  Right value -> pure value

mint :: IO FilePath
mint = do
  tmp <- getTemporaryDirectory
  (p,h) <- openTempFile tmp "installed-resources-check"
  hClose h
  removeFile p
  createDirectory p
  canonicalizePath p

hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

-- Expected behavior comes from the existing schema-1 index contract:
-- schema=1, ghc_version=9.14, jstg_abi=2.2-draft, per-doc lowercase SHA.
-- Fixture hashes are synthetic; no fixture discovery claims integrity.
indexText :: String -> String
indexText version = "{\"schema\":1,\"profile\":{\"ghc_version\":\"" ++ version
  ++ "\",\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA
  ++ "\"},\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}]}"

fixture :: FilePath -> IO DiscoveryInput
fixture home = do
  let layout = installLayout home
      lib = home </> "libexec/ghc-jvm"
      jdk = home </> "jdk with spaces"
      tools = home </> "tools with spaces"
  forM_ [ rtsClasses layout, nativeDir layout, licensesDir layout
        , home </> "bin", jdk </> "bin", tools ] (createDirectoryIfMissing True)
  forM_ [ frontendExe layout, compilerJar layout, rtsJar layout, bcprovJar layout
        , validatorJar layout
        , jdk </> "bin/java", home </> "bin/jvm-unknown-java25-ghc" ] $ \p -> do
    createDirectoryIfMissing True (takeDirectory p)
    writeFile p "fixture data only; never executed"
  forM_ [frontendExe layout, jdk </> "bin/java"] $ \p -> do
    perms <- getPermissions p
    setPermissions p perms {executable = True}
  createDirectoryIfMissing True (takeDirectory (validatorSchema layout))
  writeFile (validatorSchema layout) "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\"}"
  writeFile (lib </> "native/native.json") "{\"schema\":1,\"assets\":[]}"
  writeFile (jdkRecord layout) (jdk ++ "\n")
  writeFile (frontendToolsRecord layout) (tools ++ "\n")
  createDirectoryIfMissing True (home </> "share/ghc-jvm/docs")
  writeFile (home </> "share/ghc-jvm/docs/library with spaces.json") "{}"
  writeFile (bootlibIndex layout) (indexText "9.14")
  pure (DiscoveryInput Nothing Nothing Nothing (home </> "bin/jvm-unknown-java25-ghc"))

main :: IO ()
main = do
  args <- getArgs
  bracket mint removeDirectoryRecursive $ \root -> do
    let home = root </> "install with spaces"
    input <- fixture home
    resources <- discoverInstalledResourcesAt input >>= need "automatic prefix"
    let layout = discoveredLayout resources
    check "automatic existing bin prefix, paths with spaces" (installHome layout == home)
    check "current frozen jar/index layout" (compilerJar layout == home </> "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
      && validatorJar layout == home </> "libexec/ghc-jvm/jvm/ghc-jvm-validator.jar"
      && bootlibIndex layout == home </> "share/ghc-jvm/bootlib.index.json")
    check "discovery is explicitly partial" (not (null (pendingChecks resources)))
    check "expected current profile (no Java 21 alias)" (lookup "jdk_profile" expectedProfile == Just "jdk-25"
      && lookup "rts_abi" expectedProfile == Just "ghc-jvm-rts-0.4-draft"
      && lookup "base" expectedProfile == Just "4.22.0.0")
    check "index-relative document path" (map bootPath (bootDocs resources)
      == [home </> "share/ghc-jvm/docs/library with spaces.json"])
    check "explicit home wins" (selectInstallHome input {explicitHome = Just "chosen", environmentHome = Just "wrong"} == Right "chosen")
    check "environment home wins" (selectInstallHome input {environmentHome = Just "chosen"} == Right "chosen")
    check "libexec caller prefix" (selectInstallHome input {callerExecutable = home </> "libexec/ghc-jvm/cmd"} == Right home)
    expectCode "arbitrary caller refuses guessing" InvalidResourcePath (selectInstallHome input {callerExecutable = "/arbitrary/cmd"})
    expectCode "NUL user path refusal" InvalidResourcePath =<< discoverInstalledResourcesAt input {explicitHome = Just "bad\0path"}
    cwd <- getCurrentDirectory
    relative <- discoverInstalledResourcesAt input {explicitHome = Just (makeRelative cwd home)} >>= need "relative override"
    check "relative override resolves to absolute binding" (isAbsolute (installHome (discoveredLayout relative)))
    withCurrentDirectory root $ do
      relativeCwd <- discoverInstalledResourcesAt input {explicitHome = Just "install with spaces"} >>= need "cwd-relative override"
      check "cwd-relative override identity" (discoveredLayout relativeCwd == layout)
    createDirectoryLink home (root </> "install link")
    linked <- discoverInstalledResourcesAt input {explicitHome = Just (root </> "install link")} >>= need "prefix symlink"
    check "prefix symlink resolves like reference" (discoveredLayout linked == layout)
    createFileLink (callerExecutable input) (root </> "command link")
    linkedExe <- discoverInstalledResourcesAt input {callerExecutable = root </> "command link"} >>= need "executable symlink"
    check "executable symlink resolves before prefix" (discoveredLayout linkedExe == layout)
    doc <- case bootDocs resources of
      [entry] -> pure (bootPath entry)
      _ -> throwIO (userError "fixture must discover exactly one boot document")
    let target = root </> "external library.json"
    writeFile target "{}"
    removeFile doc
    createFileLink target doc
    _ <- discoverInstalledResourcesAt input >>= need "document symlink accepted"
    putStrLn "PASS document symlink follows reference policy (no containment claim)"
    removeFile target
    expectCode "dangling document symlink" MissingResource =<< discoverInstalledResourcesAt input
    writeFile target "{}"
    writeFile (bootlibIndex layout) (indexText "9.8.4")
    expectCode "incompatible GHC profile" IncompatibleResource =<< discoverInstalledResourcesAt input
    writeFile (bootlibIndex layout) "{\"schema\":1,\"docs\":["
    expectCode "truncated index" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (bootlibIndex layout) (indexText "9.14")
    expectCode "duplicate JSON key" MalformedResource (parseBootIndex "index" "{\"schema\":1,\"schema\":1}")
    expectCode "raw JSON control" MalformedResource (parseBootIndex "index" "{\"bad\nkey\":1}")
    expectCode "empty library" MalformedResource (parseBootIndex "index"
      ("{\"schema\":1,\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA ++ "\"},\"docs\":[]}"))
    writeFile (frontendToolsRecord layout) "relative/tools"
    expectCode "relative frontend tool record" MalformedResource =<< discoverInstalledResourcesAt input
    check "empty tool PATH fields are ignored like reference" (parseFrontendTools "tools" ":/absolute/tools::"
      == Right ["/absolute/tools"])
    writeFile (frontendToolsRecord layout) (root </> "missing-tools")
    expectCode "missing frontend tool directory" MissingResource =<< discoverInstalledResourcesAt input
    writeFile (frontendToolsRecord layout) (home </> "tools with spaces")
    writeFile (jdkRecord layout) ""
    fallback <- discoverInstalledResourcesAt input >>= need "empty JDK record reference fallback"
    check "empty JDK record declares PATH Java pending probe" (discoveredJava fallback == SearchPathJava)
    writeFile (jdkRecord layout) "bad\nJDK"
    expectCode "multiline JDK record" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (jdkRecord layout) (home </> "jdk with spaces")
    writeFile (validatorSchema layout) "{"
    expectCode "truncated schema" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (validatorSchema layout) "{}"
    setFileMode (frontendExe layout) 0o644
    expectCode "frontend without execute bits refuses" UnreadableResource =<< discoverInstalledResourcesAt input
    setFileMode (frontendExe layout) 0o755
    removeFile (compilerJar layout)
    expectCode "missing required compiler jar" MissingResource =<< discoverInstalledResourcesAt input
    createDirectory (compilerJar layout)
    expectCode "directory cannot masquerade as jar" MissingResource =<< discoverInstalledResourcesAt input
    expectCode "no digest provider cannot pass" DigestUnavailable =<< verifyResourceDigests Nothing resources
    expectCode "provider failure refuses" DigestUnavailable =<< verifyResourceDigests (Just (\_ -> pure (Left "unavailable"))) resources
    expectCode "malformed provider digest refuses" MalformedResource =<< verifyResourceDigests (Just (\_ -> pure (Right "bad"))) resources
    expectCode "changed frontend bytes refuse" DigestMismatch =<< verifyResourceDigests (Just (\_ -> pure (Right hashB))) resources
    -- A tiny controlled provider tests plumbing only, not real SHA or the install.
    snapshots <- verifyResourceDigests (Just (\p -> pure (Right
      (if "ghc-jvm-frontend" `isSuffixOf` p then hashA
       else if "jstg-v2.schema.json" `isSuffixOf` p then schemaSha256 else hashB)))) resources >>= need "digest plumbing"
    check "explicit test provider plumbing only" (length snapshots == length (digestRequests resources))
  case args of
    [] -> putStrLn "SKIP actual install (pass its prefix as one argument)"
    [home] -> do
      canonicalHome <- canonicalizePath home
      result <- discoverInstalledResourcesAt (DiscoveryInput Nothing Nothing Nothing
        (home </> "bin/jvm-unknown-java25-ghc")) >>= need "actual immutable install"
      let layout = discoveredLayout result
      check "actual install: 207 indexed boot docs" (length (bootDocs result) == 207)
      check "actual install: recorded Temurin25 binding" (discoveredJava result == RecordedJava
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java")
      check "actual install: existing frontend and jar names" (frontendExe layout == canonicalHome </> "libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
        && rtsJar layout == canonicalHome </> "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar")
      check "actual install: pending integrity remains explicit" (not (null (pendingChecks result)))
      putStrLn ("ACTUAL structural discovery only: " ++ show (length (digestRequests result)) ++ " digest requests; no code executed")
    _ -> throwIO (userError "usage: check [READ_ONLY_INSTALL_PREFIX]")
  putStrLn "PASS installed-resource checks; owned fixtures removed"
