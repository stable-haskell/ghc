-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, bounded real-IO checks. Compile with provisioned GHC 9.14:
-- ghc -Wall -Werror -hide-all-packages -package base -package directory
--     -package filepath -package unix -inative-hs/jstg
--     -inative-hs/driver -outputdir OWNED_DIR
--     native-hs/driver/InstalledResourcesCheck.hs -o OWNED_DIR/check
-- Run: check /tmp/jvm-ghc-null-install-ef4a3343-bcofix-20261016
-- The optional argument is a READ-ONLY real install. Fixtures are unique,
-- owned and removed with bracket even on check failure. No subprocesses.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (Exception (..), IOException, SomeAsyncException, asyncExceptionFromException, asyncExceptionToException, bracket, evaluate, finally, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Bits ((.&.))
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf, nub, sort)
import InstalledResources
import ProjectedProductionOps
  ( ProductionProjectedConfig (..), mkProductionProjectedConfig, productionProjectedOps )
import System.Directory
  ( canonicalizePath, copyFile, createDirectory, createDirectoryIfMissing, createDirectoryLink, createFileLink
  , doesDirectoryExist, doesFileExist, findExecutable, getCurrentDirectory, getDirectoryContents, getFileSize, getPermissions, getTemporaryDirectory
  , executable, removeDirectory, removeDirectoryRecursive, removeFile, renameDirectory, setPermissions, withCurrentDirectory )
import System.Environment (getArgs)
import System.FilePath ((</>), isAbsolute, makeRelative, takeDirectory)
import System.IO (IOMode (ReadMode), hClose, hGetContents, hSetEncoding, openTempFile, utf8, withFile)
import System.Posix.Files (fileMode, getFileStatus, getSymbolicLinkStatus, isSymbolicLink, setFileMode)
import System.Posix.User (getEffectiveUserID)

data ProjectedCancel = ProjectedCancel deriving (Show)

instance Exception ProjectedCancel where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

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

hashC :: String
hashC = replicate 64 'c'

-- Expected behavior comes from the existing schema-1 index contract:
-- schema=1, ghc_version=9.14, jstg_abi=2.2-draft, per-doc lowercase SHA.
-- Fixture hashes are synthetic; no fixture discovery claims integrity.
indexText :: String -> String
indexText version = "{\"schema\":1,\"profile\":{\"ghc_version\":\"" ++ version
  ++ "\",\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\"" ++ hashA
  ++ "\"},\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}]}"

-- The tool runtime and producer records name real /nix/store roots,
-- which no hermetic fixture can mint: resolve the pinned dev-shell
-- tool binaries and bind all three records to their store roots
-- (loud failure outside the pinned environment, mirroring the
-- installer E2E ambient-store pattern). The producer SHA binds the
-- fixture frontend the same way the synthetic index does (hashA).
fixture :: FilePath -> IO (DiscoveryInput, [FilePath])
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
  hasher <- maybe (throwIO (userError "fixture requires sha256sum on PATH (pinned dev shell)")) pure
    =<< findExecutable "sha256sum"
  greper <- maybe (throwIO (userError "fixture requires grep on PATH (pinned dev shell)")) pure
    =<< findExecutable "grep"
  let storeRoot p = takeDirectory (takeDirectory p)
      roots = nub [storeRoot hasher, storeRoot greper]
  unless (length roots == 2) (throwIO (userError "fixture requires two distinct tool store roots"))
  _ <- need "fixture store roots" (parseToolRuntimeRoots "fixture" (unlines roots))
  writeFile (toolRuntimeRootsRecord layout) (unlines roots)
  writeFile (toolRuntimeSeedsRecord layout) (unlines roots)
  writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashA ++ "\n" ++ unlines roots)
  createDirectoryIfMissing True (home </> "share/ghc-jvm/docs")
  writeFile (home </> "share/ghc-jvm/docs/library with spaces.json") "{}"
  writeFile (bootlibIndex layout) (indexText "9.14")
  pure (DiscoveryInput Nothing Nothing Nothing (home </> "bin/jvm-unknown-java25-ghc"), roots)

main :: IO ()
main = do
  args <- getArgs
  bracket mint removeDirectoryRecursive $ \root -> do
    let home = root </> "install with spaces"
    (input, storeRoots) <- fixture home
    resources <- discoverInstalledResourcesAt input >>= need "automatic prefix"
    let layout = discoveredLayout resources
    check "automatic existing bin prefix, paths with spaces" (installHome layout == home)
    check "current frozen jar/index layout" (compilerJar layout == home </> "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
      && validatorJar layout == home </> "libexec/ghc-jvm/jvm/ghc-jvm-validator.jar"
      && bootlibIndex layout == home </> "share/ghc-jvm/bootlib.index.json")
    check "discovery is explicitly partial" (not (null (pendingChecks resources)))
    check "expected current profile (no Java 21 alias)" (lookup "jdk_profile" expectedProfile == Just "jdk-25"
      && lookup "rts_abi" expectedProfile == Just "ghc-jvm-rts-0.4-draft"
      && lookup "ghc_jvm_link_schema" expectedProfile == Just "3"
      && lookup "base" expectedProfile == Just "4.22.0.0")
    check "index-relative document path" (map bootPath (bootDocs resources)
      == [home </> "share/ghc-jvm/docs/library with spaces.json"])
    check "producer seeds discovered" (sort (frontendProducerSeeds resources) == sort storeRoots)
    let producerGood = "frontend " ++ hashA ++ "\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"
    check "producer record round-trips" (parseFrontendProducerSeeds "producer" producerGood
      == Right (FrontendProducerSeeds hashA ["/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name"]))
    expectCode "producer record empty refuses" MalformedResource (parseFrontendProducerSeeds "producer" "")
    expectCode "producer record sha keyword refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("fronted " ++ hashA ++ "\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record short sha refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ take 63 hashA ++ "\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record uppercase sha refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ map (\c -> if c == 'a' then 'A' else c) hashA ++ "\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record missing roots refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ hashA ++ "\n"))
    expectCode "producer record malformed root refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ hashA ++ "\nnix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record blank line refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ hashA ++ "\n\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record CR refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ hashA ++ "\r\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record duplicate roots refuses" MalformedResource (parseFrontendProducerSeeds "producer"
      ("frontend " ++ hashA ++ "\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name\n"))
    expectCode "producer record 65 roots refuse" MalformedResource (parseFrontendProducerSeeds "producer"
      (unlines (("frontend " ++ hashA) : ["/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-n" ++ show i | i <- ([1..65] :: [Int])])))
    check "producer record 64 roots pass" (parseFrontendProducerSeeds "producer"
      (unlines (("frontend " ++ hashA) : ["/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-n" ++ show i | i <- ([1..64] :: [Int])]))
      == Right (FrontendProducerSeeds hashA ["/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-n" ++ show i | i <- ([1..64] :: [Int])]))
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashB ++ "\n" ++ unlines storeRoots)
    expectCode "stale producer record refuses" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashA ++ "\n" ++ unlines storeRoots)
    let consumerGood = "{\"schema\":1,"
          ++ "\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},"
          ++ "\"consumer\":{\"frontend_sha256\":\"" ++ hashB ++ "\"},"
          ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},"
          ++ "\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}],"
          ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":1}}"
        consumerPath = bootConsumerRecordPath layout
        indexDir = takeDirectory (bootlibIndex layout)
        indexDocs = bootDocs resources
    check "consumer record round-trips" (parseBootConsumerRecord consumerPath consumerGood
      == Right (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)]))
    check "consumer producer binding accepts" (checkBootConsumerProducer
      (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)])
      indexDir hashA indexDocs == Right ())
    expectCode "consumer producer frontend mismatch refuses" IncompatibleResource (checkBootConsumerProducer
      (BootConsumerRecord hashB hashC hashB [("docs/library with spaces.json", hashB)])
      indexDir hashA indexDocs)
    expectCode "consumer doc sha mismatch refuses" IncompatibleResource (checkBootConsumerProducer
      (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashA)])
      indexDir hashA indexDocs)
    expectCode "consumer doc path mismatch refuses" IncompatibleResource (checkBootConsumerProducer
      (BootConsumerRecord hashA hashC hashB [("docs/other.json", hashB)])
      indexDir hashA indexDocs)
    check "consumer use authorization accepts" (authorizeBootConsumer
      (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)])
      indexDir hashC hashA hashB indexDocs == Right ())
    expectCode "consumer index bytes mismatch refuses" IncompatibleResource (authorizeBootConsumer
      (BootConsumerRecord hashA hashB hashB [("docs/library with spaces.json", hashB)])
      indexDir hashC hashA hashB indexDocs)
    expectCode "consumer producer frontend mismatch at use refuses" IncompatibleResource (authorizeBootConsumer
      (BootConsumerRecord hashB hashC hashB [("docs/library with spaces.json", hashB)])
      indexDir hashC hashA hashB indexDocs)
    expectCode "consumer frontend mismatch at use refuses" IncompatibleResource (authorizeBootConsumer
      (BootConsumerRecord hashA hashC hashA [("docs/library with spaces.json", hashB)])
      indexDir hashC hashA hashB indexDocs)
    expectCode "consumer docs mismatch at use refuses" IncompatibleResource (authorizeBootConsumer
      (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashA)])
      indexDir hashC hashA hashB indexDocs)
    expectCode "consumer record bad schema refuses" MalformedResource
      (parseBootConsumerRecord consumerPath "{\"schema\":2}")
    expectCode "consumer record unknown key refuses" MalformedResource
      (parseBootConsumerRecord consumerPath "{\"schema\":1,\"extra\":1}")
    expectCode "consumer record bad producer sha refuses" MalformedResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"zzz\",\"index_sha256\":\"" ++ hashC ++ "\"}}"))
    expectCode "consumer record bad consumer sha refuses" MalformedResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},\"consumer\":{\"frontend_sha256\":\"zzz\"}}"))
    expectCode "consumer record empty docs refuses" MalformedResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},"
        ++ "\"consumer\":{\"frontend_sha256\":\"" ++ hashB ++ "\"},"
        ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},\"docs\":[],"
        ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":0}}"))
    expectCode "consumer record profile drift refuses" IncompatibleResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},"
        ++ "\"consumer\":{\"frontend_sha256\":\"" ++ hashB ++ "\"},"
        ++ "\"profile\":{\"ghc_version\":\"9.8.4\",\"jstg_abi\":\"jstg-2.2-draft\"},"
        ++ "\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}],"
        ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":1}}"))
    expectCode "consumer record unvalidated marker refuses" MalformedResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},"
        ++ "\"consumer\":{\"frontend_sha256\":\"" ++ hashB ++ "\"},"
        ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},"
        ++ "\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}],"
        ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"pending\",\"docs_validated\":1}}"))
    expectCode "consumer record count mismatch refuses" MalformedResource
      (parseBootConsumerRecord consumerPath
        ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ hashA ++ "\",\"index_sha256\":\"" ++ hashC ++ "\"},"
        ++ "\"consumer\":{\"frontend_sha256\":\"" ++ hashB ++ "\"},"
        ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},"
        ++ "\"docs\":[{\"path\":\"docs/library with spaces.json\",\"sha256\":\"" ++ hashB ++ "\"}],"
        ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":2}}"))
    check "single install carries no consumer bridge" (not (hasBootConsumerBridge resources))
    writeFile consumerPath consumerGood
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashB ++ "\n" ++ unlines storeRoots)
    bridged <- discoverInstalledResourcesAt input >>= need "consumer record bridges producer to consumer frontend"
    check "bridge install carries the consumer routing signal" (hasBootConsumerBridge bridged)
    check "bridge keeps old docs under the producer frontend"
      (consumerProducerFrontend (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)]) == hashA
        && consumerFrontend (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)]) == hashB
        && hashA /= hashB)
    check "self-declared validation is not proof: discovery accepts but live index mismatch refuses"
      (checkBootConsumerProducer
        (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)])
        indexDir hashA indexDocs == Right ()
        && case authorizeBootConsumer
          (BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)])
          indexDir hashB hashA hashB indexDocs of
            Left _ -> True
            Right _ -> False)
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashA ++ "\n" ++ unlines storeRoots)
    expectCode "consumer bridge keeps stale seeds refused" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashB ++ "\n" ++ unlines storeRoots)
    removeFile consumerPath
    writeFile (frontendProducerSeedsRecord layout) ("frontend " ++ hashA ++ "\n" ++ unlines storeRoots)
    case storeRoots of
      seed : _ -> writeFile (toolRuntimeSeedsRecord layout) (seed ++ "\n")
      [] -> throwIO (userError "fixture requires a store seed root")
    expectCode "producer seed omitted from query seeds refuses" MalformedResource =<< discoverInstalledResourcesAt input
    writeFile (toolRuntimeSeedsRecord layout) (unlines storeRoots)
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
    expectCode "double-minus JSON number refuses" MalformedResource (parseBootIndex "index" "{\"schema\":--1}")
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
  bracket mint removeDirectoryRecursive $ \bootRoot -> do
    let bootHome = bootRoot </> "boot-home"
        bootLayout = installLayout bootHome
        bootResources = DiscoveredResources bootLayout SearchPathJava [] [] [] [] [] [] []
        noDigests :: FilePath -> IO (Either String String)
        noDigests path = throwIO (userError ("boot archive discovery must not consult digests: " ++ path))
        manifest = bootArchiveManifestPath bootLayout
        archive = bootArchiveFilePath bootLayout
        shaRecord = bootArchiveShaRecordPath bootLayout
        receiptRecord = bootArchiveReceiptRecordPath bootLayout
        goodRecord = (++ "\n")
        upperA = map (\c -> if c == 'a' then 'A' else c) hashA
    check "boot archive writer version" (bootArchiveWriterVersion == "boot-archiver-1")
    check "boot archive paths sit beside the index" (manifest == takeDirectory (bootlibIndex bootLayout) </> "boot-archive-manifest.json"
      && archive == takeDirectory (bootlibIndex bootLayout) </> "boot-archive.jar"
      && shaRecord == takeDirectory (bootlibIndex bootLayout) </> "boot-archive.jar.sha256"
      && receiptRecord == takeDirectory (bootlibIndex bootLayout) </> "boot-archive-producer-receipt.sha256")
    check "boot archive SHA record round-trips" (parseBootArchiveShaRecord "boot archive SHA record" shaRecord (goodRecord hashA) == Right hashA)
    expectCode "boot archive SHA record short refuses" MalformedResource (parseBootArchiveShaRecord "boot archive SHA record" shaRecord (goodRecord (take 63 hashA)))
    expectCode "boot archive SHA record no-LF refuses" MalformedResource (parseBootArchiveShaRecord "boot archive SHA record" shaRecord (replicate 65 'a'))
    expectCode "boot archive SHA record uppercase refuses" MalformedResource (parseBootArchiveShaRecord "boot archive SHA record" shaRecord (goodRecord upperA))
    expectCode "boot archive SHA record empty refuses" MalformedResource (parseBootArchiveShaRecord "boot archive SHA record" shaRecord "")
    absent <- need "boot archive absent needs nothing" =<< discoverBootArchiveConfig noDigests bootResources
    check "boot archive absent means ordinary compile" (absent == Nothing)
    createDirectoryIfMissing True (takeDirectory manifest)
    writeFile manifest "{}"
    writeFile archive "fixture bytes only; never executed"
    writeFile shaRecord (goodRecord hashA)
    writeFile receiptRecord (goodRecord hashB)
    bound <- need "boot archive triple binds" =<< discoverBootArchiveConfig noDigests bootResources
    check "boot archive triple binds shas" (bound == Just (BootArchiveConfig manifest archive hashA hashB))
    removeFile manifest
    createDirectory manifest
    dirRefusal <- discoverBootArchiveConfig noDigests bootResources
    check "boot archive manifest directory refuses with exact detail" (dirRefusal == Left
      (ResourceRefusal MalformedResource manifest "boot archive manifest path is a directory; refusing reuse"))
    removeDirectory manifest
    createFileLink (bootRoot </> "no-such-target") manifest
    dangling <- discoverBootArchiveConfig noDigests bootResources
    check "boot archive dangling manifest symlink refuses naming it" (case dangling of
      Left refusal -> refusalCode refusal == UnreadableResource && refusalExitCode refusal == 2
        && refusalPath refusal == manifest && "dangling symlink" `isInfixOf` refusalDetail refusal
        && manifest `isInfixOf` refusalDetail refusal
      Right _ -> False)
    removeFile manifest
    writeFile manifest "{}"
    euid <- getEffectiveUserID
    if euid == 0
      then putStrLn "SKIP boot archive EACCES vector (root ignores file modes)"
      else do
        setFileMode (takeDirectory manifest) 0o000
        finally
          (expectCode "boot archive EACCES manifest probe refuses" UnreadableResource
            =<< discoverBootArchiveConfig noDigests bootResources)
          (setFileMode (takeDirectory manifest) 0o755)
    removeFile shaRecord
    expectCode "boot archive missing sha record refuses" MissingResource =<< discoverBootArchiveConfig noDigests bootResources
    writeFile shaRecord (goodRecord (take 63 hashA))
    expectCode "boot archive malformed sha record refuses" MalformedResource =<< discoverBootArchiveConfig noDigests bootResources
    writeFile shaRecord (goodRecord hashA)
    removeFile archive
    expectCode "boot archive missing archive refuses" MissingResource =<< discoverBootArchiveConfig noDigests bootResources
    writeFile archive "fixture bytes only; never executed"
    removeFile receiptRecord
    expectCode "boot archive missing receipt refuses" MissingResource =<< discoverBootArchiveConfig noDigests bootResources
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
  checkFrontendProjectedSeeds
  checkProjectedSeedBuild
  checkProjectedExecution
  checkProjectedTreeRelpath
  checkProjectedProductionOps
  putStrLn "PASS installed-resource checks; owned fixtures removed"

-- | Future-route projected-seed vectors (additive; no existing vector
-- edited). Covers the seven required cases: a valid record round-trips
-- and verifies; a bad re-hash refuses; a missing file refuses; a wrong
-- version refuses; a relative path refuses; an oversized record
-- refuses; and an absent record resolves to route-unavailable (never a
-- guessed libdir). FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
checkFrontendProjectedSeeds :: IO ()
checkFrontendProjectedSeeds = do
  let root = "/tmp/projected-root"
      lib = "/tmp/projected-root/lib"
      bound = "/tmp/projected-root/lib/settings"
      store = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name"
      good = unlines
        [ "projected 1"
        , "root " ++ root
        , "libdir " ++ lib
        , "file " ++ bound ++ " " ++ hashA
        , "store " ++ store
        , "rewrite prefix-rewrite-v1"
        , "recache " ++ hashB
        ]
  seeds <- need "projected record round-trips" (parseFrontendProjectedSeeds "projected" good)
  check "projected record fields bind" (seeds == FrontendProjectedSeeds "1" root lib [(bound, hashA)] [store] "prefix-rewrite-v1" hashB)
  verified <- need "projected re-hash verifies" (verifyFrontendProjectedSeeds seeds (\_ -> Right hashA))
  check "verified projection libdir resolves" (resolveProjectedLibdir (Just verified) == Right lib)
  expectCode "projected bad hash refuses" DigestMismatch
    (verifyFrontendProjectedSeeds seeds (\_ -> Right hashB))
  expectCode "projected missing file refuses" MissingResource
    (verifyFrontendProjectedSeeds seeds (\path -> Left (ResourceRefusal MissingResource path "gone")))
  expectCode "projected malformed provider digest refuses" MalformedResource
    (verifyFrontendProjectedSeeds seeds (\_ -> Right "bad"))
  expectCode "projected wrong version refuses" MalformedResource (parseFrontendProjectedSeeds "projected"
    (unlines ("projected 2" : drop 1 (lines good))))
  expectCode "projected relative root refuses" MalformedResource (parseFrontendProjectedSeeds "projected"
    (unlines ("projected 1" : "root relative/root" : drop 2 (lines good))))
  expectCode "projected oversized refuses" MalformedResource
    (parseFrontendProjectedSeeds "projected" (replicate 65537 'a'))
  expectCode "projected absent record means unavailable" MissingResource (resolveProjectedLibdir Nothing)

-- | Future-route projected-seed builder core vectors (additive; no
-- existing vector edited except the binary legs corrected to the
-- verbatim-copy policy). Covers: a valid plan derives with the
-- canonical step order and the derived pinned recache tool; an unknown
-- rewrite rule refuses; a live-path binary file is excluded; a file
-- without a policy class refuses; binary-diagnostic plans derive at any
-- prefix length (verbatim copy needs no length relation) while binary
-- rewrites refuse; text rewrite is byte-exact; an
-- unresolved absolute (declared or foreign) fails closed listing the
-- offending staged file; clean staged content validates; malformed
-- validator inputs refuse; output digest mismatch refuses; oversized,
-- empty, duplicate, and malformed plan inputs refuse. FUTURE ROUTE, NOT
-- WIRED, NO EQUIVALENCE CLAIMED.
checkProjectedSeedBuild :: IO ()
checkProjectedSeedBuild = do
  let root = "/tmp/projected-root"
      lib = "/tmp/projected-root/lib"
      bound = "/tmp/projected-root/lib/settings"
      store = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-name"
      good = FrontendProjectedSeeds "1" root lib [(bound, hashA)] [store] "prefix-rewrite-v1" hashB
      policy = ProjectedPolicy store ["prefix-rewrite-v1"] [(bound, ProjectedText)]
  plan <- need "projected build plan derives" (deriveBuildPlan good policy)
  check "projected plan carries canonical steps" (projectedPlanSteps plan == projectedBuildOrder
    && projectedBuildOrder == [VerifySourceHashes, StageCopy, ApplyRewrite, RecacheViaPinnedTool
      , ValidateNoUnresolvedAbsolutes, VerifyOutputHashes, AtomicPublish])
  check "projected plan binds oracle and derived recache tool" (projectedPlanSourceRoot plan == store
    && projectedPlanDestRoot plan == root
    && projectedPlanRecacheTool plan == pinnedGhcPkgOf store
    && pinnedGhcPkgOf store == store </> "stage2/store/host/aarch64-apple-darwin/bin/ghc-pkg")
  expectCode "projected unknown rule refuses" IncompatibleResource
    (deriveBuildPlan (good { projectedRewriteRule = "bogus-rule-9" }) policy)
  expectCode "projected rule outside policy refuses" IncompatibleResource
    (deriveBuildPlan good policy { policyAllowedRules = [] })
  expectCode "projected live-path binary excluded" IncompatibleResource
    (deriveBuildPlan good policy { policyFileClasses = [(bound, ProjectedBinaryLivePath)] })
  expectCode "projected out-of-scope class refused" IncompatibleResource
    (deriveBuildPlan good policy { policyFileClasses = [(bound, ProjectedOutOfScope)] })
  expectCode "projected class-less file refused" IncompatibleResource
    (deriveBuildPlan good policy { policyFileClasses = [] })
  let binaryPolicy = policy { policyFileClasses = [(bound, ProjectedBinaryDiagnostic)] }
  -- Verbatim-copy policy: binary-diagnostic files stage byte-for-byte
  -- (byte-rewriting .hi fingerprints/serialization is semantically
  -- unprovable), so prefix lengths are irrelevant and every binary plan
  -- derives; only the rewrite entry point refuses the class.
  binaryPlan <- need "projected verbatim binary plan derives" (deriveBuildPlan good binaryPolicy)
  check "projected verbatim plan binds dest" (projectedPlanDestRoot binaryPlan == root)
  let evenDest = "/tmp/" ++ replicate (length store - length "/tmp/") 'p'
      evenGood = good { projectedRoot = evenDest }
  evenPlan <- need "projected length-preserving binary plan derives" (deriveBuildPlan evenGood binaryPolicy)
  check "projected even plan binds dest" (projectedPlanDestRoot evenPlan == evenDest)
  check "projected text rewrite is byte-exact" (applyRewriteRule "prefix-rewrite-v1"
    ProjectedText "/a" "/bb" "x /a/y /a." == Right "x /bb/y /bb.")
  expectCode "projected rewrite unknown rule refuses" IncompatibleResource
    (applyRewriteRule "bogus-rule-9" ProjectedText "/a" "/bb" "x")
  expectCode "projected rewrite identity refuses" MalformedResource
    (applyRewriteRule "prefix-rewrite-v1" ProjectedText "/a" "/a" "x")
  expectCode "projected rewrite relative prefix refuses" MalformedResource
    (applyRewriteRule "prefix-rewrite-v1" ProjectedText "a" "/bb" "x")
  expectCode "projected rewrite excluded class refuses" IncompatibleResource
    (applyRewriteRule "prefix-rewrite-v1" ProjectedBinaryLivePath "/a" "/bb" "x")
  expectCode "projected binary rewrite refuses (verbatim-copy policy)" IncompatibleResource
    (applyRewriteRule "prefix-rewrite-v1" ProjectedBinaryDiagnostic store root "x")
  expectCode "projected binary length-preserving rewrite refuses (verbatim-copy policy)" IncompatibleResource
    (applyRewriteRule "prefix-rewrite-v1" ProjectedBinaryDiagnostic store evenDest ("see " ++ store ++ "/lib"))
  check "projected clean staged content validates"
    (validateNoUnresolvedAbsolutes [store] [(bound, "import-dir: " ++ root ++ "/lib")] == Right ())
  let unresolved = validateNoUnresolvedAbsolutes [store] [(bound, "import-dir: " ++ store ++ "/lib")]
  check "projected unresolved absolute fails closed listing the staged file" (case unresolved of
    Left refusal -> refusalCode refusal == InvalidResourcePath && refusalPath refusal == bound
      && bound `isInfixOf` refusalDetail refusal && store `isInfixOf` refusalDetail refusal
      && refusalExitCode refusal == 2
    Right _ -> False)
  let foreignHit = validateNoUnresolvedAbsolutes [store]
        [(bound, "src: /nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/x.hs")]
  check "projected foreign absolute fails closed" (case foreignHit of
    Left refusal -> refusalCode refusal == InvalidResourcePath
      && bound `isInfixOf` refusalDetail refusal
    Right _ -> False)
  expectCode "projected validator without prefixes refuses" MalformedResource
    (validateNoUnresolvedAbsolutes [] [(bound, "x")])
  expectCode "projected validator without staged files refuses" MalformedResource
    (validateNoUnresolvedAbsolutes [store] [])
  expectCode "projected validator relative prefix refuses" MalformedResource
    (validateNoUnresolvedAbsolutes ["relative/root"] [(bound, "x")])
  check "projected output hashes verify"
    (verifyProjectedOutputHashes [(bound, hashA)] (\_ -> Right hashA) == Right ())
  expectCode "projected output digest mismatch refuses" DigestMismatch
    (verifyProjectedOutputHashes [(bound, hashA)] (\_ -> Right hashB))
  expectCode "projected output missing file refuses" MissingResource
    (verifyProjectedOutputHashes [(bound, hashA)]
      (\path -> Left (ResourceRefusal MissingResource path "gone")))
  expectCode "projected output malformed digest refuses" MalformedResource
    (verifyProjectedOutputHashes [(bound, hashA)] (\_ -> Right "bad"))
  expectCode "projected output empty wants refuse" MalformedResource
    (verifyProjectedOutputHashes [] (\_ -> Right hashA))
  expectCode "projected empty plan refuses" MalformedResource
    (deriveBuildPlan (good { projectedFiles = [] }) policy)
  let tooMany = [(bound ++ "-" ++ show i, hashA) | i <- ([1..1025] :: [Int])]
  expectCode "projected oversized plan refuses" MalformedResource
    (deriveBuildPlan (good { projectedFiles = tooMany })
      policy { policyFileClasses = [(path, ProjectedText) | (path, _) <- tooMany] })
  expectCode "projected duplicate plan bindings refuse" MalformedResource
    (deriveBuildPlan (good { projectedFiles = [(bound, hashA), (bound, hashB)] }) policy)
  expectCode "projected relative plan path refuses" MalformedResource
    (deriveBuildPlan (good { projectedFiles = [("relative/x", hashA)] })
      policy { policyFileClasses = [("relative/x", ProjectedText)] })
  expectCode "projected out-of-manifest oracle refuses" IncompatibleResource
    (deriveBuildPlan good
      policy { policyOracleRoot = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-name" })
  expectCode "projected coincident roots refuse" MalformedResource
    (deriveBuildPlan (good { projectedRoot = store }) policy)

-- | Future-route projected-seed execution vectors (tree-structured
-- staging; oracle-hermetic legs updated). Hermetic stub ops over owned
-- temp dirs (existing mint pattern): the rehash and recache
-- observations are canned stubs while reads, writes, copies, sizes,
-- existence, staging, publishing, and cleanup run against real owned
-- temp dirs, so rename/exists/cleanup semantics are exercised without
-- touching a real oracle (the oracle itself is an owned directory:
-- tree staging places sources relative to the oracle libdir). Covers:
-- a tree end-to-end receipt with a pinned-tool assertion (top-level,
-- nested, and binary placements); a source-hash mismatch; byte-exact
-- staged text; verbatim staged binaries; a live-path refusal with
-- cleanup; a recache mismatch with cleanup; an unresolved staged text
-- with cleanup; a pre-existing destination with cleanup; oversize file
-- and total bounds; and the justified limit constants. The G2 builder
-- legs above are retained untouched apart from the verbatim-copy
-- correction. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
checkProjectedExecution :: IO ()
checkProjectedExecution = bracket mint removeDirectoryRecursive $ \root -> do
  -- Hermetic oracle: tree staging places sources relative to the
  -- oracle libdir, so the oracle is an owned directory here (the
  -- builder core only needs oracle membership in the store roots, no
  -- /nix/store shape). The foreign-root leg below keeps its real
  -- /nix/store shape for the validator text scan.
  let oracle = root </> "oracle"
      oracleLib = oracle </> "lib"
      foreignRoot = "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source"
      workDir = root </> "work"
  createDirectoryIfMissing True (oracleLib </> "package.conf.d")
  createDirectory workDir
  stageCounter <- newIORef (0 :: Int)
  cleanupLog <- newIORef ([] :: [FilePath])
  stagedLog <- newIORef ([] :: [FilePath])
  toolLog <- newIORef (Nothing :: Maybe FilePath)
  let strictRead path = withFile path ReadMode $ \h -> do
        hSetEncoding h utf8
        text <- hGetContents h
        _ <- evaluate (length text)
        pure text
      failOp :: String -> FilePath -> IO (Either ResourceRefusal a)
      failOp label path = pure (Left (ResourceRefusal UnreadableResource path
        ("projected check stub cannot " ++ label ++ "; refusing")))
      realOps rehash recache = ProjectedOps
        { opsRehash = rehash
        , opsReadText = \path -> do
            outcome <- (try (strictRead path) :: IO (Either IOException String))
            case outcome of
              Left _ -> failOp "read" path
              Right text -> pure (Right text)
        , opsWriteText = \path content -> do
            outcome <- (try (writeFile path content) :: IO (Either IOException ()))
            case outcome of
              Left _ -> failOp "write" path
              Right () -> pure (Right ())
        , opsCopyFile = \src dst -> do
            outcome <- (try (createDirectoryIfMissing True (takeDirectory dst)
              >> copyFile src dst) :: IO (Either IOException ()))
            case outcome of
              Left _ -> failOp "copy" src
              Right () -> pure (Right ())
        , opsFileSize = \path -> do
            outcome <- (try (getFileSize path) :: IO (Either IOException Integer))
            case outcome of
              Left _ -> failOp "size" path
              Right size -> pure (Right size)
        , opsExists = \path -> do
            file <- doesFileExist path
            dir <- doesDirectoryExist path
            pure (file || dir)
        , opsStage = do
            n <- readIORef stageCounter
            writeIORef stageCounter (n + 1)
            let staging = workDir </> ("staging-" ++ show n)
            createDirectory staging
            modifyIORef stagedLog (staging :)
            pure staging
        , opsPublish = \src dst -> do
            outcome <- (try (renameDirectory src dst) :: IO (Either IOException ()))
            case outcome of
              Left _ -> failOp "publish" src
              Right () -> pure (Right ())
        , opsCleanup = \path -> do
            modifyIORef cleanupLog (path :)
            _discarded <- (try (removeDirectoryRecursive path) :: IO (Either IOException ()))
            pure ()
        , opsRecache = recache
        }
      mkSeeds dest files rule receipt =
        FrontendProjectedSeeds "1" dest (dest </> "lib") files [oracle] rule receipt
      mkPolicy classes = ProjectedPolicy oracle ["prefix-rewrite-v1"] classes
      assertCleaned label = do
        staged <- readIORef stagedLog
        cleaned <- readIORef cleanupLog
        case staged of
          [] -> throwIO (userError (label ++ ": no staging was acquired"))
          (latest : _) -> do
            gone <- doesDirectoryExist latest
            check label (latest `elem` cleaned && not gone)
      goodRehash _ = pure (Right hashA)
      goodRecache req
        | recacheTool req /= pinnedGhcPkgOf oracle = pure (Left (ResourceRefusal IncompatibleResource
            (recacheTool req) "projected check stub refuses a non-pinned recache tool"))
        | otherwise = do
            writeIORef toolLog (Just (recacheTool req))
            pure (Right (ProjectedRecacheReceipt (recacheTool req) hashB))
  let destE2E = root </> "dest-e2e"
      confSrc = oracleLib </> "pkg.conf"
      nestedSrc = oracleLib </> "package.conf.d" </> "x.conf"
      diagSrc = oracleLib </> "Mod.hi"
      confContent = "import-dirs: " ++ oracle ++ "/lib\nlibrary-dirs: " ++ oracle ++ "/lib\n"
      nestedContent = "libdir: " ++ oracle ++ "/lib\n"
      diagContent = "HI-DIAG " ++ oracle ++ "/stage2/src/Mod.hi fingerprint=deadbeef\n"
  writeFile confSrc confContent
  writeFile nestedSrc nestedContent
  writeFile diagSrc diagContent
  let filesE2E = [(confSrc, hashA), (nestedSrc, hashA), (diagSrc, hashA)]
      seedsE2E = mkSeeds destE2E filesE2E "prefix-rewrite-v1" hashB
      policyE2E = mkPolicy [(confSrc, ProjectedText), (nestedSrc, ProjectedText)
        , (diagSrc, ProjectedBinaryDiagnostic)]
      relConf = "pkg.conf"
      relNested = "package.conf.d" </> "x.conf"
      relDiag = "Mod.hi"
  planE2E <- need "projected exec plan derives" (deriveBuildPlan seedsE2E policyE2E)
  receiptE2E <- executeProjectedBuild planE2E defaultProjectedStageLimits
    (realOps goodRehash goodRecache) >>= need "projected exec end-to-end"
  check "projected exec receipt binds pinned tool, manifest hash, dest, and tree pairs"
    (buildReceiptTool receiptE2E == pinnedGhcPkgOf oracle
      && buildReceiptHash receiptE2E == hashB
      && buildReceiptDest receiptE2E == destE2E
      && buildReceiptFiles receiptE2E == [(confSrc, destE2E </> relConf)
        , (nestedSrc, destE2E </> relNested), (diagSrc, destE2E </> relDiag)])
  observedTool <- readIORef toolLog
  check "projected exec recache used the pinned oracle tool" (observedTool == Just (pinnedGhcPkgOf oracle))
  expectedConf <- need "projected exec expected rewrite"
    (applyRewriteRule "prefix-rewrite-v1" ProjectedText oracle destE2E confContent)
  stagedConf <- strictRead (destE2E </> relConf)
  check "projected exec staged text is byte-exact" (stagedConf == expectedConf)
  expectedNested <- need "projected exec expected nested rewrite"
    (applyRewriteRule "prefix-rewrite-v1" ProjectedText oracle destE2E nestedContent)
  stagedNested <- strictRead (destE2E </> relNested)
  check "projected exec nested staged text is byte-exact" (stagedNested == expectedNested)
  stagedDiag <- strictRead (destE2E </> relDiag)
  check "projected exec binary is verbatim" (stagedDiag == diagContent)
  cleanedE2E <- readIORef cleanupLog
  check "projected exec success performs no cleanup" (null cleanedE2E)
  let badRehash path
        | path == confSrc = pure (Right hashB)
        | otherwise = pure (Right hashA)
  expectCode "projected exec source-hash mismatch refuses" DigestMismatch
    =<< executeProjectedBuild planE2E defaultProjectedStageLimits (realOps badRehash goodRecache)
  let liveSrc = oracleLib </> "live.conf"
      destLive = root </> "dest-live"
  writeFile liveSrc confContent
  let liveSeeds = mkSeeds destLive [(liveSrc, hashA)] "prefix-rewrite-v1" hashB
      livePlan = ProjectedSeedBuild liveSeeds projectedBuildOrder "prefix-rewrite-v1"
        oracle destLive (pinnedGhcPkgOf oracle) [(liveSrc, ProjectedBinaryLivePath)]
  expectCode "projected exec live-path refuses" IncompatibleResource
    =<< executeProjectedBuild livePlan defaultProjectedStageLimits (realOps goodRehash goodRecache)
  assertCleaned "projected exec live-path cleans staging"
  let destRecache = root </> "dest-recache"
  planRecache <- need "projected exec recache plan derives"
    (deriveBuildPlan (mkSeeds destRecache filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  let badRecache req = pure (Right (ProjectedRecacheReceipt (recacheTool req) hashA))
  expectCode "projected exec recache mismatch refuses" DigestMismatch
    =<< executeProjectedBuild planRecache defaultProjectedStageLimits (realOps goodRehash badRecache)
  assertCleaned "projected exec recache mismatch cleans staging"
  let foreignSrc = oracleLib </> "foreign.conf"
      foreignContent = "import-dirs: " ++ oracle ++ "/lib\nsrc: " ++ foreignRoot ++ "/x.hs\n"
      destForeign = root </> "dest-foreign"
  writeFile foreignSrc foreignContent
  planForeign <- need "projected exec foreign plan derives"
    (deriveBuildPlan (mkSeeds destForeign [(foreignSrc, hashA)] "prefix-rewrite-v1" hashB)
      (mkPolicy [(foreignSrc, ProjectedText)]))
  expectCode "projected exec unresolved staged text refuses" InvalidResourcePath
    =<< executeProjectedBuild planForeign defaultProjectedStageLimits (realOps goodRehash goodRecache)
  assertCleaned "projected exec unresolved staged text cleans staging"
  let destClash = root </> "dest-clash"
  createDirectory destClash
  planClash <- need "projected exec clash plan derives"
    (deriveBuildPlan (mkSeeds destClash filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  clashOutcome <- executeProjectedBuild planClash defaultProjectedStageLimits
    (realOps goodRehash goodRecache)
  expectCode "projected exec pre-existing dest refuses" InvalidResourcePath clashOutcome
  assertCleaned "projected exec pre-existing dest cleans staging"
  clashSurvives <- doesDirectoryExist destClash
  check "projected exec pre-existing dest is preserved" clashSurvives
  let tinyFile = ProjectedStageLimits 4 maxProjectedTotalBytes
      destTiny = root </> "dest-tiny"
  planTiny <- need "projected exec tiny plan derives"
    (deriveBuildPlan (mkSeeds destTiny filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  expectCode "projected exec oversize file refuses" MalformedResource
    =<< executeProjectedBuild planTiny tinyFile (realOps goodRehash goodRecache)
  assertCleaned "projected exec oversize file cleans staging"
  let tinyTotal = ProjectedStageLimits maxProjectedFileBytes 10
      destTotal = root </> "dest-total"
  planTotal <- need "projected exec total plan derives"
    (deriveBuildPlan (mkSeeds destTotal filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  expectCode "projected exec oversize total refuses" MalformedResource
    =<< executeProjectedBuild planTotal tinyTotal (realOps goodRehash goodRecache)
  assertCleaned "projected exec oversize total cleans staging"
  -- A thrown operation after acquisition must not leak an unpublished
  -- staging tree. Preserve the original exception for the caller.
  let destThrow = root </> "dest-throw-before-publish"
  planThrow <- need "projected exec exception plan derives"
    (deriveBuildPlan (mkSeeds destThrow filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  let throwOps = (realOps goodRehash goodRecache)
        { opsFileSize = \_ -> throwIO (userError "size operation failed") }
  thrown <- try (executeProjectedBuild planThrow defaultProjectedStageLimits throwOps)
    :: IO (Either IOException (Either ResourceRefusal ProjectedBuildReceipt))
  check "projected exec propagates staging operation exception" (case thrown of
    Left err -> "size operation failed" `isInfixOf` show err
    Right _ -> False)
  assertCleaned "projected exec thrown staging operation cleans unpublished tree"
  let existsThrowOps = (realOps goodRehash goodRecache)
        { opsExists = \_ -> throwIO (userError "existence check failed") }
  existsThrown <- try (executeProjectedBuild planThrow defaultProjectedStageLimits existsThrowOps)
    :: IO (Either IOException (Either ResourceRefusal ProjectedBuildReceipt))
  check "projected exec propagates existence exception" (case existsThrown of
    Left err -> "existence check failed" `isInfixOf` show err
    Right _ -> False)
  assertCleaned "projected exec thrown existence check cleans unpublished tree"
  let cleanupThrowOps = throwOps { opsCleanup = \_ -> error "cleanup failed" }
  cleanupThrown <- try (executeProjectedBuild planThrow defaultProjectedStageLimits cleanupThrowOps)
    :: IO (Either IOException (Either ResourceRefusal ProjectedBuildReceipt))
  check "projected exec preserves original exception if cleanup throws" (case cleanupThrown of
    Left err -> "size operation failed" `isInfixOf` show err
    Right _ -> False)
  let cleanupCancelOps = throwOps { opsCleanup = \_ -> throwIO ProjectedCancel }
  cleanupCancelled <- try (executeProjectedBuild planThrow defaultProjectedStageLimits cleanupCancelOps)
    :: IO (Either SomeAsyncException (Either ResourceRefusal ProjectedBuildReceipt))
  check "projected exec propagates custom async cancellation from cleanup" (case cleanupCancelled of
    Left _ -> True
    Right _ -> False)
  -- A publisher that throws after creating the link leaves ownership
  -- ambiguous. Removing its target would corrupt the visible result.
  let destPublishedThrow = root </> "dest-throw-after-publish"
  planPublishedThrow <- need "projected exec post-publish exception plan derives"
    (deriveBuildPlan (mkSeeds destPublishedThrow filesE2E "prefix-rewrite-v1" hashB) policyE2E)
  let publishedThrowOps = (realOps goodRehash goodRecache)
        { opsPublish = \src dst -> do
            createDirectoryLink src dst
            throwIO (userError "publisher failed after link") }
  publishedThrown <- try (executeProjectedBuild planPublishedThrow defaultProjectedStageLimits publishedThrowOps)
    :: IO (Either IOException (Either ResourceRefusal ProjectedBuildReceipt))
  check "projected exec propagates post-publish exception" (case publishedThrown of
    Left err -> "publisher failed after link" `isInfixOf` show err
    Right _ -> False)
  publishedStillExists <- doesDirectoryExist destPublishedThrow
  check "projected exec preserves published target after ambiguous exception" publishedStillExists
  check "projected stage limits are justified and ordered"
    (maxProjectedFileBytes == 16777216 && maxProjectedTotalBytes == 1073741824
      && defaultProjectedStageLimits == ProjectedStageLimits maxProjectedFileBytes maxProjectedTotalBytes)

-- | Tree-placement legs for 'projectedTreeRelpath' (pure): libdir
-- children place by relative path (top-level and nested); uncontained
-- sources, sibling-prefix lookalikes, parent escapes, the libdir
-- itself, and non-canonical inputs refuse fail-closed. FUTURE ROUTE,
-- NOT WIRED, NO EQUIVALENCE CLAIMED.
checkProjectedTreeRelpath :: IO ()
checkProjectedTreeRelpath = do
  check "projected tree relpath places top-level children"
    (projectedTreeRelpath "/o/lib" "/o/lib/settings" == Right "settings")
  check "projected tree relpath places nested children"
    (projectedTreeRelpath "/o/lib" "/o/lib/package.conf.d/x.conf"
      == Right ("package.conf.d" </> "x.conf"))
  expectCode "projected tree relpath uncontained refuses" InvalidResourcePath
    (projectedTreeRelpath "/o/lib" "/o/other.conf")
  expectCode "projected tree relpath sibling-prefix refuses" InvalidResourcePath
    (projectedTreeRelpath "/o/lib" "/o/libevil/x.conf")
  expectCode "projected tree relpath parent escape refuses" InvalidResourcePath
    (projectedTreeRelpath "/o/lib" "/o/x.conf")
  expectCode "projected tree relpath libdir itself refuses" InvalidResourcePath
    (projectedTreeRelpath "/o/lib" "/o/lib")
  expectCode "projected tree relpath relative source refuses" MalformedResource
    (projectedTreeRelpath "/o/lib" "relative/x.conf")
  expectCode "projected tree relpath relative libdir refuses" MalformedResource
    (projectedTreeRelpath "relative/lib" "/o/lib/x.conf")
  expectCode "projected tree relpath non-normalised source refuses" MalformedResource
    (projectedTreeRelpath "/o/lib" "/o/lib//x.conf")

-- | Production file-ops legs over owned temp dirs (no subprocesses):
-- config validation, source containment with symlink-escape refusal,
-- dest symlink refusal (broken links included), parent creation,
-- unknown-publish-src refusal, dest-exists preservation,
-- single-syscall symlink-atomic publish pins (dest is a link to the
-- retained staging tree; staged content served through the link; a
-- concurrent reader observes only absent-or-complete as a
-- supplementary loop, never the sole proof), provider-error mapping,
-- 0700 staging mint, best-effort cleanup, and recache pre-spawn
-- refusals. The 'ProcOk' recache path is
-- review-covered and flagged for the heavy differential: it needs a
-- real supervisor and real ghc-pkg, which this hermetic check never
-- spawns. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
checkProjectedProductionOps :: IO ()
checkProjectedProductionOps = bracket mint removeDirectoryRecursive $ \root -> do
  let sup = root </> "supervisor"
      noExecSup = root </> "supervisor-noexec"
      wok = root </> "work"
      noSuchWok = root </> "no-such-work"
      fileWok = root </> "file-work"
      allowed = root </> "allowed"
      outside = root </> "outside"
  writeFile sup "#!/bin/sh\nexit 0\n"
  setFileMode sup 0o755
  writeFile noExecSup "#!/bin/sh\nexit 0\n"
  setFileMode noExecSup 0o644
  writeFile fileWok "not a directory"
  createDirectory wok
  createDirectory allowed
  createDirectory outside
  writeFile (allowed </> "a.txt") "hello"
  writeFile (outside </> "secret.txt") "secret"
  createFileLink (outside </> "secret.txt") (allowed </> "evil.txt")
  good <- need "production config validates"
    =<< mkProductionProjectedConfig sup wok 30 0
  check "production config binds canonical roots and bounds"
    (supervisor good == sup && workRoot good == wok
      && timeoutSecs good == 30 && cpuSecs good == 0)
  expectCode "production config relative supervisor refuses" MalformedResource
    =<< mkProductionProjectedConfig "relative/sup" wok 30 0
  expectCode "production config missing supervisor refuses" MissingResource
    =<< mkProductionProjectedConfig (root </> "no-such-sup") wok 30 0
  expectCode "production config non-executable supervisor refuses" UnreadableResource
    =<< mkProductionProjectedConfig noExecSup wok 30 0
  expectCode "production config missing work root refuses" MissingResource
    =<< mkProductionProjectedConfig sup noSuchWok 30 0
  expectCode "production config file work root refuses" MissingResource
    =<< mkProductionProjectedConfig sup fileWok 30 0
  expectCode "production config zero timeout refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 0 0
  expectCode "production config negative timeout refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok (-1) 0
  expectCode "production config over-cap timeout refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 3601 0
  expectCode "production config infinite timeout refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok (1 / 0) 0
  expectCode "production config negative cpu refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 30 (-1)
  expectCode "production config over-cap cpu refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 30 86401
  expectCode "production config subsecond cpu refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 30 0.5
  expectCode "production config adapter overflow refuses" MalformedResource
    =<< mkProductionProjectedConfig sup wok 3600 0
  validCpu <- need "production config nonzero cpu validates"
    =<< mkProductionProjectedConfig sup wok 30 60
  check "production config carries cpu bound" (cpuSecs validCpu == 60)
  let uniform _ = pure (Right hashA)
  ops <- productionProjectedOps good [allowed] uniform
  outcome <- opsReadText ops (allowed </> "a.txt")
  check "production read serves contained sources" (outcome == Right "hello")
  expectCode "production read symlink escape refuses" InvalidResourcePath
    =<< opsReadText ops (allowed </> "evil.txt")
  expectCode "production read missing refuses" MissingResource
    =<< opsReadText ops (allowed </> "no-such.txt")
  rehashed <- opsRehash ops (allowed </> "a.txt")
  check "production rehash serves contained sources" (rehashed == Right hashA)
  opsDown <- productionProjectedOps good [allowed] (\_ -> pure (Left "boom"))
  expectCode "production rehash provider failure refuses" DigestUnavailable
    =<< opsRehash opsDown (allowed </> "a.txt")
  opsBad <- productionProjectedOps good [allowed] (\_ -> pure (Right "bad"))
  expectCode "production rehash malformed provider refuses" MalformedResource
    =<< opsRehash opsBad (allowed </> "a.txt")
  opsThrow <- productionProjectedOps good [allowed]
    (\_ -> throwIO (userError "provider exploded"))
  expectCode "production rehash throwing provider refuses" UnreadableResource
    =<< opsRehash opsThrow (allowed </> "a.txt")
  sized <- opsFileSize ops (allowed </> "a.txt")
  check "production size serves contained sources" (sized == Right 5)
  expectCode "production size symlink escape refuses" InvalidResourcePath
    =<< opsFileSize ops (allowed </> "evil.txt")
  let deep = allowed </> "sub" </> "dir" </> "b.txt"
  written <- opsWriteText ops deep "deep"
  check "production write creates parents" (written == Right ())
  reread <- opsReadText ops deep
  check "production write round-trips" (reread == Right "deep")
  createFileLink (allowed </> "a.txt") (allowed </> "link.txt")
  createFileLink (root </> "no-such-target") (allowed </> "broken.txt")
  expectCode "production write symlink dest refuses" InvalidResourcePath
    =<< opsWriteText ops (allowed </> "link.txt") "x"
  expectCode "production write broken symlink dest refuses" InvalidResourcePath
    =<< opsWriteText ops (allowed </> "broken.txt") "x"
  copied <- opsCopyFile ops (allowed </> "a.txt") (allowed </> "cp" </> "c.txt")
  check "production copy creates parents" (copied == Right ())
  expectCode "production copy escape src refuses" InvalidResourcePath
    =<< opsCopyFile ops (allowed </> "evil.txt") (allowed </> "cp" </> "e.txt")
  expectCode "production copy symlink dest refuses" InvalidResourcePath
    =<< opsCopyFile ops (allowed </> "a.txt") (allowed </> "link.txt")
  missing <- opsExists ops (allowed </> "no-such.txt")
  check "production exists missing is False" (not missing)
  present <- opsExists ops (allowed </> "a.txt")
  check "production exists present is True" present
  linkSeen <- opsExists ops (allowed </> "link.txt")
  check "production exists symlink reads True" linkSeen
  brokenSeen <- opsExists ops (allowed </> "broken.txt")
  check "production exists broken symlink reads True" brokenSeen
  stage <- opsStage ops
  check "production stage mints under the work root" (takeDirectory stage == wok)
  stageStatus <- getFileStatus stage
  check "production stage mint is owner-only 0700"
    (fileMode stageStatus .&. 0o777 == 0o700)
  expectCode "production publish unknown src refuses" InvalidResourcePath
    =<< opsPublish ops allowed (root </> "pub-unknown")
  let destKeep = root </> "pub-keep"
  published <- opsPublish ops stage destKeep
  check "production publish mints to dest" (published == Right ())
  -- Deterministic atomic-publish pins (each FAILS on the old
  -- createDirectory-then-move code, where dest was a real directory
  -- and staging was emptied and removed): dest is a symlink, the
  -- link resolves to the minted staging tree, and the staging tree
  -- is retained as the live tree.
  destStatus <- getSymbolicLinkStatus destKeep
  check "production publish dest is a symlink" (isSymbolicLink destStatus)
  destCanon <- canonicalizePath destKeep
  check "production publish link targets the staging tree" (destCanon == stage)
  stagingKept <- doesDirectoryExist stage
  check "production publish retains staging as the live tree" stagingKept
  stagePayload <- opsStage ops
  writeFile (stagePayload </> "payload.txt") "payload"
  let destPayload = root </> "pub-payload"
  payloadOutcome <- opsPublish ops stagePayload destPayload
  check "production publish payload tree publishes" (payloadOutcome == Right ())
  payloadViaDest <- readFile (destPayload </> "payload.txt")
  check "production publish serves staged content through the link" (payloadViaDest == "payload")
  payloadViaStaging <- readFile (stagePayload </> "payload.txt")
  check "production publish staged tree intact post-publish" (payloadViaStaging == "payload")
  -- Supplementary loop only (never sole proof): a concurrent reader
  -- observes only absent-or-complete while a publish lands. The link
  -- appears atomically over a fully built staging tree, so a present
  -- destination always serves the complete payload.
  stageWatch <- opsStage ops
  writeFile (stageWatch </> "w.txt") "W"
  let destWatch = root </> "pub-watch"
  watchBad <- newIORef False
  watchDone <- newEmptyMVar
  _ <- forkIO ((forM_ ([1..500] :: [Int]) $ \_ -> do
    dirExists <- doesDirectoryExist destWatch
    when dirExists $ do
      fExists <- doesFileExist (destWatch </> "w.txt")
      unless fExists (writeIORef watchBad True)) `finally` putMVar watchDone ())
  watchOutcome <- opsPublish ops stageWatch destWatch
  check "production watched publish succeeds" (watchOutcome == Right ())
  takeMVar watchDone
  watchSawPartial <- readIORef watchBad
  check "production concurrent reader observes only absent-or-complete" (not watchSawPartial)
  writeFile (destKeep </> "keep.txt") "keep"
  stageClash <- opsStage ops
  clashOutcome <- opsPublish ops stageClash destKeep
  check "production publish existing dest refuses" (case clashOutcome of
    Left refusal -> refusalCode refusal == InvalidResourcePath
    Right _ -> False)
  kept <- readFile (destKeep </> "keep.txt")
  check "production publish existing dest is preserved" (kept == "keep")
  let emptyDest = root </> "pub-empty-race"
  createDirectory emptyDest
  stageEmpty <- opsStage ops
  writeFile (stageEmpty </> "payload.txt") "payload"
  emptyOutcome <- opsPublish ops stageEmpty emptyDest
  check "production publish empty-dir dest refuses" (case emptyOutcome of
    Left refusal -> refusalCode refusal == InvalidResourcePath
    Right _ -> False)
  emptySurvives <- doesDirectoryExist emptyDest
  check "production publish empty-dir dest is preserved" emptySurvives
  emptyKept <- getDirectoryContents emptyDest
  check "production publish empty-dir dest stays empty"
    (sort emptyKept == sort [".", ".."])
  opsCleanup ops stageEmpty
  emptyStagingGone <- doesDirectoryExist stageEmpty
  check "production publish refused staging is cleaned" (not emptyStagingGone)
  stageA <- opsStage ops
  stageB <- opsStage ops
  writeFile (stageA </> "f.txt") "A"
  writeFile (stageA </> "g.txt") "GA"
  writeFile (stageB </> "f.txt") "B"
  writeFile (stageB </> "g.txt") "GB"
  let raceDest = root </> "pub-race"
  mvarA <- newEmptyMVar
  mvarB <- newEmptyMVar
  _ <- forkIO (opsPublish ops stageA raceDest >>= putMVar mvarA)
  _ <- forkIO (opsPublish ops stageB raceDest >>= putMVar mvarB)
  outA <- takeMVar mvarA
  outB <- takeMVar mvarB
  let successes = length [() | Right () <- [outA, outB]]
      refusals = [refusal | Left refusal <- [outA, outB]]
  check "production concurrent publish yields one success" (successes == 1)
  check "production concurrent publish yields one no-overwrite refusal"
    (case refusals of
      [refusal] -> refusalCode refusal == InvalidResourcePath
      _ -> False)
  raceF <- readFile (raceDest </> "f.txt")
  raceG <- readFile (raceDest </> "g.txt")
  check "production concurrent publish winner tree intact"
    ((raceF == "A" && raceG == "GA") || (raceF == "B" && raceG == "GB"))
  let goneDir = root </> "gone"
  createDirectory goneDir
  opsCleanup ops goneDir
  gone <- doesDirectoryExist goneDir
  check "production cleanup removes staging" (not gone)
  let toolBin = wok </> "ghc-pkg"
      badToolReq = ProjectedRecacheRequest sup stageClash "prefix-rewrite-v1"
      unknownStageReq = ProjectedRecacheRequest toolBin allowed "prefix-rewrite-v1"
      noDbReq = ProjectedRecacheRequest toolBin stageClash "prefix-rewrite-v1"
  expectCode "production recache bad basename refuses" IncompatibleResource
    =<< opsRecache ops badToolReq
  expectCode "production recache unknown staging refuses" InvalidResourcePath
    =<< opsRecache ops unknownStageReq
  expectCode "production recache missing db refuses" MissingResource
    =<< opsRecache ops noDbReq
  createDirectory (stageClash </> "package.conf.d")
  expectCode "production recache empty db refuses" MalformedResource
    =<< opsRecache ops noDbReq
  -- The ProcOk recache path is review-covered and flagged for the
  -- heavy differential: it needs a real supervisor and real ghc-pkg,
  -- which this hermetic check never spawns.
