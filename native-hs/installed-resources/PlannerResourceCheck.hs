-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Selected-prune planner discovery checks, with tiny owned real-IO fixtures.
-- No helper, digest program, frontend or Java is executed. The controlled
-- provider tests digest plumbing, not SHA-256 or planner compatibility.
-- Requires the additive PlannerResource API; ordinary resource discovery is
-- not replaced or admitted by this check. All execution is separately owed.
-- Build like InstalledResourcesCheck: base/directory/filepath/unix packages,
-- -inative-hs/installed-resources -inative-hs/jstg-reader, separate owned output.
module Main (main) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM_, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import InstalledResources
import System.Directory
  ( canonicalizePath, createDirectory, createDirectoryIfMissing
  , createDirectoryLink, createFileLink, getTemporaryDirectory
  , removeDirectoryRecursive, removeFile, renameDirectory, renameFile
  , withCurrentDirectory )
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, openTempFile)
import System.Posix.Files (setFileMode)

check :: String -> Bool -> IO ()
check label ok = if ok then putStrLn ("PASS " ++ label)
  else throwIO (userError ("FAIL " ++ label))

need :: String -> Either ResourceRefusal a -> IO a
need label result = case result of
  Left refusal -> throwIO (userError (label ++ ": " ++ show refusal))
  Right value -> pure value

expectCode :: String -> RefusalCode -> Either ResourceRefusal a -> IO ()
expectCode label code result = check label $ case result of
  Left refusal -> refusalCode refusal == code && refusalExitCode refusal == 2
    && not (null (refusalDetail refusal))
  Right _ -> False

hashA, hashB, hashC :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'
hashC = replicate 64 'c'

helperBytes :: String
helperBytes = "owned fixture only; never executed\n"

data Fixture = Fixture
  { fxRoot :: FilePath, fxHelper :: FilePath, fxRecord :: FilePath
  , fxResources :: DiscoveredResources }

mint :: IO FilePath
mint = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "planner-resource-check"
  hClose handle
  removeFile path
  createDirectory path
  canonicalizePath path

withFixture :: (Fixture -> IO a) -> IO a
withFixture action = bracket mint removeDirectoryRecursive $ \root -> do
  let home = root </> "install with spaces"
      helper = home </> "libexec/ghc-jvm/metadata-planner"
      record = helper ++ ".sha256"
      -- A synthetic structural carrier is sufficient for this separate API.
      -- The unrelated request MUST NOT be sent to the selected-pair provider.
      resources = DiscoveredResources
        { discoveredLayout = installLayout home, discoveredJava = SearchPathJava
        , frontendToolsDirs = [], bootDocs = []
        , digestRequests = [DigestRequest "unrelated resource" (root </> "unrelated") Nothing]
        , pendingChecks = ["compatibility and semantic validation remain owed"]
        , toolRuntimeRoots = [], toolRuntimeSeeds = [], frontendProducerSeeds = [] }
  createDirectoryIfMissing True (takeDirectory helper)
  writeFile helper helperBytes
  setFileMode helper 0o755
  writeFile record (hashA ++ "\n")
  action (Fixture root helper record resources)

providerFor :: Fixture -> DigestProvider
providerFor fixture path
  | path == fxRecord fixture = pure (Right hashB)
  | path == fxHelper fixture = pure (Right hashA)
  | otherwise = pure (Left "unexpected digest request outside selected pair")

aliasFile :: FilePath -> FilePath -> IO ()
aliasFile path target = renameFile path target >> createFileLink target path

-- Alter only owned fixture files during the helper digest callback. This
-- exercises the API's final record/path/mode checks without production hooks.
changingProvider :: (Fixture -> IO ()) -> Fixture -> DigestProvider
changingProvider change fixture path = do
  when (path == fxHelper fixture) (change fixture)
  providerFor fixture path

main :: IO ()
main = do
  let varied = concat (replicate 4 "0123456789abcdef")
  check "exact lowercase SHA plus one LF" (parsePlannerSha256 "record" (varied ++ "\n") == Right varied)
  check "all-zero SHA is syntactically valid" (parsePlannerSha256 "record" (replicate 64 '0' ++ "\n")
    == Right (replicate 64 '0'))
  forM_
    [ ("empty", ""), ("short", take 63 hashA ++ "\n"), ("long", hashA ++ "a\n")
    , ("missing LF", hashA), ("uppercase", replicate 64 'A' ++ "\n")
    , ("nonhex", replicate 64 'g' ++ "\n"), ("leading space", " " ++ hashA ++ "\n")
    , ("embedded space", take 32 hashA ++ " " ++ take 31 hashA ++ "\n")
    , ("CRLF", hashA ++ "\r\n"), ("extra LF", hashA ++ "\n\n")
    , ("path-bearing", hashA ++ "  metadata-planner\n")
    , ("Unicode", replicate 64 '\233' ++ "\n") ] $ \(label, raw) ->
      expectCode ("record parser refuses " ++ label) MalformedResource (parsePlannerSha256 "record" raw)

  withFixture $ \fixture -> do
    calls <- newIORef []
    let provider path = modifyIORef' calls (++ [path]) >> providerFor fixture path
        resources = fxResources fixture
        expectedSnapshots =
          [ DigestSnapshot (DigestRequest "native metadata planner SHA record snapshot" (fxRecord fixture) Nothing) hashB
          , DigestSnapshot (DigestRequest "native metadata planner" (fxHelper fixture) (Just hashA)) hashA ]
    planned <- discoverPlannerResource (Just provider) resources >>= need "valid planner resource"
    check "canonical fixed helper and expected digest" (plannerExecutable planned == fxHelper fixture
      && plannerExpectedSha256 planned == hashA)
    check "exact ordered record snapshot and expected-helper evidence"
      (plannerDigestSnapshots planned == expectedSnapshots)
    requested <- readIORef calls
    check "only the selected record and helper are hashed" (requested == [fxRecord fixture, fxHelper fixture])
    helperAfter <- readFile (fxHelper fixture)
    recordAfter <- readFile (fxRecord fixture)
    check "discovery preserves fixture bytes and original obligations" (helperAfter == helperBytes
      && recordAfter == hashA ++ "\n" && pendingChecks resources == ["compatibility and semantic validation remain owed"]
      && digestRequests resources == [DigestRequest "unrelated resource" (fxRoot fixture </> "unrelated") Nothing])

  forM_
    [ ("missing helper", MissingResource, \f -> removeFile (fxHelper f))
    , ("missing record", MissingResource, \f -> removeFile (fxRecord f))
    , ("directory helper", MissingResource, \f -> removeFile (fxHelper f) >> createDirectory (fxHelper f))
    , ("directory record", MissingResource, \f -> removeFile (fxRecord f) >> createDirectory (fxRecord f))
    , ("no execute mode bits", UnreadableResource, \f -> setFileMode (fxHelper f) 0o644)
    , ("oversized record", MalformedResource, \f -> writeFile (fxRecord f) (replicate 4096 'a'))
    , ("uppercase record", MalformedResource, \f -> writeFile (fxRecord f) (replicate 64 'A' ++ "\n"))
    , ("helper symlink", InvalidResourcePath, \f -> aliasFile (fxHelper f) (fxRoot f </> "helper target"))
    , ("record symlink", InvalidResourcePath, \f -> aliasFile (fxRecord f) (fxRoot f </> "record target"))
    , ("parent symlink", InvalidResourcePath, \f -> do
         let lib = takeDirectory (fxHelper f); target = fxRoot f </> "real lib"
         renameDirectory lib target
         createDirectoryLink target lib)
    ] $ \(label, code, change) -> withFixture $ \fixture -> do
      change fixture
      calls <- newIORef []
      let provider path = modifyIORef' calls (++ [path]) >> providerFor fixture path
      expectCode label code =<< discoverPlannerResource (Just provider) (fxResources fixture)
      requested <- readIORef calls
      check (label ++ " refuses before digest provider") (null requested)

  withFixture $ \fixture -> do
    let resources = fxResources fixture
    expectCode "missing provider" DigestUnavailable =<< discoverPlannerResource Nothing resources
    expectCode "provider failure" DigestUnavailable =<< discoverPlannerResource
      (Just (\_ -> pure (Left "deliberately unavailable"))) resources
    expectCode "malformed provider digest" MalformedResource =<< discoverPlannerResource
      (Just (\_ -> pure (Right "not a SHA"))) resources
    expectCode "uppercase provider digest" MalformedResource =<< discoverPlannerResource
      (Just (\_ -> pure (Right (replicate 64 'A')))) resources
    expectCode "helper digest mismatch" DigestMismatch =<< discoverPlannerResource
      (Just (\_ -> pure (Right hashB))) resources

  withFixture $ \fixture -> do
    let linkedHome = fxRoot fixture </> "install alias"
        resources = fxResources fixture
    createDirectoryLink (installHome (discoveredLayout resources)) linkedHome
    expectCode "install-home alias" InvalidResourcePath =<< discoverPlannerResource
      (Just (providerFor fixture)) resources {discoveredLayout = installLayout linkedHome}
    withCurrentDirectory (fxRoot fixture) $
      expectCode "relative install home" InvalidResourcePath =<< discoverPlannerResource
        (Just (providerFor fixture)) resources {discoveredLayout = installLayout "install with spaces"}

  forM_
    [ ("record changes while hashing helper", DigestMismatch, \f -> writeFile (fxRecord f) (hashC ++ "\n"))
    , ("helper execute bits change while hashing", UnreadableResource, \f -> setFileMode (fxHelper f) 0o644)
    , ("helper becomes directory while hashing", MissingResource, \f -> removeFile (fxHelper f) >> createDirectory (fxHelper f))
    , ("helper becomes alias while hashing", InvalidResourcePath, \f -> aliasFile (fxHelper f) (fxRoot f </> "new target"))
    ] $ \(label, code, change) -> withFixture $ \fixture ->
      expectCode label code =<< discoverPlannerResource (Just (changingProvider change fixture)) (fxResources fixture)
  putStrLn "PASS planner-resource checks; owned fixtures removed; no helper executed"
