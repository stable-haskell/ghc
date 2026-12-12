-- SPDX-License-Identifier: Apache-2.0
-- | Bind the application packager to explicit inputs. The production
-- compiler validates the supplied boot index before lowering the app.
-- A missing asset must never silently select the old compiler installation.
--
-- Note [Standalone JAR Input Snapshot]: a snapshot reads each input
-- exactly once -- boot archive bytes, bcprov bytes, and every RTS,
-- native and license file -- validates those immutable bytes, and
-- folds them into a 'PreloadedBootCache' the packager assembles
-- from memory. No path is re-read after validation, so a file
-- swapped on disk after the read can never enter the assembled
-- JAR. The boot index is validated on the raw decoded entry set
-- ('JarWriter.readZipEntriesRaw' + 'validateProductionBootEntries')
-- before any assembly-side manifest filtering, so a boot carrying
-- @META-INF/MANIFEST.MF@ refuses instead of being silently stripped.
-- Directory walks reject symbolic links below the (possibly linked)
-- configured roots exactly as before.
module JvmProductionJarInputs
  ( ProductionJarSnapshot (..)
  , loadProductionJarSnapshot
  , loadPinnedProductionJarSnapshot
  , loadProductionJarSpec
  ) where

import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort, sortOn, stripPrefix)
import qualified Data.Set as Set
import Data.Word (Word32)
import ExecutableJarAssembler (ExecutableJarSpec (..), PreloadedBootCache,
                               checkClassPlacement, depRaws,
                               preloadBootCacheFromRows)
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw)
import qualified Jstg.Json as Json
import JvmProductionBootIndex (validateProductionBootEntries)
import qualified LinkMetadata as LM
import MstgCasHasher (hashRaw, hashToHex)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory,
                         pathIsSymbolicLink)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)

-- | One immutable read of every standalone-JAR input: the spec
-- (paths, kept only for diagnostics), the validated boot manifests
-- of the read boot bytes, and the warm cache packaging reuses.
data ProductionJarSnapshot = ProductionJarSnapshot
  { pjsSpec :: !ExecutableJarSpec
  , pjsManifests :: [LM.Manifest]
  , pjsCache :: !PreloadedBootCache
  } deriving (Show)

-- | Read and validate every production JAR input exactly once.
loadProductionJarSnapshot :: FilePath -> IO (Either String ProductionJarSnapshot)
loadProductionJarSnapshot = loadSnapshotWith Nothing

-- The caller supplies the pinned jar from nix/bcprov-1.83.nix.
-- Verify its exact compressed bytes before accepting any archive rows.
-- ZIP data descriptors and method 8 payloads need no separate inflation.
loadPinnedProductionJarSnapshot :: FilePath -> IO (Either String ProductionJarSnapshot)
loadPinnedProductionJarSnapshot = loadSnapshotWith
  (Just "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb")

loadSnapshotWith :: Maybe String -> FilePath -> IO (Either String ProductionJarSnapshot)
loadSnapshotWith expectedBc boot = do
  result <- tryIOError $ do
    require "production boot jar" doesFileExist boot
    bootBytes <- BS.readFile boot
    bootEntries <- either (fail . (("production boot jar: ") ++)) pure
      (readZipEntriesRaw bootBytes)
    checkEntries "production boot jar" bootEntries
    manifests <- either fail pure (validateProductionBootEntries bootEntries)
    rtsRoot <- configured "GHC_JVM_RTS_CLASSES" doesDirectoryExist
    rtsRows <- readDirRows "GHC_JVM_RTS_CLASSES" rtsRoot
    case lookup "ghcjvm/rts/JarMain.class" rtsRows of
      Nothing -> fail "GHC_JVM_RTS_CLASSES lacks JarMain.class"
      Just bytes | BS.null bytes -> fail "GHC_JVM_RTS_CLASSES: empty JarMain.class"
      _ -> pure ()
    forM_ rtsRows $ \(name, bytes) ->
      unless (BS.length bytes >= 8 && BS.pack [0xca,0xfe,0xba,0xbe] `BS.isPrefixOf` bytes)
        (fail ("GHC_JVM_RTS_CLASSES: missing class header in " ++ name))
    bcPath <- configured "GHC_JVM_BCPROV_JAR" doesFileExist
    bcBytes <- BS.readFile bcPath
    forM_ expectedBc $ \expected ->
      unless (hashToHex (hashRaw bcBytes) == expected)
        (fail "GHC_JVM_BCPROV_JAR: SHA-256 does not match pinned bcprov 1.83")
    depEntries <- either (fail . (("GHC_JVM_BCPROV_JAR: ") ++)) pure (depRaws bcBytes)
    checkEntries "GHC_JVM_BCPROV_JAR" depEntries
    nativeRoot <- configured "GHC_JVM_NATIVE_DIR" doesDirectoryExist
    nativeRows <- readDirRows "GHC_JVM_NATIVE_DIR" nativeRoot
    checkNativeRows nativeRows
    licensesRoot <- configured "GHC_JVM_LICENSES_DIR" doesDirectoryExist
    licenseRows <- readDirRows "GHC_JVM_LICENSES_DIR" licensesRoot
    when (null licenseRows) (fail "GHC_JVM_LICENSES_DIR contributes no files")
    cache <- either fail pure
      (preloadBootCacheFromRows bootEntries depEntries rtsRows nativeRows licenseRows)
    pure ProductionJarSnapshot
      { pjsSpec = ExecutableJarSpec
          { ejsBootArchiveJar = boot, ejsEnvelopes = []
          , ejsEntryModuleName = "Main", ejsEntrySymbol = "main"
          , ejsRtsClassesDir = rtsRoot, ejsBcprovJar = bcPath
          , ejsNativeDir = Just nativeRoot, ejsLicensesDir = Just licensesRoot }
      , pjsManifests = manifests
      , pjsCache = cache }
  pure (either (Left . ("production-jar-inputs: " ++) . show) Right result)

-- | Backwards-compatible spec view of the one-read snapshot.
loadProductionJarSpec :: FilePath -> IO (Either String ExecutableJarSpec)
loadProductionJarSpec boot = fmap pjsSpec <$> loadProductionJarSnapshot boot

require :: String -> (FilePath -> IO Bool) -> FilePath -> IO ()
require key predicate path = do
  ok <- predicate path
  unless ok (fail (key ++ " missing or wrong type: " ++ path))

configured :: String -> (FilePath -> IO Bool) -> IO FilePath
configured key predicate = do
  val <- lookupEnv key
  case val of
    Just path | not (null path) -> require key predicate path >> pure path
    _ -> fail (key ++ " is unset or empty")

-- | Read a directory tree once: sorted, symbolic links below the
-- root refused, every regular file read exactly once into rows.
readDirRows :: String -> FilePath -> IO [(FilePath, BS.ByteString)]
readDirRows key root = sortOn fst <$> walk "" root
  where
    walk rel dir = do
      names <- sort <$> listDirectory dir
      concat <$> mapM visit names
      where
        visit name = do
          let relPath = if null rel then name else rel ++ "/" ++ name
              path = dir </> name
          link <- pathIsSymbolicLink path
          when link (fail (key ++ " contains a symbolic link: " ++ path))
          dir' <- doesDirectoryExist path
          if dir' then walk relPath path
            else require key doesFileExist path >> BS.readFile path >>= \b -> pure [(relPath, b)]

-- | Non-empty, duplicate-free, class placement: the strict boot
-- validator already refuses duplicates on the boot set; this is
-- the shared placement gate for boot and dependency rows.
checkEntries :: String -> [ZipEntryRaw] -> IO ()
checkEntries key entries = do
  when (null entries) (fail (key ++ " contributes no entries"))
  let paths = map zerPath entries
  when (length paths /= Set.size (Set.fromList paths)) (fail (key ++ " has duplicate entries"))
  forM_ paths (either fail pure . checkClassPlacement)

-- Mirror ghcjvm.rts.NativeAssets (parseIndex/selectLayout) before
-- assembling a runnable jar: exact frozen schema and row keys (no
-- unknown/missing/duplicate), schema 1, non-empty assets, every row
-- path native/<frozen platform>/<plain filename> with a 64-lowercase-hex
-- sha256 and non-empty role, no duplicate path, and exactly one
-- bindable "signal" role (ROLE_PROPERTY's only seam) per supplied
-- platform. Each indexed library is checked against the rows read
-- in this snapshot: present, non-empty, hashing (vetted
-- MstgCasHasher only) to its pinned sha.
checkNativeRows :: [(FilePath, BS.ByteString)] -> IO ()
checkNativeRows rows = do
  raw <- case lookup "native.json" rows of
    Just bytes -> pure bytes
    Nothing -> fail "GHC_JVM_NATIVE_DIR lacks native.json"
  parsed <- either (fail . (("invalid native.json: ") ++)) pure
    (decodeNameBytes raw >>= Json.parseJson >>= parseNativeRows)
  forM_ parsed (checkNativeRow rows)
  unless (sort (map fst rows) == sort ("native.json" : map nrPath parsed))
    (fail "GHC_JVM_NATIVE_DIR contains files outside native.json")

data NativeRow = NativeRow
  { nrPath, nrSha, nrPlatform :: String }

parseNativeRows :: Json.JVal -> Either String [NativeRow]
parseNativeRows (Json.JObj fields)
  | sort (map fst fields) == ["assets", "schema"]
  , Just (Json.JNum "1") <- lookup "schema" fields
  , Just (Json.JArr items) <- lookup "assets" fields = do
      when (null items) (Left "empty assets array")
      rows <- mapM parseNativeRow items
      when (Set.size (Set.fromList (map nrPlatform rows)) /= length rows)
        (Left "duplicate signal asset for platform")
      pure rows
parseNativeRows _ = Left "expected schema 1 and an assets array"

parseNativeRow :: Json.JVal -> Either String NativeRow
parseNativeRow (Json.JObj fields)
  | sort (map fst fields) == ["path", "role", "sha256"]
  , Just (Json.JStr "signal") <- lookup "role" fields
  , Just (Json.JStr digest) <- lookup "sha256" fields
  , isLowerHex64 digest
  , Just (Json.JStr path) <- lookup "path" fields
  , Just suffix <- stripPrefix "native/" path
  , (platform, '/' : name) <- break (== '/') suffix
  , platform `elem` ["darwin64", "linux-aarch64", "linux-x86_64"]
  , isPlainFileName name = Right (NativeRow path digest platform)
parseNativeRow _ = Left "invalid signal asset, platform path or SHA-256"

isPlainFileName :: String -> Bool
isPlainFileName file =
  not (null file) && all plainChar file && file /= "." && file /= ".." && not (".." `isInfixOf` file)
  where
    plainChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c == '.' || c == '_' || c == '-'

isLowerHex64 :: String -> Bool
isLowerHex64 s = length s == 64 && all hexDig s
  where hexDig c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

checkNativeRow :: [(FilePath, BS.ByteString)] -> NativeRow -> IO ()
checkNativeRow rows row = do
  bytes <- case lookup (nrPath row) rows of
    Just b -> pure b
    Nothing -> fail ("native asset " ++ nrPath row ++ " missing or wrong type")
  when (BS.null bytes) (fail ("native asset is empty: " ++ nrPath row))
  when (BS.length bytes > fromIntegral (maxBound :: Word32)) $
    fail ("native asset exceeds 32-bit hash length: " ++ nrPath row)
  when (hashToHex (hashRaw bytes) /= nrSha row) $
    fail ("native asset sha256 mismatch for " ++ nrPath row ++ ": index pins " ++ nrSha row)
