-- SPDX-License-Identifier: Apache-2.0
-- | Bind the application packager to explicit inputs. The production
-- compiler validates the supplied boot index before lowering the app.
-- A missing asset must never silently select the old compiler installation.
module JvmProductionJarInputs (loadProductionJarSpec) where

import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort, stripPrefix)
import qualified Data.Set as Set
import Data.Word (Word32)
import ExecutableJarAssembler (ExecutableJarSpec (..), checkClassPlacement, depRaws)
import JarWriter (ZipEntryRaw (..), decodeNameBytes, readZipEntriesRaw)
import qualified Jstg.Json as Json
import MstgCasHasher (hashRaw, hashToHex)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory,
                         pathIsSymbolicLink)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (tryIOError)

-- Keep the failure context on the input, including directory traversal
-- failures. Only IO errors cross the exception boundary here.
loadProductionJarSpec :: FilePath -> IO (Either String ExecutableJarSpec)
loadProductionJarSpec boot = do
  result <- tryIOError $ do
    require "production boot jar" doesFileExist boot
    checkJar "production boot jar" readZipEntriesRaw boot
    rts <- directory "GHC_JVM_RTS_CLASSES"
    let launcher = rts </> "ghcjvm/rts/JarMain.class"
    require "GHC_JVM_RTS_CLASSES lacks JarMain.class" doesFileExist launcher
    size <- getFileSize launcher
    when (size == 0) (fail "GHC_JVM_RTS_CLASSES: empty JarMain.class")
    bc <- configured "GHC_JVM_BCPROV_JAR" doesFileExist
    checkJar "GHC_JVM_BCPROV_JAR" depRaws bc
    native <- directory "GHC_JVM_NATIVE_DIR"
    checkNativeIndex (native </> "native.json")
    licenses <- directory "GHC_JVM_LICENSES_DIR"
    pure ExecutableJarSpec
      { ejsBootArchiveJar = boot, ejsEnvelopes = []
      , ejsEntryModuleName = "Main", ejsEntrySymbol = "main"
      , ejsRtsClassesDir = rts, ejsBcprovJar = bc
      , ejsNativeDir = Just native, ejsLicensesDir = Just licenses }
  pure (either (Left . ("production-jar-inputs: " ++) . show) Right result)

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

-- Do not let a symlink cycle or an escaping directory member through
-- the recursive asset walk. The root itself may be a Nix store link.
directory :: String -> IO FilePath
directory key = do
  root <- configured key doesDirectoryExist
  nonempty <- walk root
  unless nonempty (fail (key ++ " contributes no files"))
  pure root
  where
    walk path = do
      names <- sort <$> listDirectory path
      or <$> mapM (visit . (path </>)) names
    visit path = do
      link <- pathIsSymbolicLink path
      when link (fail (key ++ " contains a symbolic link: " ++ path))
      dir <- doesDirectoryExist path
      if dir then walk path else require key doesFileExist path >> pure True

checkJar :: String -> (BS.ByteString -> Either String [ZipEntryRaw]) -> FilePath -> IO ()
checkJar key decode path = do
  contents <- BS.readFile path
  entries <- either (fail . ((key ++ ": ") ++)) pure (decode contents)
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
-- platform. Each indexed library must also exist under the native dir,
-- be non-empty, and hash (vetted MstgCasHasher only) to its pinned sha.
checkNativeIndex :: FilePath -> IO ()
checkNativeIndex path = do
  require "GHC_JVM_NATIVE_DIR lacks native.json" doesFileExist path
  raw <- BS.readFile path
  rows <- either (fail . (("invalid native.json: " ++ path ++ ": ") ++)) pure
    (decodeNameBytes raw >>= Json.parseJson >>= parseNativeRows)
  forM_ rows (checkNativeFile path)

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

checkNativeFile :: FilePath -> NativeRow -> IO ()
checkNativeFile indexPath row = do
  let file = takeDirectory indexPath </> nrPath row
  require ("native asset " ++ nrPath row) doesFileExist file
  link <- pathIsSymbolicLink file
  when link (fail ("native asset is a symbolic link: " ++ nrPath row))
  size <- getFileSize file
  when (size > fromIntegral (maxBound :: Word32)) $
    fail ("native asset exceeds 32-bit hash length: " ++ nrPath row)
  bytes <- BS.readFile file
  when (BS.null bytes) (fail ("native asset is empty: " ++ nrPath row))
  -- hashRaw/CC_SHA256 takes a 32-bit length on Darwin; refuse before
  -- calling it rather than hashing a truncated prefix (the vetted
  -- hasher also refuses, but as an ErrorCall outside Left handling).
  when (BS.length bytes > fromIntegral (maxBound :: Word32)) $
    fail ("native asset exceeds 32-bit hash length: " ++ nrPath row)
  when (hashToHex (hashRaw bytes) /= nrSha row) $
    fail ("native asset sha256 mismatch for " ++ nrPath row ++ ": index pins " ++ nrSha row)
