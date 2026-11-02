-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell executable-JAR assembler (Goal 0030 Steps 7-8): the
-- equivalent of @JarAsm.java@ + @AssembleExecutable.java@ with no
-- @jar@, @java@, @javac@ or Python call. It splices the pinned
-- @DEFLATED@ boot archive and the @bcprov@ dependency as raw stored
-- bytes ('JarWriter.readZipEntriesRaw', no decompression), adds the
-- user envelopes ('EnvelopePackager.packageEnvelope'), the compiled
-- RTS classes and the packaged native assets and licenses, then
-- emits one deterministic archive with
-- 'JarWriter.writeJarWithManifestRaw' (@Main-Class:
-- @ghcjvm.rts.JarMain@, fixed DOS stamp).
--
-- The emitted layout is exactly the one @ghcjvm.rts.JarMain@ and
-- @ghcjvm.rts.NativeAssets@ enforce (mirroring @JarAsm@, not a new
-- scheme): per-module @.class@ + @.link.json@ rows, the compiler
-- recorded @META-INF/ghcjvm/entry.json@, RTS classes, @org/bouncycastle/@
-- plus multi-release @META-INF/versions/@ classes, @NATIVE/@ assets
-- with @META-INF/ghcjvm/native.json@, and readable licenses under
-- @META-INF/ghcjvm/licenses/@. Duplicate paths across any sources
-- refuse (the D-034 duplicate-refusal posture); nothing silently wins.
--
-- Only pinned boot packages (@base@, @bytestring@, @containers@,
-- @directory@, @filepath@) are used.
module ExecutableJarAssembler
  ( ExecutableJarSpec (..)
  , assembleExecutableJar
  , assembleExecutableJarBytes
  ) where

import qualified Data.ByteString as BS
import Control.Exception (IOException, try)
import Data.List (isPrefixOf, sort)
import qualified Data.Set as Set
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath ((</>), takeDirectory)
import EnvelopePackager (PackagedEnvelope (..), packageEnvelope)
import qualified LinkMetadata as LM
import JarWriter
  ( ZipEntryRaw (..)
  , crc32
  , readZipEntriesRaw
  , writeJarWithManifestRaw
  )

-- | Inputs for one standalone executable JAR. Paths are host paths;
-- entry selection names the executable envelope (for example @"Main"@
-- and @"main"@ for the Hello program).
data ExecutableJarSpec = ExecutableJarSpec
  { ejsBootArchiveJar :: !FilePath
  -- ^ Pinned boot-library archive (for example
  -- @.build/boot-archive/boot-archive.jar@); every entry is kept
  -- except @META-INF/MANIFEST.MF@, which the assembled manifest
  -- replaces.
  , ejsEnvelopes :: ![PackagedEnvelope]
  -- ^ Compiled user/library modules; exactly one carries 'peEntry'.
  , ejsEntryModuleName :: !String
  -- ^ Required 'peModule' of the entry envelope (@"Main"@).
  , ejsEntrySymbol :: !String
  -- ^ Required entry identity name (@"main"@).
  , ejsRtsClassesDir :: !FilePath
  -- ^ Compiled RTS classes (for example @.build/jvm/rts@), stored
  -- under their paths relative to this directory.
  , ejsBcprovJar :: !FilePath
  -- ^ Pinned Bouncy Castle archive; only @org/bouncycastle/@ and
  -- multi-release @META-INF/versions/@ entries are kept (dependency
  -- manifest, signing material and module descriptors are skipped,
  -- mirroring @JarAsm@).
  , ejsNativeDir :: !(Maybe FilePath)
  -- ^ Optional native inputs: a top-level @native.json@ maps to
  -- @META-INF/ghcjvm/native.json@ and every other file maps under
  -- @NATIVE/@ (the @NativeAssets@ contract).
  , ejsLicensesDir :: !(Maybe FilePath)
  -- ^ Optional license inputs: every file maps under
  -- @META-INF/ghcjvm/licenses/@ preserving its relative path.
  } deriving (Show, Eq)

-- | The launcher class pinned as @Main-Class@ (mirrors
-- @JarAsm.MAIN_CLASS@).
jarMainClass :: String
jarMainClass = "ghcjvm.rts.JarMain"

-- | Manifest extras (mirrors @JarAsm@: native access without re-exec
-- and multi-release activation for the @bcprov@ versioned classes).
manifestExtras :: [(String, String)]
manifestExtras =
  [ ("Enable-Native-Access", "ALL-UNNAMED")
  , ("Multi-Release", "true")
  ]

refuse :: String -> Either String a
refuse msg = Left ("executable jar: " ++ msg)

-- | Read a whole file, trapping @IOException@ into 'Left'.
readInputFile :: FilePath -> IO (Either String BS.ByteString)
readInputFile path = do
  result <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case result of
    Left err -> return (refuse ("cannot read " ++ path ++ ": " ++ show err))
    Right bytes -> return (Right bytes)

-- | Recursively list regular files under a directory as
-- @(unix-relative-path, bytes)@ rows in ascending path order.
walkDir :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
walkDir root rel = do
  let dir = if null rel then root else root </> rel
  namesResult <- try (listDirectory dir) :: IO (Either IOException [FilePath])
  case namesResult of
    Left err -> return (refuse ("cannot list " ++ dir ++ ": " ++ show err))
    Right names -> go (sort names)
  where
    go [] = return (Right [])
    go (name : rest) = do
      let relPath = if null rel then name else rel </> name
          full = root </> relPath
      isDir <- doesDirectoryExist full
      isFile <- doesFileExist full
      restRows <- go rest
      case (isDir, isFile, restRows) of
        (True, _, Right rows) -> do
          sub <- walkDir root relPath
          case sub of
            Left why -> return (Left why)
            Right subRows -> return (Right (subRows ++ rows))
        (False, True, Right rows) -> do
          content <- readInputFile full
          case content of
            Left why -> return (Left why)
            Right bytes -> return (Right ((toUnix relPath, bytes) : rows))
        (_, _, Left why) -> return (Left why)
        _ -> return (refuse ("not a regular file: " ++ full))
    toUnix = map (\c -> if c == '\\' then '/' else c)

-- | Stored raw entries for freshly read bytes.
storedRaws :: [(FilePath, BS.ByteString)] -> [ZipEntryRaw]
storedRaws rows =
  [ ZipEntryRaw path 0 (crc32 bytes) (fromIntegral (BS.length bytes)) bytes
  | (path, bytes) <- rows
  ]

-- | The user-envelope rows as stored entries, with the entry-envelope
-- selection and identity checks. Exactly one envelope must carry
-- 'peEntry'; its module must be 'ejsEntryModuleName' and the entry
-- identity name must be 'ejsEntrySymbol' (for example @"Main"@ and
-- @"main"@, the real @:Main.main@ identity the launcher enforces).
envelopeRaws :: ExecutableJarSpec -> Either String [ZipEntryRaw]
envelopeRaws spec = do
  let envs = ejsEnvelopes spec
  case [env | env <- envs, isEntry env] of
    [] -> refuse "no entry-carrying envelope"
    [_] -> Right ()
    _ -> refuse "more than one entry-carrying envelope"
  rows <- concat <$> mapM packageEnvelopeRow envs
  Right (storedRaws rows)
  where
    isEntry env = case peEntry env of
      Nothing -> False
      Just _ -> True
    packageEnvelopeRow env = case packageEnvelope env of
      Left why -> refuse ("envelope " ++ peModule env ++ " refused: " ++ why)
      Right rows -> case peEntry env of
        Nothing -> Right rows
        Just (declMod, entryId, _) -> do
          case LM.identName entryId == ejsEntrySymbol spec
            && peModule env == ejsEntryModuleName spec
            && declMod == ejsEntryModuleName spec of
            True -> Right rows
            False -> refuse ("entry envelope selects " ++ peModule env ++ "/"
              ++ LM.identName entryId ++ ", want "
              ++ ejsEntryModuleName spec ++ "/" ++ ejsEntrySymbol spec)

-- | Boot-archive entries, kept as stored except the manifest the
-- assembled manifest replaces.
bootRaws :: BS.ByteString -> Either String [ZipEntryRaw]
bootRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> refuse ("boot archive unreadable: " ++ why)
    Right parsed -> Right parsed
  case entries of
    [] -> refuse "boot archive contributes no entries"
    _ -> Right [entry | entry <- entries, zerPath entry /= "META-INF/MANIFEST.MF"]

-- | Dependency entries: @org/bouncycastle/@ classes plus multi-release
-- @META-INF/versions/@ classes. The dependency manifest, signing
-- material and module descriptors are skipped, mirroring @JarAsm@.
depRaws :: BS.ByteString -> Either String [ZipEntryRaw]
depRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> refuse ("dependency jar unreadable: " ++ why)
    Right parsed -> Right parsed
  let kept =
        [ entry
        | entry <- entries
        , let path = zerPath entry
        , "org/bouncycastle/" `isPrefixOf` path
            || "META-INF/versions/" `isPrefixOf` path
        ]
  case kept of
    [] -> refuse "dependency jar contributes no classes"
    _ -> Right kept

-- | Native inputs: a top-level @native.json@ maps to
-- @META-INF/ghcjvm/native.json@, every other file maps under @NATIVE/@.
nativeRaws :: Maybe FilePath -> IO (Either String [ZipEntryRaw])
nativeRaws Nothing = return (Right [])
nativeRaws (Just dir) = do
  exists <- doesDirectoryExist dir
  if not exists
    then return (refuse ("native dir is missing: " ++ dir))
    else do
      rowsResult <- walkDir dir ""
      case rowsResult of
        Left why -> return (Left why)
        Right [] -> return (refuse ("native dir is present but empty: " ++ dir))
        Right rows -> return (Right (storedRaws (map mapNative rows)))
  where
    mapNative (path, bytes)
      | path == "native.json" = ("META-INF/ghcjvm/native.json", bytes)
      | otherwise = ("NATIVE/" ++ path, bytes)

-- | License inputs: every file maps under
-- @META-INF/ghcjvm/licenses/@.
licenseRaws :: Maybe FilePath -> IO (Either String [ZipEntryRaw])
licenseRaws Nothing = return (Right [])
licenseRaws (Just dir) = do
  exists <- doesDirectoryExist dir
  if not exists
    then return (refuse ("licenses dir is missing: " ++ dir))
    else do
      rowsResult <- walkDir dir ""
      case rowsResult of
        Left why -> return (Left why)
        Right [] -> return (refuse ("licenses dir is present but empty: " ++ dir))
        Right rows -> return (Right (storedRaws
          [("META-INF/ghcjvm/licenses/" ++ path, bytes) | (path, bytes) <- rows]))

-- | RTS classes as stored entries; at least one @.class@ is required.
rtsRaws :: FilePath -> IO (Either String [ZipEntryRaw])
rtsRaws dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then return (refuse ("rts dir is missing: " ++ dir))
    else do
      rowsResult <- walkDir dir ""
      case rowsResult of
        Left why -> return (Left why)
        Right rows -> case [path | (path, _) <- rows, ".class" `isSuffixOf` path] of
          [] -> return (refuse ("rts dir contributes no classes: " ++ dir))
          _ -> return (Right (storedRaws rows))
  where
    isSuffixOf suffix path = reverse suffix `isPrefixOf` reverse path

-- | Assemble the archive bytes. Every input is ordinary file data;
-- no @java@, @jar@, @javac@, Python or JVM process is invoked.
assembleExecutableJarBytes :: ExecutableJarSpec -> IO (Either String BS.ByteString)
assembleExecutableJarBytes spec = do
  bootBytes <- readInputFile (ejsBootArchiveJar spec)
  depBytes <- readInputFile (ejsBcprovJar spec)
  rts <- rtsRaws (ejsRtsClassesDir spec)
  native <- nativeRaws (ejsNativeDir spec)
  licenses <- licenseRaws (ejsLicensesDir spec)
  return $ do
    boot <- bootBytes >>= bootRaws
    dep <- depBytes >>= depRaws
    user <- envelopeRaws spec
    rtsEntries <- rts
    nativeEntries <- native
    licenseEntries <- licenses
    let combined = user ++ boot ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
        paths = map zerPath combined
    case length paths - Set.size (Set.fromList paths) of
      0 -> Right ()
      _ -> refuse "duplicate zip entry across assembly sources"
    case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
      Left why -> refuse why
      Right bytes -> Right bytes

-- | Assemble the archive and write it to @outJar@, creating parent
-- directories as needed.
assembleExecutableJar :: ExecutableJarSpec -> FilePath -> IO (Either String ())
assembleExecutableJar spec outJar = do
  bytes <- assembleExecutableJarBytes spec
  case bytes of
    Left why -> return (Left why)
    Right content -> do
      mkResult <- try (createDirectoryIfMissing True (takeDirectory outJar))
        :: IO (Either IOException ())
      case mkResult of
        Left err -> return (refuse ("cannot create output dir: " ++ show err))
        Right _ -> do
          writeResult <- try (BS.writeFile outJar content) :: IO (Either IOException ())
          case writeResult of
            Left err -> return (refuse ("cannot write " ++ outJar ++ ": " ++ show err))
            Right _ -> return (Right ())
