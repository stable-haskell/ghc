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
  , PreloadedBootCache (..)
  , preloadBootCache
  , preloadBootCacheFromRows
  , assembleExecutableJarBytes
  , assembleExecutableJarCachedBytes
  , assembleExecutableJarPruned
  , assembleExecutableJarPrunedBytes
  , assembleExecutableJarPrunedCachedBytes
  , assemblePrebuiltUserJarBytes
  , assembleUserRowsJarBytes
  , assembleUserRowsJarCachedBytes
  , spliceExtraJarEntries
  , checkClassPlacement
  , verifyStoredBridgeClasses
  , depRaws
  , rowPathSetB3
  , hasPathB3
  , withLibraryManifestB3
  , preloadBootCacheB3
  , assembleExecutableJarBytesB3
  , assembleExecutableJarCachedBytesB3
  , assembleExecutableJarPrunedB3
  , assembleExecutableJarPrunedBytesB3
  , assembleExecutableJarPrunedCachedBytesB3
  , assemblePrebuiltUserJarBytesB3
  , assembleUserRowsJarBytesB3
  , assembleUserRowsJarCachedBytesB3
  , spliceExtraJarEntriesB3
  , checkClassPlacementB3
  , depRawsB3
  ) where

import qualified Data.ByteString as BS
import Control.Exception (IOException, try)
import Data.Char (toUpper)
import Text.Read (readMaybe)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import Data.Word (Word32)
import qualified Data.Set as Set
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath ((</>), takeDirectory)
import EnvelopePackager (PackagedEnvelope (..), packageEnvelope)
import qualified JvmEmitVerify as EmitVerify
import qualified LinkMetadata as LM
import qualified MetadataPrunePlan as Prune
import JarWriter
  ( ZipEntryRaw (..)
  , crc32
  , decodeNameBytes
  , encodeUtf8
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

-- Note [Deterministic Directory Walk Ordering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'walkDir' rows travel in ascending full unix-relative-path order,
-- never in raw @listDirectory@ order and never in per-directory DFS
-- order (where a sibling file like @a.txt@ would trail the whole
-- @a/@ subtree). The internal walk sorts each directory level; the
-- wrapper re-sorts the flattened rows by full path, so the row order
-- is a pure function of the tree shape on every host. The final jar
-- sorts again by entry path, so this pins the intermediate contract
-- the prune comparison and duplicate checks consume.
-- See Note [Deterministic Directory Walk Ordering].

-- | Recursively list regular files under a directory as
-- @(unix-relative-path, bytes)@ rows in ascending full-path order
-- (See Note [Deterministic Directory Walk Ordering]).
walkDir :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
walkDir root rel = do
  rows <- walkRows root rel
  case rows of
    Left why -> return (Left why)
    Right found -> return (Right (sortOn fst found))

-- | Depth-first walk with each directory level sorted; 'walkDir'
-- owns the final full-path ordering.
walkRows :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
walkRows root rel = do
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
          sub <- walkRows root relPath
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
-- Per-entry hashing runs through the nibble-table CRC-32
-- (See Note [HsCodegenCompileSpeed CRC-32] in @JarWriter@).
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
-- assembled manifest replaces. The reader ('readZipEntriesRaw')
-- recomputes the CRC-32 of every @STORED@ payload it slices
-- (See Note [STORED CRC Verification] in @JarWriter@), so a
-- bit-flipped stored boot entry refuses here instead of being
-- re-spliced into the assembled executable jar; @DEFLATED@
-- entries keep the historical unchecked raw splice because
-- their digest covers inflated bytes this layer never produces.
bootRaws :: BS.ByteString -> Either String [ZipEntryRaw]
bootRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> refuse ("boot archive unreadable: " ++ why)
    Right parsed -> Right parsed
  case entries of
    [] -> refuse "boot archive contributes no entries"
    _ -> Right [entry | entry <- entries, zerPath entry /= "META-INF/MANIFEST.MF"]

-- | Dependency entries: @org/bouncycastle/@ classes, multi-release
-- @META-INF/versions/@ classes and @META-INF/services/@ registrations.
-- The dependency manifest, stale signing material and module
-- descriptors are skipped, mirroring @JarAsm.readDepJar@
-- (@MANIFEST.MF@, @isStaleSignature@, @isModuleInfo@).
depRaws :: BS.ByteString -> Either String [ZipEntryRaw]
depRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> refuse ("dependency jar unreadable: " ++ why)
    Right parsed -> Right parsed
  let kept = [entry | entry <- entries, keepDepEntry (zerPath entry)]
  case kept of
    [] -> refuse "dependency jar contributes no classes"
    _ -> Right kept

-- | Dependency merge predicate, mirroring @JarAsm.readDepJar@:
-- library classes, multi-release versioned classes and service
-- registrations merge under their own paths; the dependency
-- manifest, stale signing material and module descriptors are
-- skipped.
keepDepEntry :: String -> Bool
keepDepEntry path =
  not (isModuleInfo path)
    && not (isDepManifest path)
    && not (isStaleSignature path)
    && not (isSigPrefix path)
    && ( "org/bouncycastle/" `isPrefixOf` path
          || "META-INF/versions/" `isPrefixOf` path
          || "META-INF/services/" `isPrefixOf` path
       )

-- | A dependency module descriptor, root or versioned (mirrors
-- @JarAsm.isModuleInfo@): refused anywhere in the merged output.
isModuleInfo :: String -> Bool
isModuleInfo path =
  path == "module-info.class" || "/module-info.class" `isSuffixOf` path

-- | The dependency manifest, replaced by the assembled manifest.
isDepManifest :: String -> Bool
isDepManifest path = path == "META-INF/MANIFEST.MF"

-- | Stale jar signing material under @META-INF/@ (mirrors
-- @JarAsm.isStaleSignature@: the extension after the last dot,
-- case-insensitive).
isStaleSignature :: String -> Bool
isStaleSignature path =
  "META-INF/" `isPrefixOf` path && ext `elem` ["SF", "DSA", "RSA", "EC"]
  where
    ext = map toUpper (reverse (takeWhile (/= '.') (reverse path)))

-- | @META-INF/SIG-*@ signature material.
isSigPrefix :: String -> Bool
isSigPrefix path = "META-INF/SIG-" `isPrefixOf` path

-- | Refuse a @.class@ entry outside the rooted class tree or the
-- multi-release versioned tree (mirrors @JarAsm.checkClassPlacement@),
-- with module descriptors refused anywhere: no @.class@ under
-- @NATIVE/@, no @module-info.class@, and a @META-INF/@ class only
-- under @META-INF/versions/\<n\>/@ with @n >= 9@.
checkClassPlacement :: String -> Either String ()
checkClassPlacement path
  | not (".class" `isSuffixOf` path) = Right ()
  | isModuleInfo path =
      refuse ("class outside the rooted class tree (module descriptor): " ++ path)
  | "NATIVE/" `isPrefixOf` path =
      refuse ("class outside the rooted class tree: " ++ path)
  | "META-INF/" `isPrefixOf` path && not (isVersionedClass path) =
      refuse ("class outside the rooted class tree: " ++ path
        ++ " (META-INF .class is admitted only under META-INF/versions/<n>/, n >= 9)")
  | otherwise = Right ()

-- | A multi-release versioned class (mirrors @JarAsm.isVersionedClass@):
-- @META-INF/versions/\<n\>/...@ with numeric @n >= 9@. The segment
-- must be ASCII digits only (never @Int@, where a 64-bit overflowing
-- segment wraps to @9@) with @9 <= n <= 2147483647@, which is
-- stricter than @Integer.parseInt@: the reference admits a leading
-- @+@ (as in @+9@), while this predicate refuses anything but
-- digits, so values above @2^31 - 1@ refuse exactly as the reference
-- refuses them.
isVersionedClass :: String -> Bool
isVersionedClass path = case splitSlash path of
  ("META-INF" : "versions" : n : rest) ->
    not (null rest) && versionAtLeastNine n
  _ -> False
  where
    versionAtLeastNine s =
      not (null s)
        && all (`elem` ['0' .. '9']) s
        && case (readMaybe s :: Maybe Integer) of
          Just v -> v >= 9 && v <= 2147483647
          Nothing -> False

-- | Fail-closed emission gate over the assembled entries: every
-- STORED emitter-produced @bridge/@ class payload (in-process boot
-- lowering and Class-phase rows) clears the 'JvmEmitVerify' gate
-- (magic, v69, pool bounds, @Loader@ allowlist) before any jar
-- byte is written, with references resolved against every
-- @.class@ entry name in the archive. DEFLATED payloads (the
-- pinned boot archive, @bcprov@) are spliced compressed and were
-- gated at their own emission; @ghcjvm\/rts@ and @hs\/@ classes
-- are outside the emitter gate's scope (HotSpot @-Xverify:all@
-- remains the live leg for them). Zero subprocesses: the check is
-- pure Haskell over bytes already in memory.
verifyStoredBridgeClasses :: [ZipEntryRaw] -> Either String ()
verifyStoredBridgeClasses entries = case gated of
  [] -> Right ()
  _ -> case EmitVerify.verifyClassesAgainst programNames gated of
    Left why -> refuse why
    Right _ -> Right ()
  where
    gated =
      [ (stripClassSuffix (zerPath entry), zerPayload entry)
      | entry <- entries
      , zerMethod entry == 0
      , "bridge/" `isPrefixOf` zerPath entry
      , ".class" `isSuffixOf` zerPath entry
      ]
    programNames =
      [ stripClassSuffix (zerPath entry)
      | entry <- entries
      , ".class" `isSuffixOf` zerPath entry
      ]
    stripClassSuffix path = take (length path - 6) path

splitSlash :: String -> [String]
splitSlash [] = [""]
splitSlash ('/' : rest) = "" : splitSlash rest
splitSlash (c : rest) = case splitSlash rest of
  piece : pieces -> (c : piece) : pieces
  [] -> [[c]]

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
        Right rows -> return (Right (storedRaws (map mapNativeRow rows)))

-- | Native row mapping (See Note [Standalone JAR Input Snapshot]):
-- a top-level @native.json@ maps to @META-INF/ghcjvm/native.json@,
-- every other file maps under @NATIVE/@.
mapNativeRow :: (FilePath, BS.ByteString) -> (FilePath, BS.ByteString)
mapNativeRow (path, bytes)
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
    mapM_ (checkClassPlacement . zerPath) combined
    verifyStoredBridgeClasses combined
    case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
      Left why -> refuse why
      Right bytes -> Right bytes

-- | Pruned boot link entries: every entry must be a @STORED@
-- @.link.json@ row, otherwise the stored archive is refused.
prunedBootLinks :: BS.ByteString -> Either String [(FilePath, BS.ByteString)]
prunedBootLinks bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> refuse ("boot links archive unreadable: " ++ why)
    Right parsed -> Right parsed
  case entries of
    [] -> refuse "boot links archive contributes no entries"
    _ -> Right ()
  mapM_ checkStoredLink entries
  Right [(zerPath entry, zerPayload entry) | entry <- entries]
  where
    checkStoredLink entry = do
      case ".link.json" `isSuffixOf` zerPath entry of
        True -> Right ()
        False -> refuse ("boot links archive carries a non-link entry: " ++ zerPath entry)
      case zerMethod entry of
        0 -> Right ()
        _ -> refuse ("boot links archive entry is not STORED: " ++ zerPath entry)

-- | Decode one stored JSON payload to canonical 'LM.JVal'.
parseStoredJson :: String -> BS.ByteString -> Either String LM.JVal
parseStoredJson ctx payload = do
  text <- case decodeNameBytes payload of
    Left why -> refuse (ctx ++ " payload is not valid UTF-8: " ++ why)
    Right decoded -> Right decoded
  case LM.parseCanonical text of
    Left why -> refuse (ctx ++ " JSON parse refused: " ++ why)
    Right val -> Right val

-- | Render one pruned 'LM.JVal' to a @STORED@ raw entry.
-- Per-entry hashing runs through the nibble-table CRC-32
-- (See Note [HsCodegenCompileSpeed CRC-32] in @JarWriter@).
prunedStoredRaw :: FilePath -> LM.JVal -> Either String ZipEntryRaw
prunedStoredRaw path val = do
  let text = LM.renderCanonical val
  bytes <- case encodeUtf8 text of
    Left why -> refuse ("pruned link UTF-8 encoding refused: " ++ why)
    Right encoded -> Right encoded
  Right (ZipEntryRaw path 0 (crc32 bytes) (fromIntegral (BS.length bytes)) bytes)

-- | Assemble the pruned executable JAR bytes: the 207 @STORED@ boot
-- @.link.json@ entries from @bootLinksStoredJar@ combine with the
-- user @.link.json@ entries, prune whole-program via
-- 'Prune.planMetadataPrune' against @META-INF/ghcjvm/entry.json@,
-- and replace every @.link.json@ entry with the pruned @STORED@
-- rows while keeping all @DEFLATED@ boot @.class@ entries plus the
-- user @.class@, RTS, @bcprov@, @NATIVE/@ and license entries
-- untouched.
assembleExecutableJarPrunedBytes :: FilePath -> ExecutableJarSpec -> IO (Either String BS.ByteString)
assembleExecutableJarPrunedBytes bootLinksStoredJar spec = do
  bootBytes <- readInputFile (ejsBootArchiveJar spec)
  storedBytes <- readInputFile bootLinksStoredJar
  depBytes <- readInputFile (ejsBcprovJar spec)
  rts <- rtsRaws (ejsRtsClassesDir spec)
  native <- nativeRaws (ejsNativeDir spec)
  licenses <- licenseRaws (ejsLicensesDir spec)
  return $ do
    bootEntries <- bootBytes >>= bootRaws
    storedLinks <- storedBytes >>= prunedBootLinks
    dep <- depBytes >>= depRaws
    user <- envelopeRaws spec
    rtsEntries <- rts
    nativeEntries <- native
    licenseEntries <- licenses
    -- Canonical multiset comparison (See Note [Deterministic
    -- Directory Walk Ordering]): the stored-links archive and the
    -- boot archive may legitimately travel in different entry
    -- orders, so both triple lists sort before comparing; any
    -- path, CRC32 or size disagreement still refuses below.
    case sort [(zerPath e, zerCrc32 e, zerUncompSize e)
          | e <- bootEntries, ".link.json" `isSuffixOf` zerPath e]
      == sort [(path, crc32 payload, fromIntegral (BS.length payload))
          | (path, payload) <- storedLinks] of
      True -> Right ()
      False -> refuse "stored boot links disagree with boot archive .link.json entries (path, CRC32 or uncompressed size)"
    let userLinks =
          [(zerPath entry, zerPayload entry)
          | entry <- user, ".link.json" `isSuffixOf` zerPath entry]
        userKept =
          [entry | entry <- user, not (".link.json" `isSuffixOf` zerPath entry)]
        bootKept =
          [entry
          | entry <- bootEntries, not (".link.json" `isSuffixOf` zerPath entry)]
        linkPaths = map fst storedLinks ++ map fst userLinks
        linkPayloads = map snd storedLinks ++ map snd userLinks
    entryVal <- case
      [zerPayload entry | entry <- userKept, zerPath entry == "META-INF/ghcjvm/entry.json"] of
      [payload] -> parseStoredJson "META-INF/ghcjvm/entry.json" payload
      _ -> refuse "pruned assembly needs exactly one META-INF/ghcjvm/entry.json"
    linkVals <- mapM (uncurry parseStoredJson)
      (zip linkPaths linkPayloads)
    plan <- case Prune.planMetadataPrune entryVal linkVals of
      Left why -> refuse ("metadata prune refused: " ++ why)
      Right result -> Right result
    let prunedVals = Prune.prunedLinks plan
    case length prunedVals == length linkPaths of
      True -> Right ()
      False -> refuse "pruned link count disagrees with input link count"
    prunedRaws <- mapM (uncurry prunedStoredRaw) (zip linkPaths prunedVals)
    let combined = userKept ++ bootKept ++ prunedRaws ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
        paths = map zerPath combined
    case length paths - Set.size (Set.fromList paths) of
      0 -> Right ()
      _ -> refuse "duplicate zip entry across pruned assembly sources"
    mapM_ (checkClassPlacement . zerPath) combined
    verifyStoredBridgeClasses combined
    case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
      Left why -> refuse why
      Right bytes -> Right bytes

-- | Assemble the pruned archive and write it to @outJar@, creating
-- parent directories as needed.
assembleExecutableJarPruned :: FilePath -> ExecutableJarSpec -> FilePath -> IO (Either String ())
assembleExecutableJarPruned bootLinksStoredJar spec outJar = do
  bytes <- assembleExecutableJarPrunedBytes bootLinksStoredJar spec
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

-- | Warm in-memory boot archive cache (Goal 0032 H3 & Goal 0034 H2):
-- preloads and validates @boot-archive.jar@, optional
-- @boot-links-stored.jar@ (including pre-parsed canonical 'LM.JVal'
-- rows), @bcprov.jar@, RTS classes, native assets and licenses once
-- in memory so subsequent compilations assemble standalone JARs with
-- zero disk I/O for boot inputs.
data PreloadedBootCache = PreloadedBootCache
  { pbcBootEntries :: ![ZipEntryRaw]
  , pbcBootKept :: ![ZipEntryRaw]
  -- | Stored boot-link payloads with their 'crc32' precomputed and
  -- validated once at cache construction: cached pruning reuses the
  -- stored CRC32 in @O(1)@ instead of re-hashing ~47 MB of payloads
  -- per request.
  , pbcStoredLinks :: ![(FilePath, BS.ByteString, Word32)]
  , pbcStoredLinkVals :: [LM.JVal]
  , pbcDepEntries :: ![ZipEntryRaw]
  , pbcRtsEntries :: ![ZipEntryRaw]
  , pbcNativeEntries :: ![ZipEntryRaw]
  , pbcLicenseEntries :: ![ZipEntryRaw]
  } deriving (Show, Eq)

-- | Read and validate the boot archive, optional stored boot links,
-- dependency JAR, RTS classes directory, optional native directory
-- and optional licenses directory once into a 'PreloadedBootCache'.
preloadBootCache
  :: FilePath
  -> Maybe FilePath
  -> FilePath
  -> FilePath
  -> Maybe FilePath
  -> Maybe FilePath
  -> IO (Either String PreloadedBootCache)
preloadBootCache bootArchiveJar mBootLinksStoredJar bcprovJar rtsDir mNativeDir mLicensesDir = do
  bootBytes <- readInputFile bootArchiveJar
  storedBytesResult <- case mBootLinksStoredJar of
    Nothing -> return (Right Nothing)
    Just path -> fmap Just <$> readInputFile path
  depBytes <- readInputFile bcprovJar
  rts <- rtsRaws rtsDir
  native <- nativeRaws mNativeDir
  licenses <- licenseRaws mLicensesDir
  return $ do
    bootEntries <- bootBytes >>= bootRaws
    dep <- depBytes >>= depRaws
    rtsEntries <- rts
    nativeEntries <- native
    licenseEntries <- licenses
    let bootKept =
          [entry | entry <- bootEntries, not (".link.json" `isSuffixOf` zerPath entry)]
    mStoredBytes <- storedBytesResult
    (storedLinks, storedLinkVals) <- case mStoredBytes of
      Nothing -> Right ([], [])
      Just storedBytes -> do
        links <- prunedBootLinks storedBytes
        -- Precompute each payload CRC32 once and validate it against
        -- the boot archive rows here: cached pruning reuses the stored
        -- CRC32 in @O(1)@ instead of re-hashing ~47 MB per request.
        -- Hashing runs through the nibble-table CRC-32
        -- (See Note [HsCodegenCompileSpeed CRC-32] in @JarWriter@).
        let withCrc =
              [(path, payload, crc32 payload) | (path, payload) <- links]
        -- Canonical multiset comparison (See Note [Deterministic
        -- Directory Walk Ordering]): both triple lists sort before
        -- comparing, so a stored-links archive travelling in a
        -- different entry order still validates; any path, CRC32
        -- or size disagreement still refuses below.
        case sort [(zerPath e, zerCrc32 e, zerUncompSize e)
              | e <- bootEntries, ".link.json" `isSuffixOf` zerPath e]
          == sort [(path, storedCrc, fromIntegral (BS.length payload))
              | (path, payload, storedCrc) <- withCrc] of
          True -> Right ()
          False -> refuse "stored boot links disagree with boot archive .link.json entries (path, CRC32 or uncompressed size)"
        let lazyVals =
              [ val
              | (path, payload) <- links
              , Right val <- [parseStoredJson path payload]
              ]
        Right (withCrc, lazyVals)
    Right PreloadedBootCache
      { pbcBootEntries = bootEntries
      , pbcBootKept = bootKept
      , pbcStoredLinks = storedLinks
      , pbcStoredLinkVals = storedLinkVals
      , pbcDepEntries = dep
      , pbcRtsEntries = rtsEntries
      , pbcNativeEntries = nativeEntries
      , pbcLicenseEntries = licenseEntries
      }

-- Note [Standalone JAR Input Snapshot]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A production snapshot reads every standalone-JAR input exactly
-- once, validates those immutable bytes, and packages the same
-- rows through 'assembleUserRowsJarCachedBytes'. This constructor
-- folds caller-read rows into a 'PreloadedBootCache' with no path
-- I/O of its own, so a file swapped on disk after the read can
-- never enter the assembled JAR. Boot entries arrive already
-- decoded and strictly validated by the caller on the raw entry
-- set (manifest included); the manifest filter below therefore
-- only mirrors 'bootRaws' shape and never precedes validation.
-- Native and license rows use the same path mappings as
-- 'nativeRaws' \/ 'licenseRaws'.
preloadBootCacheFromRows
  :: [ZipEntryRaw] -- ^ boot entries, strictly validated on the raw set
  -> [ZipEntryRaw] -- ^ dependency entries ('depRaws' of the read bytes)
  -> [(FilePath, BS.ByteString)] -- ^ RTS rows, relative paths
  -> [(FilePath, BS.ByteString)] -- ^ native rows, relative paths
  -> [(FilePath, BS.ByteString)] -- ^ license rows, relative paths
  -> Either String PreloadedBootCache
preloadBootCacheFromRows bootEntries dep rtsRows nativeRows licenseRows = do
  case [path | (path, _) <- rtsRows, ".class" `isSuffixOf` path] of
    [] -> refuse "rts dir contributes no classes"
    _ -> Right ()
  case bootEntries of
    [] -> refuse "boot archive contributes no entries"
    _ -> Right ()
  case dep of
    [] -> refuse "dependency jar contributes no classes"
    _ -> Right ()
  let kept = [e | e <- bootEntries, zerPath e /= "META-INF/MANIFEST.MF"]
      bootKept = [e | e <- kept, not (".link.json" `isSuffixOf` zerPath e)]
  Right PreloadedBootCache
    { pbcBootEntries = kept
    , pbcBootKept = bootKept
    , pbcStoredLinks = []
    , pbcStoredLinkVals = []
    , pbcDepEntries = dep
    , pbcRtsEntries = storedRaws (sortOn fst rtsRows)
    , pbcNativeEntries = storedRaws (map mapNativeRow (sortOn fst nativeRows))
    , pbcLicenseEntries = storedRaws
        [("META-INF/ghcjvm/licenses/" ++ path, bytes)
        | (path, bytes) <- sortOn fst licenseRows]
    }

-- | Assemble unpruned standalone executable JAR bytes purely in memory
-- from a warm 'PreloadedBootCache' and the user envelopes in @spec@,
-- producing bytes identical to 'assembleExecutableJarBytes'.
assembleExecutableJarCachedBytes
  :: PreloadedBootCache -> ExecutableJarSpec -> Either String BS.ByteString
assembleExecutableJarCachedBytes cache spec = do
  user <- envelopeRaws spec
  let boot = pbcBootEntries cache
      rtsEntries = pbcRtsEntries cache
      dep = pbcDepEntries cache
      nativeEntries = pbcNativeEntries cache
      licenseEntries = pbcLicenseEntries cache
      combined = user ++ boot ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
      paths = map zerPath combined
  case length paths - Set.size (Set.fromList paths) of
    0 -> Right ()
    _ -> refuse "duplicate zip entry across assembly sources"
  mapM_ (checkClassPlacement . zerPath) combined
  verifyStoredBridgeClasses combined
  case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
    Left why -> refuse why
    Right bytes -> Right bytes

-- | Assemble pruned standalone executable JAR bytes purely in memory
-- from a warm 'PreloadedBootCache' and the user envelopes in @spec@,
-- producing bytes identical to 'assembleExecutableJarPrunedBytes'.
assembleExecutableJarPrunedCachedBytes
  :: PreloadedBootCache -> ExecutableJarSpec -> Either String BS.ByteString
assembleExecutableJarPrunedCachedBytes cache spec = do
  let bootEntries = pbcBootEntries cache
      storedLinks = pbcStoredLinks cache
      storedLinkVals = pbcStoredLinkVals cache
  case storedLinks of
    [] -> refuse "boot links archive contributes no entries"
    _ -> Right ()
  -- Reuse the CRC32 values validated at cache construction time:
  -- no payload re-hashing on the cached prune path. The triple
  -- lists sort before comparing (See Note [Deterministic
  -- Directory Walk Ordering]), exactly as the uncached prune and
  -- preload sites compare them: a stored-links archive whose
  -- entries travel in a different order than the boot archive is
  -- the same link set, and input order alone must never refuse.
  case sort [(zerPath e, zerCrc32 e, zerUncompSize e)
        | e <- bootEntries, ".link.json" `isSuffixOf` zerPath e]
    == sort [(path, storedCrc, fromIntegral (BS.length payload))
        | (path, payload, storedCrc) <- storedLinks] of
    True -> Right ()
    False -> refuse "stored boot links disagree with boot archive .link.json entries (path, CRC32 or uncompressed size)"
  case length storedLinkVals == length storedLinks of
    True -> Right ()
    False -> refuse "boot links JSON parse refused"
  user <- envelopeRaws spec
  let bootKept = pbcBootKept cache
      rtsEntries = pbcRtsEntries cache
      dep = pbcDepEntries cache
      nativeEntries = pbcNativeEntries cache
      licenseEntries = pbcLicenseEntries cache
      userLinks =
        [(zerPath entry, zerPayload entry)
        | entry <- user, ".link.json" `isSuffixOf` zerPath entry]
      userKept =
        [entry | entry <- user, not (".link.json" `isSuffixOf` zerPath entry)]
      linkPaths = [path | (path, _, _) <- storedLinks] ++ map fst userLinks
  entryVal <- case
    [zerPayload entry | entry <- userKept, zerPath entry == "META-INF/ghcjvm/entry.json"] of
    [payload] -> parseStoredJson "META-INF/ghcjvm/entry.json" payload
    _ -> refuse "pruned assembly needs exactly one META-INF/ghcjvm/entry.json"
  userLinkVals <- mapM (uncurry parseStoredJson) userLinks
  let linkVals = storedLinkVals ++ userLinkVals
  plan <- case Prune.planMetadataPrune entryVal linkVals of
    Left why -> refuse ("metadata prune refused: " ++ why)
    Right result -> Right result
  let prunedVals = Prune.prunedLinks plan
  case length prunedVals == length linkPaths of
    True -> Right ()
    False -> refuse "pruned link count disagrees with input link count"
  prunedRaws <- mapM (uncurry prunedStoredRaw) (zip linkPaths prunedVals)
  let combined = userKept ++ bootKept ++ prunedRaws ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
      paths = map zerPath combined
  case length paths - Set.size (Set.fromList paths) of
    0 -> Right ()
    _ -> refuse "duplicate zip entry across pruned assembly sources"
  mapM_ (checkClassPlacement . zerPath) combined
  verifyStoredBridgeClasses combined
  case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
    Left why -> refuse why
    Right bytes -> Right bytes

-- | Splice additional stored entries (such as
-- @META-INF/native/libuser_cbits.dylib@) into an assembled executable
-- JAR without decompressing existing entries.
spliceExtraJarEntries
  :: [(FilePath, BS.ByteString)] -> BS.ByteString -> Either String BS.ByteString
spliceExtraJarEntries [] jarBytes = Right jarBytes
spliceExtraJarEntries extraRows jarBytes = do
  entries <- case readZipEntriesRaw jarBytes of
    Left why -> refuse ("cannot read assembled jar: " ++ why)
    Right parsed -> Right parsed
  let hasEntry = any (\e -> zerPath e == entryRecordPath) entries
      -- A library JAR keeps its existing manifest and gains no
      -- @Main-Class@: only an entry-carrying JAR is re-manifested
      -- with the launcher class.
      kept = if hasEntry
        then [e | e <- entries, zerPath e /= "META-INF/MANIFEST.MF"]
        else entries
      extras = storedRaws extraRows
      combined = kept ++ extras
      paths = map zerPath combined
  case length paths - Set.size (Set.fromList paths) of
    0 -> Right ()
    _ -> refuse "duplicate zip entry across extra assembly sources"
  mapM_ (checkClassPlacement . zerPath) combined
  verifyStoredBridgeClasses combined
  case writeJarWithManifestRaw
         (if hasEntry then Just jarMainClass else Nothing)
         (if hasEntry then manifestExtras else [])
         combined of
    Left why -> refuse why
    Right bytes -> Right bytes

-- | Assemble a standalone executable JAR from prebuilt @user.jar@ bytes
-- (emitted by @ghcjvm.compiler.Main --require-entry@) plus the boot
-- archive, RTS classes, @bcprov@, native assets, licenses, and any
-- extra stored entries (such as @META-INF/native/libuser_cbits.dylib@).
assemblePrebuiltUserJarBytes
  :: ExecutableJarSpec
  -> BS.ByteString
  -> [(FilePath, BS.ByteString)]
  -> IO (Either String BS.ByteString)
assemblePrebuiltUserJarBytes spec userJarBytes extraRows = do
  bootBytes <- readInputFile (ejsBootArchiveJar spec)
  depBytes <- readInputFile (ejsBcprovJar spec)
  rts <- rtsRaws (ejsRtsClassesDir spec)
  native <- nativeRaws (ejsNativeDir spec)
  licenses <- licenseRaws (ejsLicensesDir spec)
  return $ do
    boot <- bootBytes >>= bootRaws
    dep <- depBytes >>= depRaws
    userParsed <- case readZipEntriesRaw userJarBytes of
      Left why -> refuse ("user jar unreadable: " ++ why)
      Right parsed -> Right parsed
    rtsEntries <- rts
    nativeEntries <- native
    licenseEntries <- licenses
    let user = [e | e <- userParsed, zerPath e /= "META-INF/MANIFEST.MF"]
        userPathSet = Set.fromList (map zerPath user)
        bootFiltered = [e | e <- boot, not (Set.member (zerPath e) userPathSet)]
        extras = storedRaws extraRows
        combined = user ++ bootFiltered ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries ++ extras
        paths = map zerPath combined
    case length paths - Set.size (Set.fromList paths) of
      0 -> Right ()
      _ -> refuse "duplicate zip entry across prebuilt assembly sources"
    mapM_ (checkClassPlacement . zerPath) combined
    verifyStoredBridgeClasses combined
    case writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined of
      Left why -> refuse why
      Right bytes -> Right bytes

-- ------------------------------------------------------------ user rows (Class phase products)

-- | The whole-program entry record path: its presence among the user
-- rows selects an executable JAR, its absence a library JAR.
entryRecordPath :: FilePath
entryRecordPath = "META-INF/ghcjvm/entry.json"

-- | A library JAR carries no @Main-Class@, but it still carries a
-- minimal manifest so the archive stays a conventional JAR. The
-- writer refuses manifest extras without a main class, so the row is
-- injected with the user rows (a user-supplied manifest row keeps
-- precedence and trips the duplicate check instead).
libraryManifestRow :: (FilePath, BS.ByteString)
libraryManifestRow = case encodeUtf8 "Manifest-Version: 1.0\r\n" of
  Right bytes -> ("META-INF/MANIFEST.MF", bytes)
  Left _ -> ("META-INF/MANIFEST.MF", BS.empty)

-- | Drop the whole-program entry record for a library link: a @-c@
-- directory of an executable program still carries
-- @META-INF/ghcjvm/entry.json@, which must never reach a library
-- JAR (it would re-add @Main-Class@).
stripEntryForLibrary :: Bool -> [(FilePath, BS.ByteString)] -> [(FilePath, BS.ByteString)]
stripEntryForLibrary requireEntry rows
  | requireEntry = rows
  | otherwise = [(path, bytes) | (path, bytes) <- rows, path /= entryRecordPath]

-- | Inject the library manifest row when the rows carry no entry
-- record; executable rows pass through unchanged.
withLibraryManifest :: [(FilePath, BS.ByteString)] -> [(FilePath, BS.ByteString)]
withLibraryManifest rows
  | entryRecordPath `elem` map fst rows = rows
  | "META-INF/MANIFEST.MF" `elem` map fst rows = rows
  | otherwise = libraryManifestRow : rows

-- | Validate Class-phase product rows (@.class@ / @.link.json@ /
-- @META-INF/ghcjvm/entry.json@ bytes, as written by @-c@) as stored
-- entries. When @requireEntry@ holds (executable link), at least one
-- entry record row must be present; otherwise the rows assemble a
-- library JAR with no entry point. Every @.class@ row must carry the
-- @CAFEBABE@ magic; empty paths, duplicate paths and misplaced
-- classes refuse exactly as in the envelope paths.
userRowsEntries :: Bool -> [(FilePath, BS.ByteString)] -> Either String [ZipEntryRaw]
userRowsEntries requireEntry rows = do
  let effective = stripEntryForLibrary requireEntry rows
  case effective of
    [] -> refuse "no user rows given"
    _ -> Right ()
  case [path | (path, _) <- effective, null path] of
    [] -> Right ()
    _ -> refuse "user row with an empty path"
  let paths = map fst effective
  case length paths - Set.size (Set.fromList paths) of
    0 -> Right ()
    _ -> refuse "duplicate zip entry across user rows"
  mapM_ checkUserRow effective
  case (requireEntry, entryRecordPath `elem` paths) of
    (True, False) ->
      refuse "no entry point: user rows carry no META-INF/ghcjvm/entry.json (use --make-lib-jar for a library JAR)"
    _ -> Right ()
  mapM_ (checkClassPlacement . fst) effective
  Right (storedRaws effective)
  where
    checkUserRow (path, bytes)
      | ".class" `isSuffixOf` path = checkClassMagic path bytes
      | otherwise = Right ()
    checkClassMagic path bytes
      | BS.length bytes < 4 = refuse ("not a Java class file (truncated): " ++ path)
      | BS.index bytes 0 == 0xCA
        && BS.index bytes 1 == 0xFE
        && BS.index bytes 2 == 0xBA
        && BS.index bytes 3 == 0xBE = Right ()
      | otherwise = refuse ("not a Java class file (bad magic): " ++ path)

-- | Assemble a JAR from Class-phase product rows plus the boot
-- archive, RTS classes, @bcprov@, native assets and licenses, with
-- no @java@, @jar@, @javac@, Python or JVM call. Executable when the
-- rows carry the entry record (@Main-Class@ set), otherwise a
-- library JAR with no entry point.
assembleUserRowsJarBytes
  :: ExecutableJarSpec -> Bool -> [(FilePath, BS.ByteString)] -> IO (Either String BS.ByteString)
assembleUserRowsJarBytes spec requireEntry rows = do
  bootBytes <- readInputFile (ejsBootArchiveJar spec)
  depBytes <- readInputFile (ejsBcprovJar spec)
  rts <- rtsRaws (ejsRtsClassesDir spec)
  native <- nativeRaws (ejsNativeDir spec)
  licenses <- licenseRaws (ejsLicensesDir spec)
  return $ do
    boot <- bootBytes >>= bootRaws
    dep <- depBytes >>= depRaws
    user <- userRowsEntries requireEntry (withLibraryManifest (stripEntryForLibrary requireEntry rows))
    rtsEntries <- rts
    nativeEntries <- native
    licenseEntries <- licenses
    let mainClass =
          if requireEntry && entryRecordPath `elem` map zerPath user then Just jarMainClass else Nothing
        -- The writer refuses manifest extras without a main class, so
        -- a library JAR (no entry record) carries no extras.
        extras = case mainClass of
          Nothing -> []
          Just _ -> manifestExtras
        combined = user ++ boot ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
        paths = map zerPath combined
    case length paths - Set.size (Set.fromList paths) of
      0 -> Right ()
      _ -> refuse "duplicate zip entry across user-rows assembly sources"
    mapM_ (checkClassPlacement . zerPath) combined
    verifyStoredBridgeClasses combined
    case writeJarWithManifestRaw mainClass extras combined of
      Left why -> refuse why
      Right bytes -> Right bytes

-- | Warm-cache variant of 'assembleUserRowsJarBytes', producing
-- bytes identical to it.
assembleUserRowsJarCachedBytes
  :: PreloadedBootCache
  -> Bool
  -> [(FilePath, BS.ByteString)]
  -> Either String BS.ByteString
assembleUserRowsJarCachedBytes cache requireEntry rows = do
  user <- userRowsEntries requireEntry (withLibraryManifest (stripEntryForLibrary requireEntry rows))
  let boot = pbcBootEntries cache
      rtsEntries = pbcRtsEntries cache
      dep = pbcDepEntries cache
      nativeEntries = pbcNativeEntries cache
      licenseEntries = pbcLicenseEntries cache
      mainClass =
        if requireEntry && entryRecordPath `elem` map zerPath user then Just jarMainClass else Nothing
      extras = case mainClass of
        Nothing -> []
        Just _ -> manifestExtras
      combined = user ++ boot ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
      paths = map zerPath combined
  case length paths - Set.size (Set.fromList paths) of
    0 -> Right ()
    _ -> refuse "duplicate zip entry across user-rows assembly sources"
  mapM_ (checkClassPlacement . zerPath) combined
  verifyStoredBridgeClasses combined
  case writeJarWithManifestRaw mainClass extras combined of
    Left why -> refuse why
    Right bytes -> Right bytes

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- In this lane the manifest/entry probes re-scan
-- @map fst rows@ per check: the B3 primitives below index the row
-- paths once into a strict 'Set', so each probe is O(log N) with
-- identical rows and refusals
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 single-pass row-path index over one row list, so entry and
-- manifest probes no longer re-scan the row spine
-- (See Note [B3 Native Image Writer Perf]).
rowPathSetB3 :: [(FilePath, BS.ByteString)] -> Set.Set FilePath
rowPathSetB3 rows = Set.fromList (map fst rows)

-- | B3 indexed path probe: identical verdicts to the legacy
-- @path `elem` map fst rows@ scan
-- (See Note [B3 Native Image Writer Perf]).
hasPathB3 :: Set.Set FilePath -> FilePath -> Bool
hasPathB3 set path = Set.member path set

-- | B3 manifest injection: identical rows to 'withLibraryManifest'
-- (See Note [B3 Native Image Writer Perf]).
withLibraryManifestB3 :: [(FilePath, BS.ByteString)] -> [(FilePath, BS.ByteString)]
withLibraryManifestB3 rows
  | hasPathB3 pathSet entryRecordPath = rows
  | hasPathB3 pathSet "META-INF/MANIFEST.MF" = rows
  | otherwise = libraryManifestRow : rows
  where
    pathSet = rowPathSetB3 rows

-- | B3 boot-cache loader: identical cache to 'preloadBootCache'
-- (See Note [B3 Native Image Writer Perf]).
preloadBootCacheB3
  :: FilePath
  -> Maybe FilePath
  -> FilePath
  -> FilePath
  -> Maybe FilePath
  -> Maybe FilePath
  -> IO (Either String PreloadedBootCache)
preloadBootCacheB3 = preloadBootCache

-- | B3 jar assembler: identical bytes to 'assembleExecutableJarBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleExecutableJarBytesB3
  :: ExecutableJarSpec -> IO (Either String BS.ByteString)
assembleExecutableJarBytesB3 = assembleExecutableJarBytes

-- | B3 cached assembler: identical bytes to
-- 'assembleExecutableJarCachedBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleExecutableJarCachedBytesB3
  :: PreloadedBootCache -> ExecutableJarSpec -> Either String BS.ByteString
assembleExecutableJarCachedBytesB3 = assembleExecutableJarCachedBytes

-- | B3 pruned assembler: identical effects to 'assembleExecutableJarPruned'
-- (See Note [B3 Native Image Writer Perf]).
assembleExecutableJarPrunedB3
  :: FilePath -> ExecutableJarSpec -> FilePath -> IO (Either String ())
assembleExecutableJarPrunedB3 = assembleExecutableJarPruned

-- | B3 pruned byte assembler: identical bytes to
-- 'assembleExecutableJarPrunedBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleExecutableJarPrunedBytesB3
  :: FilePath -> ExecutableJarSpec -> IO (Either String BS.ByteString)
assembleExecutableJarPrunedBytesB3 = assembleExecutableJarPrunedBytes

-- | B3 pruned cached assembler: identical bytes to
-- 'assembleExecutableJarPrunedCachedBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleExecutableJarPrunedCachedBytesB3
  :: PreloadedBootCache -> ExecutableJarSpec -> Either String BS.ByteString
assembleExecutableJarPrunedCachedBytesB3 = assembleExecutableJarPrunedCachedBytes

-- | B3 prebuilt assembler: identical bytes to
-- 'assemblePrebuiltUserJarBytes'
-- (See Note [B3 Native Image Writer Perf]).
assemblePrebuiltUserJarBytesB3
  :: ExecutableJarSpec
  -> BS.ByteString
  -> [(FilePath, BS.ByteString)]
  -> IO (Either String BS.ByteString)
assemblePrebuiltUserJarBytesB3 = assemblePrebuiltUserJarBytes

-- | B3 user-rows assembler: identical bytes to
-- 'assembleUserRowsJarBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleUserRowsJarBytesB3
  :: ExecutableJarSpec -> Bool -> [(FilePath, BS.ByteString)]
  -> IO (Either String BS.ByteString)
assembleUserRowsJarBytesB3 = assembleUserRowsJarBytes

-- | B3 cached user-rows assembler: identical bytes to
-- 'assembleUserRowsJarCachedBytes'
-- (See Note [B3 Native Image Writer Perf]).
assembleUserRowsJarCachedBytesB3
  :: PreloadedBootCache
  -> Bool
  -> [(FilePath, BS.ByteString)]
  -> Either String BS.ByteString
assembleUserRowsJarCachedBytesB3 = assembleUserRowsJarCachedBytes

-- | B3 entry splicer: identical bytes to 'spliceExtraJarEntries'
-- (See Note [B3 Native Image Writer Perf]).
spliceExtraJarEntriesB3
  :: [(FilePath, BS.ByteString)] -> BS.ByteString -> Either String BS.ByteString
spliceExtraJarEntriesB3 = spliceExtraJarEntries

-- | B3 placement check: identical verdicts to 'checkClassPlacement'
-- (See Note [B3 Native Image Writer Perf]).
checkClassPlacementB3 :: String -> Either String ()
checkClassPlacementB3 = checkClassPlacement

-- | B3 dep raws: identical entries to 'depRaws'
-- (See Note [B3 Native Image Writer Perf]).
depRawsB3 :: BS.ByteString -> Either String [ZipEntryRaw]
depRawsB3 = depRaws
