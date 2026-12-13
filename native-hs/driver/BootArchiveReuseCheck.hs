-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, bounded real-IO checks for 'BootArchiveReuse'. Compile
-- with provisioned GHC 9.14:
-- ghc -Wall -Werror -hide-all-packages -package base -package directory
--     -package filepath -package unix -inative-hs/driver
--     -inative-hs/jstg -outputdir OWNED_DIR
--     native-hs/driver/BootArchiveReuseCheck.hs -o OWNED_DIR/check
-- Run: check
-- No installed tree, no digest helper, no Java and no network are
-- needed: the install slice is synthesized at runtime under a unique
-- owned root (removed afterwards even on failure), digests come from
-- a canned caller provider, publication goes through a stub seam, and
-- archives are minimal stored-method zips built by hand below. Real
-- byte paths (manifest read, zip inventory, exclusive copy, owned
-- staging, cleanup) all execute against the synthesized files.
module Main (main) where

import Prelude hiding (log)
import BootArchiveReuse
import Control.Concurrent
  ( MVar
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  )
import Control.Exception (AsyncException (ThreadKilled), IOException, throwIO, try)
import Data.Bits (complement, shiftR, xor, (.&.))
import Data.Char (intToDigit, ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf, sort)
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (pokeArray)
import InstalledResources
  ( BootDoc (..)
  , DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , bcprovJar
  , bootlibIndex
  , compilerJar
  , installLayout
  , licensesDir
  , nativeDir
  , rtsJar
  )
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.Posix.Files (createSymbolicLink)
import System.IO
  ( IOMode (WriteMode)
  , hClose
  , hPutBuf
  , openTempFile
  , withBinaryFile
  )
import qualified System.Info as Info

-- | Leg assertion: prints PASS or throws (the runner then fails loud
-- after owned cleanup).
check :: String -> Bool -> IO ()
check label ok =
  if ok
    then putStrLn ("PASS " ++ label)
    else throwIO (userError ("FAIL " ++ label))

-- | Refusal-code assertion (detail-agnostic).
expectCode :: String -> ArchiveRefusalCode -> Either BootArchiveRefusal a -> IO ()
expectCode label code result = check label $ case result of
  Left refusal -> archiveRefusalCode refusal == code
  Right _ -> False

-- | Exact-refusal assertion: code plus the complete refusal string.
expectRefusal
  :: String -> ArchiveRefusalCode -> String -> Either BootArchiveRefusal a -> IO ()
expectRefusal label code detail result = check label $ case result of
  Left refusal ->
    archiveRefusalCode refusal == code && archiveRefusalDetail refusal == detail
  Right _ -> False

-- | Unique owned check root. Mirrors the installed-resources mint:
-- exclusive temp file, replaced by a canonical directory.
mintRoot :: IO FilePath
mintRoot = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "boot-archive-reuse-check"
  hClose handle
  removeFile path
  createDirectory path
  canonicalizePath path

-- | Canned 64-hex digests. The stub provider returns these regardless
-- of file bytes; the check asserts binding logic, never crypto.
shaA, shaB, shaC, shaD, shaE, shaF :: String
shaA = replicate 64 'a'
shaB = replicate 64 'b'
shaC = replicate 64 'c'
shaD = replicate 64 'd'
shaE = replicate 64 'e'
shaF = replicate 64 'f'

-- | Canned source-to-class producer receipt: a well-formed hex digest
-- the installer binds beside the class inventory.
shaR :: String
shaR = replicate 64 '9'

-- | Minimal JSON string escaper for fixture rendering.
escJson :: String -> String
escJson = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
      | c < ' ' =
          "\\u00" ++ [intToDigit (ord c `div` 16), intToDigit (ord c `mod` 16)]
      | otherwise = [c]

-- | Fixture manifest parameters: every schema field plus omission
-- and raw-extra knobs for the negative legs.
data FixtureManifest = FixtureManifest
  { fmSchema :: String
  , fmArchivePath :: String
  , fmArchiveSha :: String
  , fmIndexPath :: String
  , fmIndexSha :: String
  , fmDocs :: [(String, String)]
  , fmFrontend :: String
  , fmGhc :: String
  , fmJdk :: String
  , fmWriter :: String
  , fmProfile :: [(String, String)]
  , fmProducer :: String
  , fmBootstrap :: Bool
  , fmReceipt :: String
  , fmFeature :: String
  , fmLicenses :: [(String, String)]
  , fmClasses :: [String]
  , fmLinks :: [String]
  , fmProducerInputs :: [(String, String)]
  , fmOmit :: [String]
  , fmExtra :: String
  }

-- | Render a fixture manifest. Key order is fixed here; the parser
-- under test is order-insensitive.
renderFixture :: FixtureManifest -> String
renderFixture fm =
  "{" ++ intercalate "," (filter (not . null) parts ++ extras) ++ "}"
  where
    field key value = "\"" ++ key ++ "\":" ++ value
    str text = "\"" ++ escJson text ++ "\""
    row (path, sha) =
      "{\"path\":" ++ str path ++ ",\"sha256\":" ++ str sha ++ "}"
    lic (name, sha) =
      "{\"name\":" ++ str name ++ ",\"sha256\":" ++ str sha ++ "}"
    keep key value = if key `elem` fmOmit fm then "" else field key value
    parts =
      [ keep "manifest" (str (fmSchema fm))
      , keep "archive" (row (fmArchivePath fm, fmArchiveSha fm))
      , keep "index" (row (fmIndexPath fm, fmIndexSha fm))
      , keep "docs" ("[" ++ intercalate "," (map row (fmDocs fm)) ++ "]")
      , keep "frontend_sha256" (str (fmFrontend fm))
      , keep "toolchain"
          ("{\"ghc_version\":" ++ str (fmGhc fm)
            ++ ",\"jdk_profile\":" ++ str (fmJdk fm) ++ "}")
      , keep "writer_version" (str (fmWriter fm))
      , keep "profile"
          ("{" ++ intercalate ","
            ["\"" ++ escJson key ++ "\":" ++ str value | (key, value) <- fmProfile fm]
            ++ "}")
      , keep "producer"
          ("{\"kind\":" ++ str (fmProducer fm)
            ++ ",\"bootstrap_only\":" ++ (if fmBootstrap fm then "true" else "false") ++ "}")
      , keep "producer_receipt_sha256" (str (fmReceipt fm))
      , keep "feature_manifest_sha256" (str (fmFeature fm))
      , keep "licenses" ("[" ++ intercalate "," (map lic (fmLicenses fm)) ++ "]")
      , keep "classes" ("[" ++ intercalate "," (map str (fmClasses fm)) ++ "]")
      , keep "link_metadata" ("[" ++ intercalate "," (map str (fmLinks fm)) ++ "]")
      , keep "producer_inputs" ("[" ++ intercalate "," (map lic (fmProducerInputs fm)) ++ "]")
      ]
    extras = if null (fmExtra fm) then [] else [fmExtra fm]

-- | IEEE CRC-32 over bytes (bitwise, no table): only the fixture
-- zip builder needs it, for well-formed stored-method entries.
-- The walk is an explicit strict recursion: the lazy 'Prelude.foldl'
-- would pile a thunk per input byte and blow the stack on large
-- entries instead of running in constant space.
crc32 :: [Word8] -> Word32
crc32 bytes = complement (go 0xFFFFFFFF bytes)
  where
    go :: Word32 -> [Word8] -> Word32
    go acc [] = acc
    go acc (byte : rest) =
      let acc' = update acc byte
      in acc' `seq` go acc' rest
    update :: Word32 -> Word8 -> Word32
    update crc byte = nest 8 step (crc `xor` fromIntegral byte)
    step acc = if acc .&. 1 == 1
      then (acc `shiftR` 1) `xor` 0xEDB88320
      else acc `shiftR` 1
    nest :: Int -> (Word32 -> Word32) -> Word32 -> Word32
    nest 0 _ acc = acc
    nest n f acc = nest (n - 1) f (f acc)

-- | Little-endian emitters for fixture zip headers.
le16 :: Int -> [Word8]
le16 n = [fromIntegral n, fromIntegral (n `div` 256)]

-- | Little-endian emitters for fixture zip headers.
le32 :: Integer -> [Word8]
le32 n =
  [ fromIntegral n
  , fromIntegral (n `div` 256)
  , fromIntegral (n `div` 65536)
  , fromIntegral (n `div` 16777216)
  ]

-- | Minimal stored-method zip: local headers plus data, then the
-- central directory and end record. Methods are never inflated by
-- the reader under test, so stored entries suffice.
zipBytes :: [(String, String)] -> [Word8]
zipBytes entries = concat locals ++ concat centrals ++ eocd
  where
    strBytes = map (fromIntegral . ord)
    prepared = [(strBytes name, strBytes content) | (name, content) <- entries]
    offsets = scanl (+) 0 [30 + length nb + length db | (nb, db) <- prepared]
    locals = [local off nb db | (off, (nb, db)) <- zip offsets prepared]
    local _off nb db =
      [0x50, 0x4B, 0x03, 0x04] ++ le16 20 ++ le16 0 ++ le16 0 ++ le16 0 ++ le16 0
        ++ le32 (fromIntegral (crc32 db))
        ++ le32 (fromIntegral (length db))
        ++ le32 (fromIntegral (length db))
        ++ le16 (length nb) ++ le16 0 ++ nb ++ db
    centrals = [central off nb db | (off, (nb, db)) <- zip offsets prepared]
    central off nb db =
      [0x50, 0x4B, 0x01, 0x02] ++ le16 20 ++ le16 20
        ++ le16 0 ++ le16 0 ++ le16 0 ++ le16 0
        ++ le32 (fromIntegral (crc32 db))
        ++ le32 (fromIntegral (length db))
        ++ le32 (fromIntegral (length db))
        ++ le16 (length nb) ++ le16 0 ++ le16 0 ++ le16 0 ++ le16 0
        ++ le32 0 ++ le32 (fromIntegral off) ++ nb
    cdStart = sum [30 + length nb + length db | (nb, db) <- prepared]
    cdSize = sum [46 + length nb | (nb, _) <- prepared]
    eocd = [0x50, 0x4B, 0x05, 0x06] ++ le16 0 ++ le16 0
      ++ le16 (length prepared) ++ le16 (length prepared)
      ++ le32 (fromIntegral cdSize) ++ le32 (fromIntegral cdStart) ++ le16 0

-- | Write fixture zip bytes through a binary handle.
writeZip :: FilePath -> [(String, String)] -> IO ()
writeZip path entries = do
  let bytes = zipBytes entries
      count = length bytes
  withBinaryFile path WriteMode (\handle ->
    allocaBytes count (\buf -> do
      pokeArray buf bytes
      hPutBuf handle buf count))

-- | Canned bound profile tuple: the nine expected installer pairs
-- (including the exact @ghc_jvm_link_schema=3@ epoch the real
-- emitters bind) plus the host OS\/architecture bindings the driver
-- supplies.
cannedProfile :: [(String, String)]
cannedProfile =
  [ ("source_profile", "stable-ghc-9.14")
  , ("base", "4.22.0.0")
  , ("ghc_version", "9.14")
  , ("jstg_abi", "jstg-2.2-draft")
  , ("rts_abi", "ghc-jvm-rts-0.4-draft")
  , ("jdk_profile", "jdk-25")
  , ("machine_model", "jvm64")
  , ("word_bits", "64")
  , ("ghc_jvm_link_schema", "3")
  , ("native_os", Info.os)
  , ("native_arch", Info.arch)
  ]

-- | Canned caller digest provider: an association lookup, never
-- crypto. Unknown paths refuse loudly like a missing helper.
stubProvider :: [(FilePath, String)] -> DigestProvider
stubProvider table path = pure (case lookup path table of
  Just sha -> Right sha
  Nothing -> Left ("stub provider has no digest for " ++ path))

-- | Stub publication seam: records each invoked copy path.
stubSeam :: IORef [FilePath] -> PublishSeam
stubSeam log path = do
  modifyIORef' log (path :)
  pure (Right ())

-- | Canned caller digest provider plus the owned-copy fallback: the
-- copy path is minted at runtime, so it cannot be keyed beforehand. It
-- always carries the archive digest (the copy is byte-equal by stage 9
-- before any provider call can observe it); every other path must be
-- table-known, so negatives stay discriminating.
providerWithCopy :: [(FilePath, String)] -> DigestProvider
providerWithCopy table path
  | takeFileName path == "boot-archive.jar" = pure (Right shaD)
  | otherwise = stubProvider table path

-- | Minimal discovered resources over a synthesized layout: the boot
-- documents plus empty request and obligation lists. Discovery itself
-- is not under test here; binding logic is.
resourcesFor :: InstalledLayout -> [(FilePath, String)] -> DiscoveredResources
resourcesFor layout docs = DiscoveredResources
  layout SearchPathJava [] [BootDoc path sha | (path, sha) <- docs] [] [] [] [] []

-- | Caller-bound expectation over synthesized absolute paths.
expectFor :: FilePath -> FilePath -> BootArchiveExpectation
expectFor archive index =
  BootArchiveExpectation archive shaD index shaB shaA "9.14" "jdk-25" "boot-archiver-1"
    ReferenceJavaBootstrap shaR cannedProfile shaE [("LICENSE", shaF)] stdInputs

-- | Synthesized install slice: layout paths, bound documents, the
-- caller provider table, the staging parent and base manifest
-- parameters. The manifest itself is rendered and written per leg so
-- each negative controls its own document.
data Slice = Slice
  { sliceLayout :: InstalledLayout
  , sliceManifestPath :: FilePath
  , sliceArchive :: FilePath
  , sliceIndex :: FilePath
  , sliceDocs :: [(FilePath, String)]
  , sliceFeature :: FilePath
  , sliceLicDir :: FilePath
  , sliceStaging :: FilePath
  , sliceTable :: [(FilePath, String)]
  , sliceManifest :: FixtureManifest
  }

-- | Synthesize an install slice under a fresh leg directory: bound
-- documents, index, feature manifest, license files and a
-- stored-method archive holding exactly the given classes (plus the
-- optional manifest entry). Digests are canned caller facts keyed by
-- absolute path.
prepare
  :: FilePath
  -> [(String, String, String)]
  -> [(String, String, String)]
  -> [(String, String)]
  -> Bool
  -> IO Slice
prepare dir docs licenses classes withManifest = do
  let home = dir </> "home"
      layout = installLayout home
      manifestDir = takeDirectory (bootlibIndex layout)
      archive = manifestDir </> "boot-library.jar"
      index = bootlibIndex layout
      feature = nativeDir layout </> "native.json"
      licDir = licensesDir layout
      staging = dir </> "staging"
  createDirectoryIfMissing True manifestDir
  createDirectoryIfMissing True licDir
  createDirectoryIfMissing True (nativeDir layout)
  createDirectoryIfMissing True staging
  mapM_ (\(rel, content, _) -> do
    let absolute = manifestDir </> rel
    createDirectoryIfMissing True (takeDirectory absolute)
    writeFile absolute content) docs
  writeFile index "index-content"
  mapM_ (\(name, content, _) -> do
    createDirectoryIfMissing True (takeDirectory (licDir </> name))
    writeFile (licDir </> name) content) licenses
  writeFile feature "feature-content"
  writeZip archive ([(name, content) | (name, content) <- classes]
    ++ [(linkOf name, "link:" ++ name) | (name, _) <- classes]
    ++ [(manifestEntryName, "Manifest-Version: 1.0\n") | withManifest])
  mapM_ (\(path, content) -> do
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path content)
    [ (compilerJar layout, "compiler-bytes")
    , (rtsJar layout, "rts-bytes")
    , (bcprovJar layout, "bcprov-bytes")
    ]
  let boundDocs = [(manifestDir </> rel, sha) | (rel, _, sha) <- docs]
      table = [(archive, shaD), (index, shaB), (feature, shaE)]
        ++ [(manifestDir </> rel, sha) | (rel, _, sha) <- docs]
        ++ [(licDir </> name, sha) | (name, _, sha) <- licenses]
        ++ [(compilerJar layout, shaB), (rtsJar layout, shaC), (bcprovJar layout, shaA)]
      fm = FixtureManifest
        { fmSchema = manifestSchemaVersion
        , fmArchivePath = "boot-library.jar"
        , fmArchiveSha = shaD
        , fmIndexPath = "bootlib.index.json"
        , fmIndexSha = shaB
        , fmDocs = [(rel, sha) | (rel, _, sha) <- docs]
        , fmFrontend = shaA
        , fmGhc = "9.14"
        , fmJdk = "jdk-25"
        , fmWriter = "boot-archiver-1"
        , fmProfile = cannedProfile
        , fmProducer = "reference-java-bootstrap"
        , fmBootstrap = True
        , fmReceipt = shaR
        , fmFeature = shaE
        , fmLicenses = [(name, sha) | (name, _, sha) <- licenses]
        , fmClasses = sort [name | (name, _) <- classes]
        , fmLinks = sort [linkOf name | (name, _) <- classes]
        , fmProducerInputs = stdInputs
        , fmOmit = []
        , fmExtra = ""
        }
  pure (Slice layout (manifestPathOf layout) archive index boundDocs
    feature licDir staging table fm)

-- | Fixed manifest path for the pure (no-IO) legs.
pureManifestPath :: FilePath
pureManifestPath = "/fixture/boot-archive-manifest.json"

-- | Base fixture manifest parameters shared by the pure legs.
baseFm :: FixtureManifest
baseFm = FixtureManifest
  { fmSchema = "boot-archive-manifest/2"
  , fmArchivePath = "boot-library.jar"
  , fmArchiveSha = shaD
  , fmIndexPath = "bootlib.index.json"
  , fmIndexSha = shaB
  , fmDocs = [("doc0.json", shaB), ("lib doc1.json", shaC)]
  , fmFrontend = shaA
  , fmGhc = "9.14"
  , fmJdk = "jdk-25"
  , fmWriter = "boot-archiver-1"
  , fmProfile = cannedProfile
  , fmProducer = "reference-java-bootstrap"
  , fmBootstrap = True
  , fmReceipt = shaR
  , fmFeature = shaE
  , fmLicenses = [("LICENSE", shaF)]
  , fmClasses = ["a/B.class", "a/C.class"]
  , fmLinks = ["a/B.link.json", "a/C.link.json"]
  , fmProducerInputs = stdInputs
  , fmOmit = []
  , fmExtra = ""
  }

-- | Parsed value the good manifest must equal (relative spellings
-- resolved against the manifest directory).
baseManifest :: BootArchiveManifest
baseManifest = BootArchiveManifest
  "/fixture/boot-library.jar" shaD "/fixture/bootlib.index.json" shaB
  [("/fixture/doc0.json", shaB), ("/fixture/lib doc1.json", shaC)]
  shaA "9.14" "jdk-25" "boot-archiver-1" ReferenceJavaBootstrap shaR cannedProfile
  shaE [("LICENSE", shaF)] ["a/B.class", "a/C.class"]
  ["a/B.link.json", "a/C.link.json"] stdInputs

-- | Bound expectation matching the good manifest.
baseExpect :: BootArchiveExpectation
baseExpect = BootArchiveExpectation
  "/fixture/boot-library.jar" shaD "/fixture/bootlib.index.json" shaB
  shaA "9.14" "jdk-25" "boot-archiver-1" ReferenceJavaBootstrap shaR cannedProfile
  shaE [("LICENSE", shaF)] stdInputs

-- | Bound documents matching the good manifest.
baseDocs :: [(FilePath, String)]
baseDocs = [("/fixture/doc0.json", shaB), ("/fixture/lib doc1.json", shaC)]

-- | Pure legs: manifest parsing, binding comparison, decline and
-- receipt rules. No IO beyond the assertions themselves.
pureLegs :: IO ()
pureLegs = do
  check "parse-good"
    (parseBootArchiveManifest pureManifestPath (renderFixture baseFm) == Right baseManifest)
  expectRefusal "parse-schema-drift" ArchiveMalformed
    "boot archive manifest is malformed: unknown boot archive manifest schema: boot-archive-manifest/1; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmSchema = "boot-archive-manifest/1" }))
  expectRefusal "parse-executable-entry" ArchiveExecutableEntry
    "boot archive manifest declares executable-entry metadata (executable_entry); refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmExtra = "\"executable_entry\":{\"handler\":\"Main\"}" }))
  expectRefusal "parse-main-class" ArchiveExecutableEntry
    "boot archive manifest declares executable-entry metadata (main_class); refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmExtra = "\"main_class\":\"Main\"" }))
  expectRefusal "parse-unknown-field" ArchiveMalformed
    "boot archive manifest is malformed: unexpected field: zzz; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmExtra = "\"zzz\":1" }))
  expectRefusal "parse-missing-field" ArchiveMalformed
    "boot archive manifest is malformed: missing field: writer_version; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmOmit = ["writer_version"] }))
  expectRefusal "parse-duplicate-key" ArchiveMalformed
    "boot archive manifest is malformed: duplicate key in manifest; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      "{\"manifest\":\"boot-archive-manifest/2\",\"manifest\":\"boot-archive-manifest/2\"}")
  check "bindings-good"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs baseManifest
      == Right ())
  expectRefusal "bindings-cached-user" ArchiveCachedUser
    "boot archive manifest lists documents outside the bound boot index: /fixture/user/Extra.json; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestDocs = manifestDocs baseManifest ++ [("/fixture/user/Extra.json", shaC)] })
  expectRefusal "bindings-doc-missing" ArchiveStale
    "boot archive manifest is stale: document list changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestDocs = [("/fixture/doc0.json", shaB)] })
  expectRefusal "bindings-doc-sha" ArchiveStale
    "boot archive manifest is stale: document list changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestDocs = [("/fixture/doc0.json", shaB), ("/fixture/lib doc1.json", shaD)] })
  expectRefusal "bindings-doc-order" ArchiveStale
    "boot archive manifest is stale: document list changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestDocs = reverse (manifestDocs baseManifest) })
  expectRefusal "bindings-frontend" ArchiveStale
    "boot archive manifest is stale: frontend digest changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestFrontendSha256 = shaB })
  expectRefusal "bindings-ghc" ArchiveStale
    "boot archive manifest is stale: pinned GHC version changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestGhcVersion = "9.12" })
  expectRefusal "bindings-jdk" ArchiveStale
    "boot archive manifest is stale: pinned JDK profile changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestJdkProfile = "jdk-21" })
  expectRefusal "bindings-writer" ArchiveStale
    "boot archive manifest is stale: writer version changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestWriterVersion = "other-writer" })
  expectRefusal "bindings-producer" ArchiveStale
    "boot archive manifest is stale: producer provenance changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProducer = NativeProducer })
  expectRefusal "bindings-profile" ArchiveStale
    "boot archive manifest is stale: profile tuple changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProfile = [("native_os", Info.os)] })
  check "bindings-link-schema-constants"
    (linkSchemaProfileKey == "ghc_jvm_link_schema" && currentLinkSchema == "3")
  expectRefusal "bindings-link-v2" ArchiveStale
    "boot archive manifest is stale: profile tuple changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProfile =
        [ (k, if k == "ghc_jvm_link_schema" then "2" else v)
        | (k, v) <- manifestProfile baseManifest ] })
  expectRefusal "bindings-link-absent" ArchiveStale
    "boot archive manifest is stale: profile tuple changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProfile =
        filter (\(k, _) -> k /= "ghc_jvm_link_schema") (manifestProfile baseManifest) })
  expectRefusal "bindings-link-expect-v2" ArchiveStale
    "boot archive manifest is stale: profile tuple changed since the archive was built; refusing reuse"
    (checkManifestBindings
      baseExpect { expectProfile =
        [ (k, if k == "ghc_jvm_link_schema" then "2" else v)
        | (k, v) <- expectProfile baseExpect ] }
      "/fixture/bootlib.index.json" baseDocs baseManifest)
  expectRefusal "bindings-link-both-v2" ArchiveStale
    "boot archive manifest is stale: profile tuple changed since the archive was built; refusing reuse"
    (checkManifestBindings
      baseExpect { expectProfile =
        [ (k, if k == "ghc_jvm_link_schema" then "2" else v)
        | (k, v) <- expectProfile baseExpect ] }
      "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProfile =
        [ (k, if k == "ghc_jvm_link_schema" then "2" else v)
        | (k, v) <- manifestProfile baseManifest ] })
  expectRefusal "bindings-archive-path" ArchiveStale
    "boot archive manifest is stale: archive path changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestArchivePath = "/fixture/moved.jar" })
  expectRefusal "bindings-archive-digest" ArchiveStale
    "boot archive manifest is stale: archive digest changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestArchiveSha256 = shaC })
  expectRefusal "bindings-index-path" ArchiveStale
    "boot archive manifest is stale: index path changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestIndexPath = "/fixture/moved-index.json" })
  expectRefusal "bindings-index-binding" ArchiveStale
    "boot archive manifest is stale: index binding changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/other/bootlib.index.json" baseDocs baseManifest)
  expectRefusal "bindings-index-digest" ArchiveStale
    "boot archive manifest is stale: index digest changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestIndexSha256 = shaC })
  expectRefusal "bindings-receipt" ArchiveStale
    "boot archive manifest is stale: producer receipt changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProducerReceipt = shaA })
  expectRefusal "bindings-feature" ArchiveStale
    "boot archive manifest is stale: feature manifest digest changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestFeatureSha256 = shaA })
  expectRefusal "bindings-licenses" ArchiveStale
    "boot archive manifest is stale: license inventory changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestLicenses = [("LICENSE", shaA)] })
  expectRefusal "bindings-producer-inputs" ArchiveStale
    "boot archive manifest is stale: producer inputs changed since the archive was built; refusing reuse"
    (checkManifestBindings baseExpect "/fixture/bootlib.index.json" baseDocs
      baseManifest { manifestProducerInputs = [("bcprov.jar", shaA)
        , ("compiler.jar", shaB), ("rts.jar", shaB)] })
  expectRefusal "parse-classes-unsorted" ArchiveMalformed
    "boot archive manifest is malformed: class inventory must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = ["b/B.class", "a/A.class"] }))
  expectRefusal "parse-classes-duplicate" ArchiveMalformed
    "boot archive manifest is malformed: class inventory must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = ["a/A.class", "a/A.class"] }))
  expectRefusal "parse-classes-shape" ArchiveMalformed
    "boot archive manifest is malformed: class inventory holds a malformed class entry; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = ["a/B.txt"] }))
  expectRefusal "parse-classes-traversal" ArchiveMalformed
    "boot archive manifest is malformed: class inventory holds a malformed class entry; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = ["../evil.class"] }))
  expectRefusal "parse-classes-empty" ArchiveMalformed
    "boot archive manifest is malformed: class inventory is empty; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = [] }))
  expectRefusal "parse-links-unsorted" ArchiveMalformed
    "boot archive manifest is malformed: link metadata inventory must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = ["a/C.link.json", "a/B.link.json"] }))
  expectRefusal "parse-links-duplicate" ArchiveMalformed
    "boot archive manifest is malformed: link metadata inventory must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = ["a/B.link.json", "a/B.link.json"] }))
  expectRefusal "parse-links-shape" ArchiveMalformed
    "boot archive manifest is malformed: link metadata inventory holds a malformed link entry; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = ["a/B.link.json", "a/B.txt"] }))
  expectRefusal "parse-links-traversal" ArchiveMalformed
    "boot archive manifest is malformed: link metadata inventory holds a malformed link entry; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = ["../evil.link.json", "a/B.link.json"] }))
  expectRefusal "parse-links-empty" ArchiveMalformed
    "boot archive manifest is malformed: link metadata inventory is empty; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = [] }))
  expectRefusal "parse-links-missing-key" ArchiveMalformed
    "boot archive manifest is malformed: missing field: link_metadata; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmOmit = ["link_metadata"] }))
  expectRefusal "parse-links-unpaired-class" ArchiveMalformed
    "boot archive manifest is malformed: link metadata does not pair with the class inventory; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmClasses = ["a/B.class", "a/C.class", "zzz/Extra.class"] }))
  expectRefusal "parse-links-unpaired-link" ArchiveMalformed
    "boot archive manifest is malformed: link metadata does not pair with the class inventory; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLinks = ["a/B.link.json"] }))
  expectRefusal "parse-inputs-unknown" ArchiveMalformed
    "boot archive manifest is malformed: producer inputs must name exactly the bound compiler artifacts; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm
        { fmProducerInputs = [("bcprov.jar", shaA), ("compiler.jar", shaB)
          , ("evil.jar", shaC), ("rts.jar", shaC)] }))
  expectRefusal "parse-inputs-missing" ArchiveMalformed
    "boot archive manifest is malformed: producer inputs must name exactly the bound compiler artifacts; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm
        { fmProducerInputs = [("bcprov.jar", shaA), ("rts.jar", shaC)] }))
  expectRefusal "parse-inputs-duplicate" ArchiveMalformed
    "boot archive manifest is malformed: producer inputs must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm
        { fmProducerInputs = [("bcprov.jar", shaA), ("bcprov.jar", shaA)
          , ("compiler.jar", shaB), ("rts.jar", shaC)] }))
  expectRefusal "parse-inputs-unsorted" ArchiveMalformed
    "boot archive manifest is malformed: producer inputs must be strictly sorted unique; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm
        { fmProducerInputs = [("rts.jar", shaC), ("bcprov.jar", shaA)
          , ("compiler.jar", shaB)] }))
  expectRefusal "parse-inputs-missing-key" ArchiveMalformed
    "boot archive manifest is malformed: missing field: producer_inputs; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmOmit = ["producer_inputs"] }))
  expectRefusal "parse-bootstrap-label" ArchiveMalformed
    "boot archive manifest is malformed: producer must carry the explicit bootstrap-only label; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmBootstrap = False }))
  expectRefusal "parse-producer-kind" ArchiveMalformed
    "boot archive manifest is malformed: unknown producer kind: java-semantic; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmProducer = "java-semantic" }))
  -- The installed license directory is a tree, so the inventory
  -- carries '/'-separated relative paths; a bare basename stays a
  -- valid single-segment entry.
  check "parse-licenses-nested"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLicenses = [("LICENSE", shaF), ("ghcjvm/LICENSE", shaA)] })
      == Right baseManifest
        { manifestLicenses = [("LICENSE", shaF), ("ghcjvm/LICENSE", shaA)] })
  expectRefusal "parse-licenses-traversal" ArchiveMalformed
    "boot archive manifest is malformed: license name must be a relative path; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLicenses = [("../evil", shaF)] }))
  expectRefusal "parse-licenses-absolute" ArchiveMalformed
    "boot archive manifest is malformed: license name must be a relative path; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLicenses = [("/etc/LICENSE", shaF)] }))
  expectRefusal "parse-licenses-backslash" ArchiveMalformed
    "boot archive manifest is malformed: license name must be a relative path; refusing reuse"
    (parseBootArchiveManifest pureManifestPath
      (renderFixture baseFm { fmLicenses = [("a\\b", shaF)] }))
  check "decline-empty" (declineForFresh (map fst baseDocs) [] == Nothing)
  check "decline-fresh-alongside"
    (declineForFresh (map fst baseDocs) ["Main.hs"] == Nothing)
  check "decline-collision"
    (declineForFresh (map fst baseDocs) ["/fixture/doc0.json"] == Just
      "fresh user module collides with a bound boot document (/fixture/doc0.json); declining boot archive reuse: the colliding module stays on the ordinary compile route and never routes to semantic Java on this path")
  expectCode "refusal-exit" ArchiveMissing (Left (BootArchiveRefusal ArchiveMissing "p" "d"))
  check "exit-code"
    (archiveRefusalExitCode (BootArchiveRefusal ArchiveMissing "p" "d") == 2)
  check "compile-argv-required"
    (mkBootCompiled [] "out.jar" 10
      == Left "boot compile receipt needs the observed compile argv; refusing to fabricate one")
  check "compile-output-required"
    (mkBootCompiled ["ghc"] "" 10 == Left "boot compile receipt needs the published output path")
  check "compile-bytes-required"
    (mkBootCompiled ["ghc"] "out.jar" 0
      == Left "boot compile receipt needs a positive published byte count")
  check "compile-ok"
    (mkBootCompiled ["ghc", "--make"] "out.jar" 123
      == Right (BootCompiled ["ghc", "--make"] "out.jar" 123))
  let identity = ManifestIdentity shaA "9.14" "jdk-25" "boot-archiver-1"
        ReferenceJavaBootstrap cannedProfile shaE [("LICENSE", shaF)] shaR
      reused = ArchiveReused shaD shaB baseDocs identity "/copy/boot-archive.jar" 12345
      rendered = renderBootArchiveReuse reused
  check "render-reuse-no-argv"
    (not ("compile_argv" `elem` words rendered)
      && ("archive_sha256 " ++ shaD) `elem` lines rendered)
  check "render-compiled-argv"
    (("compile_argv ghc --make")
      `elem` lines (renderBootArchiveReuse (BootCompiled ["ghc", "--make"] "out.jar" 123)))

-- | Zip inventory round trip plus the non-zip refusal, against a
-- synthesized stored-method archive.
zipLegs :: FilePath -> IO ()
zipLegs dir = do
  createDirectoryIfMissing True dir
  let archive = dir </> "roundtrip.zip"
  writeZip archive [("a/B.class", "class-bytes-b"), (manifestEntryName, "Manifest-Version: 1.0\n")]
  names <- readZipEntryNames archive
  check "zip-inventory" (names == Right ["a/B.class", manifestEntryName])
  let bogus = dir </> "bogus.zip"
  writeFile bogus "not a zip archive"
  bad <- readZipEntryNames bogus
  check "zip-nonzip"
    (bad == Left "boot archive stored bytes are not a zip archive; refusing reuse")

-- | Standard fixture contents shared by the entry legs.
stdDocs :: [(String, String, String)]
stdDocs =
  [("doc0.json", "doc-zero", shaB), ("lib doc1.json", "doc-one", shaC)]

-- | Standard fixture contents shared by the entry legs.
stdLicenses :: [(String, String, String)]
stdLicenses = [("LICENSE", "license-text", shaF)]

-- | Standard fixture contents shared by the entry legs.
stdClasses :: [(String, String)]
stdClasses = [("a/B.class", "class-b"), ("a/C.class", "class-c")]

-- | Link entry paired with a class entry: same stem, @.link.json@
-- suffix. Fixture classes always end in @.class@.
linkOf :: String -> String
linkOf name = take (length name - length ".class") name ++ ".link.json"

-- | Bound compiler-artifact producer inputs shared by every fixture
-- manifest and expectation: exactly the schema-2 vocabulary, sorted.
stdInputs :: [(String, String)]
stdInputs = [("bcprov.jar", shaA), ("compiler.jar", shaB), ("rts.jar", shaC)]

-- | Standard slice: sorted classes plus the manifest entry.
prepareStd :: FilePath -> IO Slice
prepareStd dir = prepare dir stdDocs stdLicenses stdClasses True

-- | Write a leg's manifest document.
writeSliceManifest :: Slice -> FixtureManifest -> IO ()
writeSliceManifest slice fm = writeFile (sliceManifestPath slice) (renderFixture fm)

-- | Run the entry over a slice with explicit bindings.
runStd
  :: Slice
  -> [(FilePath, String)]
  -> BootArchiveExpectation
  -> PublishSeam
  -> FilePath
  -> [FilePath]
  -> IO (Either BootArchiveRefusal ReuseDecision)
runStd slice table expect seam staging fresh =
  reuseBootArchive (providerWithCopy table) expect
    (resourcesFor (sliceLayout slice) (sliceDocs slice)) staging seam fresh

-- | Opt-in archive batch path with an explicit fresh ordered verifier.
runStdWithBindingVerifier
  :: Slice
  -> [(FilePath, String)]
  -> BootArchiveExpectation
  -> BindingVerifier
  -> PublishSeam
  -> FilePath
  -> [FilePath]
  -> IO (Either BootArchiveRefusal ReuseDecision)
runStdWithBindingVerifier slice table expect verifier seam staging fresh =
  reuseBootArchiveWithBindingVerifier verifier (providerWithCopy table) expect
    (resourcesFor (sliceLayout slice) (sliceDocs slice)) staging seam fresh

-- | The opt-in path invokes one fresh batch at establishment and another
-- at use, preserving the full exact binding order and keeping copy hashing
-- on the original provider path.
batchedPositiveLeg :: FilePath -> IO ()
batchedPositiveLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  batches <- newIORef ([] :: [[(FilePath, String)]])
  let bindings = archiveBindings slice
      verifier found = do
        modifyIORef' batches (++ [found])
        pure (Right found)
  outcome <- runStdWithBindingVerifier slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice)) verifier
    (stubSeam log) (sliceStaging slice) []
  case outcome of
    Right (ReuseAccepted _) -> check "batch-positive-accepted" True
    _ -> check "batch-positive-accepted" False
  calls <- readIORef batches
  check "batch-positive-fresh-order-twice" (calls == [bindings, bindings])
  seamCalls <- readIORef log
  check "batch-positive-seam-once" (length seamCalls == 1)

-- | The complete ordered batch reports the first logical mismatch path.
batchedMismatchLeg :: FilePath -> IO ()
batchedMismatchLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let wrongFirst = case archiveBindings slice of
        [] -> []
        (path, _) : rest -> (path, shaC) : rest
      verifier _ = pure (Right wrongFirst)
      firstPath = sliceArchive slice
  outcome <- runStdWithBindingVerifier slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice)) verifier
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "batch-mismatch-first-path" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ firstPath
      ++ ": expected " ++ shaD ++ ", observed " ++ shaC ++ "; refusing reuse")
    outcome
  seamCalls <- readIORef log
  check "batch-mismatch-no-seam" (null seamCalls)

-- | Incomplete or reordered callback outputs refuse against the batch
-- anchor; they never fall back to per-file hashing. A complete malformed
-- digest remains attributed to its actual ordered input path.
batchedProtocolRefusalLeg :: FilePath -> IO ()
batchedProtocolRefusalLeg dir = do
  runCase "reordered" reverse (const "sha256sum batch")
  runCase "short" dropLast (const "sha256sum batch")
  runCase "extra" addDuplicate (const "sha256sum batch")
  runCase "wrong-path" changeFirstPath (const "sha256sum batch")
  runCase "malformed" malformedFirst firstBoundPath
  where
    firstBoundPath slice = case archiveBindings slice of
      (path, _) : _ -> path
      [] -> "sha256sum batch"
    runCase name alter expectedPath = do
      let caseDir = dir </> name
      slice <- prepareStd caseDir
      writeSliceManifest slice (sliceManifest slice)
      providerCalls <- newIORef ([] :: [FilePath])
      seamCalls <- newIORef []
      let verifier found = pure (Right (alter found))
          provider path = do
            modifyIORef' providerCalls (++ [path])
            providerWithCopy (sliceTable slice) path
      outcome <- reuseBootArchiveWithBindingVerifier verifier provider
        (expectFor (sliceArchive slice) (sliceIndex slice))
        (resourcesFor (sliceLayout slice) (sliceDocs slice))
        (sliceStaging slice) (stubSeam seamCalls) []
      check ("batch-protocol-" ++ name)
        (case outcome of
          Left refusal -> archiveRefusalCode refusal == ArchiveDigestMismatch
            && archiveRefusalPath refusal == expectedPath slice
          Right _ -> False)
      calls <- readIORef providerCalls
      check ("batch-protocol-no-provider-fallback-" ++ name) (null calls)
      seam <- readIORef seamCalls
      check ("batch-protocol-no-seam-" ++ name) (null seam)
      contents <- listDirectory (sliceStaging slice)
      check ("batch-protocol-no-staging-" ++ name) (null contents)
    dropLast [] = []
    dropLast [_] = []
    dropLast (value : rest) = value : dropLast rest
    addDuplicate [] = []
    addDuplicate [value] = [value, value]
    addDuplicate (value : rest) = value : addDuplicate rest
    changeFirstPath [] = []
    changeFirstPath ((path, sha) : rest) = ((path ++ ".other", sha) : rest)
    malformedFirst [] = []
    malformedFirst ((path, _) : rest) = ((path, "bad") : rest)

-- | A changed input on the second invocation refuses at use, and no seam
-- runs. The same callback is called again instead of reusing establishment
-- results.
batchedAtUseMutationLeg :: FilePath -> IO ()
batchedAtUseMutationLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  batches <- newIORef (0 :: Int)
  let verifier bindings = do
        n <- readIORef batches
        modifyIORef' batches (+ 1)
        pure (Right (if n == 0 then bindings else changeFirst bindings))
      changeFirst [] = []
      changeFirst ((path, _) : rest) = (path, shaC) : rest
  outcome <- runStdWithBindingVerifier slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice)) verifier
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "batch-atuse-mutation" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ sliceArchive slice
      ++ ": expected " ++ shaD ++ ", observed " ++ shaC ++ "; refusing reuse")
    outcome
  calls <- readIORef batches
  check "batch-atuse-fresh-call" (calls == 2)
  seamCalls <- readIORef log
  check "batch-atuse-no-seam" (null seamCalls)
  contents <- listDirectory (sliceStaging slice)
  check "batch-atuse-cleanup" (null contents)

-- | A failed batch refuses at a batch-level anchor and never retries via
-- the legacy provider.
batchedFailureLeg :: FilePath -> IO ()
batchedFailureLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  providerCalls <- newIORef ([] :: [FilePath])
  seamCalls <- newIORef []
  let provider path = do
        modifyIORef' providerCalls (++ [path])
        providerWithCopy (sliceTable slice) path
      verifier _ = pure (Left "controlled batch refusal")
  outcome <- reuseBootArchiveWithBindingVerifier verifier provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam seamCalls) []
  check "batch-failure-anchor" (case outcome of
    Left refusal -> archiveRefusalCode refusal == ArchiveDigestMismatch
      && archiveRefusalPath refusal == "sha256sum batch"
      && "controlled batch refusal" `isInfixOf` archiveRefusalDetail refusal
    Right _ -> False)
  hashed <- readIORef providerCalls
  check "batch-failure-no-provider-fallback" (null hashed)
  seam <- readIORef seamCalls
  check "batch-failure-no-seam" (null seam)
  contents <- listDirectory (sliceStaging slice)
  check "batch-failure-no-staging" (null contents)

archiveBindings :: Slice -> [(FilePath, String)]
archiveBindings slice =
  [ (sliceArchive slice, shaD)
  , (sliceIndex slice, shaB)
  ] ++ sliceDocs slice
    ++ [(sliceFeature slice, shaE)]
    ++ [(sliceLicDir slice </> "LICENSE", shaF)]
    ++ [ (bcprovJar (sliceLayout slice), shaA)
       , (compilerJar (sliceLayout slice), shaB)
       , (rtsJar (sliceLayout slice), shaC)
       ]

-- | Positive leg: full reuse, seam invocation, receipt evidence and
-- owned cleanup of both the copy and its staging directory.
positiveLeg :: FilePath -> IO ()
positiveLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  archSize <- getFileSize (sliceArchive slice)
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  case outcome of
    Right (ReuseAccepted (ArchiveReused arch idx docs ident copy bytes)) -> do
      check "positive-arch" (arch == shaD)
      check "positive-index" (idx == shaB)
      check "positive-docs" (docs == sliceDocs slice)
      check "positive-identity"
        (ident == ManifestIdentity shaA "9.14" "jdk-25" "boot-archiver-1"
          ReferenceJavaBootstrap cannedProfile shaE [("LICENSE", shaF)] shaR)
      check "positive-bytes" (bytes == archSize && bytes > 0)
      calls <- readIORef log
      check "positive-seam" (calls == [copy])
      gone <- doesFileExist copy
      check "positive-copy-cleaned" (not gone)
      contents <- listDirectory (sliceStaging slice)
      check "positive-staging-cleaned" (null contents)
    _ -> throwIO (userError "FAIL positive: expected ReuseAccepted")

-- | A fresh path that collides with a bound boot document declines
-- explicitly: no seam call, no staging.
declineLeg :: FilePath -> IO ()
declineLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  colliding <- case sliceDocs slice of
    (path, _) : _ -> pure path
    [] -> throwIO (userError "FAIL decline: fixture has no boot documents")
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) [colliding]
  case outcome of
    Right (ReuseDeclined _) -> do
      calls <- readIORef log
      check "decline-no-seam" (null calls)
      contents <- listDirectory (sliceStaging slice)
      check "decline-no-staging" (null contents)
    _ -> throwIO (userError "FAIL decline: expected ReuseDeclined")

-- | Non-colliding fresh user modules are normal alongside boot reuse
-- (adopted R940): reuse is accepted, the seam runs, and owned staging
-- is still cleaned up.
freshAlongsideLeg :: FilePath -> IO ()
freshAlongsideLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) ["Main.hs"]
  case outcome of
    Right (ReuseAccepted (ArchiveReused arch _ _ _ copy bytes)) -> do
      check "alongside-arch" (arch == shaD && bytes > 0)
      calls <- readIORef log
      check "alongside-seam" (calls == [copy])
      gone <- doesFileExist copy
      check "alongside-copy-cleaned" (not gone)
      contents <- listDirectory (sliceStaging slice)
      check "alongside-staging-cleaned" (null contents)
    _ -> throwIO (userError "FAIL alongside: expected ReuseAccepted")

-- | Archive digest drift refuses as a mismatch with both digests
-- quoted, before any staging exists.
mismatchLeg :: FilePath -> IO ()
mismatchLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let table =
        [(path, if path == sliceArchive slice then shaC else sha)
          | (path, sha) <- sliceTable slice]
  outcome <- runStd slice table
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "mismatch-archive" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ sliceArchive slice
      ++ ": expected " ++ shaD ++ ", observed " ++ shaC ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "mismatch-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "mismatch-no-staging" (null contents)

-- | Writer identity drift refuses as stale; nothing is published.
staleLeg :: FilePath -> IO ()
staleLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let expect = (expectFor (sliceArchive slice) (sliceIndex slice))
        { expectWriterVersion = "other-writer" }
  outcome <- runStd slice (sliceTable slice) expect
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "stale-writer" ArchiveStale
    "boot archive manifest is stale: writer version changed since the archive was built; refusing reuse"
    outcome
  calls <- readIORef log
  check "stale-no-seam" (null calls)

-- | Missing archive refuses before any digest or staging.
missingArchiveLeg :: FilePath -> IO ()
missingArchiveLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  removeFile (sliceArchive slice)
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "missing-archive" ArchiveMissing
    ("boot archive archive file is missing: " ++ sliceArchive slice ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "missing-archive-no-seam" (null calls)

-- | Missing index refuses before any digest or staging.
missingIndexLeg :: FilePath -> IO ()
missingIndexLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  removeFile (sliceIndex slice)
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "missing-index" ArchiveMissing
    ("boot archive index file is missing: " ++ sliceIndex slice ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "missing-index-no-seam" (null calls)

-- | Missing manifest refuses before anything is read.
missingManifestLeg :: FilePath -> IO ()
missingManifestLeg dir = do
  slice <- prepareStd dir
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "missing-manifest" ArchiveMissing
    ("boot archive manifest is missing: " ++ sliceManifestPath slice ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "missing-manifest-no-seam" (null calls)

-- | An archive entry outside the manifest inventory refuses as an
-- unexpected class, naming the entry. The fixture archive carries the
-- extra entry while the written manifest inventories only the bound
-- classes (an archive and manifest that agree would be a positive, not
-- a negative).
extraClassLeg :: FilePath -> IO ()
extraClassLeg dir = do
  slice <- prepare dir stdDocs stdLicenses
    (stdClasses ++ [("zzz/Extra.class", "extra")]) True
  writeSliceManifest slice
    ((sliceManifest slice)
      { fmClasses = sort [name | (name, _) <- stdClasses]
      , fmLinks = sort [linkOf name | (name, _) <- stdClasses] })
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "unexpected-class" ArchiveUnexpectedClass
    "boot archive holds entry outside the manifest class and link inventory: zzz/Extra.class; refusing reuse"
    outcome
  calls <- readIORef log
  check "unexpected-class-no-seam" (null calls)

-- | A manifest class absent from the stored bytes refuses as
-- missing, naming the entry.
missingClassLeg :: FilePath -> IO ()
missingClassLeg dir = do
  slice <- prepareStd dir
  let fm = (sliceManifest slice)
        { fmClasses = ["a/B.class", "a/C.class", "gone/Gone.class"]
        , fmLinks = ["a/B.link.json", "a/C.link.json", "gone/Gone.link.json"] }
  writeSliceManifest slice fm
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "missing-entry" ArchiveMissing
    "boot archive entry is missing from the stored bytes: gone/Gone.class; refusing reuse"
    outcome
  calls <- readIORef log
  check "missing-entry-no-seam" (null calls)

-- | A manifest document outside the bound index refuses as a cached
-- user module, before any file existence check.
cachedUserLeg :: FilePath -> IO ()
cachedUserLeg dir = do
  slice <- prepareStd dir
  let fm = (sliceManifest slice)
        { fmDocs = fmDocs (sliceManifest slice) ++ [("user/Extra.json", shaC)] }
  writeSliceManifest slice fm
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "cached-user-entry" ArchiveCachedUser
    ("boot archive manifest lists documents outside the bound boot index: "
      ++ takeDirectory (sliceManifestPath slice) </> "user/Extra.json"
      ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "cached-user-no-seam" (null calls)

-- | A refusing seam fails the run after the at-use recheck, with
-- owned staging still cleaned up.
seamRefusalLeg :: FilePath -> IO ()
seamRefusalLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (\_ -> pure (Left "boom")) (sliceStaging slice) []
  expectRefusal "seam-refused" ArchiveStageFailure
    "boot archive publish seam refused: boom; refusing reuse"
    outcome
  contents <- listDirectory (sliceStaging slice)
  check "seam-refused-cleaned" (null contents)

-- | License byte drift refuses as a mismatch on the license path.
licenseDriftLeg :: FilePath -> IO ()
licenseDriftLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let licPath = sliceLicDir slice </> "LICENSE"
      table = [(path, if path == licPath then shaA else sha)
        | (path, sha) <- sliceTable slice]
  outcome <- runStd slice table
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "license-mismatch" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ licPath
      ++ ": expected " ++ shaF ++ ", observed " ++ shaA ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "license-mismatch-no-seam" (null calls)

-- | An uninventoried license file on disk refuses as stale installer
-- state.
licenseExtraLeg :: FilePath -> IO ()
licenseExtraLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  writeFile (sliceLicDir slice </> "EXTRA") "extra-license"
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "license-extra" ArchiveStale
    ("boot archive manifest is stale: licenses changed since the archive was built (EXTRA)"
      ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "license-extra-no-seam" (null calls)

-- | Nested license tree (Source113 integration): the installed
-- license directory is a tree, so an inventory with '/'-separated
-- relative paths reuses with the nested bindings in the receipt.
nestedLicenseLeg :: FilePath -> IO ()
nestedLicenseLeg dir = do
  slice <- prepare dir stdDocs
    [("LICENSE", "license-text", shaF), ("ghcjvm/LICENSE", "nested-text", shaA)]
    stdClasses True
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let expect = (expectFor (sliceArchive slice) (sliceIndex slice))
        { expectLicenses = [("LICENSE", shaF), ("ghcjvm/LICENSE", shaA)] }
  outcome <- runStd slice (sliceTable slice) expect
    (stubSeam log) (sliceStaging slice) []
  case outcome of
    Right (ReuseAccepted (ArchiveReused _ _ _ ident copy bytes)) -> do
      check "nested-licenses-accepted" True
      check "nested-licenses-identity"
        (identityLicenses ident == [("LICENSE", shaF), ("ghcjvm/LICENSE", shaA)])
      check "nested-licenses-bytes" (bytes > 0)
      calls <- readIORef log
      check "nested-licenses-seam" (calls == [copy])
      contents <- listDirectory (sliceStaging slice)
      check "nested-licenses-cleaned" (null contents)
    _ -> throwIO (userError "FAIL nested-licenses: expected ReuseAccepted")

-- | An uninventoried nested license entry refuses as stale installer
-- state, naming the relative path.
nestedLicenseExtraLeg :: FilePath -> IO ()
nestedLicenseExtraLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  createDirectoryIfMissing True (sliceLicDir slice </> "ghcjvm")
  writeFile (sliceLicDir slice </> "ghcjvm" </> "EXTRA") "extra-license"
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "nested-license-extra" ArchiveStale
    ("boot archive manifest is stale: licenses changed since the archive was built (ghcjvm/EXTRA)"
      ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "nested-license-extra-no-seam" (null calls)

-- | A non-absolute staging parent refuses before minting.
relativeStagingLeg :: FilePath -> IO ()
relativeStagingLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) "relative" []
  expectRefusal "staging-relative" ArchiveStageFailure
    "boot archive staging parent is not absolute; refusing reuse"
    outcome
  calls <- readIORef log
  check "staging-relative-no-seam" (null calls)

-- | A stored manifest entry with a nonzero body size and executable
-- attribute is read from its valid local header, then refuses naming the
-- attribute. This pins the local-header size field before manifest bytes
-- are inspected; filename allowance alone never clears the entry.
executableManifestLeg :: FilePath -> IO ()
executableManifestLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  writeZip (sliceArchive slice)
    (stdClasses ++ [(linkOf name, "link:" ++ name) | (name, _) <- stdClasses]
      ++ [(manifestEntryName, "Manifest-Version: 1.0\nMain-Class: Main\n")])
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "stored-manifest-nonempty-body" ArchiveExecutableEntry
    "boot archive manifest entry declares executable-entry metadata (Main-Class); refusing reuse"
    outcome
  calls <- readIORef log
  check "executable-manifest-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "executable-manifest-no-staging" (null contents)

-- | The paired per-class Linker documents ride the standard slice
-- archive (written by 'prepare') and the positive leg above reuses
-- them. An uninventoried @.link.json@ entry is not an allowed extra:
-- it refuses as an unexpected entry, naming the document.
extraLinkLeg :: FilePath -> IO ()
extraLinkLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  writeZip (sliceArchive slice)
    (stdClasses
      ++ [(linkOf name, "link:" ++ name) | (name, _) <- stdClasses]
      ++ [(manifestEntryName, "Manifest-Version: 1.0\n")
        , ("META-INF/boot.link.json", "{}")])
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "unexpected-link" ArchiveUnexpectedClass
    "boot archive holds entry outside the manifest class and link inventory: META-INF/boot.link.json; refusing reuse"
    outcome
  calls <- readIORef log
  check "unexpected-link-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "unexpected-link-no-staging" (null contents)

-- | An inventoried Linker document absent from the stored bytes
-- refuses as missing, naming the document.
missingLinkLeg :: FilePath -> IO ()
missingLinkLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  writeZip (sliceArchive slice)
    (stdClasses
      ++ [(linkOf name, "link:" ++ name) | (name, _) <- take 1 stdClasses]
      ++ [(manifestEntryName, "Manifest-Version: 1.0\n")])
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "missing-link" ArchiveMissing
    "boot archive entry is missing from the stored bytes: a/C.link.json; refusing reuse"
    outcome
  calls <- readIORef log
  check "missing-link-no-seam" (null calls)

-- | A duplicate stored entry name refuses, naming the entry.
duplicateLeg :: FilePath -> IO ()
duplicateLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  writeZip (sliceArchive slice)
    (stdClasses
      ++ [(linkOf name, "link:" ++ name) | (name, _) <- stdClasses]
      ++ [("a/B.class", "duplicate-bytes")
        , (manifestEntryName, "Manifest-Version: 1.0\n")])
  log <- newIORef []
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "duplicate-entry" ArchiveUnexpectedClass
    "boot archive holds a duplicate entry name in the stored bytes: a/B.class; refusing reuse"
    outcome
  calls <- readIORef log
  check "duplicate-entry-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "duplicate-entry-no-staging" (null contents)

-- | A symlinked bound document refuses as an untrusted input (not a
-- missing one): no seam call, no staging, and the refusal names the link.
symlinkLeg :: FilePath -> IO ()
symlinkLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  victim <- case sliceDocs slice of
    (path, _) : _ -> pure path
    [] -> throwIO (userError "FAIL symlink: fixture has no boot documents")
  removeFile victim
  createSymbolicLink (sliceIndex slice) victim
  outcome <- runStd slice (sliceTable slice)
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (stubSeam log) (sliceStaging slice) []
  expectRefusal "symlink-doc" ArchiveStageFailure
    ("boot archive document is not a canonical owned regular file: " ++ victim
      ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "symlink-doc-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "symlink-doc-no-staging" (null contents)

-- | Caller digest provider that flips the archive digest to a drifted
-- value once the establish-time calls (nine ordered bindings plus the
-- copy check) are done, so the at-use recheck observes the mutation.
driftProvider :: [(FilePath, String)] -> FilePath -> IORef Int -> DigestProvider
driftProvider table archivePath ref path = do
  n <- readIORef ref
  modifyIORef' ref (+ 1)
  if n >= 10 && path == archivePath
    then pure (Right shaC)
    else providerWithCopy table path

-- | Byte drift between establish and use refuses at the at-use recheck:
-- no seam call, and owned staging is still cleaned up.
atUseDriftLeg :: FilePath -> IO ()
atUseDriftLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  counter <- newIORef 0
  let provider = driftProvider (sliceTable slice) (sliceArchive slice) counter
  outcome <- reuseBootArchive provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam log) []
  expectRefusal "atuse-drift" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ sliceArchive slice
      ++ ": expected " ++ shaD ++ ", observed " ++ shaC ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "atuse-drift-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "atuse-drift-no-staging" (null contents)

-- | Caller digest provider that models a post-establish mutation of a
-- producer artifact: once the recheck phase begins (nine ordered
-- bindings plus the copy check), the RTS file is rewritten on disk
-- and its digest flips. The ownership re-proof still passes (a
-- regular owned file), so only the byte re-verification can refuse.
-- The stub provider is the check's stand-in for bytes (it returns
-- canned digests regardless of file content), exactly like
-- 'driftProvider' for the archive; the on-disk rewrite keeps the
-- modeled window honest if the provider ever becomes content-aware.
mutateProducerProvider :: Slice -> [(FilePath, String)] -> IORef Int -> DigestProvider
mutateProducerProvider slice table ref path = do
  n <- readIORef ref
  modifyIORef' ref (+ 1)
  if n >= 10
    then do
      writeFile (rtsJar (sliceLayout slice)) "mutated-rts-bytes"
      if path == rtsJar (sliceLayout slice)
        then pure (Right shaA)
        else providerWithCopy table path
    else providerWithCopy table path

-- | Producer artifact mutated between establish and use refuses at the
-- at-use byte re-verification: no seam call, and owned staging is
-- still cleaned up. The existing drift leg flips only the archive
-- digest; this leg proves the newly bound producer inputs are
-- re-hashed from the caller-derived layout paths before publication.
producerMutateLeg :: FilePath -> IO ()
producerMutateLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  counter <- newIORef 0
  let provider = mutateProducerProvider slice (sliceTable slice) counter
      rts = rtsJar (sliceLayout slice)
  outcome <- reuseBootArchive provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam log) []
  expectRefusal "producer-mutated" ArchiveDigestMismatch
    ("boot archive byte mismatch for " ++ rts
      ++ ": expected " ++ shaC ++ ", observed " ++ shaA ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "producer-mutated-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "producer-mutated-no-staging" (null contents)

-- | Caller digest provider that swaps the manifest file (writer
-- drift) once the owned copy is hashed: the establish leg passes
-- over the bound manifest, while the at-use re-read observes the
-- swapped document. The copy path is identified exactly the way the
-- canned copy fallback is (by file name), so the trigger stays
-- aligned with the provider it wraps.
swapManifestProvider :: Slice -> FixtureManifest -> [(FilePath, String)] -> DigestProvider
swapManifestProvider slice fm table path =
  if takeFileName path == "boot-archive.jar"
    then do
      writeFile (sliceManifestPath slice) (renderFixture fm)
      providerWithCopy table path
    else providerWithCopy table path

-- | Manifest swap between establish and use refuses as stale at the
-- at-use recheck: no seam call, and owned staging is still cleaned
-- up.
atUseManifestSwapLeg :: FilePath -> IO ()
atUseManifestSwapLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let swapped = (sliceManifest slice) { fmWriter = "other-writer" }
      provider = swapManifestProvider slice swapped (sliceTable slice)
  outcome <- reuseBootArchive provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam log) []
  expectRefusal "atuse-manifest-swap" ArchiveStale
    "boot archive manifest changed between establish and use; refusing reuse"
    outcome
  calls <- readIORef log
  check "atuse-manifest-swap-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "atuse-manifest-swap-no-staging" (null contents)

-- | Caller digest provider that plants an uninventoried license file
-- once the owned copy is hashed: the establish leg passes over the
-- exact inventory, while the at-use re-listing observes the added
-- installer state.
addLicenseProvider :: Slice -> [(FilePath, String)] -> DigestProvider
addLicenseProvider slice table path =
  if takeFileName path == "boot-archive.jar"
    then do
      writeFile (sliceLicDir slice </> "EXTRA") "extra-license"
      providerWithCopy table path
    else providerWithCopy table path

-- | License file added between establish and use refuses as stale
-- installer state at the at-use re-listing: no seam call, and owned
-- staging is still cleaned up. (The establish-time license-extra leg
-- covers the same drift planted before the run; this leg proves the
-- at-use recheck derives a fresh listing instead of trusting the
-- establish-time one, so it refuses where the old self-context
-- recheck accepted.)
atUseLicenseAddLeg :: FilePath -> IO ()
atUseLicenseAddLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let provider = addLicenseProvider slice (sliceTable slice)
  outcome <- reuseBootArchive provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam log) []
  expectRefusal "atuse-license-add" ArchiveStale
    ("boot archive manifest is stale: licenses changed since the archive was built (EXTRA)"
      ++ "; refusing reuse")
    outcome
  calls <- readIORef log
  check "atuse-license-add-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "atuse-license-add-no-staging" (null contents)

-- | Caller digest provider that vouches every establishing binding but
-- lies about the owned copy: the staged copy basename never collides
-- with the archive basename (@boot-library.jar@), so the basename
-- fallback identifies the copy exactly with no call counting.
lyingCopyProvider :: [(FilePath, String)] -> DigestProvider
lyingCopyProvider table path =
  if takeFileName path == "boot-archive.jar"
    then pure (Right shaC)
    else providerWithCopy table path

-- | A forged copy digest refuses at the copy binding: size equality
-- alone never vouches bytes. No seam call, and owned staging is still
-- cleaned up.
copyDigestMismatchLeg :: FilePath -> IO ()
copyDigestMismatchLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  let provider = lyingCopyProvider (sliceTable slice)
  outcome <- reuseBootArchive provider
    (expectFor (sliceArchive slice) (sliceIndex slice))
    (resourcesFor (sliceLayout slice) (sliceDocs slice))
    (sliceStaging slice) (stubSeam log) []
  check "copy-digest-mismatch" (case outcome of
    Left refusal -> archiveRefusalCode refusal == ArchiveDigestMismatch
      && (sliceStaging slice ++ "/") `isPrefixOf` archiveRefusalPath refusal
      && takeFileName (archiveRefusalPath refusal) == "boot-archive.jar"
      && ("expected " ++ shaD ++ ", observed " ++ shaC ++ "; refusing reuse")
        `isInfixOf` archiveRefusalDetail refusal
    Right _ -> False)
  calls <- readIORef log
  check "copy-digest-mismatch-no-seam" (null calls)
  contents <- listDirectory (sliceStaging slice)
  check "copy-digest-mismatch-no-staging" (null contents)

-- | An async exception (cancellation) while the seam runs still removes
-- owned staging: the exception propagates to the caller and nothing is
-- left behind.
cancellationLeg :: FilePath -> IO ()
cancellationLeg dir = do
  slice <- prepareStd dir
  writeSliceManifest slice (sliceManifest slice)
  log <- newIORef []
  started <- newEmptyMVar
  blocked <- newEmptyMVar :: IO (MVar ())
  resultVar <- newEmptyMVar
  let seam path = do
        modifyIORef' log (path :)
        putMVar started ()
        takeMVar blocked
        pure (Right ())
  worker <- forkIO (do
    outcome <- try (runStd slice (sliceTable slice)
      (expectFor (sliceArchive slice) (sliceIndex slice))
      seam (sliceStaging slice) [])
    putMVar resultVar outcome)
  takeMVar started
  killThread worker
  outcome <- takeMVar resultVar
  check "cancel-propagates" (case outcome of
    Left ThreadKilled -> True
    _ -> False)
  calls <- readIORef log
  case calls of
    [copy] -> do
      check "cancel-seam-entered" True
      gone <- doesFileExist copy
      check "cancel-copy-cleaned" (not gone)
    _ -> throwIO (userError "FAIL cancel: expected one seam call")
  contents <- listDirectory (sliceStaging slice)
  check "cancel-cleaned" (null contents)

-- | Entry legs over fresh synthesized slices.
ioLegs :: FilePath -> IO ()
ioLegs root = do
  positiveLeg (root </> "positive")
  batchedPositiveLeg (root </> "batched-positive")
  batchedMismatchLeg (root </> "batched-mismatch")
  batchedProtocolRefusalLeg (root </> "batched-protocol")
  batchedAtUseMutationLeg (root </> "batched-atuse-mutation")
  batchedFailureLeg (root </> "batched-failure")
  declineLeg (root </> "decline")
  freshAlongsideLeg (root </> "alongside")
  mismatchLeg (root </> "mismatch")
  staleLeg (root </> "stale")
  missingArchiveLeg (root </> "missing-archive")
  missingIndexLeg (root </> "missing-index")
  missingManifestLeg (root </> "missing-manifest")
  extraClassLeg (root </> "extra-class")
  executableManifestLeg (root </> "executable-manifest")
  extraLinkLeg (root </> "extra-link")
  missingLinkLeg (root </> "missing-link")
  duplicateLeg (root </> "duplicate")
  missingClassLeg (root </> "missing-class")
  cachedUserLeg (root </> "cached-user")
  symlinkLeg (root </> "symlink")
  atUseDriftLeg (root </> "atuse-drift")
  producerMutateLeg (root </> "producer-mutated")
  atUseManifestSwapLeg (root </> "atuse-manifest-swap")
  atUseLicenseAddLeg (root </> "atuse-license-add")
  copyDigestMismatchLeg (root </> "copy-digest-mismatch")
  seamRefusalLeg (root </> "seam-refusal")
  cancellationLeg (root </> "cancellation")
  licenseDriftLeg (root </> "license-drift")
  licenseExtraLeg (root </> "license-extra")
  nestedLicenseLeg (root </> "nested-licenses")
  nestedLicenseExtraLeg (root </> "nested-license-extra")
  relativeStagingLeg (root </> "relative-staging")

-- | Check runner: pure legs, zip legs, then one fresh slice per
-- entry leg. The owned root is removed afterwards even on failure.
main :: IO ()
main = do
  root <- mintRoot
  outcome <- try (do
    pureLegs
    zipLegs (root </> "zip")
    ioLegs root) :: IO (Either IOException ())
  _ <- try (removeDirectoryRecursive root) :: IO (Either IOException ())
  case outcome of
    Left err -> throwIO err
    Right () -> putStrLn "boot archive reuse checks passed"
