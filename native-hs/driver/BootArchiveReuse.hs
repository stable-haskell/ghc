{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Installed boot-library archive reuse (Goal29 Source108 bootstrap slice).
--
-- A prebuilt boot-library archive (a program library JAR built once from
-- the validated boot documents) is described by an installer-owned JSON
-- manifest, @boot-archive-manifest\/1@, kept beside the bootlib index.
-- This module re-derives the expected manifest from bound inputs,
-- byte-verifies the stored archive, copies it to uniquely-owned staging,
-- rechecks manifest and bytes at use, binds the copied bytes, and hands
-- the copy to the caller-wired mechanical publication seam
-- ('PublishSeam', the existing Java-owned @appendOwned@ path). It never
-- reimplements assembly, never runs semantic validation itself, and never
-- routes fresh user modules to semantic Java: fresh modules are normal
-- alongside reuse and only a fresh path that collides with a bound boot
-- document declines explicitly ('ReuseDeclined').
--
-- Ordering (first refusal wins, in this order):
--
-- 1. manifest file present ('ArchiveMissing');
-- 2. manifest readable, bounded (1 MiB) and well-formed, exact schema tag
--    and exact key set ('ArchiveMalformed');
-- 3. no executable-entry metadata ('ArchiveExecutableEntry');
-- 4. manifest documents equal the bound boot index documents exactly:
--    extras are cached user modules ('ArchiveCachedUser'), anything else
--    is ('ArchiveStale');
-- 5. remaining manifest fields equal the bound expectation: archive and
--    index paths and digests, frontend, pinned toolchain, writer, full
--    profile tuple, producer provenance and source-to-class producer
--    receipt, feature manifest digest and license inventory
--    ('ArchiveStale'; every digest is additionally byte-verified live
--    at stage 7, while stage 5 binds the manifest claims to driver
--    values);
-- 6. files present: archive, index, every bound document, the feature
--    manifest (@native.json@), every inventoried license
--    ('ArchiveMissing');
-- 7. digests over the exact stored bytes equal the manifest claims, in
--    the order archive, index, documents (index order), feature
--    manifest, licenses (sorted) ('ArchiveDigestMismatch');
-- 8. the archive's actual zip entry inventory equals the manifest class
--    inventory (plus the optional @META-INF\/MANIFEST.MF@ and
--    installer-required @*.link.json@ link metadata): duplicate stored
--    names ('ArchiveUnexpectedClass'), missing inventoried entries
--    ('ArchiveMissing'), anything else ('ArchiveUnexpectedClass'); the
--    stored manifest entry must not declare executable-entry
--    attributes ('ArchiveExecutableEntry');
-- 9. uniquely-owned staging plus exclusive copy, size equality, copied
--    bytes bound through the caller provider
--    ('ArchiveStageFailure' \/ 'ArchiveDigestMismatch');
-- 10. at-use recheck from a fresh context (manifest re-read and
--    re-parse equality, bindings re-derived against the live
--    expectation and resources, license inventory re-listed,
--    ownership re-proved, plus every establish-time byte binding and
--    the copy digest) immediately before the publish seam
--    ('ArchiveStale' \/ 'ArchiveDigestMismatch');
-- 11. mechanical publication through the caller seam, then owned cleanup
--    ('ArchiveStageFailure' on a seam refusal).
--
-- SHA digests alone are never sufficient: every accepted byte set is
-- bound to the full manifest (ordered index, identities, profile,
-- provenance). Native boot semantic validation and its receipts are
-- untouched: this module takes the driver's bound documents as inputs
-- and neither consults nor alters 'BootNativeGate' state.
--
-- Installer obligations (Root builds the installer side): the manifest
-- lives at @<share\/ghc-jvm\/boot-archive-manifest.json@; the archive is
-- a single-disk non-zip64 zip whose entries are exactly the manifest
-- classes plus an optional @META-INF\/MANIFEST.MF@ (no directory
-- entries); @bootstrap_only@ is @true@; the writer version recorded here
-- must equal the driver's bound writer identity.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck plus execution are owed to a Root strict window; no
-- GHC\/JVM execution happened here.
module BootArchiveReuse
  ( manifestSchemaVersion
  , linkSchemaProfileKey
  , currentLinkSchema
  , manifestFileName
  , manifestEntryName
  , ProducerKind (..)
  , producerKindText
  , ManifestIdentity (..)
  , BootArchiveExpectation (..)
  , BootArchiveManifest (..)
  , BootArchiveRefusal (..)
  , ArchiveRefusalCode (..)
  , archiveRefusalExitCode
  , renderBootArchiveRefusal
  , BootArchiveReuse (..)
  , mkBootCompiled
  , renderBootArchiveReuse
  , ReuseDecision (..)
  , PublishSeam
  , BindingVerifier
  , manifestPathOf
  , parseBootArchiveManifest
  , checkManifestBindings
  , declineForFresh
  , readZipEntryNames
  , walkLicenseTree
  , reuseBootArchive
  , reuseBootArchiveWithBindingVerifier
  ) where

import Control.Exception
  ( IOException
  , catch
  , evaluate
  , finally
  , mask
  , mask_
  , try
  )
import Data.Bits ((.&.))
import Data.Char (chr, toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sort)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr)
import InstalledResources
  ( BootDoc (..)
  , DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  )
import Jstg.Json (JVal (..), parseJson)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , doesFileExist
  , getFileSize
  , listDirectory
  , removeDirectory
  , removeFile
  )
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
import System.IO
  ( Handle
  , IOMode (ReadMode)
  , SeekMode (AbsoluteSeek, RelativeSeek)
  , hClose
  , hFileSize
  , hGetBuf
  , hGetContents
  , hPutBuf
  , hSeek
  , hSetEncoding
  , utf8
  , withBinaryFile
  , withFile
  )
import System.Posix.Files
  ( FileStatus
  , fileMode
  , fileOwner
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , setFileMode
  )
import System.Posix.IO
  ( OpenMode (WriteOnly)
  , closeFd
  , creat
  , defaultFileFlags
  , exclusive
  , fdToHandle
  , openFd
  )
import System.Posix.Process (getProcessID)
import System.Posix.User (getEffectiveUserID)

-- | Versioned manifest document tag. The tag is compared exactly; any
-- other schema refuses before any byte is trusted.
-- | Accepted manifest schema. Schema 2 adds the installer-required
-- Linker metadata inventory (@link_metadata@, exact-paired with the
-- class inventory) and the bound compiler-artifact inputs
-- (@producer_inputs@, cross-checked against the driver's verified
-- snapshots). Schema 1 manifests no longer parse: the old tag meant
-- "link metadata merely allowed", which misdescribed the required
-- Linker contract, so the revision is explicit rather than a silent
-- same-tag meaning change.
manifestSchemaVersion :: String
manifestSchemaVersion = "boot-archive-manifest/2"

-- | Profile key binding the INV-COMP-008 link cache epoch inside the
-- existing free-form profile map (no new manifest key). The real
-- emitters unconditionally bind it; the consumer binds the same row
-- via @InstalledResources.expectedProfile@.
linkSchemaProfileKey :: String
linkSchemaProfileKey = "ghc_jvm_link_schema"

-- | Current link cache epoch. Exact string @3@: absent, @2@, @3.0@,
-- or any other value is stale on either side of the binding check.
currentLinkSchema :: String
currentLinkSchema = "3"

-- | Manifest file name inside the bootlib index directory.
manifestFileName :: String
manifestFileName = "boot-archive-manifest.json"

-- | The single non-class entry a stored archive may carry. Every other
-- entry in the stored bytes must be a manifest-inventoried @.class@.
manifestEntryName :: String
manifestEntryName = "META-INF/MANIFEST.MF"

-- | Manifest read cap (bytes). Mirrors the 1 MiB metadata-record bound
-- used for installer-owned records elsewhere; anything larger refuses
-- before parsing.
manifestCap :: Integer
manifestCap = 1048576

-- | Setup producer provenance. The reference-Java library is setup
-- bootstrap ONLY (never production semantics, never relabeled as
-- mechanical output); the native producer is the mechanical route.
data ProducerKind = ReferenceJavaBootstrap | NativeProducer
  deriving (Eq, Show)

-- | Canonical producer spelling used in the manifest document.
producerKindText :: ProducerKind -> String
producerKindText ReferenceJavaBootstrap = "reference-java-bootstrap"
producerKindText NativeProducer = "native"

-- | Refusal verdicts. The six verification kinds from the reuse
-- contract plus malformed-input and stage (ownership\/copy\/publish)
-- failures. Every failure path yields exactly one of these.
data ArchiveRefusalCode
  = ArchiveMissing
  | ArchiveStale
  | ArchiveDigestMismatch
  | ArchiveMalformed
  | ArchiveExecutableEntry
  | ArchiveCachedUser
  | ArchiveUnexpectedClass
  | ArchiveStageFailure
  deriving (Eq, Show)

-- | Structured reuse refusal: what kind, at which path, and why.
data BootArchiveRefusal = BootArchiveRefusal
  { archiveRefusalCode :: !ArchiveRefusalCode
  , archiveRefusalPath :: !FilePath
  , archiveRefusalDetail :: !String
  } deriving (Eq, Show)

-- | CLI exit status for a reuse refusal. Mirrors the installed-resource
-- refusal contract: 2, never 0, never a signal.
archiveRefusalExitCode :: BootArchiveRefusal -> Int
archiveRefusalExitCode _ = 2

-- | Full refusal evidence. The detail already carries the complete
-- ordered refusal string, so rendering is exact-text identity.
renderBootArchiveRefusal :: BootArchiveRefusal -> String
renderBootArchiveRefusal = archiveRefusalDetail

-- | Manifest identity and profile bindings carried in the reuse
-- receipt: the frontend, pinned toolchain and writer identities, the
-- producer provenance and the full bound profile tuple.
data ManifestIdentity = ManifestIdentity
  { identityFrontendSha256 :: !String
  , identityGhcVersion :: !String
  , identityJdkProfile :: !String
  , identityWriterVersion :: !String
  , identityProducer :: !ProducerKind
  , identityProfile :: ![(String, String)]
  , identityFeatureSha256 :: !String
  , identityLicenses :: ![(String, String)]
  , identityProducerReceipt :: !String
  } deriving (Eq, Show)

-- | Caller-bound expectation the stored manifest is re-derived
-- against: the bound installed paths and their driver-held digests
-- (the actual compiler artifact identities), the verified frontend
-- identity, the pinned toolchain and writer identities, the required
-- producer provenance and source-to-class producer receipt, and the
-- full bound profile tuple (source, JSTG, RTS, JDK, machine, native
-- OS\/architecture) plus the feature manifest and license bindings as
-- agreed with the installer. The driver builds this from discovery
-- plus its verified dependency snapshots; nothing here is inferred
-- from the archive itself.
data BootArchiveExpectation = BootArchiveExpectation
  { expectArchiveFile :: !FilePath
  , expectArchiveSha256 :: !String
  , expectIndexFile :: !FilePath
  , expectIndexSha256 :: !String
  , expectFrontendSha256 :: !String
  , expectGhcVersion :: !String
  , expectJdkProfile :: !String
  , expectWriterVersion :: !String
  , expectProducer :: !ProducerKind
  , expectProducerReceipt :: !String
  , expectProfile :: ![(String, String)]
  , expectFeatureSha256 :: !String
  , expectLicenses :: ![(String, String)]
  , expectProducerInputs :: ![(String, String)]
  } deriving (Eq, Show)

-- | Parsed manifest value. Document paths are resolved against the
-- manifest directory (relative) or taken as-is (absolute), exactly
-- like boot-index documents. The class inventory is the strictly
-- sorted unique entry list the stored bytes must match.
data BootArchiveManifest = BootArchiveManifest
  { manifestArchivePath :: !FilePath
  , manifestArchiveSha256 :: !String
  , manifestIndexPath :: !FilePath
  , manifestIndexSha256 :: !String
  , manifestDocs :: ![(FilePath, String)]
  , manifestFrontendSha256 :: !String
  , manifestGhcVersion :: !String
  , manifestJdkProfile :: !String
  , manifestWriterVersion :: !String
  , manifestProducer :: !ProducerKind
  , manifestProducerReceipt :: !String
  , manifestProfile :: ![(String, String)]
  , manifestFeatureSha256 :: !String
  , manifestLicenses :: ![(String, String)]
  , manifestClasses :: ![String]
  , manifestLinkMetadata :: ![String]
  , manifestProducerInputs :: ![(String, String)]
  } deriving (Eq, Show)

-- | Reuse-vs-compile discriminator returned to the driver.
-- 'ArchiveReused' carries the archive bytes hash actually copied, the
-- ordered index and document hashes verified, the manifest identity
-- and profile bindings, and the owned copy path plus byte count. It
-- carries NO compile argv by construction: a reuse is never evidenced
-- by a compile command. 'BootCompiled' is built only by the driver on
-- the ordinary route through 'mkBootCompiled' with the observed real
-- argv; nothing here fabricates one.
data BootArchiveReuse
  = ArchiveReused
    { reusedArchiveSha256 :: !String
    , reusedIndexSha256 :: !String
    , reusedDocBindings :: ![(FilePath, String)]
    , reusedManifestIdentity :: !ManifestIdentity
    , reusedCopyPath :: !FilePath
    , reusedCopyBytes :: !Integer
    }
  | BootCompiled
    { compiledArgv :: ![String]
    , compiledOutput :: !FilePath
    , compiledBytes :: !Integer
    }
  deriving (Eq, Show)

-- | Smart constructor for the compile leg. An empty argv, an empty
-- output path or a non-positive byte count refuses: no leg may invent
-- compile evidence for a reuse.
mkBootCompiled :: [String] -> FilePath -> Integer -> Either String BootArchiveReuse
mkBootCompiled argv output bytes
  | null argv = Left "boot compile receipt needs the observed compile argv; refusing to fabricate one"
  | null output = Left "boot compile receipt needs the published output path"
  | bytes < 1 = Left "boot compile receipt needs a positive published byte count"
  | otherwise = Right (BootCompiled argv output bytes)

-- | Evidence rendering. The reuse leg renders identity, bindings, copy
-- path and byte count; it can never render a compile argv because the
-- constructor carries none.
renderBootArchiveReuse :: BootArchiveReuse -> String
renderBootArchiveReuse (ArchiveReused archive index docs identity copy bytes) =
  intercalate "\n"
    ( [ "boot archive reused"
      , "archive_sha256 " ++ archive
      , "index_sha256 " ++ index
      , "documents " ++ show (length docs)
      ]
      ++ ["document " ++ path ++ " " ++ sha | (path, sha) <- docs]
      ++ [ "frontend_sha256 " ++ identityFrontendSha256 identity
         , "ghc_version " ++ identityGhcVersion identity
         , "jdk_profile " ++ identityJdkProfile identity
         , "writer_version " ++ identityWriterVersion identity
         , "producer " ++ producerKindText (identityProducer identity)
         , "producer_receipt " ++ identityProducerReceipt identity
         ]
      ++ ["profile " ++ key ++ "=" ++ value | (key, value) <- identityProfile identity]
      ++ [ "feature_sha256 " ++ identityFeatureSha256 identity
         ]
      ++ ["license " ++ name ++ " " ++ sha | (name, sha) <- identityLicenses identity]
      ++ [ "copy " ++ copy
         , "copy_bytes " ++ show bytes
         ]
    )
renderBootArchiveReuse (BootCompiled argv output bytes) =
  intercalate "\n"
    ( [ "boot archive compiled"
      , "compile_argv " ++ unwords argv
      , "output " ++ output
      , "output_bytes " ++ show bytes
      ]
    )

-- | Reuse entry outcome: accepted with a receipt, or declined (a fresh
-- path collides with a bound boot document, so the ordinary compile
-- route owns the colliding module). A decline is not a refusal: the
-- run proceeds, just not through here.
data ReuseDecision
  = ReuseAccepted BootArchiveReuse
  | ReuseDeclined String
  deriving (Eq, Show)

-- | Mechanical publication seam. The driver wires this to the
-- existing Java-owned @appendOwned@ path (publish the owned copy into
-- the program JAR); this module calls it and never reimplements
-- assembly. Loader\/Linker checks, full-export library data,
-- classfile restrictions and duplicate\/collision refusal are
-- preserved exactly by routing through that seam.
type PublishSeam = FilePath -> IO (Either String ())

-- | Fresh verifier for an ordered set of caller-bound path/digest pairs.
-- It returns observations in request order; the archive module checks
-- cardinality, path identity, digest shape and expected values itself.
type BindingVerifier = [(FilePath, String)] -> IO (Either String [(FilePath, String)])

-- | Fixed manifest location derived from the discovered layout: beside
-- the bootlib index. The archive itself is named inside the manifest.
manifestPathOf :: InstalledLayout -> FilePath
manifestPathOf layout = takeDirectory (bootlibIndex layout) </> manifestFileName

-- | Exact manifest key set. Unknown keys refuse (fail closed); the two
-- executable-entry spellings refuse with their own verdict below.
manifestKeys :: [String]
manifestKeys =
  [ "archive", "classes", "docs", "feature_manifest_sha256"
  , "frontend_sha256", "index", "licenses", "link_metadata", "manifest"
  , "producer", "producer_inputs", "producer_receipt_sha256", "profile"
  , "toolchain", "writer_version"
  ]

-- | Lowercase hex predicate shared by every digest check: constant time
-- per character with no per-call table allocation. Hoisted out of the
-- per-document and per-entry hot paths.
isHexLower :: Char -> Bool
isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Lowercase SHA-256 hex shape shared with the installed-resource
-- digest contract. The provider output is checked the same way.
-- One fused strict pass (see Note [B3 Native Driver Boot Perf]
-- above): the old @length@-then-@all@ spelling traversed the
-- digest twice. Verdicts are unchanged.
isHex64 :: String -> Bool
isHex64 = go (0 :: Int)
  where
    go !n [] = n == 64
    go !n (c : rest)
      | n >= 64 = False
      | isHexLower c = go (n + 1) rest
      | otherwise = False

-- | Sorted-unique copy of a list, used as the membership set
-- throughout this module. Membership is a binary search
-- ('memberSorted') over this sorted list, so the module needs no
-- @containers@ dependency: the declared-package neighbour check
-- (base\/directory\/filepath\/unix only) builds this module as-is.
sortedUnique :: Ord a => [a] -> [a]
sortedUnique = dedupAdjacent . sort
  where
    dedupAdjacent (a : b : rest)
      | a == b = dedupAdjacent (b : rest)
      | otherwise = a : dedupAdjacent (b : rest)
    dedupAdjacent xs = xs

-- | Binary-search membership in a 'sortedUnique' list. Total: the
-- length argument is the exact remaining length on every recursive
-- call, so the pivot split always finds its pivot or stops empty.
memberSorted :: Ord a => [a] -> a -> Bool
memberSorted haystack needle = go (length haystack) haystack
  where
    go 0 _ = False
    go _ [] = False
    go n ys = case splitAt (n `div` 2) ys of
      (before, pivot : after) -> case compare needle pivot of
        LT -> go (length before) before
        EQ -> True
        GT -> go (n - length before - 1) after
      (_, []) -> False

-- | Duplicate-key/duplicate-name probe over an unordered key list:
-- exactly the old duplicate-scan verdict, decided by
-- one sorted-unique pass instead of the quadratic 'nub'.
hasDuplicates :: [String] -> Bool
hasDuplicates names = length (sortedUnique names) /= length names

-- | Strictly-sorted-unique probe in one linear pass: accepts exactly the
-- inputs the old sorted-unique spelling accepted (strictly ascending,
-- hence duplicate-free), without the old quadratic scan or re-sort.
strictSortedUnique :: [String] -> Bool
strictSortedUnique [] = True
strictSortedUnique [_] = True
strictSortedUnique (first : rest@(second : _)) =
  first < second && strictSortedUnique rest

-- | First value occurring twice in a row in a sorted list, if any:
-- exactly the head the old adjacent-duplicate scan reported,
-- found by one linear scan.
firstDupSorted :: [String] -> [String]
firstDupSorted (first : rest@(second : _))
  | first == second = [first]
  | otherwise = firstDupSorted rest
firstDupSorted _ = []

-- | Exact manifest key set as a set, hoisted out of the per-key
-- membership checks in 'parseBootArchiveManifest'.
manifestKeySet :: [String]
manifestKeySet = sortedUnique manifestKeys

-- | Executable-entry attribute names as a set, hoisted out of the
-- per-line scan in 'executableAttribute'.
executableAttributeSet :: [String]
executableAttributeSet = sortedUnique executableAttributes

-- | Malformed-manifest refusal builder.
badManifest :: FilePath -> String -> Either BootArchiveRefusal a
badManifest path detail =
  Left (BootArchiveRefusal ArchiveMalformed path
    ("boot archive manifest is malformed: " ++ detail ++ "; refusing reuse"))

-- | Stale-manifest refusal builder: a bound input changed since the
-- archive was built.
staleManifest :: FilePath -> String -> Either BootArchiveRefusal a
staleManifest path field =
  Left (BootArchiveRefusal ArchiveStale path
    ("boot archive manifest is stale: " ++ field
      ++ " changed since the archive was built; refusing reuse"))

-- | Byte-mismatch refusal builder: the stored bytes do not match the
-- manifest claim.
mismatchAt :: FilePath -> String -> BootArchiveRefusal
mismatchAt path detail =
  BootArchiveRefusal ArchiveDigestMismatch path
    ("boot archive byte mismatch for " ++ path ++ ": " ++ detail
      ++ "; refusing reuse")

-- | Object lookup with duplicate-key rejection (the JSON parser
-- preserves document order and duplicates; policy stays here).
asObject :: FilePath -> String -> JVal -> Either BootArchiveRefusal [(String, JVal)]
asObject path ctx (JObj pairs)
  | not (hasDuplicates (map fst pairs)) = Right pairs
  | otherwise = badManifest path ("duplicate key in " ++ ctx)
asObject path ctx _ = badManifest path ("expected object for " ++ ctx)

-- | Required field lookup.
reqField :: FilePath -> [(String, JVal)] -> String -> Either BootArchiveRefusal JVal
reqField path pairs key = case lookup key pairs of
  Just value -> Right value
  Nothing -> badManifest path ("missing field: " ++ key)

-- | String value extraction.
asString :: FilePath -> String -> JVal -> Either BootArchiveRefusal String
asString _path _ctx (JStr text) = Right text
asString path ctx _ = badManifest path ("expected string for " ++ ctx)

-- | Array value extraction.
asArray :: FilePath -> String -> JVal -> Either BootArchiveRefusal [JVal]
asArray _path _ctx (JArr rows) = Right rows
asArray path ctx _ = badManifest path ("expected array for " ++ ctx)

-- | Boolean value extraction.
asBool :: FilePath -> String -> JVal -> Either BootArchiveRefusal Bool
asBool _path _ctx (JBool flag) = Right flag
asBool path ctx _ = badManifest path ("expected boolean for " ++ ctx)

-- | SHA-256 value extraction.
asSha :: FilePath -> String -> JVal -> Either BootArchiveRefusal String
asSha path ctx value = do
  text <- asString path ctx value
  if isHex64 text
    then Right text
    else badManifest path ("expected 64 lowercase SHA-256 hex digits for " ++ ctx)

-- | Non-empty path text without NUL bytes.
asPathText :: FilePath -> String -> JVal -> Either BootArchiveRefusal String
asPathText path ctx value = do
  text <- asString path ctx value
  if null text || '\0' `elem` text
    then badManifest path ("empty path or NUL in " ++ ctx)
    else Right text

-- | Single-line opaque token: non-empty, no controls, no DEL.
asToken :: FilePath -> String -> JVal -> Either BootArchiveRefusal String
asToken path ctx value = do
  text <- asString path ctx value
  if null text || any (\c -> c < ' ' || c == '\DEL') text
    then badManifest path ("expected single-line token for " ++ ctx)
    else Right text

-- | Resolve a manifest-relative path against the manifest directory;
-- absolute paths are accepted as-is (mirrors boot-index documents; no
-- containment guarantee is made here).
resolveManifestPath :: FilePath -> String -> Either BootArchiveRefusal FilePath
resolveManifestPath manifestPath raw
  | null raw || '\0' `elem` raw =
      badManifest manifestPath "empty path or NUL in resource path"
  | isAbsolute raw = Right (normalise raw)
  | otherwise = Right (normalise (takeDirectory manifestPath </> raw))

-- | Split on a separator (local: filepath's splitter is platform
-- dependent, entry names always use '/').
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (c : rest)
  | c == sep = "" : splitOn sep rest
  | otherwise = case splitOn sep rest of
      (first : more) -> (c : first) : more
      [] -> [[c]]

-- | Boot-library class entry shape: ASCII, slash-separated, no empty,
-- dot or dot-dot segments, no backslashes, and a @.class@ suffix.
validClassName :: String -> Bool
validClassName name =
  not (null name)
  && all (< '\128') name
  && ".class" `isSuffixOf` name
  && '\\' `notElem` name
  && not ("/" `isPrefixOf` name)
  && all segmentOk (splitOn '/' name)
  where
    segmentOk segment = not (null segment) && segment /= "." && segment /= ".."

-- | Parse one @{"path","sha256"}@ row (archive, index, document).
parsePathRow :: FilePath -> String -> JVal -> Either BootArchiveRefusal (FilePath, String)
parsePathRow manifestPath ctx value = do
  pairs <- asObject manifestPath ctx value
  case [key | (key, _) <- pairs, key `notElem` ["path", "sha256"]] of
    (bad : _) -> badManifest manifestPath ("unexpected field in " ++ ctx ++ ": " ++ bad)
    [] -> do
      raw <- reqField manifestPath pairs "path" >>= asPathText manifestPath (ctx ++ ".path")
      sha <- reqField manifestPath pairs "sha256" >>= asSha manifestPath (ctx ++ ".sha256")
      resolved <- resolveManifestPath manifestPath raw
      Right (resolved, sha)

-- | Parse the document list: non-empty, each row bound as above.
parseDocRows :: FilePath -> JVal -> Either BootArchiveRefusal [(FilePath, String)]
parseDocRows manifestPath value = do
  rows <- asArray manifestPath "docs" value
  if null rows
    then badManifest manifestPath "document list is empty"
    else mapM (parsePathRow manifestPath "docs[]") rows

-- | Parse the license inventory: sorted unique relative paths, each
-- row bound. The installed license directory is a tree
-- (per-installation subdirectories), so names are '/'-separated
-- paths relative to that directory; a bare basename stays a valid
-- single-segment path.
parseLicenseRows :: FilePath -> JVal -> Either BootArchiveRefusal [(String, String)]
parseLicenseRows manifestPath value = do
  rows <- asArray manifestPath "licenses" value
  bound <- mapM row rows
  let names = map fst bound
  if strictSortedUnique names
    then Right bound
    else badManifest manifestPath "license inventory must be strictly sorted unique"
  where
    row entry = do
      pairs <- asObject manifestPath "licenses[]" entry
      case [key | (key, _) <- pairs, key `notElem` ["name", "sha256"]] of
        (bad : _) -> badManifest manifestPath ("unexpected field in licenses[]: " ++ bad)
        [] -> do
          name <- reqField manifestPath pairs "name" >>= asPathText manifestPath "licenses[].name"
          if validLicenseName name
            then do
              sha <- reqField manifestPath pairs "sha256" >>= asSha manifestPath "licenses[].sha256"
              Right (name, sha)
            else badManifest manifestPath "license name must be a relative path"

-- | License inventory names are '/'-separated paths relative to the
-- license directory: non-empty, no NUL (enforced by 'asPathText'),
-- no backslashes, no leading slash, and no empty, dot or dot-dot
-- segments. Basenames remain valid single-segment paths.
validLicenseName :: String -> Bool
validLicenseName name =
  not (null name)
  && '\\' `notElem` name
  && not ("/" `isPrefixOf` name)
  && all segmentOk (splitOn '/' name)
  where
    segmentOk segment = not (null segment) && segment /= "." && segment /= ".."

-- | Parse the class inventory: non-empty, strictly sorted unique,
-- well-formed boot-library class entries.
parseClassRows :: FilePath -> JVal -> Either BootArchiveRefusal [String]
parseClassRows manifestPath value = do
  rows <- asArray manifestPath "classes" value
  names <- mapM (asString manifestPath "classes[]") rows
  if null names
    then badManifest manifestPath "class inventory is empty"
    else if any (not . validClassName) names
      then badManifest manifestPath "class inventory holds a malformed class entry"
      else if strictSortedUnique names
        then Right names
        else badManifest manifestPath "class inventory must be strictly sorted unique"

-- | Linker metadata names are '/'-separated paths relative to the
-- archive root: ASCII, exactly one trailing ".link.json", no
-- backslashes, no leading slash, and no empty, dot or dot-dot
-- segments, with a non-empty class stem. Every stored per-class
-- Linker document is inventoried; anything else is refused at the
-- inventory gate, never merely allowed.
validLinkName :: String -> Bool
validLinkName name =
  length name > length linkSuffix
  && all (< '\128') name
  && linkSuffix `isSuffixOf` name
  && '\\' `notElem` name
  && not ("/" `isPrefixOf` name)
  && all segmentOk (splitOn '/' name)
  where
    segmentOk segment = not (null segment) && segment /= "." && segment /= ".."

linkSuffix :: String
linkSuffix = ".link.json"

classSuffix :: String
classSuffix = ".class"

-- | Class stem shared by a class entry and its Linker metadata
-- document: both suffixes are guaranteed present by the validators
-- above, so stripping is total on validated names.
linkStem :: String -> String
linkStem name = take (length name - length linkSuffix) name

classStem :: String -> String
classStem name = take (length name - length classSuffix) name

-- | Parse the Linker metadata inventory: non-empty, strictly sorted
-- unique, well-formed per-class link names, exactly paired with the
-- class inventory (same stems both directions). The reference Java
-- producer always writes one @.link.json@ per class; a missing or
-- extra link document is a malformed inventory, never an allowed
-- extra.
parseLinkMetadataRows :: FilePath -> [String] -> JVal -> Either BootArchiveRefusal [String]
parseLinkMetadataRows manifestPath classes value = do
  rows <- asArray manifestPath "link_metadata" value
  names <- mapM (asString manifestPath "link_metadata[]") rows
  if null names
    then badManifest manifestPath "link metadata inventory is empty"
    else if any (not . validLinkName) names
      then badManifest manifestPath "link metadata inventory holds a malformed link entry"
      else if not (strictSortedUnique names)
        then badManifest manifestPath "link metadata inventory must be strictly sorted unique"
        else if map linkStem names /= map classStem classes
          then badManifest manifestPath "link metadata does not pair with the class inventory"
          else Right names

-- | Bound compiler-artifact input names: the exact producer
-- dependencies the driver cross-checks against its verified
-- snapshots. A new input needs a schema revision, not a silent
-- extension.
producerInputNames :: [String]
producerInputNames = ["bcprov.jar", "compiler.jar", "rts.jar"]

-- | Parse the bound producer inputs: exactly the compiler-artifact
-- vocabulary above, each with a digest, sorted unique. Anything else
-- is malformed provenance, never a silent default.
parseProducerInputs :: FilePath -> JVal -> Either BootArchiveRefusal [(String, String)]
parseProducerInputs manifestPath value = do
  rows <- asArray manifestPath "producer_inputs" value
  bound <- mapM row rows
  let names = map fst bound
  if not (strictSortedUnique names)
    then badManifest manifestPath "producer inputs must be strictly sorted unique"
    else if names /= producerInputNames
      then badManifest manifestPath "producer inputs must name exactly the bound compiler artifacts"
      else Right bound
  where
    row entry = do
      pairs <- asObject manifestPath "producer_inputs[]" entry
      case [key | (key, _) <- pairs, key `notElem` ["name", "sha256"]] of
        (bad : _) -> badManifest manifestPath ("unexpected field in producer_inputs[]: " ++ bad)
        [] -> do
          name <- reqField manifestPath pairs "name" >>= asPathText manifestPath "producer_inputs[].name"
          sha <- reqField manifestPath pairs "sha256" >>= asSha manifestPath "producer_inputs[].sha256"
          Right (name, sha)

-- | Parse the producer provenance: known kind plus the explicit
-- bootstrap-only label. Anything else is malformed provenance, never
-- a silent default.
parseProducer :: FilePath -> JVal -> Either BootArchiveRefusal ProducerKind
parseProducer manifestPath value = do
  pairs <- asObject manifestPath "producer" value
  case [key | (key, _) <- pairs, key `notElem` ["kind", "bootstrap_only"]] of
    (bad : _) -> badManifest manifestPath ("unexpected field in producer: " ++ bad)
    [] -> do
      kind <- reqField manifestPath pairs "kind" >>= asString manifestPath "producer.kind"
      flag <- reqField manifestPath pairs "bootstrap_only" >>= asBool manifestPath "producer.bootstrap_only"
      if not flag
        then badManifest manifestPath "producer must carry the explicit bootstrap-only label"
        else case kind of
          "reference-java-bootstrap" -> Right ReferenceJavaBootstrap
          "native" -> Right NativeProducer
          _ -> badManifest manifestPath ("unknown producer kind: " ++ kind)

-- | Parse the toolchain binding: exact keys, single-line tokens.
parseToolchain :: FilePath -> JVal -> Either BootArchiveRefusal (String, String)
parseToolchain manifestPath value = do
  pairs <- asObject manifestPath "toolchain" value
  case [key | (key, _) <- pairs, key `notElem` ["ghc_version", "jdk_profile"]] of
    (bad : _) -> badManifest manifestPath ("unexpected field in toolchain: " ++ bad)
    [] -> do
      ghc <- reqField manifestPath pairs "ghc_version" >>= asToken manifestPath "toolchain.ghc_version"
      jdk <- reqField manifestPath pairs "jdk_profile" >>= asToken manifestPath "toolchain.jdk_profile"
      Right (ghc, jdk)

-- | Parse the profile tuple: a non-empty string-valued object with
-- unique keys (duplicate rejection rides in 'asObject') and non-empty
-- values. The caller-bound expectation never carries an empty value,
-- so an empty-valued claim could never bind: it refuses here at parse
-- with the precise shape verdict instead of a downstream stale.
parseProfile :: FilePath -> JVal -> Either BootArchiveRefusal [(String, String)]
parseProfile manifestPath value = do
  pairs <- asObject manifestPath "profile" value
  if null pairs
    then badManifest manifestPath "profile tuple is empty"
    else mapM pair pairs
  where
    pair (key, entry) = do
      text <- asString manifestPath ("profile." ++ key) entry
      if null key || '\0' `elem` key
        then badManifest manifestPath "profile key is empty or contains NUL"
        else if null text
          then badManifest manifestPath ("profile value is empty: " ++ key)
          else Right (key, text)

-- | Pure manifest parser. Refuses the two executable-entry spellings
-- with 'ArchiveExecutableEntry'; every other shape violation is
-- 'ArchiveMalformed'. Document paths resolve against the manifest
-- directory.
parseBootArchiveManifest :: FilePath -> String -> Either BootArchiveRefusal BootArchiveManifest
parseBootArchiveManifest manifestPath raw = do
  top <- case parseJson raw of
    Left err -> badManifest manifestPath ("unparsable JSON: " ++ err)
    Right value -> Right value
  pairs <- asObject manifestPath "manifest" top
  let keys = map fst pairs
      keySet = sortedUnique keys
  case [key | key <- keys, key == "executable_entry" || key == "main_class"] of
    (bad : _) -> Left (BootArchiveRefusal ArchiveExecutableEntry manifestPath
      ("boot archive manifest declares executable-entry metadata (" ++ bad ++ "); refusing reuse"))
    [] -> case [key | key <- keys, not (memberSorted manifestKeySet key)] of
      (bad : _) -> badManifest manifestPath ("unexpected field: " ++ bad)
      [] -> case [key | key <- manifestKeys, not (memberSorted keySet key)] of
        (missing : _) -> badManifest manifestPath ("missing field: " ++ missing)
        [] -> do
          tag <- reqField manifestPath pairs "manifest" >>= asString manifestPath "manifest"
          if tag /= manifestSchemaVersion
            then badManifest manifestPath ("unknown boot archive manifest schema: " ++ tag)
            else do
              (archivePath, archiveSha) <- reqField manifestPath pairs "archive"
                >>= parsePathRow manifestPath "archive"
              (indexPath, indexSha) <- reqField manifestPath pairs "index"
                >>= parsePathRow manifestPath "index"
              docs <- reqField manifestPath pairs "docs" >>= parseDocRows manifestPath
              frontend <- reqField manifestPath pairs "frontend_sha256"
                >>= asSha manifestPath "frontend_sha256"
              (ghcVersion, jdkProfile) <- reqField manifestPath pairs "toolchain"
                >>= parseToolchain manifestPath
              writer <- reqField manifestPath pairs "writer_version"
                >>= asToken manifestPath "writer_version"
              profile <- reqField manifestPath pairs "profile" >>= parseProfile manifestPath
              producer <- reqField manifestPath pairs "producer" >>= parseProducer manifestPath
              licenses <- reqField manifestPath pairs "licenses" >>= parseLicenseRows manifestPath
              classes <- reqField manifestPath pairs "classes" >>= parseClassRows manifestPath
              links <- reqField manifestPath pairs "link_metadata"
                >>= parseLinkMetadataRows manifestPath classes
              inputs <- reqField manifestPath pairs "producer_inputs"
                >>= parseProducerInputs manifestPath
              feature <- reqField manifestPath pairs "feature_manifest_sha256"
                >>= asSha manifestPath "feature_manifest_sha256"
              receipt <- reqField manifestPath pairs "producer_receipt_sha256"
                >>= asSha manifestPath "producer_receipt_sha256"
              Right (BootArchiveManifest archivePath archiveSha indexPath indexSha
                docs frontend ghcVersion jdkProfile writer producer receipt profile
                feature licenses classes links inputs)

-- | Re-derive check: the stored manifest against the bound inputs.
-- The manifest document list must equal the bound boot documents
-- exactly (order and digests): extra entries are cached user modules
-- and refuse as 'ArchiveCachedUser', anything else is stale. All
-- remaining identity, path, digest-claim, provenance and profile
-- bindings must match the caller-bound expectation exactly
-- ('ArchiveStale' on drift): a manifest whose claims disagree with
-- the driver's own held digests, receipt or tool-context values is
-- stale even when it is internally consistent. The
-- @ghc_jvm_link_schema@ row must additionally be exactly
-- 'currentLinkSchema' on both sides, so a stale-v2 pair that agrees
-- with itself still refuses. Live bytes are NOT hashed here; the
-- entry verifies those through the caller provider in the
-- documented order.
checkManifestBindings
  :: BootArchiveExpectation
  -> FilePath
  -> [(FilePath, String)]
  -> BootArchiveManifest
  -> Either BootArchiveRefusal ()
checkManifestBindings expect boundIndex boundDocs manifest = do
  let path = manifestArchivePath manifest
      boundPaths = sortedUnique (map fst boundDocs)
  case [doc | doc <- manifestDocs manifest, not (memberSorted boundPaths (fst doc))] of
    ((extra, _) : _) -> Left (BootArchiveRefusal ArchiveCachedUser path
      ("boot archive manifest lists documents outside the bound boot index: "
        ++ extra ++ "; refusing reuse"))
    [] -> Right ()
  if manifestDocs manifest /= boundDocs
    then staleManifest path "document list"
    else if manifestArchivePath manifest /= expectArchiveFile expect
      then staleManifest path "archive path"
      else if manifestArchiveSha256 manifest /= expectArchiveSha256 expect
        then staleManifest path "archive digest"
        else if manifestIndexPath manifest /= expectIndexFile expect
          then staleManifest path "index path"
          else if boundIndex /= expectIndexFile expect
            then staleManifest path "index binding"
            else if manifestIndexSha256 manifest /= expectIndexSha256 expect
              then staleManifest path "index digest"
              else Right ()
  _ <- if manifestFrontendSha256 manifest /= expectFrontendSha256 expect
    then staleManifest path "frontend digest"
    else Right ()
  _ <- if manifestGhcVersion manifest /= expectGhcVersion expect
    then staleManifest path "pinned GHC version"
    else Right ()
  _ <- if manifestJdkProfile manifest /= expectJdkProfile expect
    then staleManifest path "pinned JDK profile"
    else Right ()
  _ <- if manifestWriterVersion manifest /= expectWriterVersion expect
    then staleManifest path "writer version"
    else Right ()
  _ <- if manifestProducer manifest /= expectProducer expect
    then staleManifest path "producer provenance"
    else Right ()
  _ <- if manifestProducerReceipt manifest /= expectProducerReceipt expect
    then staleManifest path "producer receipt"
    else Right ()
  _ <- if manifestFeatureSha256 manifest /= expectFeatureSha256 expect
    then staleManifest path "feature manifest digest"
    else Right ()
  _ <- if manifestLicenses manifest /= expectLicenses expect
    then staleManifest path "license inventory"
    else Right ()
  _ <- if manifestProducerInputs manifest /= expectProducerInputs expect
    then staleManifest path "producer inputs"
    else Right ()
  -- Exact v3 epoch on BOTH sides, independent of caller equality:
  -- a stale caller expectation (absent or @2@) must not admit a
  -- matching stale manifest, and a fresh expectation must not admit
  -- a stale manifest. The sorted equality below then binds every
  -- other row (and exact key multiplicity) as before.
  if lookup linkSchemaProfileKey (manifestProfile manifest) /= Just currentLinkSchema
       || lookup linkSchemaProfileKey (expectProfile expect) /= Just currentLinkSchema
    then staleManifest path "profile tuple"
    else if sort (manifestProfile manifest) /= sort (expectProfile expect)
      then staleManifest path "profile tuple"
      else Right ()

-- | Producer-artifact byte bindings from the CALLER-derived layout and
-- the expected digests: never manifest-controlled paths. The schema-2
-- vocabulary is fixed; anything else refuses (the manifest parser
-- enforces the same vocabulary on its side, and the driver constructs
-- the expectation with exactly it, so this fires only on direct
-- misuse). The entry hashes these bytes at establish and re-hashes
-- them at use; a post-establish mutation refuses before publication.
producerInputBindings :: FilePath -> InstalledLayout -> [(String, String)]
  -> Either BootArchiveRefusal [(FilePath, String)]
producerInputBindings manifestPath layout inputs = mapM bind inputs
  where
    bind ("compiler.jar", sha) = Right (compilerJar layout, sha)
    bind ("rts.jar", sha) = Right (rtsJar layout, sha)
    bind ("bcprov.jar", sha) = Right (bcprovJar layout, sha)
    bind (name, _) = Left (BootArchiveRefusal ArchiveMalformed manifestPath
      ("boot archive producer inputs name an unbound compiler artifact: "
        ++ name ++ "; refusing reuse"))

-- | Fresh-module collision rule, enforced before any IO: fresh user or
-- local modules are NORMAL alongside boot reuse (adopted R940) and
-- never route to semantic Java on this path, so a non-empty
-- fresh-module list alone never declines. Only a fresh path that
-- collides with a bound boot document declines explicitly (the driver
-- then owns the ordinary compile route for the colliding module).
-- Both sides are compared in 'normalise'd form: user-facing fresh
-- spellings (such as @a/./b@, @a//b@, or a trailing separator) resolve
-- to the same bound document as their canonical spelling, so a
-- spelling-equivalent collision declines here instead of slipping into
-- the reuse route and dying later as an assembler duplicate. The
-- reported path keeps the caller's original spelling. Archive-cached
-- user content itself refuses later through manifest bindings
-- ('ArchiveCachedUser'), never through this gate.
declineForFresh :: [FilePath] -> [FilePath] -> Maybe String
declineForFresh bound fresh =
  let boundPaths = sortedUnique (map normalise bound)
  in case [path | path <- fresh, memberSorted boundPaths (normalise path)] of
  [] -> Nothing
  (dup : _) -> Just
    ("fresh user module collides with a bound boot document (" ++ dup
      ++ "); declining boot archive reuse: the colliding module stays on the ordinary compile route and never routes to semantic Java on this path")

-- | Little-endian 16-bit value from a byte list at an offset.
u16le :: [Word8] -> Int -> Int
u16le bytes off =
  byteAt off + 256 * byteAt (off + 1)
  where
    -- Total: bytes past the end read as 0. Every caller length-guards
    -- the record first (22 / 46 / 30 bytes), so truncation refuses
    -- before this fallback is reachable.
    -- See Note [B20 Partial Function Elimination].
    byteAt i = case drop i bytes of
      (b : _) -> fromIntegral b
      [] -> 0

-- | Little-endian 32-bit value from a byte list at an offset.
u32le :: [Word8] -> Int -> Integer
u32le bytes off =
  fromIntegral (u16le bytes off) + 65536 * fromIntegral (u16le bytes (off + 2))

-- | Locate the last end-of-central-directory signature (@PK\x05\x06@)
-- in a byte window, returning its offset. A single linear scan keeps
-- the 64 KiB window cheap; taking the LAST occurrence matches the
-- zip layout (the record trails all file data).
scanEocd :: [Word8] -> Maybe Int
scanEocd = go Nothing 0
  where
    go acc _ [] = acc
    go acc _ [_] = acc
    go acc _ [_, _] = acc
    go acc _ [_, _, _] = acc
    go acc i (b0 : b1 : b2 : b3 : rest)
      | b0 == 0x50 && b1 == 0x4B && b2 == 0x05 && b3 == 0x06 =
          go (Just i) (i + 1) (b1 : b2 : b3 : rest)
      | otherwise = go acc (i + 1) (b1 : b2 : b3 : rest)

-- | Parse the end-of-central-directory record. Multi-disk archives
-- and zip64 end markers refuse: the installer contract is a single
-- plain zip.
parseEocd :: [Word8] -> Either String (Integer, Int)
parseEocd bytes
  | length bytes < 22 = Left "boot archive stored bytes hold a truncated end-of-central-directory; refusing reuse"
  | u16le bytes 4 /= 0 || u16le bytes 6 /= 0 =
      Left "boot archive stored bytes span multiple disks; refusing reuse"
  | u16le bytes 8 == 0xFFFF || u16le bytes 10 == 0xFFFF
    || u32le bytes 12 == 0xFFFFFFFF || u32le bytes 16 == 0xFFFFFFFF =
      Left "boot archive stored bytes need zip64; refusing reuse"
  | otherwise = Right (u32le bytes 16, u16le bytes 10)

-- | Decode a zip entry name: ASCII only. Non-ASCII names refuse; the
-- boot-library inventory is ASCII by installer contract.
decodeEntryName :: [Word8] -> Either String String
decodeEntryName bytes
  | all (< 128) bytes = Right (map (chr . fromIntegral) bytes)
  | otherwise = Left "boot archive stored bytes hold a non-ASCII entry name; refusing reuse"

-- | Read one central-directory entry at the current handle position:
-- 46-byte fixed header, signature check, then the name plus the local
-- header offset (for stored-manifest inspection). Extra and comment
-- fields are skipped by seeking, never loaded.
readEntryName :: Handle -> IO (Either String (String, Integer))
readEntryName handle = do
  header <- allocaBytes 46 (\buf -> do
    got <- hGetBuf handle buf 46
    if got /= 46
      then pure Nothing
      else do
        bytes <- peekArray 46 buf
        pure (Just bytes))
  case header of
    Nothing -> pure (Left "boot archive stored bytes hold a truncated central directory entry; refusing reuse")
    Just bytes
      | take 4 bytes /= [0x50, 0x4B, 0x01, 0x02] ->
          pure (Left "boot archive stored bytes hold a bad central directory signature; refusing reuse")
      | otherwise -> do
          let nameLen = u16le bytes 28
              extraLen = u16le bytes 30
              commentLen = u16le bytes 32
          name <- allocaBytes nameLen (\buf -> do
            got <- hGetBuf handle buf nameLen
            if got /= nameLen
              then pure Nothing
              else do
                raw <- peekArray nameLen buf
                pure (Just raw))
          case name of
            Nothing -> pure (Left "boot archive stored bytes hold a truncated entry name; refusing reuse")
            Just raw -> case decodeEntryName raw of
              Left why -> pure (Left why)
              Right entry -> do
                hSeek handle RelativeSeek (fromIntegral extraLen + fromIntegral commentLen)
                pure (Right (entry, u32le bytes 42))

-- | Read the zip central-directory entries of the stored archive:
-- names plus local header offsets (the offsets feed stored-manifest
-- inspection; entry bodies are otherwise never inflated). The
-- whole-file digest already covers integrity.
readZipEntries :: FilePath -> IO (Either String [(String, Integer)])
readZipEntries path = do
  attempt <- try readNames
  case attempt of
    Left err -> pure (Left ("boot archive entry inventory unreadable: " ++ show (err :: IOException) ++ "; refusing reuse"))
    Right names -> pure names
  where
    readNames :: IO (Either String [(String, Integer)])
    readNames = withBinaryFile path ReadMode (\handle -> do
      size <- hFileSize handle
      if size < 22
        then pure (Left "boot archive stored bytes are not a zip archive; refusing reuse")
        else do
          let window = min size 65557
          eocd <- allocaBytes (fromIntegral window) (\buf -> do
            hSeek handle AbsoluteSeek (size - window)
            got <- hGetBuf handle buf (fromIntegral window)
            if fromIntegral got /= window
              then pure (Left "boot archive stored bytes end in a short read; refusing reuse" :: Either String [Word8])
              else peekArray (fromIntegral window) buf >>= pure . Right)
          case eocd of
            Left why -> pure (Left why)
            Right bytes -> case scanEocd bytes of
              Nothing -> pure (Left "boot archive stored bytes are not a zip archive; refusing reuse")
              Just pos -> case parseEocd (drop pos bytes) of
                Left why -> pure (Left why)
                Right (cdOffset, cdCount) -> streamNames handle size cdOffset cdCount)
    streamNames :: Handle -> Integer -> Integer -> Int -> IO (Either String [(String, Integer)])
    streamNames handle size cdOffset cdCount
      | cdCount < 0 || cdCount > 100000 =
          pure (Left "boot archive central directory entry count is out of bounds; refusing reuse")
      | cdOffset < 0 || cdOffset > size =
          pure (Left "boot archive central directory offset is out of bounds; refusing reuse")
      | otherwise = do
          hSeek handle AbsoluteSeek cdOffset
          go cdCount []
      where
        go 0 acc = pure (Right (reverse acc))
        go n acc = do
          entry <- readEntryName handle
          case entry of
            Left why -> pure (Left why)
            Right pair -> go (n - 1) (pair : acc)

-- | Read the zip central-directory entry names of the stored archive.
-- Name-only view over 'readZipEntries'.
readZipEntryNames :: FilePath -> IO (Either String [String])
readZipEntryNames path = do
  entries <- readZipEntries path
  pure (fmap (map fst) entries)

-- | Manifest-entry content cap (bytes): mirrors the 1 MiB
-- installer-owned record bound; anything larger refuses uninspected.
manifestEntryCap :: Integer
manifestEntryCap = 1048576

-- | Read one stored-method entry's bytes from its local header offset:
-- the method must be stored (anything else cannot be inspected, so it
-- refuses fail-closed) and the size is capped before any byte is read.
readStoredEntry :: FilePath -> Integer -> IO (Either String [Word8])
readStoredEntry path localOff = withBinaryFile path ReadMode (\handle -> do
  hSeek handle AbsoluteSeek localOff
  header <- allocaBytes 30 (\buf -> do
    got <- hGetBuf handle buf 30
    if got /= 30
      then pure Nothing
      else do
        bytes <- peekArray 30 buf
        pure (Just bytes))
  case header of
    Nothing -> pure (Left "boot archive stored bytes hold a truncated local file header; refusing reuse")
    Just bytes
      | take 4 bytes /= [0x50, 0x4B, 0x03, 0x04] ->
          pure (Left "boot archive stored bytes hold a bad local file header signature; refusing reuse")
      | u16le bytes 8 /= 0 ->
          pure (Left "boot archive stored bytes hold a deflated entry that cannot be inspected; refusing reuse")
      | otherwise -> do
          let nameLen = u16le bytes 26
              extraLen = u16le bytes 28
              -- The local-file header stores compressed size at byte 18;
              -- byte 30 is the end of this fixed 30-byte header.
              compSize = u32le bytes 18
          hSeek handle RelativeSeek (fromIntegral nameLen + fromIntegral extraLen)
          if compSize > manifestEntryCap
            then pure (Left "boot archive manifest entry exceeds 1MiB; refusing reuse")
            else allocaBytes (fromIntegral compSize) (\buf -> do
              got <- hGetBuf handle buf (fromIntegral compSize)
              if fromIntegral got /= compSize
                then pure (Left "boot archive stored bytes hold a truncated entry body; refusing reuse")
                else do
                  raw <- peekArray (fromIntegral compSize) buf
                  pure (Right raw)))

-- | Decode stored manifest-entry bytes: ASCII only, mirroring the
-- boot-library inventory contract.
decodeManifestEntry :: [Word8] -> Either String String
decodeManifestEntry bytes
  | all (< 128) bytes = Right (map (chr . fromIntegral) bytes)
  | otherwise = Left "boot archive manifest entry holds non-ASCII bytes; refusing reuse"

-- | Unfold JAR manifest continuation lines (a leading space appends to
-- the previous line) before attribute inspection.
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pending line is a 'ShowS' difference list: the old
-- @(acc ++ continued)@ spelling re-copied the growing line per
-- continuation (quadratic in the continuation count). Unfolded lines
-- are byte-identical.
unfoldManifestLines :: String -> [String]
unfoldManifestLines text = go id (lines text)
  where
    go acc [] = [acc "" | not (null (acc ""))]
    go acc ((' ' : continued) : rest) = go (acc . (continued ++)) rest
    go acc (line : rest)
      | null (acc "") = go (line ++) rest
      | otherwise = acc "" : go (line ++) rest

-- | Executable entry attributes refused inside the stored manifest
-- entry (compared case-insensitively; the attribute name as written
-- is reported).
executableAttributes :: [String]
executableAttributes =
  ["main-class", "premain-class", "launcher-agent-class", "agent-class"]

-- | Trim spaces and tabs around a manifest attribute name.
trimAttr :: String -> String
trimAttr = dropWhile isBlank . reverse . dropWhile isBlank . reverse
  where
    isBlank c = c == ' ' || c == '\t'

-- | Find the first executable-entry attribute in unfolded manifest
-- text, if any.
executableAttribute :: String -> Maybe String
executableAttribute text =
  case [raw | line <- unfoldManifestLines text, Just raw <- [attrOf line]] of
    (found : _) -> Just found
    [] -> Nothing
  where
    attrOf line = case break (== ':') line of
      (raw, _ : _)
        | memberSorted executableAttributeSet (map toLower (trimAttr raw)) -> Just (trimAttr raw)
      _ -> Nothing

-- | Stored manifest-entry inspection: the permitted manifest entry
-- must not declare executable-entry attributes ('Main-Class' and its
-- launcher siblings). Filename allowance alone never clears it.
inspectStoredManifest
  :: FilePath -> [(String, Integer)] -> IO (Either BootArchiveRefusal ())
inspectStoredManifest archive entries =
  case [off | (name, off) <- entries, name == manifestEntryName] of
    [] -> pure (Right ())
    [off] -> do
      body <- readStoredEntry archive off
      case body of
        Left why -> pure (Left (BootArchiveRefusal ArchiveMalformed archive why))
        Right raw -> case decodeManifestEntry raw of
          Left why -> pure (Left (BootArchiveRefusal ArchiveMalformed archive why))
          Right text -> case executableAttribute text of
            Just attr -> pure (Left (BootArchiveRefusal ArchiveExecutableEntry archive
              ("boot archive manifest entry declares executable-entry metadata ("
                ++ attr ++ "); refusing reuse")))
            Nothing -> pure (Right ())
    (_ : _ : _) -> pure (Left (BootArchiveRefusal ArchiveUnexpectedClass archive
      ("boot archive holds a duplicate entry name in the stored bytes: "
        ++ manifestEntryName ++ "; refusing reuse")))

-- | Ignore an IO failure during best-effort owned cleanup. Cleanup
-- never masks the verdict it follows.
ignoreOwned :: IOException -> IO ()
ignoreOwned _ = pure ()

-- | Bounded strict-UTF8 manifest read (1 MiB cap, mirrors the
-- installer-owned record bound). The cap is enforced as take-then-
-- force over the lazy stream (at most cap+1 characters are ever pulled
-- from the handle), never as a size pre-check: a pre-check races with
-- concurrent writers, while the take bound holds regardless. A read
-- failure after the existence check is malformed input, never a
-- missing file.
readBoundedManifest :: FilePath -> IO (Either BootArchiveRefusal String)
readBoundedManifest path = do
  attempt <- try readIt
  case attempt of
    Left err -> pure (Left (BootArchiveRefusal ArchiveMalformed path
      ("boot archive manifest is malformed: unreadable: " ++ show (err :: IOException) ++ "; refusing reuse")))
    Right value -> pure value
  where
    readIt :: IO (Either BootArchiveRefusal String)
    readIt = withFile path ReadMode (\handle -> do
      hSetEncoding handle utf8
      text <- hGetContents handle
      let bounded = take (fromIntegral manifestCap + 1) text
      forced <- evaluate (length bounded)
      if forced > fromIntegral manifestCap
        then pure (Left (BootArchiveRefusal ArchiveMalformed path
          "boot archive manifest is malformed: manifest exceeds 1MiB; refusing reuse"))
        else pure (Right bounded))

-- | Remove the owned staging directory contents best-effort:
-- regular files directly inside are unlinked, then the directory
-- itself. Newly appeared subdirectories are never recursed into, so
-- unowned content is never deleted as if it were ours.
cleanupOwnedStaging :: FilePath -> IO ()
cleanupOwnedStaging dir = do
  entries <- catch (listDirectory dir) (\(_ :: IOException) -> pure [])
  mapM_ (\entry -> catch (removeFile (dir </> entry)) ignoreOwned) entries
  catch (removeDirectory dir) ignoreOwned

-- | Mint a uniquely-owned staging directory under the given absolute
-- parent: no fixed sibling temp name is ever used (process id plus a
-- collision counter), creation is exclusive, and the result is
-- verified canonical, owner-held, mode 0700 and empty before use.
-- Mirrors the owned-validation-directory semantics: any verification
-- failure removes the freshly created directory and refuses.
mintOwnedStaging :: FilePath -> IO (Either BootArchiveRefusal FilePath)
mintOwnedStaging parent
  | not (isAbsolute parent) || '\0' `elem` parent =
      pure (Left (BootArchiveRefusal ArchiveStageFailure parent
        "boot archive staging parent is not absolute; refusing reuse"))
  | otherwise = mask_ (tryNames 0)
  where
    tryNames :: Int -> IO (Either BootArchiveRefusal FilePath)
    tryNames n
      | n > 999 = pure (Left (BootArchiveRefusal ArchiveStageFailure parent
          "boot archive staging attempts exhausted; refusing reuse"))
      | otherwise = do
          pid <- getProcessID
          let dir = parent </> ("boot-archive-copy-" ++ show pid ++ "-" ++ show n)
          created <- try (createDirectory dir)
          case created of
            Left (_ :: IOException) -> tryNames (n + 1)
            Right () -> verifyOwned dir
    verifyOwned :: FilePath -> IO (Either BootArchiveRefusal FilePath)
    verifyOwned dir = do
      let abort detail = do
            catch (removeDirectory dir) ignoreOwned
            pure (Left (BootArchiveRefusal ArchiveStageFailure dir
              ("boot archive owned staging failed " ++ detail ++ ": " ++ dir ++ "; refusing reuse")))
      locked <- try (setFileMode dir 0o700)
      case locked of
        Left (_ :: IOException) -> abort "lock"
        Right () -> do
          checked <- try (do
            actual <- canonicalizePath dir
            status <- getSymbolicLinkStatus dir
            owner <- getEffectiveUserID
            entries <- listDirectory dir
            pure (actual == dir && isDirectory status && fileOwner status == owner
              && (fromIntegral (fileMode status) :: Int) .&. 0o7777 == 0o700
              && null entries))
          case checked of
            Left (_ :: IOException) -> abort "verification"
            Right False -> abort "canonical, owner, mode, or empty checks"
            Right True -> pure (Right dir)

-- | Run an action under freshly minted owned staging, always cleaning
-- the staging up afterwards (success, refusal or exception alike: the
-- callback runs unmasked under 'mask' with cleanup in 'finally'). The
-- callback must consume the owned copy INSIDE the callback, before
-- cleanup; the receipt keeps the copy path as purely historical
-- evidence (the bytes are published through the seam first, and the
-- file itself is gone by the time the receipt returns).
withOwnedStaging
  :: FilePath
  -> (FilePath -> IO (Either BootArchiveRefusal a))
  -> IO (Either BootArchiveRefusal a)
withOwnedStaging parent action = mask $ \restore -> do
  minted <- mintOwnedStaging parent
  case minted of
    Left refusal -> pure (Left refusal)
    Right dir ->
      restore (action dir) `finally` cleanupOwnedStaging dir

-- | Exclusive byte copy through a 32 KiB buffer: the destination must
-- not exist (collision refuses, never clobbers), and any failure
-- unlinks the owned partial copy. Returns the copied byte count. The
-- destination handle is owned by a 'Handle' from the start, so a
-- source-side open failure still closes the destination fd (the old
-- bracket shape leaked it); the close itself runs in 'finally'.
copyBytesExclusive :: FilePath -> FilePath -> IO (Either String Integer)
copyBytesExclusive src dst = mask_ $ do
  opened <- try (openFd dst WriteOnly (defaultFileFlags { creat = Just 0o644, exclusive = True }))
  case opened of
    Left (_ :: IOException) ->
      pure (Left ("refusing to create boot archive copy over an existing path: " ++ dst))
    Right fd -> do
      openedHandle <- try (fdToHandle fd) :: IO (Either IOException Handle)
      case openedHandle of
        Left err -> do
          catch (closeFd fd) ignoreOwned
          pure (Left ("boot archive copy handle unavailable: " ++ dst ++ ": " ++ show err))
        Right dstHandle -> do
          result <- try (withBinaryFile src ReadMode (\srcHandle ->
            allocaBytes chunkSize (\buf -> pump srcHandle dstHandle buf 0))
            `finally` hClose dstHandle)
          case result of
            Left err -> do
              catch (removeFile dst) ignoreOwned
              pure (Left ("boot archive copy failed: " ++ dst ++ ": " ++ show (err :: IOException)))
            Right count -> pure (Right count)
  where
    chunkSize :: Int
    chunkSize = 32768
    pump :: Handle -> Handle -> Ptr Word8 -> Integer -> IO Integer
    pump srcHandle dstHandle buf count = do
      got <- hGetBuf srcHandle buf chunkSize
      if got == 0
        then pure count
        else do
          hPutBuf dstHandle buf got
          pump srcHandle dstHandle buf (count + fromIntegral got)

-- | Ordered byte verification through the caller provider: each path
-- is hashed over its exact stored bytes and compared to the manifest
-- claim before the next path is touched, so the first mismatch ends
-- the run. A provider failure or malformed provider output refuses as
-- a mismatch: byte identity could not be established.
verifyOrderedBytes
  :: DigestProvider
  -> [(FilePath, String)]
  -> IO (Either BootArchiveRefusal [(FilePath, String)])
verifyOrderedBytes _ [] = pure (Right [])
verifyOrderedBytes provider ((path, want) : rest) = do
  attempt <- try (provider path)
  case attempt of
    Left err -> pure (Left (mismatchAt path ("digest unavailable: " ++ show (err :: IOException))))
    Right (Left why) -> pure (Left (mismatchAt path ("digest unavailable: " ++ why)))
    Right (Right sha)
      | not (isHex64 sha) -> pure (Left (mismatchAt path "digest malformed"))
      | sha /= want ->
          pure (Left (mismatchAt path ("expected " ++ want ++ ", observed " ++ sha)))
      | otherwise -> do
          tailBound <- verifyOrderedBytes provider rest
          pure (fmap ((path, sha) :) tailBound)

-- | Feature-manifest (native asset record) path, mirroring the
-- discovery-time native asset binding.
featureManifestPathOf :: InstalledLayout -> FilePath
featureManifestPathOf layout = nativeDir layout </> "native.json"

-- | Monadic sequencing for ordered checks: the first refusal ends
-- the run, mirroring the per-document gate semantics.
andThen
  :: IO (Either BootArchiveRefusal a)
  -> (a -> IO (Either BootArchiveRefusal b))
  -> IO (Either BootArchiveRefusal b)
andThen action next = do
  outcome <- action
  case outcome of
    Left refusal -> pure (Left refusal)
    Right value -> next value

-- | Trusted-input proof for one bound file: it must exist, and it
-- must prove canonical (no symlinks, no @..@, fully resolved),
-- owner-held, and a regular file. The same proof applies to the
-- manifest and archive inputs: symlinks, foreign-owned files,
-- directories and special files refuse as stage failures, never as
-- missing inputs.
requireOwnedInput :: FilePath -> String -> IO (Either BootArchiveRefusal ())
requireOwnedInput path what = do
  ok <- doesFileExist path
  if not ok
    then pure (Left (BootArchiveRefusal ArchiveMissing path
      ("boot archive " ++ what ++ " is missing: " ++ path ++ "; refusing reuse")))
    else do
      checked <- try $ do
        status <- getSymbolicLinkStatus path
        owner <- getEffectiveUserID
        actual <- canonicalizePath path
        pure (isRegularFile status && not (isSymbolicLink status)
          && fileOwner status == owner && actual == normalise path)
      case checked of
        Left err -> pure (Left (BootArchiveRefusal ArchiveStageFailure path
          ("boot archive " ++ what ++ " ownership proof unreadable: " ++ path
            ++ ": " ++ show (err :: IOException) ++ "; refusing reuse")))
        Right False -> pure (Left (BootArchiveRefusal ArchiveStageFailure path
          ("boot archive " ++ what ++ " is not a canonical owned regular file: "
            ++ path ++ "; refusing reuse")))
        Right True -> pure (Right ())

-- | Trusted-input proof for every bound document pair, in order.
requireOwnedInputs :: [(FilePath, String)] -> String -> IO (Either BootArchiveRefusal ())
requireOwnedInputs [] _ = pure (Right ())
requireOwnedInputs ((path, _) : rest) what =
  requireOwnedInput path what `andThen` \_ -> requireOwnedInputs rest what

-- | Recursive regular-file inventory of a license tree: '/'-separated
-- paths relative to the root, strictly sorted. The installed license
-- directory is a tree (per-installation subdirectories), so the
-- inventory descends into directories and never lists them; anything
-- unreadable refuses as a stage failure. A symbolic link is listed by
-- name and never traversed (no cycle risk); the later ownership proof
-- refuses it as a non-regular input.
walkLicenseTree :: FilePath -> IO (Either BootArchiveRefusal [String])
walkLicenseTree root = fmap sort <$> go ""
  where
    go rel = do
      let dir = if null rel then root else root </> rel
      attempt <- try (listDirectory dir)
      case attempt of
        Left err -> pure (Left (BootArchiveRefusal ArchiveStageFailure dir
          ("boot archive licenses inventory unreadable: " ++ dir ++ ": "
            ++ show (err :: IOException) ++ "; refusing reuse")))
        Right names -> collect dir rel (sort names)
    collect _ _ [] = pure (Right [])
    collect dir rel (name : rest) = do
      status <- try (getSymbolicLinkStatus (dir </> name))
        :: IO (Either IOException FileStatus)
      case status of
        Left err -> pure (Left (BootArchiveRefusal ArchiveStageFailure (dir </> name)
          ("boot archive license entry unreadable: " ++ (dir </> name) ++ ": "
            ++ show err ++ "; refusing reuse")))
        Right st
          | isDirectory st -> do
              sub <- go (joinRel rel name)
              following <- collect dir rel rest
              case (sub, following) of
                (Right found, Right more) -> pure (Right (found ++ more))
                (Left refusal, _) -> pure (Left refusal)
                (_, Left refusal) -> pure (Left refusal)
          | otherwise -> do
              following <- collect dir rel rest
              case following of
                Left refusal -> pure (Left refusal)
                Right more -> pure (Right (joinRel rel name : more))
    joinRel "" name = name
    joinRel rel name = rel ++ "/" ++ name

-- | License inventory binding: the live license TREE must name
-- exactly the manifest inventory (extras are stale installer state,
-- missing entries refuse as missing). Names are '/'-separated paths
-- relative to the directory (see 'walkLicenseTree'); a bare basename
-- stays a valid single-segment entry. Returns the ordered digest
-- pairs for byte verification.
requireLicenses
  :: FilePath
  -> [(String, String)]
  -> IO (Either BootArchiveRefusal [(FilePath, String)])
requireLicenses dir want = do
  walked <- walkLicenseTree dir
  case walked of
    Left refusal -> pure (Left refusal)
    Right live ->
      let claimed = map fst want
          claimedSet = sortedUnique claimed
          liveSet = sortedUnique live
          extras = [name | name <- live, not (memberSorted claimedSet name)]
          gone = [name | name <- claimed, not (memberSorted liveSet name)]
      in case extras of
        (extra : _) -> pure (Left (BootArchiveRefusal ArchiveStale dir
          ("boot archive manifest is stale: licenses changed since the archive was built ("
            ++ extra ++ "); refusing reuse")))
        [] -> case gone of
          (missing : _) -> pure (Left (BootArchiveRefusal ArchiveMissing (dir </> missing)
            ("boot archive license entry is missing: " ++ (dir </> missing) ++ "; refusing reuse")))
          [] -> pure (Right [(dir </> name, sha) | (name, sha) <- want])

-- | Permitted non-class entries: exactly the zip tool's own manifest
-- entry. Its executable attributes are inspected separately
-- ('inspectStoredManifest'); filename allowance alone never clears
-- executable metadata. Linker metadata documents ride the inventoried
-- 'link_metadata' section instead: an uninventoried @.link.json@
-- refuses as an unexpected entry, never as an allowed extra.
allowedNonClassEntry :: String -> Bool
allowedNonClassEntry name = name == manifestEntryName

-- | Stored-entry inventory check against the manifest classes and the
-- paired Linker metadata inventory (plus the allowed manifest entry
-- above). Duplicate stored names refuse as unexpected entries;
-- missing inventoried entries refuse as missing; anything else in the
-- stored bytes refuses as an unexpected class. Deterministic: both
-- sides are compared sorted.
checkInventory :: FilePath -> [String] -> [String] -> [String] -> Either BootArchiveRefusal ()
checkInventory archive classes links actual =
  let want = classes ++ links
      stored = sort actual
      wantSet = sortedUnique want
      storedSet = sortedUnique stored
      dups = firstDupSorted stored
      missing = [name | name <- want, not (memberSorted storedSet name)]
      extras =
        [name | name <- stored, not (allowedNonClassEntry name), not (memberSorted wantSet name)]
  in case dups of
    (dup : _) -> Left (BootArchiveRefusal ArchiveUnexpectedClass archive
      ("boot archive holds a duplicate entry name in the stored bytes: "
        ++ dup ++ "; refusing reuse"))
    [] -> case missing of
      (gone : _) -> Left (BootArchiveRefusal ArchiveMissing archive
        ("boot archive entry is missing from the stored bytes: " ++ gone ++ "; refusing reuse"))
      [] -> case extras of
        (extra : _) -> Left (BootArchiveRefusal ArchiveUnexpectedClass archive
          ("boot archive holds entry outside the manifest class and link inventory: "
            ++ extra ++ "; refusing reuse"))
        [] -> Right ()

-- | At-use recheck immediately before publication, derived from a
-- FRESH current context (never the establish-time values alone): the
-- manifest file is re-read, ownership re-proved and re-parsed (it
-- must equal the established value, so a swapped manifest refuses
-- as stale); the live manifest is then re-bound against the current
-- driver expectation and the current bound documents (index, docs,
-- tools, profile, provenance, feature manifest, licenses and the
-- caller-derived producer-artifact paths: any tool-context drift
-- refuses as stale); the license inventory is re-listed (installer
-- state added or removed since establish refuses); every trusted
-- input, including the producer artifacts re-derived from the caller
-- layout (never manifest paths), is ownership re-proved; and every
-- establish-time byte bindings are freshly re-hashed through the
-- caller-selected ordered verifier; the owned copy is then separately
-- re-hashed through the legacy provider before publication. A producer
-- artifact mutated after
-- establish therefore refuses here, before the publication seam.
recheckAtUse
  :: Maybe BindingVerifier
  -> BootArchiveExpectation
  -> DiscoveredResources
  -> BootArchiveManifest
  -> DigestProvider
  -> [(FilePath, String)]
  -> FilePath
  -> IO (Either BootArchiveRefusal ())
recheckAtUse bindingVerifier expect resources manifest provider bindings copy = do
  let layout = discoveredLayout resources
      manifestPath = manifestPathOf layout
      boundDocs = [(bootPath doc, bootSha256 doc) | doc <- bootDocs resources]
      archive = manifestArchivePath manifest
      index = manifestIndexPath manifest
      feature = featureManifestPathOf layout
  requireOwnedInput manifestPath "manifest" `andThen` \_ ->
    readBoundedManifest manifestPath `andThen` \raw ->
      case parseBootArchiveManifest manifestPath raw of
        Left refusal -> pure (Left refusal)
        Right fresh
          | fresh /= manifest -> pure (Left (BootArchiveRefusal ArchiveStale manifestPath
              "boot archive manifest changed between establish and use; refusing reuse"))
          | otherwise -> case checkManifestBindings expect (bootlibIndex layout) boundDocs fresh of
              Left refusal -> pure (Left refusal)
              Right () ->
                case producerInputBindings manifestPath layout (manifestProducerInputs fresh) of
                  Left refusal -> pure (Left refusal)
                  Right prodPairs ->
                    requireOwnedInput archive "archive file" `andThen` \_ ->
                    requireOwnedInput index "index file" `andThen` \_ ->
                    requireOwnedInputs boundDocs "document" `andThen` \_ ->
                    requireOwnedInput feature "feature manifest" `andThen` \_ ->
                    requireLicenses (licensesDir layout) (manifestLicenses fresh)
                      `andThen` \licPairs ->
                    requireOwnedInputs licPairs "license entry" `andThen` \_ ->
                    requireOwnedInputs prodPairs "producer artifact" `andThen` \_ ->
                    verifyBoundBytes bindingVerifier provider bindings
                    `andThen` \_ ->
                    verifyOrderedBytes provider [(copy, manifestArchiveSha256 manifest)]
                    `andThen` \_ -> pure (Right ())

-- | Verify caller-bound archive inputs with the legacy provider or one
-- fresh batch. Batch protocol failures use a batch anchor because no
-- specific input can be named truthfully; a complete ordered batch is
-- checked in logical binding order and reports the first digest mismatch.
verifyBoundBytes
  :: Maybe BindingVerifier
  -> DigestProvider
  -> [(FilePath, String)]
  -> IO (Either BootArchiveRefusal [(FilePath, String)])
verifyBoundBytes Nothing provider bindings = verifyOrderedBytes provider bindings
verifyBoundBytes (Just verifier) _provider bindings = do
  attempted <- try (verifier bindings)
  pure $ case attempted of
    Left err -> batchRefusal ("digest batch threw: " ++ show (err :: IOException))
    Right (Left why) -> batchRefusal ("digest batch refused: " ++ why)
    Right (Right observed)
      | length observed /= length bindings ->
          batchRefusal "digest batch count mismatch; refusing substitution"
      | map fst observed /= map fst bindings ->
          batchRefusal "digest batch changed path identity or order; refusing substitution"
      | otherwise -> checkObserved (zip bindings observed)
  where
    batchRefusal detail = Left (BootArchiveRefusal ArchiveDigestMismatch "sha256sum batch"
      ("boot archive batch byte verification refused: " ++ detail ++ "; refusing reuse"))
    checkObserved [] = Right []
    checkObserved (((path, want), (_, got)) : rest)
      | not (isHex64 got) = Left (mismatchAt path "digest malformed")
      | got /= want = Left (mismatchAt path ("expected " ++ want ++ ", observed " ++ got))
      | otherwise = ((path, got) :) <$> checkObserved rest

-- | Installed boot-library archive reuse. The decline gate runs
-- first (pure, before any IO). Every later stage follows the
-- documented refusal order; the first refusal ends the run with no
-- publication and no leftover staging. On success the owned copy is
-- published through the caller seam, the staging is removed, and the
-- receipt carries the copied-bytes bindings as evidence.
reuseBootArchive
  :: DigestProvider
  -> BootArchiveExpectation
  -> DiscoveredResources
  -> FilePath
  -> PublishSeam
  -> [FilePath]
  -> IO (Either BootArchiveRefusal ReuseDecision)
reuseBootArchive = reuseBootArchiveUsing Nothing

-- | Opt-in reuse entry for callers with a fresh batch verifier. The
-- legacy entry remains bound to the provider's original per-file path.
reuseBootArchiveWithBindingVerifier
  :: BindingVerifier
  -> DigestProvider
  -> BootArchiveExpectation
  -> DiscoveredResources
  -> FilePath
  -> PublishSeam
  -> [FilePath]
  -> IO (Either BootArchiveRefusal ReuseDecision)
reuseBootArchiveWithBindingVerifier verifier = reuseBootArchiveUsing (Just verifier)

reuseBootArchiveUsing
  :: Maybe BindingVerifier
  -> DigestProvider
  -> BootArchiveExpectation
  -> DiscoveredResources
  -> FilePath
  -> PublishSeam
  -> [FilePath]
  -> IO (Either BootArchiveRefusal ReuseDecision)
reuseBootArchiveUsing bindingVerifier provider expect resources stageParent seam fresh =
  case declineForFresh (map fst boundDocs) fresh of
    Just why -> pure (Right (ReuseDeclined why))
    Nothing -> do
      let layout = discoveredLayout resources
          manifestPath = manifestPathOf layout
      requireOwnedInput manifestPath "manifest" `andThen` \_ ->
        readBoundedManifest manifestPath `andThen` \raw ->
          case parseBootArchiveManifest manifestPath raw of
            Left refusal -> pure (Left refusal)
            Right manifest ->
              case checkManifestBindings expect (bootlibIndex layout) boundDocs manifest of
                Left refusal -> pure (Left refusal)
                Right () -> establish manifest
  where
    boundDocs = [(bootPath doc, bootSha256 doc) | doc <- bootDocs resources]
    establish manifest =
      let layout = discoveredLayout resources
          archive = manifestArchivePath manifest
          index = manifestIndexPath manifest
          feature = featureManifestPathOf layout
          licPairs = [(licensesDir layout </> name, sha) | (name, sha) <- manifestLicenses manifest]
      in case producerInputBindings (manifestPathOf layout) layout (manifestProducerInputs manifest) of
        Left refusal -> pure (Left refusal)
        Right prodPairs ->
          let bindings =
                [(archive, manifestArchiveSha256 manifest), (index, manifestIndexSha256 manifest)]
                  ++ manifestDocs manifest
                  ++ [(feature, manifestFeatureSha256 manifest)]
                  ++ licPairs
                  ++ prodPairs
          in requireOwnedInput archive "archive file" `andThen` \_ ->
             requireOwnedInput index "index file" `andThen` \_ ->
             requireOwnedInputs (manifestDocs manifest) "document" `andThen` \_ ->
             requireOwnedInput feature "feature manifest" `andThen` \_ ->
             requireLicenses (licensesDir layout) (manifestLicenses manifest) `andThen` \_ ->
             requireOwnedInputs licPairs "license entry" `andThen` \_ ->
             requireOwnedInputs prodPairs "producer artifact" `andThen` \_ ->
             verifyBoundBytes bindingVerifier provider bindings `andThen` \_ -> do
               inventory <- readZipEntries archive
               case inventory of
                 Left why -> pure (Left (BootArchiveRefusal ArchiveMalformed archive why))
                 Right entries ->
                   case checkInventory archive
                     (manifestClasses manifest) (manifestLinkMetadata manifest) (map fst entries) of
                     Left refusal -> pure (Left refusal)
                     Right () -> inspectStoredManifest archive entries `andThen` \_ ->
                       withOwnedStaging stageParent (publishCopy manifest archive bindings)
    publishCopy manifest archive bindings staging = do
      let copy = staging </> "boot-archive.jar"
      copied <- copyBytesExclusive archive copy
      case copied of
        Left why -> pure (Left (BootArchiveRefusal ArchiveStageFailure copy
          ("boot archive copy failed: " ++ why ++ "; refusing reuse")))
        Right _ -> do
          sized <- try (do
            srcBytes <- getFileSize archive
            dstBytes <- getFileSize copy
            pure (srcBytes, dstBytes))
          case sized of
            Left err -> pure (Left (BootArchiveRefusal ArchiveStageFailure copy
              ("boot archive copy size unreadable: " ++ show (err :: IOException) ++ "; refusing reuse")))
            Right (srcBytes, dstBytes)
              | srcBytes /= dstBytes -> pure (Left (mismatchAt copy
                  "copy size differs from the stored bytes"))
              | otherwise ->
                  verifyOrderedBytes provider [(copy, manifestArchiveSha256 manifest)]
                  `andThen` \_ ->
                  recheckAtUse bindingVerifier expect resources manifest
                    provider bindings copy `andThen` \_ -> do
                  outcome <- try (seam copy)
                  case outcome of
                    Left err -> pure (Left (BootArchiveRefusal ArchiveStageFailure copy
                      ("boot archive publish seam threw: " ++ show (err :: IOException) ++ "; refusing reuse")))
                    Right (Left why) -> pure (Left (BootArchiveRefusal ArchiveStageFailure copy
                      ("boot archive publish seam refused: " ++ why ++ "; refusing reuse")))
                    Right (Right ()) -> pure (Right (ReuseAccepted (ArchiveReused
                      (manifestArchiveSha256 manifest)
                      (manifestIndexSha256 manifest)
                      (manifestDocs manifest)
                      (ManifestIdentity
                        (manifestFrontendSha256 manifest)
                        (manifestGhcVersion manifest)
                        (manifestJdkProfile manifest)
                        (manifestWriterVersion manifest)
                        (manifestProducer manifest)
                        (manifestProfile manifest)
                        (manifestFeatureSha256 manifest)
                        (manifestLicenses manifest)
                        (manifestProducerReceipt manifest))
                      copy
                      dstBytes)))
