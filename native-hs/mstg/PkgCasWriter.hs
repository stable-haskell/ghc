-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic @.pkg-cas@ v1 pack builder with atomic-rename install.
--
-- Writes emit to a content-addressed staging file
-- (@\<out>.pkg-cas.tmp.\<pid>.\<hash8>@), @fsync@ the file and the parent
-- directory, then atomically @rename(2)@ over the final name, so readers
-- never observe a partial pack under POSIX rename atomicity.
module PkgCasWriter
  ( BuildReport (..)
  , buildPkgCas
  , writePkgCas
  , prefixOffsets
  , CasFingerprint (..)
  , mkCasFingerprint
  , mkCasFingerprintWithProfile
  , bindLiveArtifacts
  , liveArtifactDigests
  , liveCasFingerprint
  , discoverRtsJar
  , discoverJvmArtifacts
  , withCasKeyProfile
  , validCasFingerprint
  , validCasDepKeys
  , casFingerprintBytes
  , casSourceKey
  , casSourceKeyWithFpBytes
  , casKeyHex
  , CasStoreResult (..)
  , CasLoaded (..)
  , storeCasModule
  , loadCasModule
  , targetCasFingerprint
  , casTargetKey
  , storeCasModuleTarget
  , loadCasModuleTarget
  , CasDagSpec (..)
  , CasDagPlan (..)
  , planCasDag
  , casFourTargets
  , validCasTarget
  , casBundleKey
  , storeCasBundle
  , loadCasBundle
  , CasIfaceDagSpec (..)
  , planCasDagIface
  , planCasDagIfaceTargets
  , CasGcPlan (..)
  , CasGcReport (..)
  , planCasGc
  , gcCasStore
  , gcCasStoreTarget
  ) where

import Control.Exception (IOException, bracket, finally, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.Char (isHexDigit, toLower)
import Data.List (intercalate, sort, sortBy, sortOn)
import qualified Data.Set as Set

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import PkgCasFormat
import PkgCasHash (h2Of, posHash, sha256, symDigest, toHexLower, xxh3_64)
import PkgCasReader (CasKeyProfile (..), MmapMode (ForcePRead), casRtsAbiHash, casTripleHash, checkBmstgMagic, checkCasMetaDag, checkCasMetaProfile, closePack, openPkgCas, packIface, validCasKeyProfile, verifyPackFull)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, doesDirectoryExist, listDirectory, makeAbsolute, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (FileStatus, fileSize, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, modificationTime)
import System.FilePath ((</>), normalise, takeDirectory, takeFileName)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (closeFd, defaultFileFlags, openFd, OpenMode (ReadOnly, ReadWrite))
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..))

-- ------------------------------------------------------------ FFI: fsync

foreign import ccall unsafe "fsync" c_fsync :: CInt -> IO CInt

-- Safe (not unsafe) FFI: flock blocks until the holder releases, and
-- the holder needs a capability to make progress, so waiters must not
-- park their capability's OS thread inside an unsafe call.
foreign import ccall "flock" c_flock :: CInt -> CInt -> IO CInt

-- | @fsync@ an open file descriptor, throwing errno on failure.
fsyncFd :: CInt -> IO ()
fsyncFd fd = throwErrnoIfMinus1_ "fsync" (c_fsync fd)

-- | Process-wide staging sequence: pid alone collides between threads
-- of one process staging to the same output, so every staging name
-- also carries this counter (see 'atomicInstall').
{-# NOINLINE stagingSeq #-}
stagingSeq :: IORef Int
stagingSeq = unsafePerformIO (newIORef 0)

nextStagingSeq :: IO Int
nextStagingSeq = atomicModifyIORef' stagingSeq (\n -> let n' = n + 1 in n' `seq` (n', n'))

-- | @fsync@ the file at a path (staged file before rename, parent
-- directory after rename so the rename itself is durable).
fsyncPath :: FilePath -> IO ()
fsyncPath p = bracket (openFd p ReadOnly defaultFileFlags) closeFd (\(Fd c) -> fsyncFd c)

-- | Install @bytes@ at @out@ atomically: unique staging file
-- (@\<out>.tmp.\<pid>.\<seq>.\<digest16>@, unique per writer thread
-- and process), @fsync@ file, @rename(2)@, @fsync@ parent directory.
-- On any failure the staging file is removed (best effort) and the
-- original error rethrown, so failed installs leak no temporaries.
atomicInstall :: FilePath -> B.ByteString -> IO ()
atomicInstall out bytes = do
  pid <- getProcessID
  seqNo <- nextStagingSeq
  let tmp =
        out ++ ".tmp." ++ show pid ++ "." ++ show seqNo ++ "."
          ++ take 16 (toHexLower (sha256 bytes))
  r <-
    try
      ( do
          B.writeFile tmp bytes
          fsyncPath tmp
          renameFile tmp out
          fsyncPath (takeDirectory out)
      ) :: IO (Either IOException ())
  case r of
    Right () -> return ()
    Left e -> do
      _ <- try (removeFile tmp) :: IO (Either IOException ())
      throwIO e

-- Note [Concurrent Cas Entry Lock]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A store is a four-file commit (pack, bmstg, hi, meta) under one
-- content key: atomic rename makes each file whole, but a concurrent
-- load could still observe the pack before its meta landed and
-- refuse a good entry. 'storeCasModule' therefore holds an exclusive
-- @flock(2)@ on @\<key\>.lock@ for the whole commit and
-- 'loadCasModule' a shared one, so loads see either the previous
-- complete entry or a @cas-miss@, never a torn one. The lock file is
-- never unlinked (unlinking a held lock file breaks exclusion for
-- later openers) and GC ignores @.lock@ names. flock locks are per
-- open-file-description, so separate opens conflict across threads
-- of one process as well as across processes. Lock acquisition is
-- best-effort: if the lock file cannot be opened (e.g. a read-only
-- store directory on load), the action runs unlocked and the atomic
-- renames still guarantee per-file wholeness.
lockShared, lockExclusive, lockUnlock :: CInt
lockShared = 1
lockExclusive = 2
lockUnlock = 8

-- | Run an action under a shared\/exclusive advisory lock on an
-- existing-or-created lock file (best effort, see Note above).
withEntryLock :: FilePath -> Bool -> IO a -> IO a
withEntryLock lockPath exclusive action = do
  have <- doesFileExist lockPath
  if have
    then return ()
    else do
      _ <- try (B.writeFile lockPath B.empty) :: IO (Either IOException ())
      return ()
  acquired <- try acquireLock :: IO (Either IOException Fd)
  case acquired of
    Left _ -> action
    Right fd -> finally action (releaseLock fd)
  where
    op = if exclusive then lockExclusive else lockShared
    acquireLock = do
      fd <- openFd lockPath ReadWrite defaultFileFlags
      let Fd c = fd
      r <- try (throwErrnoIfMinus1_ "flock" (c_flock c op)) :: IO (Either IOException ())
      case r of
        Right () -> return fd
        Left e -> do
          closeFd fd
          throwIO e
    releaseLock (Fd c) = do
      _ <- try (c_flock c lockUnlock) :: IO (Either IOException CInt)
      closeFd (Fd c)

-- ------------------------------------------------------------ report

-- | Canonical assignments chosen by the builder (for tests and debugging).
data BuildReport = BuildReport
  { reportStrings :: [B.ByteString]
  , reportSccOrder :: [Int]
  , reportCapacity :: Word32
  , reportTotalBytes :: Word64
  } deriving (Eq, Show)

-- ------------------------------------------------------------ validation

-- | Check a bound 32-byte content hash field: exactly 32 bytes and
-- not the all-zero unbound sentinel. Every field validated here
-- (wire\/call\/rts\/iface header digests, SCC sem\/mstg hashes, code
-- MSTG\/epoch digests) is 'INV-COMP-008' key material, so a zero
-- field would emit a pack keyed to the unbound epoch that no honest
-- reader may serve. See Note [PkgCas Strict SHA-256 Key Components]
-- in 'PkgCasFormat' and 'checkBoundEpochDigest'.
needHash32 :: String -> B.ByteString -> Either PkgCasError ()
needHash32 field bs
  | isBoundEpochDigest bs = Right ()
  | otherwise =
      Left (pkgCasCorrupt "build" 0 0 (field ++ ": expected bound 32-byte SHA-256 digest (non-zero)"))

-- | Validate the whole-unit input (programmer errors fail before any I\/O).
validateUnit :: PkgCasUnit -> Either PkgCasError ()
validateUnit unit = do
  needHash32 "puWireHash" (puWireHash unit)
  needHash32 "puCallHash" (puCallHash unit)
  needHash32 "puRtsHash" (puRtsHash unit)
  needHash32 "puIfaceHash" (puIfaceHash unit)
  if puBackend unit >= 1 && puBackend unit <= 8
    then Right ()
    else Left (pkgCasCorrupt "build" 0 0 "puBackend: code 1..8 required")
  if puBits unit == 4 || puBits unit == 8
    then Right ()
    else Left (pkgCasCorrupt "build" 0 0 "puBits: 4 or 8 required")
  if puPurity unit == 1 || puPurity unit == 2
    then Right ()
    else Left (pkgCasCorrupt "build" 0 0 "puPurity: code 1..2 required")
  if null (puUnitId unit)
    then Left (pkgCasCorrupt "build" 0 0 "puUnitId: empty")
    else Right ()
  mapM_ validateScc (puSccs unit)
  mapM_ validateCoh (puCoh unit)
  mapM_ validateCode (puCodes unit)
  mapM_ validateFix (puFixities unit)
  mapM_ validateLib (puLibs unit)
  where
    validateScc s = do
      needHash32 "sccSem" (sccSem s)
      needHash32 "sccMstg" (sccMstg s)
      if sccVis s >= visExported && sccVis s <= visInstanceOnly
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "sccVis: code 1..3 required")
      if sccInline s .&. 0x0F <= 3
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "sccInline: low nibble 0..3 required")
      if sccSafe s <= 2
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "sccSafe: code 0..2 required")
      if length (sccRoles s) <= 255 && length (sccBangs s) <= 255
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "roles/bangs: at most 255 entries")
      if length (sccPragRefs s) <= 255
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "pragma refs: at most 255 entries")
    validateCoh c = do
      if cohKind c >= cohKindClsInst && cohKind c <= cohKindComplete
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "cohKind: code 1..5 required")
      if length (cohMembers c) <= 65535
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "cohMembers: at most 65535 entries")
    validateCode c = do
      needHash32 "codeMstg" (codeMstg c)
      needHash32 "codeEpoch" (codeEpoch c)
      if codeArch c >= 1 && codeArch c <= 9
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "codeArch: code 1..9 required")
      if fromIntegral (length (codeRelocs c)) <= (maxBound :: Word32)
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "relocs: too many")
      mapM_ (validateReloc (B.length (codeBytes c)) (length (puCodes unit))) (codeRelocs c)
    validateReloc codeLen nAtoms r = do
      if relKind r >= 1 && relKind r <= 6
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "relKind: code 1..6 required")
      -- Width-aware end bound: kind 6 patches eight bytes (the reader's
      -- 'verifyRelocs' rule), every other kind patches four. A fixed +4
      -- here would emit packs the verifier refuses.
      let width = if relKind r == 6 then 8 else 4
      if fromIntegral (relOff r) + width <= codeLen
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "reloc past end of code")
      if fromIntegral (relTarget r) < nAtoms
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "reloc target out of range")
    validateFix f = do
      if fixAssoc f <= 3
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "fixAssoc: code 0..3 required")
      if fixPrec f <= 9
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "fixPrec: 0..9 required")
    validateLib (_, kind) =
      if kind <= 3
        then Right ()
        else Left (pkgCasCorrupt "build" 0 0 "lib kind: code 1..3 required")

-- ------------------------------------------------------------ interning

-- | String-table flags.
flagIsModule, flagIsPkg, flagNonAscii :: Word32
flagIsModule = 0x01
flagIsPkg = 0x02
flagNonAscii = 0x04

-- | Collect every interned string with its flags.
collectStrings :: PkgCasUnit -> [([Char], Word32)]
collectStrings unit =
  modStrs ++ sccStrs ++ reStrs ++ cohStrs ++ fixStrs
    ++ hdrStrs ++ libStrs ++ holeStrs
  where
    tag name flags = (name, flags)
    modStrs =
      concatMap
        (\m -> [tag (modPkg m) flagIsPkg, tag (modName m) flagIsModule])
        (puModules unit)
    sccStrs =
      concatMap
        ( \s ->
            [ tag (sccModPkg s) flagIsPkg
            , tag (sccModName s) flagIsModule
            , tag (sccOcc s) 0
            ]
        )
        (puSccs unit)
    reStrs =
      concatMap
        ( \r ->
            [ tag (reFromMod r) 0
            , tag (reFromOcc r) 0
            , tag (reTargetMod r) 0
            , tag (reTargetOcc r) 0
            ]
        )
        (puReexports unit)
    cohStrs =
      concatMap
        ( \c ->
            tag (cohKeyPkg c) flagIsPkg : tag (cohKeyName c) 0
              : concatMap (\(m, o, _) -> [tag m 0, tag o 0]) (cohMembers c)
        )
        (puCoh unit)
    fixStrs =
      concatMap (\f -> [tag (fixPkg f) flagIsPkg, tag (fixName f) 0]) (puFixities unit)
    hdrStrs = map (\(n, _) -> tag n 0) (puHeaders unit)
    libStrs = map (\(n, _) -> tag n 0) (puLibs unit)
    holeStrs = map (\(n, _) -> tag n 0) (puHoles unit)

-- | Canonical string table: deduplicated, sorted by UTF-8 bytes, with merged
-- flags. Returns the table and an index map.
internStrings :: [([Char], Word32)] -> ([B.ByteString], Map B.ByteString Word32, [Word32])
internStrings tagged =
  let merged =
        Map.fromListWith
          (.|.)
          [(utf8Encode s, nonAsciiFlag s .|. f) | (s, f) <- tagged]
      ordered = sortBy compare (Map.keys merged)
      indexOf = Map.fromList (zip ordered [0 ..])
      flagsOf = map (\bs -> fromMaybe 0 (Map.lookup bs merged)) ordered
   in (ordered, indexOf, flagsOf)
  where
    nonAsciiFlag s = if any (\c -> fromEnum c >= 0x80) s then flagNonAscii else 0

-- ------------------------------------------------------------ type blobs

-- | Encode a 'TypeBlobSlice': version, kind, roles, strictness bangs,
-- fixity, pragma presence\/links, then the opaque canonical payload.
-- @H_sig@ is defined as SHA-256 over these exact bytes.
encodeTypeBlob :: SccKind -> [Word8] -> [(Word8, Word8)] -> Word8 -> Word8 -> [Word32] -> B.ByteString -> B.ByteString
encodeTypeBlob kind roles bangs fixity pragFlags pragRefs payload =
  BL.toStrict
    . BB.toLazyByteString
    $ BB.word8 1
      <> BB.word8 (sccKindCode kind)
      <> BB.word8 (fromIntegral (length roles))
      <> mconcat (map BB.word8 roles)
      <> BB.word8 (fromIntegral (length bangs))
      <> mconcat [BB.word8 a <> BB.word8 b | (a, b) <- bangs]
      <> BB.word8 fixity
      <> BB.word8 pragFlags
      <> BB.word8 (fromIntegral (length pragRefs))
      <> mconcat (map putU32le pragRefs)
      <> putU32le (fromIntegral (B.length payload))
      <> BB.byteString payload

-- | Encode an @UnfoldingBlobSlice@: version, fuel node count
-- (conservative: one fuel unit per raw byte), then opaque canonical bytes.
encodeUnfolding :: B.ByteString -> B.ByteString
encodeUnfolding raw =
  BL.toStrict . BB.toLazyByteString $
    BB.word8 1 <> putU32le (fromIntegral (B.length raw)) <> BB.byteString raw

-- ------------------------------------------------------------ canonical order

-- | Sort SCC spec indices by @(moduleIdx, hSem, occBytes, nsCode)@,
-- where @moduleIdx@ is the canonical module-table order.
--
-- Schwartzian transform: sort keys are decorated once per element
-- instead of re-walking the spec list ('listAt' per comparison, which
-- is quadratic times the log factor) inside the comparator.
sortSccOrder :: Map (B.ByteString, B.ByteString) Word32 -> [Int] -> [SccSpec] -> [Int]
sortSccOrder modOrder order specs =
  map fst (sortBy (comparing snd) [(i, keyFor i) | i <- order])
  where
    specMap = Map.fromList (zip [0 ..] specs)
    keyFor i = case Map.lookup i specMap of
      Just s ->
        let m = fromMaybe (maxBound :: Word32)
                  (Map.lookup (utf8Encode (sccModPkg s), utf8Encode (sccModName s)) modOrder)
         in (m, sccSem s, utf8Encode (sccOcc s), nsTagCode (sccNs s))
      -- Unreachable: @i@ ranges over valid spec positions. Bottom key
      -- keeps the ordering total without a partial operator.
      Nothing -> (maxBound, B.empty, B.empty, maxBound)

-- | Index capacity: smallest power of two >= 8 with count*8 <= cap*7.
indexCapacity :: Word64 -> Word64
indexCapacity count = go 8
  where
    go cap
      | count * 8 <= cap * 7 = cap
      | otherwise = go (cap * 2)

-- ------------------------------------------------------------ section assembly

-- | Pad a section body to 64 B with zero bytes (padding is SHA-covered).
-- See Note [PkgCas v1 Header & Section Alignment].
padSection :: B.ByteString -> B.ByteString
padSection body =
  let want = alignUp64 (fromIntegral (B.length body))
      missing = fromIntegral want - B.length body
   in body `B.append` B.replicate missing 0

-- Note [PkgCas Prefix Offsets]
-- Every section builder needs the running start offset of each payload
-- in a concatenated arena. @prefixOffsets base sizes@ is the total
-- replacement for the partial running-sum-then-drop combinator: the
-- structural recursion covers the empty arena (which yields no offsets)
-- and the non-empty arena alike, so no partial operator can observe a
-- missing element. The result pairs positionally with the input list.
--
-- > prefixOffsets 10 [1,2,3] == [10,11,13]
-- > prefixOffsets 0 [] == []
prefixOffsets :: (Num a) => a -> [a] -> [a]
prefixOffsets _ [] = []
prefixOffsets base (x : xs) = base : prefixOffsets (base + x) xs

-- | A laid-out section: tag, content bytes (padded), element count.
data Section = Section
  { secTag :: Word32
  , secFlags :: Word32
  , secBytes :: B.ByteString
  , secElems :: Word64
  } deriving (Eq, Show)

-- ------------------------------------------------------------ pure build

-- | Strict total minimum/maximum over a non-empty record list.
-- Explicit strict tail recursion instead of the partial 'minimum' /
-- 'maximum' (which throw on @[]@): the @(lo, hi)@ accumulator stays
-- evaluated, so long record runs cannot build a thunk chain. The
-- @(r0 : rs)@ split at the call site keeps the empty case a
-- fail-closed 'Left'.
minMaxRec :: Int -> [Int] -> (Int, Int)
minMaxRec lo0 = go lo0 lo0
  where
    go lo hi [] = (lo, hi)
    go lo hi (r : rs) =
      let lo' = min lo r
          hi' = max hi r
       in lo' `seq` hi' `seq` go lo' hi' rs

-- | Deterministically build the exact pack bytes plus a build report.
buildPkgCas :: PkgCasUnit -> Either PkgCasError (B.ByteString, BuildReport)
buildPkgCas unit = do
  validateUnit unit
  let (strTab, strIdx, strFlags) = internStrings (collectStrings unit)
      strAt s = case Map.lookup (utf8Encode s) strIdx of
        Just i -> Right i
        Nothing -> Left (pkgCasCorrupt "build" 0 0 ("interned string missing: " ++ s))
  -- Canonical module order: sorted by (pkgBytes, modBytes).
  modOrderList <-
    mapM
      (\m -> do
        p <- strAt (modPkg m)
        n <- strAt (modName m)
        return ((utf8Encode (modPkg m), utf8Encode (modName m)), (p, n, m))
      )
      (puModules unit)
  let modSorted = sortBy compare (map fst modOrderList)
  mapM_
    ( \(a, b) ->
        if a == b
          then Left (pkgCasCorrupt "build" 0 0 "duplicate module declaration")
          else Right ()
    )
    (zip modSorted (drop 1 modSorted))
  let modOrder = Map.fromList (zip modSorted [0 ..])
      modInfo = Map.fromList [(k, v) | (k, v) <- modOrderList]
  -- Every SCC module must be declared.
  mapM_
    ( \s -> case Map.lookup (utf8Encode (sccModPkg s), utf8Encode (sccModName s)) modOrder of
        Just _ -> Right ()
        Nothing ->
          Left (pkgCasCorrupt "build" 0 0 ("undeclared SCC module: " ++ sccModName s))
    )
    (puSccs unit)
  let specs = puSccs unit
      order = sortSccOrder modOrder [0 .. length specs - 1] specs
      -- Record-space specs: specAt rec is the SCC stored at record rec.
      nRecs = length order
      -- Both spec lists indexed once: the old version re-walked them
      -- with 'listAt' per record, per comparison, and per pragma
      -- reference (quadratic overall).
      specMap = Map.fromList (zip [0 ..] specs)
      atSpec i = case Map.lookup i specMap of
        Just s -> Right s
        Nothing -> Left (pkgCasCorrupt "build" 0 0 "scc order out of range")
  rspecs <- mapM atSpec order
  let recMap = Map.fromList (zip [0 ..] rspecs)
      specAt rec = case Map.lookup rec recMap of
        Just s -> Right s
        Nothing -> Left (pkgCasCorrupt "build" 0 0 "record out of range")
  -- Symbol map: (modIdx, occIdx, nsCode) -> record index.
  symEntries <-
    mapM
      ( \rec -> do
          s <- specAt rec
          mi <- case Map.lookup (utf8Encode (sccModPkg s), utf8Encode (sccModName s)) modOrder of
            Just i -> Right i
            Nothing -> Left (pkgCasCorrupt "build" 0 0 "module vanished")
          oi <- strAt (sccOcc s)
          return ((mi, oi, nsTagCode (sccNs s)), rec)
      )
      [0 .. nRecs - 1]
  _ <- foldInsert symEntries
  -- Indexed symbol/module maps: reference resolution is one map
  -- lookup per name instead of a full entry scan per reference.
  let symMap = Map.fromList [(k, rec) | (k, rec) <- symEntries]
      modNameToMis =
        Map.fromListWith (++)
          [(modB, [mi]) | ((_, modB), mi) <- Map.toList modOrder]
  -- Resolve an (modName, occ, ns) reference to a record index.
  let resolveSym (mName, occ, ns) = do
        oi <- strAt occ
        let mis = fromMaybe [] (Map.lookup (utf8Encode mName) modNameToMis)
            recs =
              [ rec
              | mi <- mis
              , Just rec <- [Map.lookup (mi, oi, nsTagCode ns) symMap]
              ]
        case recs of
          [rec] -> Right rec
          [] -> Left (pkgCasCorrupt "build" 0 0 ("unresolved symbol: " ++ occ))
          _ -> Left (pkgCasCorrupt "build" 0 0 ("ambiguous symbol: " ++ occ))
  -- Type blobs with resolved pragma links.
  typeBlobs <-
    mapM
      ( \rec -> do
          s <- specAt rec
          refs <- mapM resolveSym (sccPragRefs s)
          let ref32 = map fromIntegral refs :: [Word32]
          return
            (encodeTypeBlob
              (sccKind s) (sccRoles s) (sccBangs s) (sccFixity s)
              (sccPragFlags s) ref32 (sccTypePayload s)
            )
      )
      [0 .. nRecs - 1]
  let hSigs = map sha256 typeBlobs
      unfoldBlobs = map (encodeUnfolding . sccUnfolding) rspecs
  -- Module ranges over the canonical record order, grouped in one
  -- pass: the old version re-scanned all records per module.
  recKeys <-
    mapM
      ( \rec -> do
          s <- specAt rec
          return ((utf8Encode (sccModPkg s), utf8Encode (sccModName s)), rec)
      )
      [0 .. nRecs - 1]
  -- Totality (INV-QUAL-004): explicit strict tail recursion grouping
  -- module records in one pass (identical map to the retired strict
  -- library fold on every input).
  let grouped = Map.map reverse (groupRecsB3 Map.empty recKeys)
      groupRecsB3 m [] = m
      groupRecsB3 m ((k, rec) : rest) =
        let m' = Map.alter (Just . (rec :) . fromMaybe []) k m
         in m' `seq` groupRecsB3 m' rest
  modRanges <- mapM
    ( \mKey -> case Map.lookup mKey grouped of
        Nothing -> Right (0xFFFFFFFF, 0 :: Word32)
        Just recs -> case recs of
          [] -> Left (pkgCasCorrupt "build" 0 0 "module records empty")
          (r0 : rs) ->
            let (lo, hi) = minMaxRec r0 rs
             in if recs == [lo .. hi]
                  then Right (fromIntegral lo, fromIntegral (length recs))
                  else Left (pkgCasCorrupt "build" 0 0 "module records not contiguous")
    )
    modSorted
  -- Sections: placeholder-base pass first (sizes are base-independent),
  -- then one rebuild of position-dependent sections (SCC\/CODE\/DOCS\/HDRS).
  unitSec <- buildUnitSec unit
  strSec <- buildStrSec strTab strFlags modSorted modInfo modRanges unit strAt
  tabSec <- buildTabSec unit strIdx modOrder rspecs
  cohSec <- buildCohSec unit strAt resolveSym
  codeSecM0 <- buildCodeSec unit 0
  (docsSecM0, docAssign) <- buildDocsSec rspecs 0
  hdrsSecM0 <- buildHdrsSec unit strAt 0
  linkSecM <- buildLinkSec unit strIdx
  bkpkSecM <- buildBkpkSec unit strIdx
  -- Order: UNIT STR TAB COH SCC [CODE] [DOCS] [HDRS] [LINK] [BKPK].
  sccSec0 <- buildSccSec rspecs hSigs typeBlobs unfoldBlobs docAssign 0
  let preSections =
        [unitSec, strSec, tabSec, cohSec, sccSec0, buildWaySec]
          ++ maybeToList codeSecM0
          ++ maybeToList docsSecM0
          ++ maybeToList hdrsSecM0
          ++ maybeToList linkSecM
          ++ maybeToList bkpkSecM
      tocLen = fromIntegral (length preSections) * tocEntrySize
      firstBase = alignUp64 (tocBase + tocLen)
  -- Assign absolute bases.
  let assignBase _ [] = []
      assignBase base (sec : rest) =
        (base, sec) : assignBase (alignUp64 (base + fromIntegral (B.length (secBytes sec)))) rest
      based = assignBase firstBase preSections
      -- Final end offset over the laid-out sections: the walk carries
      -- the end of each section, so the result is the end of the
      -- trailing section (and @firstBase@ for no sections). Total by
      -- construction; no thunk chain over the section list.
      -- Totality (INV-QUAL-004): explicit strict tail recursion
      -- (identical offset to the retired strict library fold).
      total = goTotalB3 firstBase based
      goTotalB3 acc [] = acc
      goTotalB3 _ ((b, s) : rest) =
        let acc' = alignUp64 (b + fromIntegral (B.length (secBytes s)))
         in acc' `seq` goTotalB3 acc' rest
      -- Section bases indexed once instead of re-scanning the layout
      -- per position-dependent section.
      baseMap = Map.fromList [(secTag s, b) | (b, s) <- based]
      baseOf tag = fromMaybe 0 (Map.lookup tag baseMap)
  if total > 0xFFFFFFFF
    then Left (pkgCasCorrupt "build" 0 total "pack exceeds 32-bit offset range")
    else Right ()
  -- Rebuild position-dependent sections at their real bases; sizes must
  -- be stable (offsets change values, never sizes).
  sccSec <- buildSccSec rspecs hSigs typeBlobs unfoldBlobs docAssign (baseOf tagSCC)
  codeSecM <- case codeSecM0 of
    Nothing -> Right Nothing
    Just _ -> buildCodeSec unit (baseOf tagCODE)
  (docsSecM, _) <- case docsSecM0 of
    Nothing -> Right (Nothing, docAssign)
    Just _ -> buildDocsSec rspecs (baseOf tagDOCS)
  hdrsSecM <- case hdrsSecM0 of
    Nothing -> Right Nothing
    Just _ -> buildHdrsSec unit strAt (baseOf tagHDRS)
  let rebuilt tag sec = case tag of
        t | t == tagSCC -> sccSec
          | t == tagCODE -> expectJust codeSecM sec
          | t == tagDOCS -> expectJust docsSecM sec
          | t == tagHDRS -> expectJust hdrsSecM sec
          | otherwise -> sec
      sections =
        map
          (\(b, s) -> (b, rebuilt (secTag s) s))
          based
  let secMap0 = Map.fromList [(secTag s0, s0) | (_, s0) <- based]
  mapM_
    ( \(b, s) ->
        case Map.lookup (secTag s) secMap0 of
          Just s0 ->
            if B.length (secBytes s) /= B.length (secBytes s0)
              then Left (pkgCasCorrupt "build" b 0 "rebuilt section size changed")
              else Right ()
          Nothing -> Right ()
    )
    sections
  let tocBytes =
        BL.toStrict . BB.toLazyByteString . mconcat $
          [ putU32le (secTag s)
              <> putU32le (secFlags s)
              <> putU64le b
              <> putU64le (fromIntegral (B.length (secBytes s)))
              <> putU64le (secElems s)
              <> BB.byteString (sha256 (secBytes s))
          | (b, s) <- sections
          ]
      flags =
        (if codeSecM == Nothing then 0 else flagHasCode)
          .|. (if puPureProfile unit then flagPureProfile else 0)
          .|. (if docsSecM == Nothing then 0 else flagHasDocs)
          .|. (if hdrsSecM == Nothing then 0 else flagHasHdrs)
          .|. (if linkSecM == Nothing then 0 else flagHasLink)
          .|. (if bkpkSecM == Nothing then 0 else flagHasBkpk)
          .|. (if puIndefinite unit then flagIndefinite else 0 :: Word16)
      headerBytes =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString pkgCasMagic
            <> putU16le pkgCasVersion
            <> putU16le flags
            <> BB.byteString (puWireHash unit)
            <> BB.byteString (puCallHash unit)
            <> BB.byteString (puRtsHash unit)
            <> BB.word8 (puBackend unit)
            <> BB.word8 (puBits unit)
            <> BB.word8 (puPurity unit)
            <> BB.word8 0
            <> putU64le total
            <> putU32le (fromIntegral (length sections))
            <> putU32le (fromIntegral (B.length tocBytes))
      authBytes =
        sha256 (headerBytes `B.append` tocBytes)
          `B.append` sha256 (utf8Encode (puUnitId unit))
      packBytes =
        headerBytes `B.append` authBytes `B.append` tocBytes
          `B.append` mconcat [secBytes s | (_, s) <- sections]
  if fromIntegral (B.length packBytes) /= total
    then Left (pkgCasCorrupt "build" 0 total "assembled size mismatch")
    else Right ()
  let report =
        BuildReport
          { reportStrings = strTab
          , reportSccOrder = order
          , reportCapacity = tabCapacity (length specs + length modSorted)
          , reportTotalBytes = total
          }
  return (packBytes, report)
  where
    maybeToList Nothing = []
    maybeToList (Just x) = [x]
    expectJust m old = case m of
      Just x -> x
      Nothing -> old
    foldInsert entries = go Map.empty entries
      where
        go acc [] = Right acc
        go acc ((k, v) : rest) =
          case Map.lookup k acc of
            Just _ -> Left (pkgCasCorrupt "build" 0 0 "duplicate symbol")
            Nothing -> go (Map.insert k v acc) rest

-- | Index capacity shared by writer and report.
tabCapacity :: Int -> Word32
tabCapacity count = fromIntegral (indexCapacity (fromIntegral count))

-- ------------------------------------------------------------ UNIT section

buildUnitSec :: PkgCasUnit -> Either PkgCasError Section
buildUnitSec unit = do
  let uidBytes = utf8Encode (puUnitId unit)
      body =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString (puIfaceHash unit)
            <> putU32le (fromIntegral (B.length uidBytes))
            <> BB.byteString uidBytes
  return (Section tagUNIT 0 (padSection body) 1)

-- ------------------------------------------------------------ STR section

buildStrSec
  :: [B.ByteString]
  -> [Word32]
  -> [(B.ByteString, B.ByteString)]
  -> Map (B.ByteString, B.ByteString) (Word32, Word32, ModuleSpec)
  -> [(Word32, Word32)]
  -> PkgCasUnit
  -> (String -> Either PkgCasError Word32)
  -> Either PkgCasError Section
buildStrSec strTab strFlags modSorted modInfo modRanges unit strAt = do
  let arena = mconcat strTab
      arenaLen = fromIntegral (B.length arena) :: Word64
      offs = scanOffsets strTab
      descs =
        mconcat
          [ putU64le off
              <> putU32le (fromIntegral (B.length bs))
              <> putU32le fl
              <> putU64le (xxh3_64 bs)
          | (bs, (off, fl)) <- zip strTab (zip offs strFlags)
          ]
  modsList <-
    mapM
      ( \(k, (base, cnt)) -> case Map.lookup k modInfo of
          Just (p, n, m) ->
            Right
              ( putU32le p <> putU32le n
                  <> BB.word8 (modSafe m) <> BB.word8 (modTrust m)
                  <> putU16le (modFlags m)
                  <> putU32le cnt <> putU32le base
              )
          Nothing -> Left (pkgCasCorrupt "build" 0 0 "module info vanished")
      )
      (zip modSorted modRanges)
  let mods = mconcat modsList
  avails <-
    mapM
      ( \r -> do
          fm <- strAt (reFromMod r)
          fo <- strAt (reFromOcc r)
          tm <- strAt (reTargetMod r)
          to <- strAt (reTargetOcc r)
          return
            ( putU32le fm <> putU32le fo
                <> BB.word8 (nsTagCode (reFromNs r))
                <> BB.word8 0 <> BB.word8 0 <> BB.word8 0
                <> BB.byteString (sha256 (utf8Encode (reTargetUnit r)))
                <> putU32le tm <> putU32le to
            )
      )
      (puReexports unit)
  let headerB =
        BL.toStrict . BB.toLazyByteString $
          putU64le arenaLen
            <> putU32le (fromIntegral (length strTab))
            <> putU32le (fromIntegral (length modSorted))
            <> putU32le (fromIntegral (length (puReexports unit)))
      body =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString headerB <> BB.byteString arena <> descs <> mods <> mconcat avails
  return (Section tagSTR 0 (padSection body) (fromIntegral (length strTab)))
  where
    scanOffsets = prefixOffsets 0 . map (fromIntegral . B.length)

-- ------------------------------------------------------------ TAB section

-- | One index insertion: @(modIdx, occIdx, recIdx, nsCode, digest)@.
type SlotKey = (Word32, Word32, Word32, Word8, B.ByteString)

buildTabSec
  :: PkgCasUnit
  -> Map B.ByteString Word32
  -> Map (B.ByteString, B.ByteString) Word32
  -> [SccSpec]
  -> Either PkgCasError Section
buildTabSec unit strIdx modOrder specs = do
  let modList = Map.toList modOrder -- ((pkgB,modB), idx)
      -- First record per module in one pass: the old version
      -- re-scanned all specs per module with 'listAt' per element.
      -- Totality (INV-QUAL-004): explicit strict tail recursion
      -- (identical map to the retired strict library fold).
      firstRec = firstRecB3 Map.empty (zip [(0 :: Int) ..] specs)
      firstRecB3 m [] = m
      firstRecB3 m ((rec, s) : rest) =
        let m' =
              Map.insertWith
                min
                (utf8Encode (sccModPkg s), utf8Encode (sccModName s))
                (fromIntegral rec :: Word32)
                m
         in m' `seq` firstRecB3 m' rest
  -- Module slots point at the module's first record (or 0xFFFFFFFF).
  modSlots <-
    mapM
      (\(mKey, mi) -> do
        let target = fromMaybe 0xFFFFFFFF (Map.lookup mKey firstRec)
        occIdx <- case Map.lookup (snd mKey) strIdx of
          Just i -> Right i
          Nothing -> Left (pkgCasCorrupt "build" 0 0 "module name not interned")
        modNameStr <- case utf8Decode (snd mKey) of
          Right s -> Right s
          Left _ -> Left (pkgCasCorrupt "build" 0 0 "module name not UTF-8")
        let digest =
              symDigest
                (utf8Encode (puUnitId unit)) (utf8Encode modNameStr) (utf8Encode modNameStr)
                NsModule
        return (mi, occIdx, target, nsTagCode NsModule, digest)
      )
      modList
  symSlots <-
    mapM
      ( \(rec, s) -> do
          mi <- case Map.lookup (utf8Encode (sccModPkg s), utf8Encode (sccModName s)) modOrder of
            Just i -> Right i
            Nothing -> Left (pkgCasCorrupt "build" 0 0 "module vanished")
          oi <- case Map.lookup (utf8Encode (sccOcc s)) strIdx of
            Just i -> Right i
            Nothing -> Left (pkgCasCorrupt "build" 0 0 "occ not interned")
          let digest =
                symDigest
                  (utf8Encode (puUnitId unit)) (utf8Encode (sccModName s))
                  (utf8Encode (sccOcc s)) (sccNs s)
          return (mi, oi, fromIntegral rec, nsTagCode (sccNs s), digest)
      )
      (zip [(0 :: Int) ..] specs)
  let slots = symSlots ++ modSlots
      count = fromIntegral (length slots) :: Word64
      cap = indexCapacity count
  table <- insertAll cap slots
  let headerB =
        BL.toStrict . BB.toLazyByteString $
          putU32le (fromIntegral cap)
            <> putU32le (fromIntegral count)
            <> putU32le 0 <> putU32le 0
      h2bytes = B.pack [maybe ctrlEmpty (h2Of . slotDigest) slot | slot <- table]
      slotBytes =
        mconcat
          [ case slot of
              Just (mi, oi, ri, ns, _) ->
                putU32le mi <> putU32le oi <> putU32le ri
                  <> putU32le (fromIntegral ns)
              Nothing ->
                putU32le 0 <> putU32le 0 <> putU32le 0 <> putU32le 0
          | slot <- table
          ]
      body =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString headerB <> BB.byteString h2bytes <> slotBytes
  return (Section tagTAB 0 (padSection body) count)
  where
    -- Linear-probing insert into the slot array, held as a map from
    -- occupied slots: probing and replacement are logarithmic instead
    -- of re-walking and re-splicing the whole array per insert.
    -- See Note [SwissTable Probe Bound & Tombstone Safety].
    insertAll cap keys = go Map.empty keys
      where
        go arr [] = Right [Map.lookup s arr | s <- [0 .. cap - 1]]
        go arr ((mi, oi, ri, ns, digest) : rest) = do
          let start = posHash digest `mod` cap
          slot <- findSlot arr cap start 0
          go (Map.insert slot (mi, oi, ri, ns, digest) arr) rest
        findSlot arr capA start step
          | step >= capA = Left (pkgCasCorrupt "build" 0 0 "index insert: table full")
          | otherwise =
              let s = (start + step) `mod` capA
               in case Map.lookup s arr of
                    Nothing -> Right s
                    Just _ -> findSlot arr capA start (step + 1)

-- | Digest carried by a filled slot.
slotDigest :: SlotKey -> B.ByteString
slotDigest (_, _, _, _, d) = d

-- ------------------------------------------------------------ COH section

buildCohSec
  :: PkgCasUnit
  -> (String -> Either PkgCasError Word32)
  -> ((String, String, NsTag) -> Either PkgCasError Int)
  -> Either PkgCasError Section
buildCohSec unit strAt resolveSym = do
  buckets <-
    mapM
      ( \c -> do
          kp <- strAt (cohKeyPkg c)
          kn <- strAt (cohKeyName c)
          members <- mapM resolveSym (cohMembers c)
          let sorted = sortBy compare (map fromIntegral members :: [Word32])
          return ((kp, kn, cohKind c), sorted)
      )
      (puCoh unit)
  let ordered = sortBy compare buckets
      -- Member runs are concatenated in bucket order; firstIdx is the
      -- cumulative member offset of each bucket.
      firsts = prefixOffsets 0 (map (length . snd) ordered)
      bucketBytes =
        mconcat
          [ putU32le kp <> putU32le kn <> BB.word8 kd <> BB.word8 0
              <> putU16le (fromIntegral (length ms))
              <> putU32le (fromIntegral first)
          | (((kp, kn, kd), ms), first) <- zip ordered firsts
          ]
      memberBytes = mconcat [putU32le m | (_, ms) <- ordered, m <- ms]
  fixBytes <-
    mapM
      ( \f -> do
          p <- strAt (fixPkg f)
          n <- strAt (fixName f)
          return
            ( putU32le p <> putU32le n
                <> BB.word8 (fixAssoc f) <> BB.word8 (fixPrec f)
                <> BB.word8 0 <> BB.word8 0
            )
      )
      (sortBy compare (puFixities unit))
  let headerB =
        BL.toStrict . BB.toLazyByteString $
          putU32le (fromIntegral (length ordered))
            <> putU32le (fromIntegral (sum (map (length . snd) ordered)))
            <> putU32le (fromIntegral (length (puFixities unit)))
            <> putU32le 0
      body =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString headerB <> bucketBytes <> memberBytes <> mconcat fixBytes
  return
    (Section tagCOH 0 (padSection body) (fromIntegral (length ordered)))

-- ------------------------------------------------------------ SCC section

-- | Build the Section 4 record array. Blob offsets are absolute, so the
-- section is rebuilt once the layout base is known (sizes are stable).
buildSccSec
  :: [SccSpec]
  -> [B.ByteString]
  -> [B.ByteString]
  -> [B.ByteString]
  -> [(Int, Word32)]
  -> Word64
  -> Either PkgCasError Section
buildSccSec rspecs hSigs typeBlobs unfoldBlobs docAssign sccBase = do
  let n = length rspecs
      recBytes = fromIntegral n * sccRecordSize
      typeSizes = map (fromIntegral . B.length) typeBlobs :: [Word64]
      unfoldSizes = map (fromIntegral . B.length) unfoldBlobs :: [Word64]
      typeOffs = prefixOffsets (sccBase + recBytes) typeSizes
      unfoldBase = sccBase + recBytes + sum typeSizes
      unfoldOffs = prefixOffsets unfoldBase unfoldSizes
      -- Parallel lists indexed once: the old version re-walked each
      -- list with 'listAt' per record (quadratic over the section).
      ix xs = Map.fromList (zip [0 ..] xs)
      hSigM = ix hSigs
      tOffM = ix typeOffs
      tSizeM = ix typeSizes
      uOffM = ix unfoldOffs
      uSizeM = ix unfoldSizes
      docMap = Map.fromList docAssign
      docOf rec = fromMaybe 0xFFFFFFFF (Map.lookup rec docMap)
  mapM_
    ( \o ->
        if o > 0xFFFFFFFF
          then Left (pkgCasCorrupt "build" o 0 "section offset exceeds 32 bits")
          else Right ()
    )
    (typeOffs ++ unfoldOffs)
  let atErr label mp rec = case Map.lookup rec mp of
        Just v -> Right v
        Nothing -> Left (pkgCasCorrupt "build" 0 0 ("SCC parallel list short: " ++ label))
  rowBytes <-
    mapM
      ( \(rec, s) -> do
          hSig <- atErr "hsig" hSigM rec
          tOff <- atErr "typeoff" tOffM rec
          tSize <- atErr "typesize" tSizeM rec
          uOff <- atErr "unfoldoff" uOffM rec
          uSize <- atErr "unfoldsize" uSizeM rec
          return
            ( BB.byteString hSig
                <> BB.byteString (sccSem s)
                <> BB.byteString (sccMstg s)
                <> putU32le
                    ( fromIntegral (sccKindCode (sccKind s))
                        .|. (fromIntegral (sccVis s) `shiftL` 8)
                        .|. (if sccHole s then 0x10000 else 0)
                    )
                <> BB.word8 (sccArity s)
                <> BB.word8 (sccInline s)
                <> BB.word8 (sccFixity s)
                <> BB.word8 (sccSafe s)
                <> putU16le (sccDemand s)
                <> putU16le (sccCprTag s)
                <> putU32le (fromIntegral tOff)
                <> putU32le (fromIntegral tSize)
                <> putU32le (fromIntegral uOff)
                <> putU32le (fromIntegral uSize)
                <> putU32le (docOf rec)
            )
      )
      (zip [0 ..] rspecs)
  let recBytesB = mconcat rowBytes
      body =
        BL.toStrict . BB.toLazyByteString $
          recBytesB <> mconcat (map BB.byteString typeBlobs)
            <> mconcat (map BB.byteString unfoldBlobs)
  if fromIntegral (B.length body) > recBytes + sum typeSizes + sum unfoldSizes
    then Left (pkgCasCorrupt "build" 0 0 "SCC size mismatch")
    else Right ()
  return (Section tagSCC 0 (padSection body) (fromIntegral n))

-- ------------------------------------------------------------ WAY section

-- | Build the @WAY@ way-projection section (Lane 28 @-dynamic-too@
-- abolition). The three rows are derived from the single canonical
-- payload of this one build: every way shares the Section 4
-- MSTG\/interface records and the header interface hash, differing only
-- in object flavour (@1@ static @.o@, @2@ dynamic @.dyn_o@, @3@ profiled
-- @.p_o@) and RTS flavour (@1@ static, @2@ dynamic, @3@ profiling). No
-- second compilation runs: the writer emits all three rows from the same
-- in-memory unit. Base-independent, so no rebuild pass is needed.
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
buildWaySec :: Section
buildWaySec =
  let headerB =
        BL.toStrict . BB.toLazyByteString $
          putU32le 3
            <> putU32le wayAbiVersion
            <> putU32le 0 <> putU32le 0
      row way obj rts =
        putU32le (fromIntegral way)
          <> putU32le obj <> putU32le rts <> putU32le 0
      body =
        BL.toStrict . BB.toLazyByteString $
          BB.byteString headerB
            <> row wayCodeNormal 1 1
            <> row wayCodeDyn 2 2
            <> row wayCodeProf 3 3
   in Section tagWAY 0 (padSection body) 3

-- ------------------------------------------------------------ CODE section

-- | Build the Section 5 arena. Payload offsets are absolute, so the
-- section is rebuilt once the layout base is known.
buildCodeSec :: PkgCasUnit -> Word64 -> Either PkgCasError (Maybe Section)
buildCodeSec unit base
  | null (puCodes unit) = Right Nothing
  | otherwise = buildAt base
  where
    buildAt secBase = do
      let codes = puCodes unit
          n = length codes
          tableBytes = 16 + fromIntegral n * codeEntrySize
          -- Lay out payloads: code 16-aligned, rodata 64-aligned.
          place off [] = Right ([], off)
          place off (c : rest) = do
            let codeOff = alignUp64 off -- 64-aligned also satisfies 16
                afterCode = codeOff + fromIntegral (B.length (codeBytes c))
                rodataOff = alignUp64 afterCode
                afterRodata = rodataOff + fromIntegral (B.length (codeRodata c))
                relocOff = alignUp64 afterRodata
                afterReloc =
                  relocOff + fromIntegral (length (codeRelocs c)) * relocEntrySize
            (tailPlaced, endOff) <- place afterReloc rest
            return ((codeOff, rodataOff, relocOff) : tailPlaced, endOff)
      (placed, _endOff) <- place (secBase + tableBytes) codes
      mapM_
        ( \o ->
            if o > 0xFFFFFFFF
              then Left (pkgCasCorrupt "build" o 0 "code offset exceeds 32 bits")
              else Right ()
        )
        (concatMap (\(a, b, c3) -> [a, b, c3]) placed)
      -- 'putI32le' emits the low 32 bits silently: refuse an
      -- out-of-range addend here instead of wrapping the wire word.
      -- See Note [PkgCas I32 Codec Range and Align Overflow] in
      -- PkgCasFormat.
      mapM_
        ( \r ->
            if relAddend r < -0x80000000 || relAddend r > 0x7FFFFFFF
              then Left (pkgCasCorrupt "build" 0 0 "reloc addend exceeds 32 bits")
              else Right ()
        )
        (concatMap codeRelocs codes)
      let entries =
            mconcat
              [ BB.byteString (codeMstg c)
                  <> BB.word8 (codeArch c) <> BB.word8 0
                  <> BB.word8 0 <> BB.word8 0 <> BB.word8 0
                  <> BB.word8 0 <> BB.word8 0 <> BB.word8 0
                  <> BB.byteString (codeEpoch c)
                  <> putU64le codeOff
                  <> putU32le (fromIntegral (B.length (codeBytes c)))
                  <> putU32le (fromIntegral (B.length (codeRodata c)))
                  <> putU64le rodataOff
                  <> putU64le relocOff
                  <> putU32le (fromIntegral (length (codeRelocs c)))
                  <> putU32le 0
              | (c, (codeOff, rodataOff, relocOff)) <- zip codes placed
              ]
          -- Payload chunks in absolute-offset order; gaps are zero-filled.
          chunks =
            concat
              [ [ (codeOff, codeBytes c)
                , ( rodataOff
                  , codeRodata c
                  )
                , ( relocOff
                  , BL.toStrict . BB.toLazyByteString . mconcat $
                      [ putU32le (relOff r) <> BB.word8 (relKind r)
                          <> BB.word8 0 <> BB.word8 0 <> BB.word8 0
                          <> putU32le (relTarget r) <> putI32le (relAddend r)
                      | r <- codeRelocs c
                      ]
                  )
                ]
              | (c, (codeOff, rodataOff, relocOff)) <- zip codes placed
              ]
          -- Strict walk: the offset accumulator is forced per chunk
          -- instead of building a thunk chain over all atoms.
          -- Totality (INV-QUAL-004): explicit strict tail recursion
          -- (identical bytes to the retired strict library fold on
          -- every input). Offsets are non-decreasing by construction,
          -- so the @off < cur@ arm stays unreachable and keeps its
          -- old value.
          (_endOff2, payloads) = emitChunksB3 (base + tableBytes, mempty) chunks
          emitChunksB3 acc [] = acc
          emitChunksB3 (cur, acc) ((off, bs) : rest)
            | off < cur = emitChunksB3 (cur, acc) rest
            | otherwise =
                let cur2 = off + fromIntegral (B.length bs)
                    acc' =
                      acc <> BB.byteString (B.replicate (fromIntegral (off - cur)) 0)
                        <> BB.byteString bs
                 in cur2 `seq` acc' `seq` emitChunksB3 (cur2, acc') rest
          headerB =
            BL.toStrict . BB.toLazyByteString $
              putU32le (fromIntegral n) <> putU32le 0 <> putU32le 0 <> putU32le 0
          body =
            BL.toStrict . BB.toLazyByteString $
              BB.byteString headerB <> entries <> payloads
      return (Just (Section tagCODE 0 (padSection body) (fromIntegral n)))

-- ------------------------------------------------------------ cold sections

-- | DOCS section plus the @(record, docIdx)@ assignment (base-independent).
buildDocsSec :: [SccSpec] -> Word64 -> Either PkgCasError (Maybe Section, [(Int, Word32)])
buildDocsSec rspecs base = do
  let documented = [(rec, d) | (rec, s) <- zip [0 ..] rspecs, Just d <- [sccDoc s]]
  if null documented
    then return (Nothing, [])
    else do
      let n = length documented
          tableBytes = 16 + fromIntegral n * coldEntrySize
          arenaOffs = prefixOffsets 0 (map (B.length . snd) documented)
          entries =
            mconcat
              [ putU32le (fromIntegral rec) <> putU32le 0
                  <> putU64le (base + tableBytes + fromIntegral ao)
                  <> putU32le (fromIntegral (B.length d))
                  <> putU32le 0
              | ((rec, d), ao) <- zip documented arenaOffs
              ]
          headerB =
            BL.toStrict . BB.toLazyByteString $
              putU32le (fromIntegral n) <> putU32le 0 <> putU32le 0 <> putU32le 0
          body =
            BL.toStrict . BB.toLazyByteString $
              BB.byteString headerB <> entries
                <> mconcat [BB.byteString d | (_, d) <- documented]
          assign = zip (map fst documented) [0 ..]
      mapM_
        ( \o ->
            if o > 0xFFFFFFFF
              then Left (pkgCasCorrupt "build" o 0 "docs offset exceeds 32 bits")
              else Right ()
        )
        [base + tableBytes + fromIntegral ao | ao <- arenaOffs]
      return (Just (Section tagDOCS 0 (padSection body) (fromIntegral n)), assign)

-- | HDRS section: exported C header slices.
buildHdrsSec
  :: PkgCasUnit
  -> (String -> Either PkgCasError Word32)
  -> Word64
  -> Either PkgCasError (Maybe Section)
buildHdrsSec unit strAt base
  | null (puHeaders unit) = Right Nothing
  | otherwise = do
      let hdrs = puHeaders unit
          n = length hdrs
          tableBytes = 16 + fromIntegral n * coldEntrySize
          arenaOffs = prefixOffsets 0 (map (B.length . snd) hdrs)
      entries <-
        mapM
          ( \((name, bytes), ao) -> do
              ni <- strAt name
              return
                ( putU32le ni <> putU32le 0
                    <> putU64le (base + tableBytes + fromIntegral ao)
                    <> putU32le (fromIntegral (B.length bytes))
                    <> putU32le 0
                )
          )
          (zip hdrs arenaOffs)
      let headerB =
            BL.toStrict . BB.toLazyByteString $
              putU32le (fromIntegral n) <> putU32le 0 <> putU32le 0 <> putU32le 0
          body =
            BL.toStrict . BB.toLazyByteString $
              BB.byteString headerB <> mconcat entries
                <> mconcat [BB.byteString bytes | (_, bytes) <- hdrs]
      return (Just (Section tagHDRS 0 (padSection body) (fromIntegral n)))

-- | LINK section: FFI linker metadata (no absolute offsets).
buildLinkSec
  :: PkgCasUnit -> Map B.ByteString Word32 -> Either PkgCasError (Maybe Section)
buildLinkSec unit strIdx
  | null (puLibs unit) = Right Nothing
  | otherwise = do
      entries <-
        mapM
          ( \(name, kind) -> case Map.lookup (utf8Encode name) strIdx of
              Just ni ->
                Right
                  ( putU32le ni <> BB.word8 kind
                      <> BB.word8 0 <> BB.word8 0 <> BB.word8 0
                  )
              Nothing -> Left (pkgCasCorrupt "build" 0 0 "lib name not interned")
          )
          (puLibs unit)
      let headerB =
            BL.toStrict . BB.toLazyByteString $
              putU32le (fromIntegral (length (puLibs unit)))
                <> putU32le 0 <> putU32le 0 <> putU32le 0
          body =
            BL.toStrict . BB.toLazyByteString $
              BB.byteString headerB <> mconcat entries
      return
        (Just (Section tagLINK 0 (padSection body) (fromIntegral (length (puLibs unit)))))

-- | BKPK section: Backpack indefinite-unit hole table.
buildBkpkSec
  :: PkgCasUnit -> Map B.ByteString Word32 -> Either PkgCasError (Maybe Section)
buildBkpkSec unit strIdx
  | null (puHoles unit) = Right Nothing
  | otherwise = do
      entries <-
        mapM
          ( \(name, bits) -> case Map.lookup (utf8Encode name) strIdx of
              Just ni -> Right (putU32le ni <> putU32le bits)
              Nothing -> Left (pkgCasCorrupt "build" 0 0 "hole name not interned")
          )
          (puHoles unit)
      let headerB =
            BL.toStrict . BB.toLazyByteString $
              putU32le (fromIntegral (length (puHoles unit)))
                <> putU32le 0 <> putU32le 0 <> putU32le 0
          body =
            BL.toStrict . BB.toLazyByteString $
              BB.byteString headerB <> mconcat entries
      return
        (Just (Section tagBKPK 0 (padSection body) (fromIntegral (length (puHoles unit)))))

-- ------------------------------------------------------------ atomic install

-- | Build the pack and install it atomically: staging temp file, @fsync@
-- of the file and the parent directory, then @rename(2)@ over the final
-- name. Readers never observe a partial pack under POSIX rename atomicity.
writePkgCas :: FilePath -> PkgCasUnit -> IO (Either PkgCasError ())
writePkgCas out unit
  | null out = return (Left (pkgCasCorrupt "write" 0 0 "empty output path"))
  | otherwise = case buildPkgCas unit of
      Left err -> return (Left err)
      Right (bytes, _) -> do
        -- Totality (INV-QUAL-004): narrowed 'IOException' (staging
        -- writes, fsync, and atomic rename are all plain file I\/O).
        result <- try (install bytes) :: IO (Either IOException ())
        case result of
          Left e -> return (Left (pkgCasCorrupt "write" 0 0 (show (e :: IOException))))
          Right () -> return (Right ())
  where
    install bytes = atomicInstall out bytes

-- ------------------------------------------------------------ CAS store (INV-COMP-008)

-- Note [PkgCas CAS Key Fingerprint]
-- Every store key binds the full INV-COMP-008 epoch: the compiler,
-- RTS, and codegen fingerprints (SHA-256 digests supplied by the
-- caller, e.g. from the pinned GHC version, the RTS ABI selection,
-- and the target/backend profile), the CAS-schema tag and version
-- from 'PkgCasFormat', the explicit @ghc-jvm-link@ v3 format tag
-- and schema version, the unit id, the exact source bytes, and the
-- sorted keys of the module's in-store dependencies. Any single
-- component drift (a new compiler epoch, an RTS/codegen change, a
-- schema revision, a source or dependency edit) derives a different
-- key, so stale entries are unreachable by construction: a lookup
-- under a drifted fingerprint is a miss, never a stale serve. An
-- entry is a keyed pack ('\<hex\>.pkg-cas') plus its exact '@.bmstg@'
-- and '@.hi@' sidecars and a '@.meta@' commit marker pinning the
-- fingerprint and sidecar digests; 'loadCasModule' re-verifies all
-- four files (meta digests, pack auth/section verification through
-- 'PkgCasReader', and the pack interface hash against the '@.bmstg@'
-- sidecar) and refuses fail-closed on any mismatch.

-- | The INV-COMP-008 fingerprint: 32-byte SHA-256 digests of the
-- compiler, RTS, and codegen identities (in that order), plus the
-- cross-host key profile: target-triple digest, RTS-ABI digest,
-- and optimization level (0..3). Every store key binds all six
-- components, so a triple\/ABI\/opt-level drift misses by
-- construction (see 'casKeyProfileHash' in 'PkgCasReader').
data CasFingerprint = CasFingerprint
  { cfCompiler :: B.ByteString
  , cfRts :: B.ByteString
  , cfCodegen :: B.ByteString
  , cfTriple :: B.ByteString
  , cfRtsAbi :: B.ByteString
  , cfOptLevel :: !Word8
  } deriving (Eq, Show)

-- | Fingerprint from caller-supplied identity strings (hashed here so
-- every component is exactly 32 bytes by construction). The profile
-- components take the canonical empty-profile digests and level 0,
-- which still lengthens every key versus the pre-profile epoch;
-- callers that know their host triple, RTS ABI, and opt level must
-- use 'mkCasFingerprintWithProfile' so those values bind the key.
mkCasFingerprint :: String -> String -> String -> CasFingerprint
mkCasFingerprint compiler rts codegen = CasFingerprint
  { cfCompiler = sha256 (utf8Encode compiler)
  , cfRts = sha256 (utf8Encode rts)
  , cfCodegen = sha256 (utf8Encode codegen)
  , cfTriple = casTripleHash ""
  , cfRtsAbi = casRtsAbiHash ""
  , cfOptLevel = 0
  }

-- | Bind a 'CasKeyProfile' (target triple + RTS ABI + opt level)
-- into a fingerprint, refusing fail-closed on an invalid profile
-- (empty triple\/ABI identity or opt level outside 0..3).
withCasKeyProfile :: CasFingerprint -> CasKeyProfile -> Either String CasFingerprint
withCasKeyProfile fp profile
  | validCasKeyProfile profile =
      Right
        fp
          { cfTriple = casTripleHash (ckpTriple profile)
          , cfRtsAbi = casRtsAbiHash (ckpRtsAbi profile)
          , cfOptLevel = ckpOptLevel profile
          }
  | otherwise = Left "cas-refuse: invalid key profile (want non-empty triple and RTS ABI, opt level 0..3)"

-- Note [Strict Cas Fingerprint Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every Either/IO epoch entry point (DAG planning, store, load,
-- bundle keying, GC) refuses a fingerprint whose compiler, RTS,
-- codegen, triple, or RTS-ABI component is not a bound 32-byte
-- SHA-256 digest, or whose opt level exceeds 3 -- before deriving
-- any key or touching any file. Before this gate, 'planCasDag'
-- happily keyed short/empty/zero components (deriving entries no
-- honest load could reach, and for GC, classifying every current
-- entry as stale and pruning it), and dep keys of any length were
-- folded into store keys despite the documented 32-byte rule.
-- The pure total 'casSourceKey' keeps its length-prefixed framing
-- (unambiguous for validated inputs); strictness lives at the
-- entry points that can refuse. See Note [PkgCas Strict SHA-256
-- Key Components] in 'PkgCasFormat'.

-- | Strict INV-COMP-008 fingerprint shape: all five digests are
-- bound (non-zero, 32-byte) SHA-256 values and opt level is 0..3.
validCasFingerprint :: CasFingerprint -> Bool
validCasFingerprint fp =
  all isBoundEpochDigest [cfCompiler fp, cfRts fp, cfCodegen fp, cfTriple fp, cfRtsAbi fp]
    && cfOptLevel fp <= 3

-- | Strict dependency-key shape: bounded count, every key a bound
-- 32-byte SHA-256 digest (the only keys 'planCasDag' can produce).
validCasDepKeys :: [B.ByteString] -> Bool
validCasDepKeys ks = length ks <= maxCasDepKeys && all isBoundEpochDigest ks

-- | Fingerprint from identity strings plus a validated key profile.
mkCasFingerprintWithProfile :: String -> String -> String -> CasKeyProfile -> Either String CasFingerprint
mkCasFingerprintWithProfile compiler rts codegen =
  withCasKeyProfile (mkCasFingerprint compiler rts codegen)

-- Note [Live Artifact Cas Epoch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Version labels and a caller-supplied epoch stamp do not identify the
-- artifact set that produced a store entry: within one schema version
-- the compiler binary, the GHC toolchain settings, and (for the JVM
-- leg) the RTS jar can all change while every label stays equal, and a
-- label-only key would then serve the stale entry. The automatic
-- store doors therefore bind verified SHA-256 digests of the live
-- artifacts actually in use onto the label fingerprint before any
-- lookup or write, via 'bindLiveArtifacts' \/ 'liveCasFingerprint':
-- @compiler\/<name>@ folds into the compiler component, @rts\/<name>@
-- into the RTS component, and @codegen\/<name>@ \/ @toolchain\/<name>@
-- into the codegen component, each as
-- @sha256(old <> lenPrefixed(name) <> digest)@ in name-sorted order.
-- Any live-artifact drift derives a different (missing) key, so the
-- stale entry is unreachable by construction -- never served, never
-- refused as corrupt. Empty sets, duplicate or malformed names,
-- unknown roles, and unbound digests refuse fail-closed: there is no
-- passthrough path that stores or loads under labels alone.
-- See Note [PkgCas CAS Key Fingerprint].

-- | Fold live-artifact digests into a label fingerprint (pure core of
-- 'liveCasFingerprint'). Names are @role\/artifact@ with role in
-- @compiler@, @rts@, @codegen@, @toolchain@; the fold is name-sorted,
-- so input order never changes the result.
bindLiveArtifacts :: CasFingerprint -> [(String, B.ByteString)] -> Either String CasFingerprint
bindLiveArtifacts fp arts
  | null arts =
      Left "cas-refuse: live artifact set is empty (want at least the live compiler artifact)"
  | dupName =
      Left "cas-refuse: live artifact names must be unique"
  | otherwise = foldlChecked fp (sortBy (\a b -> compare (fst a) (fst b)) arts)
  where
    names = sort (map fst arts)
    dupName = any (uncurry (==)) (zip names (drop 1 names))
    foldlChecked acc [] = Right acc
    foldlChecked acc ((name, digest) : rest) = case foldOne acc name digest of
      Left err -> Left err
      Right acc' -> foldlChecked acc' rest
    roleOf name = case break (== '/') name of
      (role, '/' : suffix)
        | not (null suffix) && role `elem` ["compiler", "rts", "codegen", "toolchain"] ->
            Just role
      _ -> Nothing
    foldOne acc name digest = case roleOf name of
      Nothing ->
        Left ("cas-refuse: live artifact " ++ show name
          ++ " wants role compiler|rts|codegen|toolchain and a non-empty artifact name")
      Just role
        | not (isBoundEpochDigest digest) ->
            Left ("cas-refuse: live artifact " ++ show name ++ " digest is not a bound 32-byte SHA-256")
        | otherwise -> Right (bindRole role)
        where
          mixed old = sha256 (old `B.append` lenPrefixed (utf8Encode name) `B.append` digest)
          bindRole "compiler" = acc {cfCompiler = mixed (cfCompiler acc)}
          bindRole "rts" = acc {cfRts = mixed (cfRts acc)}
          bindRole _ = acc {cfCodegen = mixed (cfCodegen acc)}

-- | Digests of live artifact files: each named file is read and
-- SHA-256-hashed here, at the consumer boundary, so a changed
-- compiler\/toolchain file drifts every key derived from the result.
-- A missing, unreadable, or empty artifact, an empty set, or a
-- duplicate name refuses fail-closed.
liveArtifactDigests :: [(String, FilePath)] -> IO (Either String [(String, B.ByteString)])
liveArtifactDigests arts
  | null arts =
      pure (Left "cas-refuse: live artifact set is empty (want at least the live compiler artifact)")
  | dupName =
      pure (Left "cas-refuse: live artifact names must be unique")
  | any (null . fst) arts =
      pure (Left "cas-refuse: live artifact name is empty")
  | otherwise = fmap sequence (mapM readOne arts)
  where
    names = sort (map fst arts)
    dupName = any (uncurry (==)) (zip names (drop 1 names))
    readOne (name, path) = do
      result <- try (B.readFile path) :: IO (Either IOException B.ByteString)
      pure (case result of
        Left err ->
          Left ("cas-refuse: cannot read live artifact " ++ name ++ " at " ++ path ++ ": " ++ show err)
        Right bytes
          | B.null bytes ->
              Left ("cas-refuse: live artifact " ++ name ++ " at " ++ path ++ " is empty")
          | otherwise -> Right (name, sha256 bytes))

-- | Bind the digests of the live artifact files in use onto a label
-- fingerprint: the automatic-door fingerprint (INV-COMP-008). Store
-- and load must both derive through here so artifact drift misses
-- instead of serving entries keyed by an older artifact set.
liveCasFingerprint :: CasFingerprint -> [(String, FilePath)] -> IO (Either String CasFingerprint)
liveCasFingerprint fp arts = do
  digests <- liveArtifactDigests arts
  pure (digests >>= bindLiveArtifacts fp)

-- | The RTS jar installed alongside a running executable, when one is
-- present in a conventional layout location. Absence is not an error:
-- the IR stores bind the RTS jar only when the leg emits against it
-- (see Note [Live Artifact Cas Epoch]).
discoverRtsJar :: FilePath -> IO (Maybe FilePath)
discoverRtsJar exePath = go candidates
  where
    exeDir = takeDirectory exePath
    candidates =
      [ exeDir </> "ghc-jvm-rts.jar"
      , exeDir </> "../libexec/ghc-jvm/jvm/ghc-jvm-rts.jar"
      , exeDir </> "../lib/ghc-jvm/jvm/ghc-jvm-rts.jar"
      , exeDir </> "../../jvm/ghc-jvm-rts.jar"
      ]
    go [] = pure Nothing
    go (c : rest) = do
      have <- doesFileExist c
      if have then pure (Just c) else go rest

-- Note [Resolved JVM Artifact Discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The automatic CAS doors must key on the artifact set actually
-- consumed, resolved from the running executable and the
-- @GHC_JVM_*@ production bindings, never on labels or a lone jar
-- probe: 'discoverJvmArtifacts' resolves the RTS classes tree
-- (@GHC_JVM_RTS_CLASSES@ when configured, else
-- @PREFIX\/libexec\/ghc-jvm\/rts-classes@ for an installed
-- @PREFIX\/bin@ executable), the production boot archive
-- (@GHC_JVM_PRODUCTION_BOOT_JAR@, else @ROOT\/boot.jar@), the
-- bcprov dependency (@GHC_JVM_BCPROV_JAR@, else
-- @ROOT\/deps\/bcprov-jdk18on-1.83.jar@), the validator jar
-- (@GHC_JVM_VALIDATOR_JAR@ when configured, else
-- @ROOT\/jvm\/ghc-jvm-validator.jar@ when present), and the
-- conventional RTS jar ('discoverRtsJar'). Every returned path
-- is absolute and canonicalised, so symlink cycles refuse
-- through canonicalisation; inside the RTS tree, symbolic links
-- (the cycle vector) refuse before they are followed. A
-- configured binding that is missing, of the wrong kind, or
-- empty refuses fail-closed, as does a tree entry that is not a
-- non-empty regular file, and an installed root that is present
-- but unreadable or not a directory. Tree files are returned
-- sorted by relative path under @rts\/\<relative>@ names, so
-- 'bindLiveArtifacts' folds their bytes in a deterministic
-- order and any tree mutation drifts every derived key.
-- Absent optional artifacts (no installed root, no configured
-- binding, no validator or RTS jar) contribute no rows: a
-- development build keys on the compiler alone, exactly as
-- before. The compiler executable is excluded; callers bind it
-- as @compiler\/executable@. See Note [Live Artifact Cas Epoch].

-- | The resolved JVM artifacts consumed alongside @exePath@: the
-- RTS classes tree (one @rts\/\<relative>@ row per file, sorted
-- by relative path), the boot archive, bcprov, the validator
-- jar when present, and the conventional RTS jar, under
-- @rts\/\<name>@ names matching 'bindLiveArtifacts'. See Note
-- [Resolved JVM Artifact Discovery].
discoverJvmArtifacts :: FilePath -> IO (Either String [(String, FilePath)])
discoverJvmArtifacts exePath
  | null exePath =
      pure (Left "cas-refuse: discoverJvmArtifacts: empty executable path")
  | '\0' `elem` exePath =
      pure (Left "cas-refuse: discoverJvmArtifacts: NUL in executable path")
  | otherwise = do
      absolute <- try (makeAbsolute exePath) :: IO (Either IOException FilePath)
      case absolute of
        Left err ->
          pure (Left ("cas-refuse: discoverJvmArtifacts: cannot absolutise executable " ++ show err))
        Right absExe -> do
          resolved <- resolveJvmExe absExe
          case resolved of
            Left err -> pure (Left err)
            Right exe -> discoverJvmFrom exe

-- | Stat result for artifact resolution: provably absent,
-- present with its unfollowed status, or uninspectable for a
-- reason other than absence. Only the first is "not there".
data JvmProbe = JvmAbsent | JvmStatus FileStatus | JvmFail String

probeJvm :: FilePath -> IO JvmProbe
probeJvm path = do
  probed <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  pure (case probed of
          Left err | isDoesNotExistError err -> JvmAbsent
                   | otherwise -> JvmFail (show err)
          Right st -> JvmStatus st)

canonJvmPath :: String -> FilePath -> IO (Either String FilePath)
canonJvmPath label path = do
  resolved <- try (canonicalizePath path) :: IO (Either IOException FilePath)
  pure (either
          (\err -> Left ("cas-refuse: " ++ label ++ ": cannot resolve " ++ path ++ ": " ++ show err))
          Right resolved)

resolveJvmExe :: FilePath -> IO (Either String FilePath)
resolveJvmExe absExe = do
  probe <- probeJvm absExe
  case probe of
    JvmFail msg ->
      pure (Left ("cas-refuse: cannot inspect executable " ++ absExe ++ ": " ++ msg))
    JvmAbsent -> pure (Right (normalise absExe))
    JvmStatus _ -> canonJvmPath "executable" absExe

-- | The validated installed root for a @PREFIX\/bin@ executable:
-- @PREFIX\/libexec\/ghc-jvm@ canonicalised, or 'Nothing' for a
-- development build (non-@bin@ executable or absent root).
jvmInstalledRoot :: FilePath -> IO (Either String (Maybe FilePath))
jvmInstalledRoot exe
  | takeFileName (takeDirectory exe) /= "bin" = pure (Right Nothing)
  | otherwise = do
      let root = takeDirectory (takeDirectory exe) </> "libexec" </> "ghc-jvm"
      probe <- probeJvm root
      case probe of
        JvmFail msg ->
          pure (Left ("cas-refuse: cannot inspect installed root " ++ root ++ ": " ++ msg))
        JvmAbsent -> pure (Right Nothing)
        JvmStatus st
          | isSymbolicLink st -> canonInstalledRoot root
          | not (isDirectory st) ->
              pure (Left ("cas-refuse: installed root is not a directory: " ++ root))
          | otherwise -> canonInstalledRoot root
  where
    canonInstalledRoot root = do
      canon <- canonJvmPath "installed root" root
      case canon of
        Left err -> pure (Left err)
        Right dir -> do
          probed <- try (getFileStatus dir) :: IO (Either IOException FileStatus)
          pure (case probed of
                  Left err -> Left ("cas-refuse: cannot inspect installed root " ++ dir ++ ": " ++ show err)
                  Right st
                    | isDirectory st -> Right (Just dir)
                    | otherwise -> Left ("cas-refuse: installed root is not a directory: " ++ root))

-- | A configured environment binding: non-empty and NUL-free,
-- or absent (unset or empty counts as unset).
jvmEnvBinding :: String -> IO (Either String (Maybe FilePath))
jvmEnvBinding name = do
  mvalue <- lookupEnv name
  pure (case mvalue of
          Just value
            | '\0' `elem` value ->
                Left ("cas-refuse: " ++ name ++ " contains NUL")
            | null value -> Right Nothing
            | otherwise -> Right (Just value)
          Nothing -> Right Nothing)

requireJvmDir :: String -> FilePath -> IO (Either String FilePath)
requireJvmDir label path = do
  canon <- canonJvmPath label path
  case canon of
    Left err -> pure (Left err)
    Right dir -> do
      probed <- try (getFileStatus dir) :: IO (Either IOException FileStatus)
      pure (case probed of
              Left err -> Left ("cas-refuse: " ++ label ++ ": cannot inspect " ++ dir ++ ": " ++ show err)
              Right st
                | isDirectory st -> Right dir
                | otherwise -> Left ("cas-refuse: " ++ label ++ " is not a directory: " ++ path))

requireJvmFile :: String -> FilePath -> IO (Either String FilePath)
requireJvmFile label path = do
  canon <- canonJvmPath label path
  case canon of
    Left err -> pure (Left err)
    Right file -> do
      probed <- try (getFileStatus file) :: IO (Either IOException FileStatus)
      pure (case probed of
              Left err -> Left ("cas-refuse: " ++ label ++ ": cannot inspect " ++ file ++ ": " ++ show err)
              Right st
                | isRegularFile st && fileSize st > 0 -> Right file
                | otherwise -> Left ("cas-refuse: " ++ label ++ " is missing, not a regular file, or empty: " ++ path))

-- | An optional installed file: present artifacts must be
-- non-empty regular files, absent ones contribute no row.
optionalJvmFile :: String -> FilePath -> IO (Either String (Maybe FilePath))
optionalJvmFile label path = do
  probe <- probeJvm path
  case probe of
    JvmAbsent -> pure (Right Nothing)
    JvmFail msg -> pure (Left ("cas-refuse: cannot inspect " ++ label ++ " " ++ path ++ ": " ++ msg))
    JvmStatus _ -> fmap Just <$> requireJvmFile label path

-- | Every file of a classes tree as @(relative, absolute)@ rows
-- sorted by relative path. Symbolic links below the root are
-- refused unfollowed, so directory cycles cannot loop the walk.
jvmTreeRows :: FilePath -> IO (Either String [(String, FilePath)])
jvmTreeRows root = do
  rows <- walk "" root
  case rows of
    Left err -> pure (Left err)
    Right rs
      | null rs ->
          pure (Left ("cas-refuse: rts classes tree contributes no files: " ++ root))
      | otherwise -> pure (Right (sortOn fst rs))
  where
    walk rel dir = do
      listed <- try (listDirectory dir) :: IO (Either IOException [String])
      case listed of
        Left err ->
          pure (Left ("cas-refuse: cannot list rts classes directory " ++ dir ++ ": " ++ show err))
        Right names -> do
          visited <- mapM visit (sort names)
          pure (concatJvmRows visited)
      where
        visit name = do
          let relPath = if null rel then name else rel ++ "/" ++ name
              path = dir </> name
          link <- probeJvm path
          case link of
            JvmFail msg ->
              pure (Left ("cas-refuse: cannot inspect rts classes entry " ++ path ++ ": " ++ msg))
            JvmAbsent ->
              pure (Left ("cas-refuse: rts classes entry vanished: " ++ path))
            JvmStatus st
              | isSymbolicLink st ->
                  pure (Left ("cas-refuse: rts classes tree contains a symbolic link: " ++ path))
              | isDirectory st -> walk relPath path
              | isRegularFile st && fileSize st > 0 -> pure (Right [(relPath, path)])
              | otherwise ->
                  pure (Left ("cas-refuse: rts classes entry is not a non-empty regular file: " ++ path))
    concatJvmRows = go []
      where
        go acc [] = Right (concat (reverse acc))
        go _ (Left err : _) = Left err
        go acc (Right rs : rest) = go (rs : acc) rest

-- | Resolve a directory artifact: the configured binding when
-- set, else the installed-root path when a root is present,
-- else absent. Configured and installed paths must validate.
resolveJvmDir :: String -> Maybe FilePath -> Maybe FilePath -> FilePath -> IO (Either String (Maybe FilePath))
resolveJvmDir label menv mroot rel = case menv of
  Just configured -> fmap Just <$> requireJvmDir label configured
  Nothing -> case mroot of
    Nothing -> pure (Right Nothing)
    Just root -> fmap Just <$> requireJvmDir label (root </> rel)

-- | Resolve a required file artifact like 'resolveJvmDir'.
resolveJvmFile :: String -> Maybe FilePath -> Maybe FilePath -> FilePath -> IO (Either String (Maybe FilePath))
resolveJvmFile label menv mroot rel = case menv of
  Just configured -> fmap Just <$> requireJvmFile label configured
  Nothing -> case mroot of
    Nothing -> pure (Right Nothing)
    Just root -> fmap Just <$> requireJvmFile label (root </> rel)

-- | The validator jar: configured when bound, else the
-- installed candidate when present, else absent.
resolveJvmValidator :: Maybe FilePath -> Maybe FilePath -> IO (Either String (Maybe FilePath))
resolveJvmValidator menv mroot = case menv of
  Just configured -> fmap Just <$> requireJvmFile "GHC_JVM_VALIDATOR_JAR" configured
  Nothing -> case mroot of
    Nothing -> pure (Right Nothing)
    Just root -> optionalJvmFile "validator jar" (root </> "jvm" </> "ghc-jvm-validator.jar")

-- | Fold rows dropping exact duplicates (same name, same
-- canonical path); a name reused for a different path refuses.
dedupeJvmRows :: [(String, FilePath)] -> Either String [(String, FilePath)]
dedupeJvmRows rows = go [] rows
  where
    go acc [] = Right (reverse acc)
    go acc ((name, path) : rest) = case lookup name acc of
      Just seen
        | seen == path -> go acc rest
        | otherwise ->
            Left ("cas-refuse: duplicate jvm artifact name " ++ show name
                  ++ " for " ++ path ++ " and " ++ seen)
      Nothing -> go ((name, path) : acc) rest

discoverJvmFrom :: FilePath -> IO (Either String [(String, FilePath)])
discoverJvmFrom exe = do
  rootE <- jvmInstalledRoot exe
  case rootE of
    Left err -> pure (Left err)
    Right mroot -> do
      envRtsE <- jvmEnvBinding "GHC_JVM_RTS_CLASSES"
      envBootE <- jvmEnvBinding "GHC_JVM_PRODUCTION_BOOT_JAR"
      envBcE <- jvmEnvBinding "GHC_JVM_BCPROV_JAR"
      envValE <- jvmEnvBinding "GHC_JVM_VALIDATOR_JAR"
      rtsDirE <- case envRtsE of
        Left err -> pure (Left err)
        Right menv -> resolveJvmDir "GHC_JVM_RTS_CLASSES" menv mroot "rts-classes"
      bootE <- case envBootE of
        Left err -> pure (Left err)
        Right menv -> resolveJvmFile "GHC_JVM_PRODUCTION_BOOT_JAR" menv mroot "boot.jar"
      bcE <- case envBcE of
        Left err -> pure (Left err)
        Right menv -> resolveJvmFile "GHC_JVM_BCPROV_JAR" menv mroot ("deps" </> "bcprov-jdk18on-1.83.jar")
      valE <- case envValE of
        Left err -> pure (Left err)
        Right menv -> resolveJvmValidator menv mroot
      jarE <- do
        mjar <- discoverRtsJar exe
        case mjar of
          Nothing -> pure (Right Nothing)
          Just path -> fmap Just <$> requireJvmFile "rts jar" path
      treeE <- case rtsDirE of
        Left err -> pure (Left err)
        Right Nothing -> pure (Right [])
        Right (Just dir) ->
          fmap (map (\(rel, p) -> ("rts/" ++ rel, p))) <$> jvmTreeRows dir
      pure (case (treeE, bootE, bcE, valE, jarE) of
              (Left err, _, _, _, _) -> Left err
              (_, Left err, _, _, _) -> Left err
              (_, _, Left err, _, _) -> Left err
              (_, _, _, Left err, _) -> Left err
              (_, _, _, _, Left err) -> Left err
              (Right treeRows, Right mboot, Right mbc, Right mval, Right mjar) ->
                dedupeJvmRows
                  (treeRows
                   ++ [("rts/boot-archive", p) | Just p <- [mboot]]
                   ++ [("rts/bcprov-archive", p) | Just p <- [mbc]]
                   ++ [("rts/validator-archive", p) | Just p <- [mval]]
                   ++ [("rts/ghc-jvm-rts.jar", p) | Just p <- [mjar]]))

-- | The fingerprint prefix of every store key: each component
-- u64le-length-prefixed (compiler, RTS, codegen, target-triple
-- digest, RTS-ABI digest, and the single opt-level byte framed the
-- same way), so no two distinct fingerprints can alias across a
-- component boundary even with non-32-byte hand-built components.
casFingerprintBytes :: CasFingerprint -> B.ByteString
casFingerprintBytes fp =
  B.concat
    [ lenPrefixed (cfCompiler fp)
    , lenPrefixed (cfRts fp)
    , lenPrefixed (cfCodegen fp)
    , lenPrefixed (cfTriple fp)
    , lenPrefixed (cfRtsAbi fp)
    , lenPrefixed (B.pack [cfOptLevel fp])
    ]

-- | Length-prefixed (u64le) component: no concatenation ambiguity
-- between adjacent key parts.
lenPrefixed :: B.ByteString -> B.ByteString
lenPrefixed bs =
  BL.toStrict (BB.toLazyByteString (putU64le (fromIntegral (B.length bs)) <> BB.byteString bs))

-- | The deterministic SHA-256 store key for one module: fingerprint,
-- CAS schema, explicit @ghc-jvm-link@ v3 tag\/version, unit id,
-- exact source bytes, and sorted dependency keys (each dependency
-- key must itself be 32 bytes).
casSourceKey :: CasFingerprint -> String -> B.ByteString -> [B.ByteString] -> B.ByteString
casSourceKey fp = casSourceKeyWithFpBytes (casFingerprintBytes fp)

-- | 'casSourceKey' over a pre-rendered fingerprint prefix: a
-- multi-unit batch derives the same @casFingerprintBytes@ input for
-- every module, so computing it once per batch (instead of six
-- length-prefixed builder passes per key) is byte-identical and
-- removes the repeated prefix work from DAG planning and loads.
casSourceKeyWithFpBytes :: B.ByteString -> String -> B.ByteString -> [B.ByteString] -> B.ByteString
casSourceKeyWithFpBytes fpBytes unitId source depKeys = sha256 $
  B.concat
    [ utf8Encode "pkg-cas-key/3"
    , fpBytes
    , pkgCasSchemaTag
    , BL.toStrict (BB.toLazyByteString (putU32le pkgCasSchemaVersion))
    , lenPrefixed pkgCasLinkFormatTag
    , BL.toStrict (BB.toLazyByteString (putU32le pkgCasLinkSchemaVersion))
    , lenPrefixed (utf8Encode unitId)
    , lenPrefixed source
    , B.concat (map lenPrefixed (sortBy compare depKeys))
    ]

-- | Lowercase hex rendering of a store key (the on-disk entry name).
casKeyHex :: B.ByteString -> String
casKeyHex = toHexLower

-- Note [Target-Bound Cas Epoch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The INV-COMP-008 triple binds compiler\/RTS\/codegen, but a
-- multi-target compile emits one artifact per backend from the same
-- module: keying only on the triple would let a @jvm-jar@ entry be
-- served where an @llvm-bc@ artifact was requested. Binding the
-- target name into the codegen digest ('targetCasFingerprint')
-- makes every target's epoch key distinct, so a wrong-target or
-- stale-epoch lookup derives a different (missing) key and can
-- never serve another target's bytes. Same fingerprint + same
-- target + same source\/deps derives the identical key (cache hit).
targetCasFingerprint :: CasFingerprint -> String -> CasFingerprint
targetCasFingerprint fp target = fp
  { cfCodegen = sha256 (utf8Encode ("target/" ++ target) `B.append` cfCodegen fp) }

-- | Store key bound to fingerprint, CAS schema, target, unit id,
-- exact source bytes, and sorted dependency keys.
casTargetKey :: CasFingerprint -> String -> String -> B.ByteString -> [B.ByteString] -> B.ByteString
casTargetKey fp target unitId source depKeys =
  casSourceKey (targetCasFingerprint fp target) unitId source depKeys

-- ------------------------------------------------------------ module DAG

-- | One module in a multi-module DAG batch: stable unit id, exact
-- source (or canonical @.bmstg@) bytes, and in-batch dependency unit
-- ids (self edges are dropped; unknown ids are refused).
data CasDagSpec = CasDagSpec
  { cdsUnitId :: String
  , cdsSource :: B.ByteString
  , cdsDeps :: [String]
  } deriving (Eq, Show)

-- | One planned module: its effective epoch key, the effective
-- dependency keys to pass to 'storeCasModuleTarget'\/'loadCasModuleTarget'
-- so the on-disk key equals 'cdpKey', and its topological depth
-- (0 = no in-batch dependencies; cyclic SCC members share a depth).
data CasDagPlan = CasDagPlan
  { cdpUnitId :: String
  , cdpKey :: B.ByteString
  , cdpKeyHex :: String
  , cdpDepKeys :: [B.ByteString]
  , cdpDepth :: Int
  } deriving (Eq, Show)

-- Note [Multi-Module DAG Epoch Keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A per-module key over source alone cannot see a dependency edit:
-- @B@ importing @A@ must miss when @A@ changes even though @B@'s bytes
-- are untouched, while an unrelated @C@ must still hit. 'planCasDag'
-- therefore keys every module over the effective keys of its direct
-- in-batch dependencies; because each dependency key already embeds
-- its own closure, the invalidation is transitive (leaf @A@ edit ->
-- @B@ -> @Main@) yet confined to the dependent subgraph. Cross-module
-- cycles (a DeclSCC SCC) have no topological order, so an SCC is
-- condensed first: its digest binds all member sources plus the
-- external dependency keys, and every member key embeds that digest,
-- so editing any member invalidates exactly the SCC and its
-- dependents. Empty target\/batch, empty or duplicate unit ids, and
-- dependencies outside the batch fail closed: a partial DAG must
-- never produce keys a later, fuller batch would silently reuse.
planCasDag :: CasFingerprint -> String -> [CasDagSpec] -> Either String [CasDagPlan]
planCasDag fp target specs
  | not (validCasFingerprint fp) = Left "cas-dag: fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3"
  | null target = Left "cas-dag: empty target"
  | null specs = Left "cas-dag: empty module batch"
  | otherwise = do
      mapM_ checkSpec specs
      checkUnique (sort (map cdsUnitId specs))
      let known = Set.fromList (map cdsUnitId specs)
      mapM_
        ( \s -> mapM_
            ( \d -> if Set.member d known
                then Right ()
                else Left ("cas-dag: " ++ cdsUnitId s ++ " depends on unknown module " ++ d))
            (effectiveDeps s))
        specs
      Right (buildPlans (targetCasFingerprint fp target) specs)
  where
    checkSpec s
      | null (cdsUnitId s) = Left "cas-dag: empty unit id"
      | otherwise = Right ()
    checkUnique ids = mapM_ dup (zip ids (drop 1 ids))
      where
        dup (a, b)
          | a == b = Left ("cas-dag: duplicate unit id " ++ a)
          | otherwise = Right ()
    effectiveDeps s = sort (Set.toList (Set.delete (cdsUnitId s) (Set.fromList (cdsDeps s))))
    buildPlans tfp allSpecs =
      -- One fingerprint prefix for the whole batch (see
      -- 'casSourceKeyWithFpBytes'): every SCC and member key below
      -- shares it instead of re-rendering the prefix per key.
      let fpBytes = casFingerprintBytes tfp
          byId = Map.fromList [(cdsUnitId s, s) | s <- allSpecs]
          depsOf uid = case Map.lookup uid byId of
            Just s -> effectiveDeps s
            Nothing -> []
          sccs = stronglyConnComp [(uid, uid, depsOf uid) | uid <- sort (Map.keys byId)]
          membersOf (AcyclicSCC u) = [u]
          membersOf (CyclicSCC us) = sort us
          tagged = zip [0 :: Int ..] sccs
          sccIdxOf =
            Map.fromList [(u, i) | (i, scc) <- tagged, u <- membersOf scc]
          idxAt i = case lookup i tagged of
            Just scc -> scc
            Nothing -> AcyclicSCC ""
          extDeps i =
            sort
              [ d
              | u <- membersOf (idxAt i)
              , d <- depsOf u
              , case Map.lookup d sccIdxOf of
                  Just j -> j /= i
                  Nothing -> False
              ]
          -- Bounded relaxation (same total pattern as 'topoModules'):
          -- depths only grow along condensation edges, so at most
          -- one pass per SCC stabilises the map.
          depths0 = Map.fromList [(i, 0) | i <- map fst tagged]
          step cur = Map.mapWithKey (\i _ -> depthStep cur i) cur
          depthStep cur i = case [cur Map.! j | d <- extDeps i, Just j <- [Map.lookup d sccIdxOf]] of
            [] -> 0
            (x : xs) -> 1 + goMax x xs
            where
              goMax acc [] = acc
              goMax acc (y : ys) =
                let acc' = if y > acc then y else acc
                 in acc' `seq` goMax acc' ys
          relax cur =
            let nxt = step cur
             in if nxt == cur then cur else relax nxt
          depths = relax depths0
          -- Process SCCs dependencies-first (ascending depth); an
          -- external dependency always sits at a smaller depth.
          order = sortBy (comparing (\i -> (depths Map.! i, i))) (map fst tagged)
          go [] _ acc = acc
          go (i : rest) keyOf acc =
            let members = membersOf (idxAt i)
                extKeys = sort [keyOf Map.! d | d <- extDeps i]
                isCyclic = case idxAt i of
                  CyclicSCC _ -> True
                  AcyclicSCC _ -> False
                sccKey =
                  casSourceKeyWithFpBytes fpBytes
                    ("scc/" ++ intercalate "+" members)
                    (B.concat [cdsSource (byId Map.! u) | u <- members])
                    extKeys
                effKeys u
                  | isCyclic = sort (extKeys ++ [sccKey])
                  | otherwise = sort [keyOf Map.! d | d <- depsOf u]
                mkPlan u =
                  let ks = effKeys u
                      k = casSourceKeyWithFpBytes fpBytes u (cdsSource (byId Map.! u)) ks
                   in CasDagPlan u k (casKeyHex k) ks (depths Map.! i)
                plansHere = map mkPlan members
                keyOf' = foldl (\m p -> Map.insert (cdpUnitId p) (cdpKey p) m) keyOf plansHere
             in go rest keyOf' (acc ++ plansHere)
       in go order Map.empty []

-- | One module in a ModIface-selective DAG batch: stable unit id, exact
-- source bytes, canonical interface-hash bytes (e.g. the real GHC
-- @ModIface@ @mi_mod_hash@ digest), and in-batch dependency unit ids.
data CasIfaceDagSpec = CasIfaceDagSpec
  { cidsUnitId :: String
  , cidsSource :: B.ByteString
  , cidsIface :: B.ByteString
  , cidsDeps :: [String]
  } deriving (Eq, Show)

-- Note [ModIface-Selective DAG Keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'planCasDag' keys a dependent over its dependencies' effective
-- (whole-module) keys, so a body-only upstream edit -- which cannot
-- change any dependent's compiled code, only the upstream module's
-- own -- misses every dependent. 'planCasDagIface' separates the two
-- hashes: a module's own key binds its exact source plus its own
-- interface key and its direct dependencies' interface keys (each
-- interface key already embeds its transitive interface closure via
-- 'planCasDag' over interface bytes), so a body-only upstream edit
-- misses only the edited module while unchanged downstream modules
-- still hit their @.pkg-cas@ entries, and an upstream signature edit
-- deterministically misses the edited module and every transitive
-- dependent while unrelated modules still hit. An empty interface is
-- refused fail-closed: without a ModIface hash there is no sound
-- selective key. Cyclic SCCs condense exactly as in 'planCasDag'.
planCasDagIface :: CasFingerprint -> String -> [CasIfaceDagSpec] -> Either String [CasDagPlan]
planCasDagIface fp target specs = do
  mapM_ checkSpec specs
  ifacePlans <- planCasDag fp target [CasDagSpec (cidsUnitId s) (cidsIface s) (cidsDeps s) | s <- specs]
  let byUnit = Map.fromList [(cdpUnitId p, p) | p <- ifacePlans]
      fpBytes = casFingerprintBytes (targetCasFingerprint fp target)
  mapM (planOf byUnit fpBytes) specs
  where
    checkSpec s
      | null (cidsUnitId s) = Left "cas-iface-dag: empty unit id"
      | B.null (cidsIface s) = Left ("cas-iface-dag: empty ModIface hash for " ++ cidsUnitId s)
      | otherwise = Right ()
    planOf byUnit fpBytes s = case Map.lookup (cidsUnitId s) byUnit of
      Nothing -> Left ("cas-iface-dag: no interface plan for " ++ cidsUnitId s)
      Just ip ->
        let deps = cdpKey ip : cdpDepKeys ip
            k = casSourceKeyWithFpBytes fpBytes (cidsUnitId s) (cidsSource s) deps
         in Right (CasDagPlan (cidsUnitId s) k (casKeyHex k) deps (cdpDepth ip))

-- | Plan one iface-selective batch under several target epochs at
-- once (see Note [ModIface-Selective DAG Keys]): the result pairs
-- each requested target, in request order, with its
-- 'planCasDagIface' plans, so a four-target rebuild derives every
-- target's keys from the same validated specs instead of repeating
-- (and possibly diverging on) per-target planning at call sites.
-- An empty target list, an empty target string, or a duplicate
-- target is refused fail-closed; spec refusals propagate unchanged.
planCasDagIfaceTargets :: CasFingerprint -> [String] -> [CasIfaceDagSpec] -> Either String [(String, [CasDagPlan])]
planCasDagIfaceTargets _ [] _ = Left "cas-iface-targets: empty target list"
planCasDagIfaceTargets fp targets specs = do
  mapM_ checkTarget targets
  checkDup (sort targets)
  mapM (\t -> (\ps -> (t, ps)) <$> planCasDagIface fp t specs) targets
  where
    checkTarget t
      | null t = Left "cas-iface-targets: empty target"
      | otherwise = Right ()
    checkDup ids = mapM_ dup (zip ids (drop 1 ids))
      where
        dup (a, b)
          | a == b = Left ("cas-iface-targets: duplicate target " ++ a)
          | otherwise = Right ()

-- | The four entry paths under a CAS directory for one key.
casEntryPaths :: FilePath -> B.ByteString -> (FilePath, FilePath, FilePath, FilePath)
casEntryPaths dir key =
  let base = dir </> casKeyHex key
   in ( base ++ ".pkg-cas", base ++ ".bmstg", base ++ ".hi", base ++ ".meta" )

-- | Per-entry lock file for 'withEntryLock' (never unlinked; see
-- Note [Concurrent Cas Entry Lock]).
casLockPath :: FilePath -> B.ByteString -> FilePath
casLockPath dir key = dir </> (casKeyHex key ++ ".lock")

-- | One stored (or reused) CAS entry.
data CasStoreResult = CasStoreResult
  { csrKey :: B.ByteString
  , csrKeyHex :: String
  , csrPkgCas :: FilePath
  , csrReused :: Bool
  } deriving (Eq, Show)

-- | One verified loaded CAS entry: exact '@.bmstg@' and '@.hi@' bytes.
data CasLoaded = CasLoaded
  { clKey :: B.ByteString
  , clKeyHex :: String
  , clPkgCas :: FilePath
  , clBmstg :: B.ByteString
  , clHi :: B.ByteString
  } deriving (Eq, Show)

-- | @.meta@ commit-marker rendering: fingerprint and sidecar digests.
-- | Meta rendering with the DAG epoch binding: one @dagkey@ line (the
-- effective store key, embedding the transitive dependency closure)
-- plus one sorted @depkey@ line per effective dependency key. A
-- tampered or truncated binding fails 'checkCasMetaDag' at load.
renderMetaDag :: CasFingerprint -> String -> B.ByteString -> B.ByteString -> B.ByteString -> [B.ByteString] -> String
renderMetaDag fp unitId bmstg hi key depKeys = unlines
  ( [ "compiler " ++ toHexLower (cfCompiler fp)
    , "rts " ++ toHexLower (cfRts fp)
    , "codegen " ++ toHexLower (cfCodegen fp)
    , "triple " ++ toHexLower (cfTriple fp)
    , "rtsabi " ++ toHexLower (cfRtsAbi fp)
    , "optlevel " ++ show (cfOptLevel fp)
    , "bmstg " ++ toHexLower (sha256 bmstg)
    , "hi " ++ toHexLower (sha256 hi)
    , "unit " ++ unitId
    , "dagkey " ++ toHexLower key
    ]
      ++ ["depkey " ++ toHexLower k | k <- sort depKeys]
  )

-- | Strict '@.meta@' lookup: the value after @\<field\> @ on its line.
-- Exactly one occurrence is honoured: a duplicated field line is a
-- tampered marker, not a first-wins lookup. The dagkey/profile
-- lines already required exactly one occurrence; the fingerprint,
-- unit, and sidecar-digest lines now match that discipline, so a
-- forged duplicate cannot steer load verification or GC epoch
-- classification (a duplicate makes the field absent: load refuses,
-- GC keeps the entry untouched as unclassifiable).
metaField :: String -> String -> Maybe String
metaField field content =
  case [ v
       | line <- lines content
       , (k, ' ' : v) <- [break (== ' ') line]
       , k == field
       ] of
    [v] -> Just v
    _ -> Nothing

-- | Write sidecar bytes atomically (unique temp, fsync, rename,
-- fsync directory, as packs).
writeAtomic :: FilePath -> B.ByteString -> IO (Either PkgCasError ())
writeAtomic out bytes = do
  result <- try (atomicInstall out bytes) :: IO (Either IOException ())
  case result of
    Left e -> pure (Left (pkgCasCorrupt "cas-write" 0 0 (show e)))
    Right () -> pure (Right ())

-- | Read an entry sidecar, 'Left' (refuse) on any I\/O failure.
readEntryFile :: String -> FilePath -> IO (Either String B.ByteString)
readEntryFile label path = do
  result <- try (B.readFile path) :: IO (Either IOException B.ByteString)
  pure (case result of
    Left e -> Left ("cas-refuse: cannot read " ++ label ++ " " ++ path ++ ": " ++ show e)
    Right bytes -> Right bytes)

-- | Store one module: deterministic pack plus '@.bmstg@'\/.hi@
-- sidecars under the INV-COMP-008 key. An existing byte-identical
-- entry is reused without rewriting ('csrReused'); an existing entry
-- with different bytes under the same key is refused, never silently
-- overwritten. The unit's header digests must equal the fingerprint
-- triple (@wire@=compiler, @call@=codegen, @rts@=RTS).
storeCasModule
  :: FilePath -> CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> B.ByteString -> B.ByteString -> PkgCasUnit
  -> IO (Either PkgCasError CasStoreResult)
storeCasModule dir fp unitId source depKeys bmstg hi unit
  | not (validCasFingerprint fp) =
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3"))
  | not (validCasDepKeys depKeys) =
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "dependency keys must be bound 32-byte SHA-256 digests, at most 65536"))
  | null unitId =
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "empty unit id"))
  | '\n' `elem` unitId =
      -- The line-based @.meta@ marker cannot represent a unit id
      -- containing a newline: storing one would inject marker lines
      -- and the entry could never load back. Refuse at the door.
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "unit id contains newline"))
  | puWireHash unit /= cfCompiler fp || puCallHash unit /= cfCodegen fp || puRtsHash unit /= cfRts fp =
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "unit header digests do not match fingerprint"))
  | otherwise = case buildPkgCas unit of
      Left err -> pure (Left err)
      Right (packBytes, _) -> do
        createDirectoryIfMissing True dir
        let key = casSourceKey fp unitId source depKeys
            (pkgPath, bmstgPath, hiPath, metaPath) = casEntryPaths dir key
            meta = utf8Encode (renderMetaDag fp unitId bmstg hi key depKeys)
        -- Exclusive entry lock for the whole four-file commit: a
        -- concurrent store of the same key serializes instead of
        -- interleaving installs, and a concurrent load (shared lock)
        -- can never observe pack-present/meta-absent.
        withEntryLock (casLockPath dir key) True $ do
          havePkg <- doesFileExist pkgPath
          if havePkg
            then reuseEntry key pkgPath bmstgPath hiPath metaPath packBytes bmstg hi meta
            else do
              wrote <- writePkgCas pkgPath unit
              case wrote of
                Left err -> pure (Left err)
                Right () -> do
                  w1 <- writeAtomic bmstgPath bmstg
                  case w1 of
                    Left err -> pure (Left err)
                    Right () -> do
                      w2 <- writeAtomic hiPath hi
                      case w2 of
                        Left err -> pure (Left err)
                        Right () -> do
                          w3 <- writeAtomic metaPath meta
                          pure (case w3 of
                            Left err -> Left err
                            Right () -> Right (CasStoreResult key (casKeyHex key) pkgPath False))
  where
    reuseEntry key pkgPath bmstgPath hiPath metaPath packBytes bmstgBytes hiBytes metaBytes = do
      existing <- readEntryFile "pack" pkgPath
      case existing of
        Left msg -> pure (Left (pkgCasCorrupt "cas-store" 0 0 msg))
        Right old
          | old /= packBytes ->
              pure (Left (pkgCasCorrupt "cas-store" 0 0 "cas entry exists with different bytes (refusing overwrite)"))
          | otherwise -> do
              w1 <- writeAtomic bmstgPath bmstgBytes
              case w1 of
                Left err -> pure (Left err)
                Right () -> do
                  w2 <- writeAtomic hiPath hiBytes
                  case w2 of
                    Left err -> pure (Left err)
                    Right () -> do
                      w3 <- writeAtomic metaPath metaBytes
                      pure (case w3 of
                        Left err -> Left err
                        Right () -> Right (CasStoreResult key (casKeyHex key) pkgPath True))

-- | Load and fully verify one entry under the current fingerprint:
-- the key is recomputed from fingerprint, schema, unit id, exact
-- source bytes, and dependency keys, so a drifted epoch derives a
-- different (missing) key. Missing entry: @cas-miss@. Any present
-- but unverifiable entry (meta, sidecar digest, pack verification,
-- or interface-hash mismatch): @cas-refuse@, fail-closed.
loadCasModule
  :: FilePath -> CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> IO (Either String CasLoaded)
loadCasModule dir fp unitId source depKeys =
  case needFingerprint32 fp of
    Left err -> pure (Left err)
    Right ()
      | not (validCasDepKeys depKeys) -> pure (Left "cas-refuse: dependency keys must be bound 32-byte SHA-256 digests, at most 65536")
      | null unitId -> pure (Left "cas-refuse: empty unit id")
      | otherwise -> loadCasModuleInner dir fp unitId source depKeys

loadCasModuleInner
  :: FilePath -> CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> IO (Either String CasLoaded)
loadCasModuleInner dir fp unitId source depKeys = do
  let key = casSourceKey fp unitId source depKeys
      (pkgPath, bmstgPath, hiPath, metaPath) = casEntryPaths dir key
  haveDir <- doesDirectoryExist dir
  if not haveDir
    then pure (Left ("cas-miss: " ++ casKeyHex key ++ " (" ++ unitId ++ ")"))
    else
      withEntryLock (casLockPath dir key) False $ do
        havePkg <- doesFileExist pkgPath
        if not havePkg
          then pure (Left ("cas-miss: " ++ casKeyHex key ++ " (" ++ unitId ++ ")"))
          else do
            metaBytes <- readEntryFile "meta" metaPath
            case metaBytes of
              Left msg -> pure (Left msg)
              Right metaRaw -> case utf8Decode metaRaw of
                Left _ -> pure (Left "cas-refuse: meta is not UTF-8")
                Right metaText -> checkMeta metaText key pkgPath bmstgPath hiPath
  where
    checkMeta metaText key pkgPath bmstgPath hiPath
      | metaField "compiler" metaText /= Just (toHexLower (cfCompiler fp))
      || metaField "rts" metaText /= Just (toHexLower (cfRts fp))
      || metaField "codegen" metaText /= Just (toHexLower (cfCodegen fp))
      || metaField "unit" metaText /= Just unitId =
          pure (Left "cas-refuse: meta fingerprint mismatch")
      | either (const True) (const False) (checkCasMetaProfile metaText (cfTriple fp) (cfRtsAbi fp) (cfOptLevel fp)) =
          pure (Left "cas-refuse: meta key-profile mismatch")
      | either (const True) (const False) (checkCasMetaDag metaText (casKeyHex key) (map casKeyHex depKeys)) =
          pure (Left "cas-refuse: meta dag epoch mismatch")
      | otherwise = do
          bmstgRes <- readEntryFile "bmstg" bmstgPath
          case bmstgRes of
            Left msg -> pure (Left msg)
            Right bmstgBytes
              | metaField "bmstg" metaText /= Just (toHexLower (sha256 bmstgBytes)) ->
                  pure (Left "cas-refuse: bmstg sidecar digest mismatch")
              | otherwise -> do
                  hiRes <- readEntryFile "hi" hiPath
                  case hiRes of
                    Left msg -> pure (Left msg)
                    Right hiBytes
                      | metaField "hi" metaText /= Just (toHexLower (sha256 hiBytes)) ->
                          pure (Left "cas-refuse: hi sidecar digest mismatch")
                      | otherwise -> verifyPackEntry key pkgPath bmstgBytes hiBytes
    verifyPackEntry key pkgPath bmstgBytes hiBytes = do
      opened <- openPkgCas ForcePRead pkgPath
      case opened of
        Left err -> pure (Left ("cas-refuse: pack open failed: " ++ pceReason err))
        Right pack -> do
          verified <- verifyPackFull pack
          closePack pack
          pure (case verified of
            Left err -> Left ("cas-refuse: pack verification failed: " ++ pceReason err)
            Right _
              | packIface pack /= sha256 bmstgBytes ->
                  Left "cas-refuse: pack interface hash does not match bmstg sidecar"
              | otherwise ->
                  Right (CasLoaded key (casKeyHex key) pkgPath bmstgBytes hiBytes))

-- | Target-bound store for pipe stages: the epoch fingerprint is bound
-- to @target@ via 'targetCasFingerprint' (so the key equals
-- 'casTargetKey' for the same inputs, and a wrong-target or stale-epoch
-- load derives a different, missing key), an empty target is refused,
-- and the @.bmstg@ stream must carry canonical magic before any file
-- is written. The unit header digests must match the target-bound
-- fingerprint, exactly as for 'storeCasModule' with that fingerprint.
storeCasModuleTarget
  :: FilePath -> CasFingerprint -> String -> String -> B.ByteString -> [B.ByteString]
  -> B.ByteString -> B.ByteString -> PkgCasUnit
  -> IO (Either PkgCasError CasStoreResult)
storeCasModuleTarget dir fp target unitId source depKeys bmstg hi unit
  | not (validCasFingerprint fp) =
      -- Validate the base fingerprint before 'targetCasFingerprint'
      -- hashes the codegen component into a fresh 32-byte digest,
      -- which would otherwise mask a short/zero codegen component.
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3"))
  | null target =
      pure (Left (pkgCasCorrupt "cas-store" 0 0 "empty target (want jvm|llvm-bc|wasmgc|clr|...)"))
  | otherwise = case checkBmstgMagic bmstg of
      Left err -> pure (Left err)
      Right () -> storeCasModule dir (targetCasFingerprint fp target) unitId source depKeys bmstg hi unit

-- | Target-bound load for pipe stages: mirrors 'storeCasModuleTarget'
-- (same 'targetCasFingerprint' binding, hence the same key and the
-- same stored bytes a direct target-bound store wrote), refuses an
-- empty target, and re-checks the loaded @.bmstg@ sidecar's magic so
-- a stream that lost its header on disk fails closed at re-entry.
loadCasModuleTarget
  :: FilePath -> CasFingerprint -> String -> String -> B.ByteString -> [B.ByteString]
  -> IO (Either String CasLoaded)
loadCasModuleTarget dir fp target unitId source depKeys
  | not (validCasFingerprint fp) = pure (Left "cas-refuse: fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3")
  | null target = pure (Left "cas-refuse: empty target")
  | otherwise = do
      loaded <- loadCasModule dir (targetCasFingerprint fp target) unitId source depKeys
      pure (case loaded of
        Left msg -> Left msg
        Right cl -> case checkBmstgMagic (clBmstg cl) of
          Left err -> Left ("cas-refuse: " ++ pceReason err)
          Right () -> Right cl)

-- Note [Cas Four-Target Bundle Epoch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'storeCasModuleTarget' binds one module to one target string. A
-- multi-target compile, however, emits a closed set of artifacts
-- (one per backend) from the same merged modules, and the epoch
-- must bind the whole set: 'casBundleKey' commits to the
-- INV-COMP-008 fingerprint triple, the CAS-schema tag\/version, the
-- explicit @ghc-jvm-link@ v3 tag\/version, the
-- unit id, the exact source bytes, the sorted dependency keys, and
-- the canonical four-target list (@jvm@, @llvm@, @clr@, @wasmgc@).
-- Artifact bytes are deliberately absent from the key (a loader
-- must derive it before reading any artifact); each artifact's
-- SHA-256 instead lives in the @.bundle.meta@ commit marker and is
-- re-verified on load. Any drift -- new compiler\/RTS\/codegen
-- epoch, schema revision, edited module, stale dependency, or a
-- target set other than exactly the four -- derives a different
-- (missing) key, so the bundle invalidates instead of serving.
casFourTargets :: [String]
casFourTargets = ["jvm", "llvm", "clr", "wasmgc"]

-- | Whether @t@ names one of the four bundle targets.
validCasTarget :: String -> Bool
validCasTarget t = t `elem` casFourTargets

-- | Canonicalise a bundle: exactly the four targets, each once,
-- in canonical order. Anything else (subset, superset, duplicate,
-- unknown spelling) is refused fail-closed.
canonicalBundle :: [(String, B.ByteString)] -> Either String [(String, B.ByteString)]
canonicalBundle arts
  | map fst sorted == casFourTargets = Right sorted
  | otherwise =
      Left
        ( "cas-refuse: bundle targets must be exactly "
            ++ intercalate "," casFourTargets
            ++ " (got "
            ++ intercalate "," (map fst arts)
            ++ ")"
        )
  where
    -- Canonical order is 'casFourTargets' order, not alphabetical:
    -- sort by each target's position in that list (unknown last,
    -- where the equality check above refuses it).
    sorted = sortBy (comparing (targetPos . fst)) arts
    targetPos t = fromMaybe (maxBound :: Int) (lookup t (zip casFourTargets [0 ..]))

-- | The strict fingerprint gate shared by bundle keys and loads:
-- bound 32-byte digests on every component, opt level 0..3.
-- See Note [Strict Cas Fingerprint Gate].
needFingerprint32 :: CasFingerprint -> Either String ()
needFingerprint32 fp
  | validCasFingerprint fp = Right ()
  | otherwise = Left "cas-refuse: fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3"

-- | Bundle epoch key: fingerprint + CAS schema + explicit
-- @ghc-jvm-link@ v3 tag\/version + unit + exact source + sorted
-- dependency keys + canonical four-target set.
-- Derivable before any artifact is read, hence load-side usable.
casBundleKey
  :: CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> [(String, B.ByteString)] -> Either String B.ByteString
casBundleKey fp unitId source depKeys arts = do
  sorted <- canonicalBundle arts
  needFingerprint32 fp
  if validCasDepKeys depKeys
    then Right ()
    else Left "cas-refuse: dependency keys must be bound 32-byte SHA-256 digests, at most 65536"
  pure
    ( sha256
        ( B.concat
            [ utf8Encode "pkg-cas-bundle/3"
            , casFingerprintBytes fp
            , pkgCasSchemaTag
            , BL.toStrict (BB.toLazyByteString (putU32le pkgCasSchemaVersion))
            , lenPrefixed pkgCasLinkFormatTag
            , BL.toStrict (BB.toLazyByteString (putU32le pkgCasLinkSchemaVersion))
            , lenPrefixed (utf8Encode unitId)
            , lenPrefixed source
            , B.concat (map lenPrefixed (sortBy compare depKeys))
            , B.concat [lenPrefixed (utf8Encode t) | (t, _) <- sorted]
            ]
        )
    )

-- | The bundle entry paths: one artifact file per target plus the
-- @.bundle.meta@ commit marker, all under the bundle hex key.
bundleEntryPaths :: FilePath -> B.ByteString -> String -> (FilePath, FilePath)
bundleEntryPaths dir key target =
  let base = dir </> casKeyHex key
   in (base ++ "." ++ target ++ ".art", base ++ ".bundle.meta")

-- | @.bundle.meta@ rendering: fingerprint, unit, per-target digests.
renderBundleMeta :: CasFingerprint -> String -> [(String, B.ByteString)] -> String
renderBundleMeta fp unitId sorted = unlines
  ( [ "compiler " ++ toHexLower (cfCompiler fp)
    , "rts " ++ toHexLower (cfRts fp)
    , "codegen " ++ toHexLower (cfCodegen fp)
    , "triple " ++ toHexLower (cfTriple fp)
    , "rtsabi " ++ toHexLower (cfRtsAbi fp)
    , "optlevel " ++ show (cfOptLevel fp)
    , "unit " ++ unitId
    ]
      ++ [ "target " ++ t ++ " " ++ toHexLower (sha256 bytes) | (t, bytes) <- sorted ]
  )

-- | The meta digest pinned for one bundle target, if present.
-- Exactly one pinning line per target is honoured; a duplicated
-- target line makes the pin absent and the bundle load refuses.
bundleTargetDigest :: String -> String -> Maybe String
bundleTargetDigest target content =
  case [ v
       | line <- lines content
       , ("target", ' ' : after) <- [break (== ' ') line]
       , (t, ' ' : v) <- [break (== ' ') after]
       , t == target
       ] of
    [v] -> Just v
    _ -> Nothing

-- | Write the four artifacts plus commit marker under the bundle
-- key (atomic renames; an existing differing artifact under the
-- same key is refused, never overwritten). Returns the hex key.
storeCasBundle
  :: FilePath -> CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> [(String, B.ByteString)] -> IO (Either String String)
storeCasBundle dir fp unitId source depKeys arts =
  if '\n' `elem` unitId
    then pure (Left "cas-refuse: unit id contains newline")
    else case canonicalBundle arts of
    Left err -> pure (Left err)
    Right sorted -> case casBundleKey fp unitId source depKeys sorted of
      Left err -> pure (Left err)
      Right key -> do
        createDirectoryIfMissing True dir
        wrote <- writeBundleArts key sorted
        case wrote of
          Left err -> pure (Left err)
          Right () -> do
            let (_, metaPath) = bundleEntryPaths dir key "jvm"
                meta = utf8Encode (renderBundleMeta fp unitId sorted)
            w <- writeAtomic metaPath meta
            pure
              ( case w of
                  Left err -> Left (pceReason err)
                  Right () -> Right (casKeyHex key)
              )
  where
    writeBundleArts _ [] = pure (Right ())
    writeBundleArts key ((t, bytes) : rest) = do
      let (artPath, _) = bundleEntryPaths dir key t
      have <- doesFileExist artPath
      if have
        then do
          old <- readEntryFile "artifact" artPath
          case old of
            Left msg -> pure (Left msg)
            Right oldBytes
              | oldBytes /= bytes ->
                  pure (Left ("cas-refuse: bundle artifact exists with different bytes: " ++ t))
              | otherwise -> writeBundleArts key rest
        else do
          w <- writeAtomic artPath bytes
          case w of
            Left err -> pure (Left (pceReason err))
            Right () -> writeBundleArts key rest

-- | Load and verify one four-target bundle under the current
-- fingerprint: the key is recomputed from fingerprint, schema,
-- unit, exact source, dependency keys, and the canonical target
-- set, so any epoch\/source drift is a @cas-miss@; a present but
-- unverifiable bundle (meta fingerprint\/unit\/digest mismatch,
-- missing or flipped artifact) is @cas-refuse@, fail-closed.
-- Returns the four artifacts in canonical target order.
loadCasBundle
  :: FilePath -> CasFingerprint -> String -> B.ByteString -> [B.ByteString]
  -> IO (Either String [(String, B.ByteString)])
loadCasBundle dir fp unitId source depKeys =
  case casBundleKey fp unitId source depKeys [(t, B.empty) | t <- casFourTargets] of
    Left err -> pure (Left err)
    Right key -> do
      let (_, metaPath) = bundleEntryPaths dir key "jvm"
      haveDir <- doesDirectoryExist dir
      haveMeta <- doesFileExist metaPath
      if not haveDir || not haveMeta
        then pure (Left ("cas-miss: " ++ casKeyHex key ++ " (" ++ unitId ++ ")"))
        else do
          metaRes <- readEntryFile "bundle-meta" metaPath
          case metaRes of
            Left msg -> pure (Left msg)
            Right metaRaw -> case utf8Decode metaRaw of
              Left _ -> pure (Left "cas-refuse: bundle meta is not UTF-8")
              Right metaText -> checkBundleMeta key metaText
  where
    checkBundleMeta key metaText
      | metaField "compiler" metaText /= Just (toHexLower (cfCompiler fp))
          || metaField "rts" metaText /= Just (toHexLower (cfRts fp))
          || metaField "codegen" metaText /= Just (toHexLower (cfCodegen fp))
          || metaField "unit" metaText /= Just unitId =
          pure (Left "cas-refuse: bundle meta fingerprint mismatch")
      | either (const True) (const False) (checkCasMetaProfile metaText (cfTriple fp) (cfRtsAbi fp) (cfOptLevel fp)) =
          pure (Left "cas-refuse: bundle meta key-profile mismatch")
      | otherwise = readBundleArts key metaText [] casFourTargets
    readBundleArts _ _ acc [] = pure (Right (reverse acc))
    readBundleArts key metaText acc (t : rest) =
      case bundleTargetDigest t metaText of
        Nothing -> pure (Left ("cas-refuse: bundle meta lacks target " ++ t))
        Just want -> do
          let (artPath, _) = bundleEntryPaths dir key t
          res <- readEntryFile "artifact" artPath
          case res of
            Left msg -> pure (Left msg)
            Right bytes
              | toHexLower (sha256 bytes) /= want ->
                  pure (Left ("cas-refuse: bundle artifact digest mismatch: " ++ t))
              | otherwise -> readBundleArts key metaText ((t, bytes) : acc) rest

-- ------------------------------------------------------------ epoch GC (INV-COMP-008)

-- | Keep\/prune key-hex lists chosen by 'planCasGc' (both sorted).
data CasGcPlan = CasGcPlan
  { cgpKeep :: [String]
  , cgpPrune :: [String]
  } deriving (Eq, Show)

-- | Outcome of one 'gcCasStore' sweep: current-epoch keys kept,
-- keys whose four entry files were removed, keys refused (kept
-- untouched), and the bounded number of candidate entries scanned.
data CasGcReport = CasGcReport
  { cgrKept :: [String]
  , cgrPruned :: [String]
  , cgrRefused :: [String]
  , cgrScanned :: !Int
  } deriving (Eq, Show)

-- Note [Bounded Epoch-Scoped CAS GC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 makes stale-epoch entries unreachable by key
-- construction, but nothing ever reclaims their disk space. GC is
-- therefore scoped to one epoch: an entry whose '@.meta@'
-- fingerprint triple differs from the caller's current fingerprint
-- is stale and pruned, however new its files are; current-epoch
-- entries beyond @maxKeep@ are pruned oldest-first (mtime, then
-- key hex, so the choice is deterministic). The sweep is bounded
-- in both directions: @maxScan@ caps the candidate entries
-- examined (an over-bound store refuses before anything is
-- deleted) and negative bounds refuse outright. Entries with a
-- missing, unreadable, non-UTF-8, or fingerprint-less '@.meta@'
-- are @refused@: kept untouched and reported, never deleted on a
-- guess -- GC must not destroy state it cannot classify.
planCasGc :: Ord t => Int -> Int -> [(String, t, Bool)] -> Either String CasGcPlan
planCasGc maxKeep maxScan entries = do
  if maxKeep < 0
    then Left "cas-gc: maxKeep must be >= 0"
    else Right ()
  if maxScan < 1
    then Left "cas-gc: maxScan must be >= 1"
    else Right ()
  if length entries > maxScan
    then Left ("cas-gc: scan of " ++ show (length entries) ++ " exceeds bound " ++ show maxScan ++ " (refusing, nothing pruned)")
    else Right ()
  let sortedKeys = sort (map (\(k, _, _) -> k) entries)
  mapM_
    ( \(a, b) ->
        if a == b
          then Left ("cas-gc: duplicate key " ++ a)
          else Right ()
    )
    (zip sortedKeys (drop 1 sortedKeys))
  let stale = [k | (k, _, cur) <- entries, not cur]
      currentSorted = sortBy (comparing (\(k, t, _) -> (t, k))) [(k, t, c) | (k, t, c) <- entries, c]
      dropCount =
        if length currentSorted > maxKeep
          then length currentSorted - maxKeep
          else 0
      prunedCurrent = [k | (k, _, _) <- take dropCount currentSorted]
      keptCurrent = [k | (k, _, _) <- drop dropCount currentSorted]
  Right (CasGcPlan (sort keptCurrent) (sort (stale ++ prunedCurrent)))

-- | True iff the '@.meta@' text carries exactly the caller's
-- fingerprint triple on its @compiler@\/@rts@\/@codegen@ lines.
casMetaEpochMatches :: CasFingerprint -> String -> Bool
casMetaEpochMatches fp metaText =
  metaField "compiler" metaText == Just (toHexLower (cfCompiler fp))
    && metaField "rts" metaText == Just (toHexLower (cfRts fp))
    && metaField "codegen" metaText == Just (toHexLower (cfCodegen fp))
    && metaField "triple" metaText == Just (toHexLower (cfTriple fp))
    && metaField "rtsabi" metaText == Just (toHexLower (cfRtsAbi fp))
    && metaField "optlevel" metaText == Just (show (cfOptLevel fp))

-- | A store-key file name body: exactly 64 lowercase hex chars.
casKeyName :: String -> Bool
casKeyName name =
  length name == 64 && all (\c -> isHexDigit c && c == toLower c) name

-- | One bounded epoch-scoped GC sweep of a CAS directory (see
-- Note [Bounded Epoch-Scoped CAS GC]): prune stale-epoch entries
-- and current-epoch entries beyond @maxKeep@ (newest kept),
-- refuse corrupt\/unclassifiable entries without touching them,
-- and refuse the whole sweep -- deleting nothing -- when the
-- candidate count exceeds @maxScan@.
gcCasStore :: FilePath -> CasFingerprint -> Int -> Int -> IO (Either String CasGcReport)
gcCasStore dir fp maxKeep maxScan
  -- Refuse a malformed fingerprint before classifying anything:
  -- its hex components can match no honest marker, so every
  -- current-epoch entry would look stale and be pruned.
  -- See Note [Strict Cas Fingerprint Gate].
  | not (validCasFingerprint fp) = pure (Left "cas-gc: fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3")
  | maxKeep < 0 = pure (Left "cas-gc: maxKeep must be >= 0")
  | maxScan < 1 = pure (Left "cas-gc: maxScan must be >= 1")
  | otherwise = do
      haveDir <- doesDirectoryExist dir
      if not haveDir
        then pure (Left ("cas-gc: no such CAS directory " ++ dir))
        else do
          names <- listDirectory dir
          let keyOfName n
                | length n == 72 && drop 64 n == ".pkg-cas" && casKeyName (take 64 n) = Just (take 64 n)
                | otherwise = Nothing
              candidates = sort [k | Just k <- map keyOfName names]
          if length candidates > maxScan
            then pure (Left ("cas-gc: scan of " ++ show (length candidates) ++ " exceeds bound " ++ show maxScan ++ " (refusing, nothing pruned)"))
            else do
              classified <- mapM classify candidates
              let entries = [(k, t, c) | (k, Just (t, c)) <- classified]
                  refused = [k | (k, Nothing) <- classified]
              case planCasGc maxKeep maxScan entries of
                Left err -> pure (Left err)
                Right plan -> do
                  deleted <- mapM (removeEntry dir) (cgpPrune plan)
                  case [m | Left m <- deleted] of
                    [] -> pure (Right (CasGcReport (cgpKeep plan) (cgpPrune plan) refused (length candidates)))
                    (m : _) -> pure (Left m)
  where
    classify key = do
      metaRes <- readEntryFile "meta" (dir </> key ++ ".meta")
      case metaRes of
        Left _ -> pure (key, Nothing)
        Right raw -> case utf8Decode raw of
          Left _ -> pure (key, Nothing)
          Right text
            | metaField "compiler" text == Nothing
                || metaField "rts" text == Nothing
                || metaField "codegen" text == Nothing
                || metaField "triple" text == Nothing
                || metaField "rtsabi" text == Nothing
                || metaField "optlevel" text == Nothing ->
                pure (key, Nothing)
            | otherwise -> do
                statRes <- try (getFileStatus (dir </> key ++ ".pkg-cas")) :: IO (Either IOException FileStatus)
                pure (case statRes of
                  Left _ -> (key, Nothing)
                  Right st -> (key, Just (modificationTime st, casMetaEpochMatches fp text)))
    removeEntry d key = do
      results <- mapM removeOne [".pkg-cas", ".bmstg", ".hi", ".meta"]
      case [m | Left m <- results] of
        [] -> pure (Right ())
        (m : _) -> pure (Left m)
      where
        removeOne suf = do
          r <- try (removeFile (d </> key ++ suf)) :: IO (Either IOException ())
          pure (case r of
            Right () -> Right ()
            Left e
              | isDoesNotExistError e -> Right ()
              | otherwise -> Left ("cas-gc: cannot remove " ++ key ++ suf ++ ": " ++ show e))

-- | Target-bound GC sweep: the fingerprint is bound to @target@
-- via 'targetCasFingerprint' (mirroring 'loadCasModuleTarget'),
-- so one target's sweep never prunes another target's current
-- epoch under the same base fingerprint. An empty target refuses.
gcCasStoreTarget :: FilePath -> CasFingerprint -> String -> Int -> Int -> IO (Either String CasGcReport)
gcCasStoreTarget dir fp target maxKeep maxScan
  | not (validCasFingerprint fp) = pure (Left "cas-gc: fingerprint components must be bound 32-byte SHA-256 digests, opt level 0..3")
  | null target = pure (Left "cas-gc: empty target")
  | otherwise = gcCasStore dir (targetCasFingerprint fp target) maxKeep maxScan


