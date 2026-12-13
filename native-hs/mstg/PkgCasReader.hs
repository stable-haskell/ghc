-- SPDX-License-Identifier: Apache-2.0
-- | @SIGBUS@-safe @.pkg-cas@ v1 reader with @GHC_NO_MMAP=1@ @pread@ parity.
--
-- Open protocol (cf. PRD section 6.1): @open(O_RDONLY)@, @fstat@, @pread@
-- the 128 B header plus TOC and verify @headerAndTocSha256@ before any
-- mapping, require @st_size == totalByteSize@ exactly, and only then
-- @mmap(PROT_READ, MAP_SHARED)@ the full range. A post-@mmap@ @fstat@
-- closes the truncation race; any size change fails closed before the
-- mapping is touched. When @GHC_NO_MMAP=1@ is set (or @mmap@ fails) the
-- reader transparently serves identical results from bounded @pread@
-- heap buffers.
module PkgCasReader
  ( MmapMode (..)
  , Pack (..)
  , TocEntry (..)
  , StrDesc (..)
  , ModInfo (..)
  , AvailInfo (..)
  , IndexInfo (..)
  , BucketInfo (..)
  , SccRecord (..)
  , CodeEntry (..)
  , LookupResult (..)
  , VerifyReport (..)
  , openPkgCas
  , closePack
  , packSlice
  , readSectionVerified
  , packSliceVerified
  , lookupSymbol
  , readSccRecord
  , readTypeBlob
  , readUnfolding
  , lookupCoherence
  , lookupFixity
  , readCodeEntry
  , readCodeBytes
  , readDocSlice
  , readHeaderSlice
  , readLibs
  , readHoles
  , resolveExport
  , resolveStackedPacks
  , checkPackTocIndex
  , verifyPackFull
  , packSccHashes
  , checkProjection
  , packEpochRoot
  , checkPackTarget
  , checkPackTargetAmong
  , packBundleEpochRoot
  , checkBmstgMagic
  , verifyPackBmstg
  , checkCasMetaDag
  , CasKeyProfile (..)
  , validCasKeyProfile
  , casTripleHash
  , casRtsAbiHash
  , casKeyProfileHash
  , checkCasMetaProfile
  ) where

import Control.Exception (AsyncException, IOException, SomeException, fromException, throwIO, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits (complement, shiftR, (.&.))
import Data.Int (Int64)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.C.Error (throwErrnoIfMinus1Retry)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr, ptrToWordPtr)
import PkgCasFormat
import PkgCasHash (h2Of, posHash, sha256, symDigest, toHexLower, xxh3_64)
import System.Environment (lookupEnv)
import System.Posix.Files (fileSize, getFdStatus)
import System.Posix.IO (closeFd, defaultFileFlags, openFd, OpenMode (ReadOnly))
import System.Posix.Types (Fd (..))

-- ------------------------------------------------------------ mmap/pread FFI

foreign import ccall unsafe "pread" c_pread
  :: CInt -> Ptr Word8 -> CSize -> Int64 -> IO Int64

foreign import ccall unsafe "mmap" c_mmap
  :: Ptr () -> CSize -> CInt -> CInt -> CInt -> Int64 -> IO (Ptr ())

foreign import ccall unsafe "munmap" c_munmap :: Ptr () -> CSize -> IO CInt

protRead, mapShared :: CInt
protRead = 1
mapShared = 1

-- | Which serving path to use.
data MmapMode
  = AutoMmap -- ^ @mmap@ unless @GHC_NO_MMAP=1@ (falls back on failure).
  | ForceMMap -- ^ @mmap@ or loud failure (parity testing).
  | ForcePRead -- ^ bounded @pread@ heap buffers (parity testing).
  deriving (Eq, Show)

-- | The byte source behind a pack.
data Source
  = MMapSource !(Ptr Word8) !Word64 !Fd
  | HeapSource !B.ByteString

-- | TOC entry.
data TocEntry = TocEntry
  { teTag :: !Word32
  , teFlags :: !Word32
  , teOff :: !Word64
  , teLen :: !Word64
  , teElems :: !Word64
  , teSha :: !B.ByteString
  } deriving (Eq, Show)

-- | Section 1 string descriptor.
data StrDesc = StrDesc
  { sdOff :: !Word64
  , sdLen :: !Word32
  , sdFlags :: !Word32
  , sdXxh :: !Word64
  } deriving (Eq, Show)

-- | Section 1 module entry.
data ModInfo = ModInfo
  { miPkg :: !Word32
  , miMod :: !Word32
  , miSafe :: !Word8
  , miTrust :: !Word8
  , miModFlags :: !Word16
  , miNSccs :: !Word32
  , miBase :: !Word32
  } deriving (Eq, Show)

-- | Section 1 re-export entry.
data AvailInfo = AvailInfo
  { aiFromMod :: !Word32
  , aiFromOcc :: !Word32
  , aiFromNs :: !Word8
  , aiTargetHash :: !B.ByteString
  , aiTargetMod :: !Word32
  , aiTargetOcc :: !Word32
  } deriving (Eq, Show)

-- | Section 2 index geometry.
data IndexInfo = IndexInfo
  { iiCap :: !Word32
  , iiCount :: !Word32
  , iiH2Off :: !Word64
  , iiSlotOff :: !Word64
  } deriving (Eq, Show)

-- | Section 3 coherence bucket.
data BucketInfo = BucketInfo
  { biPkg :: !Word32
  , biStr :: !Word32
  , biKind :: !Word8
  , biCount :: !Word16
  , biFirst :: !Word32
  } deriving (Eq, Show)

-- | Parsed 128 B Section 4 record.
data SccRecord = SccRecord
  { srHSig :: !B.ByteString
  , srHSem :: !B.ByteString
  , srHMstg :: !B.ByteString
  , srKindVis :: !Word32
  , srArity :: !Word8
  , srInline :: !Word8
  , srFixity :: !Word8
  , srSafe :: !Word8
  , srDemand :: !Word16
  , srCpr :: !Word16
  , srTypeOff :: !Word32
  , srTypeLen :: !Word32
  , srUnfoldOff :: !Word32
  , srUnfoldLen :: !Word32
  , srDoc :: !Word32
  } deriving (Eq, Show)

-- | Parsed Section 5 code entry.
data CodeEntry = CodeEntry
  { ceMstg :: !B.ByteString
  , ceArch :: !Word8
  , ceEpoch :: !B.ByteString
  , ceCodeOff :: !Word64
  , ceCodeLen :: !Word32
  , ceRodataOff :: !Word64
  , ceRodataLen :: !Word32
  , ceRelocOff :: !Word64
  , ceRelocCount :: !Word32
  } deriving (Eq, Show)

-- | Symbol lookup outcome (probe steps counted for the bound check).
data LookupResult = LookupResult
  { lrSteps :: !Int
  , lrRecIdx :: !Word32
  , lrRecord :: !SccRecord
  } deriving (Eq, Show)

-- | Full-verification census.
data VerifyReport = VerifyReport
  { vrSections :: !Int
  , vrSymbols :: !Int
  , vrSccs :: !Int
  , vrBuckets :: !Int
  , vrCodeAtoms :: !Int
  } deriving (Eq, Show)

-- | Read exactly @n@ bytes at absolute offset @off@ via @pread(2)@.
-- Short reads and errors fail closed as 'PkgCasError'.
preadAll :: Fd -> Word64 -> Word64 -> IO (Either PkgCasError B.ByteString)
preadAll fd off n =
  let Fd cfd = fd
   in go cfd off n mempty
  where
    chunk = 65536
    -- 'BB.Builder' accumulation renders once at the end: no chunk
    -- list, no 'reverse', and no whole-buffer 'mconcat' re-traversal.
    go _ _ 0 acc = return (Right (BL.toStrict (BB.toLazyByteString acc)))
    go cfd o remaining acc = do
      let want = min remaining chunk
      piece <-
        try
          ( allocaBytes (fromIntegral want) $ \buf -> do
              got <- throwErrnoIfMinus1Retry "pread" (c_pread cfd buf (CSize want) (fromIntegral o))
              B.packCStringLen (castPtr buf, fromIntegral got)
          )
      case piece of
        Left e -> return (Left (pkgCasCorrupt "pread" o remaining (show (e :: IOException))))
        Right bytes
          | B.length bytes == 0 ->
              return (Left (pkgCasCorrupt "pread" o remaining "unexpected EOF"))
          | otherwise ->
              go cfd (o + fromIntegral (B.length bytes)) (remaining - fromIntegral (B.length bytes)) (acc <> BB.byteString bytes)

-- | An open, verified pack. Slices are served from the mapping (or heap)
-- through 'packSlice'; all offsets are range-checked first.
data Pack = Pack
  { packPath :: !FilePath
  , packTotal :: !Word64
  , packSource :: !Source
  , packFlags :: !Word16
  , packTarget :: !(Word8, Word8, Word8, Word8)
  , packToc :: ![TocEntry]
  , packSections :: !(Map Word32 TocEntry)
  , packUnitId :: !B.ByteString
  , packIface :: !B.ByteString
  , packArenaOff :: !Word64
  , packArenaLen :: !Word64
  , packStrs :: !(Map Word32 StrDesc)
  , packStrIndex :: !(Map B.ByteString Word32)
  , packMods :: ![ModInfo]
  , packAvails :: ![AvailInfo]
  , packIndex :: !IndexInfo
  , packBuckets :: ![BucketInfo]
  , packMembers :: ![Word32]
  , packFixities :: ![(Word32, Word32, Word8, Word8)]
  , packSccBase :: !Word64
  , packSccCount :: !Word32
  , packCodeBase :: !(Maybe Word64)
  , packCodeCount :: !Word32
  , packDocs :: ![(Word32, Word64, Word32)]
  , packHdrs :: ![(Word32, Word64, Word32)]
  , packLibs :: ![(Word32, Word8)]
  , packHoles :: ![(Word32, Word32)]
  }

-- ------------------------------------------------------------ open protocol

-- | Copy @n@ bytes from a mapping (bounds already checked).
copyFromMap :: Ptr Word8 -> Word64 -> Word64 -> IO B.ByteString
copyFromMap ptr off n =
  B.packCStringLen (ptr `plusPtr` fromIntegral off, fromIntegral n)

-- | Exception guard for every reader entry point (INV-QUAL-003):
-- on bit-flipped\/truncated pack bytes any residual crash (index,
-- overflow, pattern failure in the section parsers) becomes a
-- deterministic 'PkgCasError' refusal instead of killing the
-- host process. Asynchronous exceptions are rethrown untouched.
guardPkgCas :: IO (Either PkgCasError a) -> IO (Either PkgCasError a)
guardPkgCas action = do
  r <- try action
  case r of
    Right v -> return v
    Left e
      | isAsyncException e -> throwIO e
      | otherwise -> return (Left (pkgCasCorrupt "fuzz-guard" 0 0 (show e)))
  where
    isAsyncException :: SomeException -> Bool
    isAsyncException e = case fromException e :: Maybe AsyncException of
      Just _ -> True
      Nothing -> False

-- | Serve a verified slice from either source (exception-guarded:
-- a corrupt slice request or backing copy refuses, never crashes).
packSlice :: Pack -> Word64 -> Word64 -> IO (Either PkgCasError B.ByteString)
packSlice pack off len = guardPkgCas (packSliceChecked pack off len)

packSliceChecked :: Pack -> Word64 -> Word64 -> IO (Either PkgCasError B.ByteString)
packSliceChecked pack off len = case checkRange "slice" (packTotal pack) off len of
  Left err -> return (Left err)
  Right () -> case packSource pack of
    HeapSource bytes ->
      return (Right (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes)))
    MMapSource ptr mappedTotal fd -> do
      -- Re-check the mapped file's size before touching the mapping: an
      -- in-place truncation after open must fail closed here rather than
      -- fault (SIGBUS) inside copyFromMap. Atomic-rename replacement
      -- cannot shrink this fd's inode, so this only fires on in-place
      -- mutation by a non-cooperating writer.
      st <- getFdStatus fd
      if fileSize st < 0 || fromIntegral (fileSize st) /= mappedTotal
        then return (Left (pkgCasCorrupt "mmap" off len "size changed after mmap"))
        else fmap Right (copyFromMap ptr off len)

-- | Read one whole TOC section after verifying its stored SHA-256
-- ("checksum verification on reads", INV-QUAL-003): the plain
-- 'packSlice' path serves backing bytes unchecked, so a bit-flipped
-- or substituted section body would be consumed as if valid. Here
-- the digest is recomputed over the exact section bytes and any
-- mismatch (or an unknown tag) fails closed as 'PkgCasError'
-- before a single byte is handed to the caller.
readSectionVerified :: Pack -> Word32 -> IO (Either PkgCasError B.ByteString)
readSectionVerified pack tag = guardPkgCas (case Map.lookup tag (packSections pack) of
  Nothing ->
    return (Left (pkgCasCorrupt "section-checksum" 0 4 ("unknown section tag " ++ show tag)))
  Just e -> do
    bodyE <- packSlice pack (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body
        | sha256 body /= teSha e ->
            return (Left (pkgCasCorrupt "section-checksum" (teOff e) (teLen e) "section digest mismatch on read"))
        | otherwise -> return (Right body))

-- | Serve a slice only from inside a single TOC section whose
-- SHA-256 verified on this read (see 'readSectionVerified'). A
-- slice crossing a section boundary, or lying outside every
-- section, is refused: there is no single stored digest that
-- covers it. A zero-length slice serves no bytes and needs none.
packSliceVerified :: Pack -> Word64 -> Word64 -> IO (Either PkgCasError B.ByteString)
packSliceVerified pack off len = guardPkgCas (do
  if len == 0
    then return (Right B.empty)
    else case filter contains (packToc pack) of
      [] ->
        return (Left (pkgCasCorrupt "section-checksum" off len "slice not within a single section"))
      (e : _) -> do
        bodyE <- readSectionVerified pack (teTag e)
        case bodyE of
          Left err -> return (Left err)
          Right body ->
            let rel = fromIntegral (off - teOff e)
             in return (Right (B.take (fromIntegral len) (B.drop rel body)))
  )
  where
    contains e =
      toInteger off >= toInteger (teOff e)
        && toInteger off + toInteger len <= toInteger (teOff e) + toInteger (teLen e)

-- | Release the mapping (no-op for heap packs). Safe to call twice only
-- if the caller does not use the pack afterwards.
closePack :: Pack -> IO ()
closePack pack = case packSource pack of
  HeapSource _ -> return ()
  MMapSource ptr total fd -> do
    _ <- c_munmap (castPtr ptr) (CSize total)
    closeFd fd

-- | Open and verify a pack. All content failures return 'Left';
-- residual crashes on corrupt bytes are converted by 'guardPkgCas'
-- rather than escaping as exceptions, so hostile packs fail
-- closed in-process.
openPkgCas :: MmapMode -> FilePath -> IO (Either PkgCasError Pack)
openPkgCas mode path = guardPkgCas (openGuarded mode path)
  where
    openGuarded m p = do
      result <- try (openInner m p)
      case result of
        Left e -> return (Left (pkgCasCorrupt "open" 0 0 (show (e :: IOException))))
        Right (Left err) -> return (Left err)
        Right (Right pack) -> return (Right pack)

openInner :: MmapMode -> FilePath -> IO (Either PkgCasError Pack)
openInner mode path = do
  useMmap <- case mode of
    ForceMMap -> return True
    ForcePRead -> return False
    AutoMmap -> do
      noMmap <- lookupEnv "GHC_NO_MMAP"
      return (noMmap /= Just "1")
  fd <- openFd path ReadOnly defaultFileFlags
  let withFd action = do
        r <- action fd
        closeFd fd
        return r
  st <- getFdStatus fd
  let fsize = fileSize st
  if fsize < 0 || fsize > 0x3FFFFFFFFFFFFFFF
    then withFd (\_ -> return (Left (pkgCasCorrupt "open" 0 0 "implausible file size")))
    else do
      let total = fromIntegral fsize :: Word64
      if total < headerSize + authSize
        then withFd (\_ -> return (Left (pkgCasCorrupt "header" 0 total "file smaller than header")))
        else do
          hdrE <- preadAll fd 0 headerSize
          case hdrE of
            Left err -> withFd (\_ -> return (Left err))
            Right hdr -> case parseHeader total hdr of
              Left err -> withFd (\_ -> return (Left err))
              Right (flags, sectionCount, tocLen) -> do
                tocE <- preadAll fd tocBase tocLen
                case tocE of
                  Left err -> withFd (\_ -> return (Left err))
                  Right tocRaw -> do
                    authE <- preadAll fd headerSize authSize
                    case authE of
                      Left err -> withFd (\_ -> return (Left err))
                      Right auth ->
                        if sha256 (hdr `B.append` tocRaw) /= B.take 32 auth
                          then withFd (\_ -> return (Left (pkgCasCorrupt "header" 0 192 "header+TOC digest mismatch")))
                          else case parseToc total tocRaw sectionCount of
                            Left err -> withFd (\_ -> return (Left err))
                            Right toc ->
                              if useMmap
                                then mmapPath path fd total flags toc hdr auth tocRaw tocLen withFd mode
                                else heapPath path fd total flags toc hdr auth tocRaw tocLen withFd

-- | Parse and range-check the 128 B header.
parseHeader :: Word64 -> B.ByteString -> Either PkgCasError (Word16, Word64, Word64)
parseHeader total hdr = do
  if B.take 8 hdr /= pkgCasMagic
    then Left (pkgCasCorrupt "header" 0 8 "bad magic")
    else Right ()
  ver <- getU16le hdr 0x08
  if ver /= pkgCasVersion
    then Left (pkgCasCorrupt "header" 0x08 2 "unsupported version")
    else Right ()
  -- Twin of 'validatePkgCasHeader': the magic's version digit must
  -- agree with the version word, so a truncated/cyclic header cannot
  -- alias a future format by editing only one of the two.
  if B.index hdr 7 /= fromIntegral (0x30 + pkgCasVersion)
    then Left (pkgCasCorrupt "header" 7 1 "magic version digit disagrees with version word")
    else Right ()
  flags <- getU16le hdr 0x0A
  -- Unknown flag bits are reserved: accepting one would let a corrupt
  -- header smuggle a key change past the fingerprint check.
  -- See Note [PkgCas INV-COMP-008 Fingerprint Inclusion] in PkgCasFormat.
  if flags .&. complement pkgCasKnownFlags /= 0
    then Left (pkgCasCorrupt "header" 0x0A 2 "unknown header flag bits")
    else Right ()
  wire <- checkedHash hdr 0x0C
  call <- checkedHash hdr 0x2C
  rts <- checkedHash hdr 0x4C
  -- INV-COMP-008 shape gate (twin of validatePkgCasHeader in
  -- PkgCasFormat): epoch digests must be present 32-byte SHA-256
  -- fields, checked before any fingerprint use of the header.
  -- See Note [PkgCas Strict SHA-256 Key Components] in PkgCasFormat.
  _ <- checkBoundEpochDigest "header" 0x0C "wireHash" wire
  _ <- checkBoundEpochDigest "header" 0x2C "callHash" call
  _ <- checkBoundEpochDigest "header" 0x4C "rtsHash" rts
  _tp <- checkedBytes hdr 0x6C 4
  reserved <- checkedBytes hdr 0x6F 1
  if reserved /= B.singleton 0
    then Left (pkgCasCorrupt "header" 0x6F 1 "reserved target byte must be zero")
    else Right ()
  totalClaimed <- getU64le hdr 0x70
  sectionCount <- getU32le hdr 0x78
  tocLen <- getU32le hdr 0x7C
  if totalClaimed /= total
    then Left (pkgCasCorrupt "header" 0x70 8 "st_size != totalByteSize")
    else Right ()
  let sc = fromIntegral sectionCount :: Word64
      tl = fromIntegral tocLen :: Word64
  if sc > maxSectionCount
    then Left (pkgCasCorrupt "header" 0x78 4 "sectionCount exceeds bound")
    else Right ()
  -- Upper bound 11: the ten v1 sections plus the Lane 28 @WAY@
  -- way-projection section (unknown sections are range-checked and
  -- skipped by tag lookup, so old readers stay total on new packs).
  -- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
  if sc < 4 || sc > 11
    then Left (pkgCasCorrupt "header" 0x78 4 "sectionCount outside v1 4..11")
    else Right ()
  if tl /= sc * tocEntrySize
    then Left (pkgCasCorrupt "header" 0x7C 4 "tocByteLen != sectionCount*64")
    else Right ()
  let tocEnd = tocBase + tl
  if tocEnd < tocBase || tocEnd > total
    then Left (pkgCasCorrupt "header" 0xC0 tl "TOC past end of file")
    else Right ()
  return (flags, sc, tl)
  where
    checkedHash bs off = do
      checkRange "header" (fromIntegral (B.length bs)) off 32
      return (B.take 32 (B.drop (fromIntegral off) bs))
    checkedBytes bs off n = do
      checkRange "header" (fromIntegral (B.length bs)) off n
      return (B.take (fromIntegral n) (B.drop (fromIntegral off) bs))

-- | Parse TOC entries with overflow-checked arithmetic and overlap checks.
parseToc :: Word64 -> B.ByteString -> Word64 -> Either PkgCasError [TocEntry]
parseToc total tocRaw sectionCount = do
  entries <- mapM (parseOne tocRaw) [0 .. sectionCount - 1]
  mapM_ checkEntry entries
  checkDuplicateTags entries
  checkOverlap entries
  checkRequired entries
  return entries
  where
    parseOne raw i = do
      let base = i * tocEntrySize
      tag <- getU32le raw base
      flags <- getU32le raw (base + 4)
      off <- getU64le raw (base + 8)
      len <- getU64le raw (base + 16)
      elems <- getU64le raw (base + 24)
      checkRange "toc" (fromIntegral (B.length raw)) (base + 32) 32
      let sha = B.take 32 (B.drop (fromIntegral (base + 32)) raw)
      -- Section digests are verified against body SHA-256 on read;
      -- a zero sentinel can never match an honest body, so refuse
      -- it here instead of letting it alias an unverified section.
      _ <- checkBoundEpochDigest "toc" (base + 32) "sectionSha" sha
      return (TocEntry tag flags off len elems sha)
    -- Duplicate tags would make the section map silently keep the
    -- last row (two TOC rows aliasing one section body: a cyclic
    -- header). Refuse at open, before any map is built.
    checkDuplicateTags entries = case firstDuplicate (map teTag entries) of
      Just tg -> Left (pkgCasCorrupt "toc" 0 0 ("duplicate TOC section tag: " ++ show tg))
      Nothing -> Right ()
    checkEntry e = do
      checkRange "toc-entry" total (teOff e) (teLen e)
      -- Zero-length sections alias whatever lives at their offset and
      -- evade the overlap scan; every honest section is 64-padded.
      if teLen e == 0
        then Left (pkgCasCorrupt "toc-entry" (teOff e) 0 "zero-length section")
        else Right ()
      if teElems e > maxTableElems
        then Left (pkgCasCorrupt "toc-entry" (teOff e) (teElems e) "elemCount exceeds bound")
        else Right ()
      checkAligned "toc-entry" (teOff e) 64 (teLen e)
      if teLen e `mod` 64 /= 0
        then Left (pkgCasCorrupt "toc-entry" (teOff e) (teLen e) "section length not 64-multiple")
        else Right ()
      if teOff e < tocBase + sectionCount * tocEntrySize
        then Left (pkgCasCorrupt "toc-entry" (teOff e) (teLen e) "section overlaps header/TOC")
        else Right ()
    checkOverlap entries = go (sortBy (comparing teOff) entries)
      where
        go [] = Right ()
        go [_] = Right ()
        go (a : b : rest)
          | teOff b < teOff a + teLen a =
              Left (pkgCasCorrupt "toc" (teOff b) (teLen b) "overlapping sections")
          | otherwise = go (b : rest)
    checkRequired entries = do
      let tags = map teTag entries
          need t name =
            if t `elem` tags
              then Right ()
              else Left (pkgCasCorrupt "toc" 0 0 ("missing section: " ++ name))
      need tagSTR "STR"
      need tagTAB "TAB"
      need tagCOH "COH"
      need tagSCC "SCC"

-- | Serve a verified slice from a raw source (pre-'Pack').
atSource :: Source -> Word64 -> Word64 -> Word64 -> IO (Either PkgCasError B.ByteString)
atSource src total off len = case checkRange "slice" total off len of
  Left err -> return (Left err)
  Right () -> case src of
    HeapSource bytes ->
      return (Right (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes)))
    MMapSource ptr _ _ ->
      fmap Right (copyFromMap ptr off len)

-- | The @mmap@ open path with post-map re-@fstat@ and mapping-identity check.
mmapPath
  :: FilePath
  -> Fd
  -> Word64
  -> Word16
  -> [TocEntry]
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> Word64
  -> ((Fd -> IO (Either PkgCasError Pack)) -> IO (Either PkgCasError Pack))
  -> MmapMode
  -> IO (Either PkgCasError Pack)
mmapPath path fd total flags toc hdr auth tocRaw tocLen withFd mode = do
  let Fd fdn = fd
  mapR <- try (c_mmap nullPtr (CSize total) protRead mapShared fdn 0)
  case mapR of
    Left e
      | mode == ForceMMap ->
          withFd (\_ -> return (Left (pkgCasCorrupt "mmap" 0 total (show (e :: IOException)))))
      | otherwise -> heapPath path fd total flags toc hdr auth tocRaw tocLen withFd
    Right p
      | ptrToWordPtr (castPtr p) == maxBound ->
          if mode == ForceMMap
            then withFd (\_ -> return (Left (pkgCasCorrupt "mmap" 0 total "mmap returned MAP_FAILED")))
            else heapPath path fd total flags toc hdr auth tocRaw tocLen withFd
      | otherwise -> do
          st2 <- getFdStatus fd
          let size2 = fileSize st2
          if size2 < 0 || fromIntegral size2 /= total
            then do
              _ <- c_munmap (castPtr p) (CSize total)
              withFd (\_ -> return (Left (pkgCasCorrupt "mmap" 0 total "size changed after mmap")))
            else do
              let src = MMapSource (castPtr p) total fd
              ident <- atSource src total 0 (tocBase + tocLen)
              case ident of
                Left err -> do
                  _ <- c_munmap (castPtr p) (CSize total)
                  withFd (\_ -> return (Left err))
                Right bytes
                  -- The mapped prefix spans header (128 B), auth (64 B) and
                  -- TOC; only header and TOC were pread, so compare the two
                  -- known ranges and skip the auth gap in between.
                  | B.take (fromIntegral headerSize) bytes /= hdr
                      || B.drop (fromIntegral tocBase) bytes /= tocRaw -> do
                      _ <- c_munmap (castPtr p) (CSize total)
                      withFd (\_ -> return (Left (pkgCasCorrupt "mmap" 0 total "mapping identity mismatch")))
                  | otherwise -> do
                      -- The Pack owns fd from here (size re-checks in
                      -- packSliceChecked); on a finishPack refusal the
                      -- mapping and fd are released here instead.
                      res <- finishPack path total flags toc hdr auth src
                      case res of
                        Right pack -> return (Right pack)
                        Left err -> do
                          _ <- c_munmap (castPtr p) (CSize total)
                          closeFd fd
                          return (Left err)

-- | The bounded-@pread@ open path: fetch exactly @total@ bytes, then prove EOF.
heapPath
  :: FilePath
  -> Fd
  -> Word64
  -> Word16
  -> [TocEntry]
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> Word64
  -> ((Fd -> IO (Either PkgCasError Pack)) -> IO (Either PkgCasError Pack))
  -> IO (Either PkgCasError Pack)
heapPath path fd total flags toc hdr auth tocRaw tocLen withFd = withFd $ \_ -> do
  wholeE <- preadAll fd 0 total
  case wholeE of
    Left err -> return (Left err)
    Right whole -> do
      let Fd cfd = fd
      extraE <- try (allocaBytes 1 (\buf -> c_pread cfd buf 1 (fromIntegral total)))
      case extraE of
        Left e -> return (Left (pkgCasCorrupt "pread" total 1 (show (e :: IOException))))
        Right got
          | got /= 0 ->
              return (Left (pkgCasCorrupt "pread" total 1 "trailing bytes past totalByteSize"))
          | otherwise ->
              -- Heap snapshot identity: the whole-file snapshot is read
              -- after the header/TOC preads above, so an in-place writer
              -- racing the open could substitute different header, auth,
              -- or TOC bytes in the snapshot than the ones digest-verified
              -- in openInner. Refuse unless all three ranges match the
              -- pre-read bytes exactly (the mmap path already does the
              -- equivalent mapping-identity check).
              if B.take (fromIntegral headerSize) whole /= hdr
                  || B.take (fromIntegral authSize) (B.drop (fromIntegral headerSize) whole) /= auth
                  || B.take (fromIntegral tocLen) (B.drop (fromIntegral tocBase) whole) /= tocRaw
                then return (Left (pkgCasCorrupt "mmap" 0 total "heap snapshot identity mismatch"))
                else finishPack path total flags toc hdr auth (HeapSource whole)

-- ------------------------------------------------------------ section parsing

-- | Fail unless the whole file fits the v1 32-bit offset range.
checkTotal32 :: Word64 -> Either PkgCasError ()
checkTotal32 total
  | total <= 0xFFFFFFFF = Right ()
  | otherwise = Left (pkgCasCorrupt "header" 0 total "pack exceeds 32-bit offset range")

-- | Flag\/presence agreement between header flags and TOC tags.
checkFlagPresence :: Word16 -> [TocEntry] -> Either PkgCasError ()
checkFlagPresence flags toc = do
  let tags = map teTag toc
      has t = t `elem` tags
      wantBit tag bit name =
        if has tag == (flags `flagsHas` bit)
          then Right ()
          else Left (pkgCasCorrupt "header" 0 0 ("flag/tag mismatch: " ++ name))
  wantBit tagCODE flagHasCode "CODE"
  wantBit tagDOCS flagHasDocs "DOCS"
  wantBit tagHDRS flagHasHdrs "HDRS"
  wantBit tagLINK flagHasLink "LINK"
  wantBit tagBKPK flagHasBkpk "BKPK"
  where
    flagsHas f b = (f .&. b) /= 0

-- | Finish opening: parse every section table with bounds checks.
finishPack
  :: FilePath
  -> Word64
  -> Word16
  -> [TocEntry]
  -> B.ByteString
  -> B.ByteString
  -> Source
  -> IO (Either PkgCasError Pack)
finishPack path total flags toc hdr auth src = do
  let secMap = Map.fromList [(teTag e, e) | e <- toc]
      sec tag name = case Map.lookup tag secMap of
        Just e -> Right e
        Nothing -> Left (pkgCasCorrupt "toc" 0 0 ("missing section: " ++ name))
  case checkTotal32 total of
    Left err -> return (Left err)
    Right () -> case checkFlagPresence flags toc of
      Left err -> return (Left err)
      Right () -> do
        let target =
              ( B.index hdr 0x6C
              , B.index hdr 0x6D
              , B.index hdr 0x6E
              , B.index hdr 0x6F
              )
        unitE <- parseUnitEntry auth src total sec
        case unitE of
          Left err -> return (Left err)
          Right (unitIdBytes, ifaceHash) -> do
            strE <- parseStrEntry src total sec
            case strE of
              Left err -> return (Left err)
              Right (arenaOff, arenaLen, strDescs, strIndex, mods, avails) -> do
                tabE <- parseTabEntry src total sec
                case tabE of
                  Left err -> return (Left err)
                  Right indexInfo -> do
                    let sccEntry = case sec tagSCC "SCC" of
                          Right e -> e
                          Left _ -> TocEntry tagSCC 0 0 0 0 B.empty
                    case parseSccCount sccEntry of
                      Left err -> return (Left err)
                      Right sccCount -> do
                        cohE <- parseCohEntry src total sec sccCount
                        case cohE of
                          Left err -> return (Left err)
                          Right (buckets, members, fixities) -> do
                            let strCount32 = fromIntegral (Map.size strDescs) :: Word32
                            codeE <- parseCodeEntry src total secMap
                            case codeE of
                              Left err -> return (Left err)
                              Right (codeBase, codeCount) -> do
                                docsE <- parseColdEntry src total sec tagDOCS "DOCS" sccCount
                                case docsE of
                                  Left err -> return (Left err)
                                  Right docs -> do
                                    hdrsE <- parseColdEntry src total sec tagHDRS "HDRS" strCount32
                                    case hdrsE of
                                      Left err -> return (Left err)
                                      Right hdrs -> do
                                        linkE <- parseNameKindEntry src total sec tagLINK "LINK" 3 strCount32
                                        case linkE of
                                          Left err -> return (Left err)
                                          Right libs -> do
                                            holeE <- parseHoleEntry src total sec tagBKPK "BKPK" strCount32
                                            case holeE of
                                              Left err -> return (Left err)
                                              Right holes ->
                                                case crossCheck mods sccCount toc strDescs of
                                                  Left err -> return (Left err)
                                                  Right () ->
                                                    return
                                                      ( Right
                                                          ( Pack
                                                              { packPath = path
                                                              , packTotal = total
                                                              , packSource = src
                                                              , packFlags = flags
                                                              , packTarget = target
                                                              , packToc = toc
                                                              , packSections = secMap
                                                              , packUnitId = unitIdBytes
                                                              , packIface = ifaceHash
                                                              , packArenaOff = arenaOff
                                                              , packArenaLen = arenaLen
                                                              , packStrs = strDescs
                                                              , packStrIndex = strIndex
                                                              , packMods = mods
                                                              , packAvails = avails
                                                              , packIndex = indexInfo
                                                              , packBuckets = buckets
                                                              , packMembers = members
                                                              , packFixities = fixities
                                                              , packSccBase = teOff sccEntry
                                                              , packSccCount = sccCount
                                                              , packCodeBase = codeBase
                                                              , packCodeCount = codeCount
                                                              , packDocs = docs
                                                              , packHdrs = hdrs
                                                              , packLibs = libs
                                                              , packHoles = holes
                                                              }
                                                          )
                                                      )

-- | Cross-checks: module ranges within SCC count, TOC counts agree.
crossCheck
  :: [ModInfo] -> Word32 -> [TocEntry] -> Map Word32 StrDesc -> Either PkgCasError ()
crossCheck mods sccCount toc strDescs = do
  let strCount = fromIntegral (Map.size strDescs) :: Word64
  mapM_
    ( \m -> do
        if fromIntegral (miPkg m) >= strCount || fromIntegral (miMod m) >= strCount
          then Left (pkgCasCorrupt "STR.mod" 0 0 "module string index out of range")
          else Right ()
        if miBase m == 0xFFFFFFFF && miNSccs m == 0
          then Right ()
          else do
            let end = fromIntegral (miBase m) + fromIntegral (miNSccs m) :: Word64
            if end <= fromIntegral sccCount
              then Right ()
              else Left (pkgCasCorrupt "STR.mod" 0 0 "module SCC range out of range")
    )
    mods
  mapM_
    ( \e -> case teTag e of
        t | t == tagUNIT -> needElems e 1
        t | t == tagSTR -> needElems e strCount
        t | t == tagTAB -> return ()
        t | t == tagCOH -> return ()
        t | t == tagSCC -> needElems e (fromIntegral sccCount)
        _ -> return ()
    )
    toc
  where
    needElems e want =
      if teElems e == want
        then Right ()
        else Left (pkgCasCorrupt "toc" (teOff e) (teLen e) "elemCount mismatch")

-- | Parse the UNIT payload: interface hash, unit id, hash agreement.
parseUnitEntry
  :: B.ByteString
  -> Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> IO (Either PkgCasError (B.ByteString, B.ByteString))
parseUnitEntry auth src total sec = case sec tagUNIT "UNIT" of
  Left err -> return (Left err)
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          if teElems e /= 1
            then Left (pkgCasCorrupt "UNIT" (teOff e) (teLen e) "elemCount != 1")
            else Right ()
          uidLen <- getU32le body 32
          let uidLen64 = fromIntegral uidLen :: Word64
          checkRange "UNIT" (teLen e) 36 uidLen64
          let uidBytes = B.take (fromIntegral uidLen) (B.drop 36 body)
              padStart = 36 + uidLen64
              padLen = teLen e - padStart
          checkRange "UNIT" (teLen e) padStart padLen
          let pad = B.take (fromIntegral padLen) (B.drop (fromIntegral padStart) body)
          if B.any (/= 0) pad
            then Left (pkgCasCorrupt "UNIT" padStart padLen "non-zero padding")
            else Right ()
          _uid <- utf8Decode uidBytes
          if sha256 uidBytes /= B.take 32 (B.drop 32 auth)
            then Left (pkgCasCorrupt "UNIT" 0 32 "unitIdHash mismatch")
            else Right ()
          _ <- checkBoundEpochDigest "UNIT" 0 "ifaceHash" (B.take 32 body)
          return (uidBytes, B.take 32 body)

-- | Parse Section 1: arena, string descriptors, modules, re-exports.
parseStrEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> IO (Either PkgCasError (Word64, Word64, Map Word32 StrDesc, Map B.ByteString Word32, [ModInfo], [AvailInfo]))
parseStrEntry src total sec = case sec tagSTR "STR" of
  Left err -> return (Left err)
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          arenaLen <- getU64le body 0
          strCount32 <- getU32le body 8
          modCount32 <- getU32le body 12
          availCount32 <- getU32le body 16
          -- Overflow-safe size bound in Integer before any allocation.
          -- Section 1 header is 20 B (arenaLen u64 + 3 counts); the arena
          -- follows the header, then descriptors, modules, re-exports.
          let need =
                20 + toInteger arenaLen + toInteger strCount32 * 24
                  + toInteger modCount32 * 20 + toInteger availCount32 * 52
          if need > toInteger (teLen e)
            then Left (pkgCasCorrupt "STR" 0 0 "table overruns section")
            else Right ()
          let arena = B.take (fromIntegral arenaLen) (B.drop 20 body)
              arenaOff = teOff e + 20
              descBase = 20 + arenaLen
              strCount64 = fromIntegral strCount32 :: Word64
              parseDesc :: Word32 -> Either PkgCasError (StrDesc, B.ByteString)
              parseDesc i = do
                let base = descBase + fromIntegral i * 24
                off <- getU64le body base
                len <- getU32le body (base + 8)
                fl <- getU32le body (base + 12)
                xxh <- getU64le body (base + 16)
                checkRange "STR.arena" arenaLen off (fromIntegral len)
                let bytes = B.take (fromIntegral len) (B.drop (fromIntegral off) arena)
                if xxh3_64 bytes /= xxh
                  then Left (pkgCasCorrupt "STR.desc" base 24 "xxh3 accelerator mismatch")
                  else Right ()
                return (StrDesc off len fl xxh, bytes)
          descPairs <- mapM parseDesc (upto strCount32)
          let descs = Map.fromList (zip [0 ..] (map fst descPairs))
              strIndex =
                Map.fromList [(bytes, i) | (i, (_, bytes)) <- zip [0 ..] descPairs]
              modBase = descBase + strCount64 * 24
              parseMod :: Word32 -> Either PkgCasError ModInfo
              parseMod i = do
                let base = modBase + fromIntegral i * 20
                p <- getU32le body base
                n <- getU32le body (base + 4)
                let safe = B.index body (fromIntegral base + 8)
                    trust = B.index body (fromIntegral base + 9)
                fl <- getU16le body (base + 10)
                cnt <- getU32le body (base + 12)
                baseRec <- getU32le body (base + 16)
                if fromIntegral p >= strCount64 || fromIntegral n >= strCount64
                  then Left (pkgCasCorrupt "STR.mod" base 20 "string index out of range")
                  else Right ()
                return (ModInfo p n safe trust fl cnt baseRec)
          mods <- mapM parseMod (upto modCount32)
          let availBase = modBase + fromIntegral modCount32 * 20
              parseAvail :: Word32 -> Either PkgCasError AvailInfo
              parseAvail i = do
                let base = availBase + fromIntegral i * 52
                fm <- getU32le body base
                fo <- getU32le body (base + 4)
                let fns = B.index body (fromIntegral base + 8)
                checkRange "STR.avail" (fromIntegral (B.length body)) (base + 12) 32
                let th = B.take 32 (B.drop (fromIntegral base + 12) body)
                tm <- getU32le body (base + 44)
                to <- getU32le body (base + 48)
                if fromIntegral fm >= strCount64 || fromIntegral fo >= strCount64
                  then Left (pkgCasCorrupt "STR.avail" base 52 "from index out of range")
                  else Right ()
                if fromIntegral tm >= strCount64 || fromIntegral to >= strCount64
                  then Left (pkgCasCorrupt "STR.avail" base 52 "target index out of range")
                  else Right ()
                case nsTagFromCode fns of
                  Nothing -> Left (pkgCasCorrupt "STR.avail" base 52 "bad name-space")
                  Just _ -> return (AvailInfo fm fo fns th tm to)
          avails <- mapM parseAvail (upto availCount32)
          return (arenaOff, arenaLen, descs, strIndex, mods, avails)

-- | @[0..n-1]@ as a list, empty when @n == 0@ (no 'Word32' wrap-around).
upto :: Word32 -> [Word32]
upto n
  | n == 0 = []
  | otherwise = [0 .. n - 1]

-- | Parse Section 2: capacity\/count geometry plus the EMPTY-sentinel proof.
parseTabEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> IO (Either PkgCasError IndexInfo)
parseTabEntry src total sec = case sec tagTAB "TAB" of
  Left err -> return (Left err)
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          cap32 <- getU32le body 0
          count32 <- getU32le body 4
          let cap = fromIntegral cap32 :: Word64
              count = fromIntegral count32 :: Word64
          if cap == 0 || cap .&. (cap - 1) /= 0
            then Left (pkgCasCorrupt "TAB" 0 4 "capacity not a power of two")
            else Right ()
          if count * 8 > cap * 7
            then Left (pkgCasCorrupt "TAB" 4 4 "load factor exceeds 7/8")
            else Right ()
          let need = 16 + cap + cap * 16
          if need > teLen e
            then Left (pkgCasCorrupt "TAB" 0 0 "index overruns section")
            else Right ()
          if teElems e /= count
            then Left (pkgCasCorrupt "TAB" (teOff e) (teLen e) "elemCount mismatch")
            else Right ()
          let h2bytes = B.take (fromIntegral cap) (B.drop 16 body)
          if B.any (== ctrlEmpty) h2bytes
            then Right ()
            else Left (pkgCasCorrupt "TAB" 16 cap "EMPTY-less table")
          return (IndexInfo cap32 count32 (teOff e + 16) (teOff e + 16 + cap))

-- | Section 4 record count from the TOC element count.
parseSccCount :: TocEntry -> Either PkgCasError Word32
parseSccCount e = do
  if teElems e > fromIntegral (maxBound :: Word32)
    then Left (pkgCasCorrupt "SCC" (teOff e) (teLen e) "record count exceeds 32 bits")
    else Right ()
  let n = fromIntegral (teElems e) :: Integer
  if n * 128 > toInteger (teLen e)
    then Left (pkgCasCorrupt "SCC" (teOff e) (teLen e) "records overrun section")
    else Right ()
  return (fromIntegral (teElems e))

-- | Parse Section 3: buckets, member runs, fixity snapshot.
parseCohEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> Word32
  -> IO (Either PkgCasError ([BucketInfo], [Word32], [(Word32, Word32, Word8, Word8)]))
parseCohEntry src total sec sccCount = case sec tagCOH "COH" of
  Left err -> return (Left err)
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          bucketCount32 <- getU32le body 0
          entryTotal32 <- getU32le body 4
          fixityCount32 <- getU32le body 8
          let need =
                16 + toInteger bucketCount32 * 16 + toInteger entryTotal32 * 4
                  + toInteger fixityCount32 * 12
          if need > toInteger (teLen e)
            then Left (pkgCasCorrupt "COH" 0 0 "table overruns section")
            else Right ()
          if teElems e /= fromIntegral bucketCount32
            then Left (pkgCasCorrupt "COH" (teOff e) (teLen e) "elemCount mismatch")
            else Right ()
          let parseBucket i = do
                -- Layout: keyPkg u32 | keyStr u32 | kind u8 | flags u8
                --         | count u16 | firstIdx u32 (16 B).
                let base = 16 + fromIntegral i * 16
                kp <- getU32le body base
                kn <- getU32le body (base + 4)
                let kd = B.index body (fromIntegral base + 8)
                cnt <- getU16le body (base + 10)
                first <- getU32le body (base + 12)
                return (BucketInfo kp kn kd cnt first)
          buckets <- mapM parseBucket (upto bucketCount32)
          let memberBase = 16 + fromIntegral bucketCount32 * 16
              parseMember j = getU32le body (memberBase + fromIntegral j * 4)
          members <- mapM parseMember (upto entryTotal32)
          mapM_
            ( \m ->
                if m >= sccCount
                  then Left (pkgCasCorrupt "COH.member" 0 4 "member out of range")
                  else Right ()
            )
            members
          mapM_
            ( \b -> do
                if biKind b < cohKindClsInst || biKind b > cohKindComplete
                  then Left (pkgCasCorrupt "COH.bucket" 0 0 "bad instance kind")
                  else Right ()
                let end = toInteger (biFirst b) + toInteger (biCount b)
                if end > toInteger entryTotal32
                  then Left (pkgCasCorrupt "COH.bucket" 0 0 "member run out of range")
                  else Right ()
                checkMemberRunSorted members (biFirst b) (biCount b)
            )
            buckets
          let fixBase = memberBase + fromIntegral entryTotal32 * 4
              parseFix i = do
                let base = fixBase + fromIntegral i * 12
                p <- getU32le body base
                n <- getU32le body (base + 4)
                let assoc = B.index body (fromIntegral base + 8)
                    prec = B.index body (fromIntegral base + 9)
                if assoc > 3 || prec > 9
                  then Left (pkgCasCorrupt "COH.fixity" base 12 "bad fixity")
                  else Right ()
                return (p, n, assoc, prec)
          fixities <- mapM parseFix (upto fixityCount32)
          return (buckets, members, fixities)

-- | Linear sortedness check for one coherence member run: a single
-- adjacent-pair scan over the run slice. The old version copied the
-- run with 'take'\/'drop' and re-sorted the copy per bucket, which is
-- quadratic across buckets; @run == sort run@ holds exactly for
-- non-decreasing runs.
checkMemberRunSorted :: [Word32] -> Word32 -> Word16 -> Either PkgCasError ()
checkMemberRunSorted members first count =
  walk (drop (fromIntegral first) members) (fromIntegral count) Nothing
  where
    walk :: [Word32] -> Int -> Maybe Word32 -> Either PkgCasError ()
    walk _ 0 _ = Right ()
    walk [] _ _ = Right ()
    walk (x : xs) k prev = case prev of
      Nothing -> walk xs (k - 1) (Just x)
      Just p
        | x < p -> Left (pkgCasCorrupt "COH.bucket" 0 0 "member run not sorted")
        | otherwise -> walk xs (k - 1) (Just x)

-- | Parse Section 5 (optional): code atoms with alignment and bounds checks.
parseCodeEntry
  :: Source
  -> Word64
  -> Map Word32 TocEntry
  -> IO (Either PkgCasError (Maybe Word64, Word32))
parseCodeEntry src total secMap = case Map.lookup tagCODE secMap of
  Nothing -> return (Right (Nothing, 0))
  Just e -> do
        bodyE <- atSource src total (teOff e) (teLen e)
        case bodyE of
          Left err -> return (Left err)
          Right body ->
            return $ do
              count32 <- getU32le body 0
              let need = 16 + toInteger count32 * 112
              if need > toInteger (teLen e)
                then Left (pkgCasCorrupt "CODE" 0 0 "table overruns section")
                else Right ()
              if teElems e /= fromIntegral count32
                then Left (pkgCasCorrupt "CODE" (teOff e) (teLen e) "elemCount mismatch")
                else Right ()
              entries <- mapM (parseAtom body) (upto count32)
              mapM_ (checkAtom e) entries
              return (Just (teOff e), count32)
  where
    parseAtom body i = do
      let base = 16 + fromIntegral i * 112
      checkRange "CODE" (fromIntegral (B.length body)) base 112
      let mstg = B.take 32 (B.drop (fromIntegral base) body)
          arch = B.index body (fromIntegral base + 32)
          epoch = B.take 32 (B.drop (fromIntegral base + 40) body)
      codeOff <- getU64le body (base + 72)
      codeLen <- getU32le body (base + 80)
      rodataLen <- getU32le body (base + 84)
      rodataOff <- getU64le body (base + 88)
      relocOff <- getU64le body (base + 96)
      relocCount <- getU32le body (base + 104)
      return (mstg, arch, epoch, codeOff, codeLen, rodataLen, rodataOff, relocOff, relocCount)
    checkAtom e (mstg, arch, epoch, codeOff, codeLen, rodataLen, rodataOff, relocOff, relocCount) = do
      -- Per-atom MSTG/epoch digests are INV-COMP-008 key material
      -- ('packEpochRoot' hashes the epoch): a zero sentinel would
      -- key the atom to the unbound epoch. Refuse at open.
      _ <- checkBoundEpochDigest "CODE" (teOff e) "codeMstg" mstg
      _ <- checkBoundEpochDigest "CODE" (teOff e) "codeEpoch" epoch
      if arch < 1 || arch > 9
        then Left (pkgCasCorrupt "CODE" codeOff 0 "bad arch code")
        else Right ()
      checkRange "CODE.code" total codeOff (fromIntegral codeLen)
      checkRange "CODE.rodata" total rodataOff (fromIntegral rodataLen)
      if codeOff `mod` 16 /= 0
        then Left (pkgCasCorrupt "CODE.code" codeOff 0 "code not 16-aligned")
        else Right ()
      if rodataLen > 0 && rodataOff `mod` 64 /= 0
        then Left (pkgCasCorrupt "CODE.rodata" rodataOff 0 "rodata not 64-aligned")
        else Right ()
      -- Payloads live inside the CODE section (lower bound first: no wrap).
      checkWithin e codeOff (fromIntegral codeLen)
      checkWithin e rodataOff (fromIntegral rodataLen)
      if relocOff `mod` 4 /= 0
        then Left (pkgCasCorrupt "CODE.reloc" relocOff 0 "relocs misaligned")
        else Right ()
      if relocOff < teOff e
        then Left (pkgCasCorrupt "CODE.reloc" relocOff 0 "relocs outside section")
        else Right ()
      let relocNeed = toInteger relocCount * 16
      if toInteger (teLen e) < toInteger (relocOff - teOff e) + relocNeed
        then Left (pkgCasCorrupt "CODE.reloc" relocOff 0 "relocs overrun section")
        else Right ()
      return ()
    checkWithin e off len = do
      if off < teOff e
        then Left (pkgCasCorrupt "CODE" off len "payload outside section")
        else Right ()
      checkRange "CODE" (teLen e) (off - teOff e) len

-- | Parse a DOCS\/HDRS cold section: @(key, off, len)@ entries with
-- section-contained slices.
parseColdEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> Word32
  -> String
  -> Word32
  -> IO (Either PkgCasError [(Word32, Word64, Word32)])
parseColdEntry src total sec tag name keyBound = case sec tag name of
  Left _ -> return (Right [])
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          count32 <- getU32le body 0
          let need = 16 + toInteger count32 * 24
          if need > toInteger (teLen e)
            then Left (pkgCasCorrupt name 0 0 "table overruns section")
            else Right ()
          if teElems e /= fromIntegral count32
            then Left (pkgCasCorrupt name (teOff e) (teLen e) "elemCount mismatch")
            else Right ()
          let parseOne i = do
                let base = 16 + fromIntegral i * 24
                key <- getU32le body base
                off <- getU64le body (base + 8)
                len <- getU32le body (base + 16)
                if key >= keyBound
                  then Left (pkgCasCorrupt name base 24 "entry key out of range")
                  else Right ()
                if off < teOff e
                  then Left (pkgCasCorrupt name off (fromIntegral len) "slice outside section")
                  else Right ()
                checkRange name (teLen e) (off - teOff e) (fromIntegral len)
                return (key, off, len)
          mapM parseOne (upto count32)

-- | Parse a LINK cold section: @(strIdx, kind)@ entries.
parseNameKindEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> Word32
  -> String
  -> Word8
  -> Word32
  -> IO (Either PkgCasError [(Word32, Word8)])
parseNameKindEntry src total sec tag name maxKind strCount = case sec tag name of
  Left _ -> return (Right [])
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          count32 <- getU32le body 0
          let need = 16 + toInteger count32 * 8
          if need > toInteger (teLen e)
            then Left (pkgCasCorrupt name 0 0 "table overruns section")
            else Right ()
          if teElems e /= fromIntegral count32
            then Left (pkgCasCorrupt name (teOff e) (teLen e) "elemCount mismatch")
            else Right ()
          let parseOne i = do
                let base = 16 + fromIntegral i * 8
                ni <- getU32le body base
                let kind = B.index body (fromIntegral base + 4)
                if kind > maxKind
                  then Left (pkgCasCorrupt name base 8 "bad entry kind")
                  else Right ()
                if ni >= strCount
                  then Left (pkgCasCorrupt name base 8 "string index out of range")
                  else Right ()
                return (ni, kind)
          mapM parseOne (upto count32)

-- | Parse the BKPK hole table: @(holeStr, bits)@ entries.
parseHoleEntry
  :: Source
  -> Word64
  -> (Word32 -> String -> Either PkgCasError TocEntry)
  -> Word32
  -> String
  -> Word32
  -> IO (Either PkgCasError [(Word32, Word32)])
parseHoleEntry src total sec tag name strCount = case sec tag name of
  Left _ -> return (Right [])
  Right e -> do
    bodyE <- atSource src total (teOff e) (teLen e)
    case bodyE of
      Left err -> return (Left err)
      Right body ->
        return $ do
          count32 <- getU32le body 0
          let need = 16 + toInteger count32 * 8
          if need > toInteger (teLen e)
            then Left (pkgCasCorrupt name 0 0 "table overruns section")
            else Right ()
          if teElems e /= fromIntegral count32
            then Left (pkgCasCorrupt name (teOff e) (teLen e) "elemCount mismatch")
            else Right ()
          let parseOne i = do
                let base = 16 + fromIntegral i * 8
                ni <- getU32le body base
                bits <- getU32le body (base + 4)
                if ni >= strCount
                  then Left (pkgCasCorrupt name base 8 "string index out of range")
                  else Right ()
                return (ni, bits)
          mapM parseOne (upto count32)

-- ------------------------------------------------------------ lookups

-- | Fetch a string slice by index.
strSlice :: Pack -> Word32 -> IO (Either PkgCasError B.ByteString)
strSlice pack i = case Map.lookup i (packStrs pack) of
  Nothing -> return (Left (pkgCasCorrupt "STR" 0 0 "string index out of range"))
  Just d ->
    packSlice pack (packArenaOff pack + sdOff d) (fromIntegral (sdLen d))

-- | Read one index slot: @(modIdx, occIdx, recIdx, nsCode)@.
readSlot :: Pack -> Word32 -> IO (Either PkgCasError (Word32, Word32, Word32, Word8))
readSlot pack i = do
  let ii = packIndex pack
  if i >= iiCap ii
    then return (Left (pkgCasCorrupt "TAB" 0 0 "slot index out of range"))
    else do
      raw <- packSlice pack (iiSlotOff ii + fromIntegral i * 16) 16
      case raw of
        Left err -> return (Left err)
        Right bytes ->
          return $ do
            mi <- getU32le bytes 0
            oi <- getU32le bytes 4
            ri <- getU32le bytes 8
            flags <- getU32le bytes 12
            return (mi, oi, ri, fromIntegral (flags .&. 0xFF))

-- | Read one h2 control byte.
readH2 :: Pack -> Word32 -> IO (Either PkgCasError Word8)
readH2 pack i = do
  raw <- packSlice pack (iiH2Off (packIndex pack) + fromIntegral i) 1
  case raw of
    Left err -> return (Left err)
    Right bytes -> return (Right (B.index bytes 0))

-- | Probe for @(modIdx, occIdx, ns)@: returns slot index and steps, or
-- 'Nothing' at the first EMPTY sentinel. Fails closed when no EMPTY is
-- Note [SwissTable Probe Bound & Tombstone Safety]
-- The symbol index is open-addressed with linear probing. Every lookup
-- terminates after at most @cap@ steps: EMPTY slots (@0x80@) end an
-- unsuccessful probe with a miss, while DELETED tombstones (@0xFE@) are
-- skipped without ending the probe. Open additionally refuses any table
-- with no EMPTY slot, so a corrupt table fails closed instead of
-- exhausting the bound. The gate asserts the per-symbol probe bound and
-- covers both the EMPTY-less refusal and the tombstone-skipping case.
--
-- found within @capacity@ steps (unbounded probing would be a fail-open
-- infinite-probe DoS on untrusted packs). Callers pass a validated 'NsTag'
-- so the digest always matches the writer's domain separation.
-- See Note [SwissTable Probe Bound & Tombstone Safety].
probe
  :: Pack -> Word32 -> Word32 -> NsTag -> B.ByteString -> B.ByteString
  -> IO (Either PkgCasError (Maybe (Word32, Int)))
probe pack mi oi ns modBytes occBytes = go 0 start
  where
    cap = iiCap (packIndex pack)
    digest = symDigest (packUnitId pack) modBytes occBytes ns
    h2 = h2Of digest
    start = fromIntegral (posHash digest `mod` fromIntegral cap) :: Word32
    nsCode = nsTagCode ns
    go steps slot
      | steps >= fromIntegral cap =
          return (Left (pkgCasCorrupt "TAB" 0 0 "probe bound exceeded: no EMPTY sentinel"))
      | otherwise = do
          h <- readH2 pack slot
          case h of
            Left err -> return (Left err)
            Right ctl
              | ctl == ctrlEmpty -> return (Right Nothing)
              | ctl == ctrlDeleted -> go (steps + 1) ((slot + 1) `mod` cap)
              | ctl /= h2 -> go (steps + 1) ((slot + 1) `mod` cap)
              | otherwise -> do
                  s <- readSlot pack slot
                  case s of
                    Left err -> return (Left err)
                    Right (smi, soi, _sri, sns)
                      | smi == mi && soi == oi && sns == nsCode ->
                          confirm steps slot soi
                      | otherwise -> go (steps + 1) ((slot + 1) `mod` cap)
    -- Normative hit equality: the 64-bit hash only selects candidates;
    -- identity is (modSymIdx, nsTag, Section-1 UTF-8 slice equality).
    confirm steps slot soi = do
      ob <- strSlice pack soi
      case ob of
        Left err -> return (Left err)
        Right obBytes
          | obBytes /= occBytes -> go (steps + 1) ((slot + 1) `mod` cap)
          | otherwise -> do
              mb <- moduleName pack mi
              case mb of
                -- A slot naming a nonexistent module is a corrupt table,
                -- not a miss: skipping it would let a corrupt pack hide
                -- behind clean misses instead of failing closed.
                Left err -> return (Left err)
                Right modB
                  | modB /= modBytes -> go (steps + 1) ((slot + 1) `mod` cap)
                  | otherwise -> return (Right (Just (slot, steps + 1)))

-- | Module name bytes for a module index ('Left' when out of range).
--
-- Single index walk: the old version traversed the module list twice
-- ('length' plus 'listAt') per probe candidate.
moduleName :: Pack -> Word32 -> IO (Either PkgCasError B.ByteString)
moduleName pack mi = walk (packMods pack) (fromIntegral mi)
  where
    walk :: [ModInfo] -> Int -> IO (Either PkgCasError B.ByteString)
    walk [] _ = return (Left (pkgCasCorrupt "TAB" 0 0 "slot module out of range"))
    walk (m : _) 0 = strSlice pack (miMod m)
    walk (_ : ms) k = walk ms (k - 1)

-- | Resolve @(pkg, mod, occ, ns)@ to a record with full hit equality:
-- @(modSymIdx, nsTag, Section-1 UTF-8 slice equality)@. Returns 'Nothing'
-- for absent symbols (not corruption).
lookupSymbol
  :: Pack -> String -> String -> String -> NsTag -> IO (Either PkgCasError (Maybe LookupResult))
lookupSymbol pack pkg modStr occ ns = guardPkgCas (lookupSymbolInner pack pkg modStr occ ns)

lookupSymbolInner
  :: Pack -> String -> String -> String -> NsTag -> IO (Either PkgCasError (Maybe LookupResult))
lookupSymbolInner pack pkg modStr occ ns = do
  let pkgB = utf8Encode pkg
      modB = utf8Encode modStr
      occB = utf8Encode occ
  found <- findModules pkgB modB (packMods pack)
  case found of
    Left err -> return (Left err)
    Right [mi] -> lookupInModule pack mi modB occB ns
    Right [] -> return (Right Nothing)
    Right _ -> return (Left (pkgCasCorrupt "STR" 0 0 "ambiguous module"))
  where
    -- Single scan that stops after two matches: full ambiguity
    -- detection without materializing per-module results or
    -- re-traversing the table. (Post-open every slice succeeds, so
    -- stopping early only skips unreachable failure arms.)
    findModules
      :: B.ByteString -> B.ByteString -> [ModInfo] -> IO (Either PkgCasError [Word32])
    findModules wantPkg wantMod mods0 = collect wantPkg wantMod mods0 0 []
    collect
      :: B.ByteString -> B.ByteString -> [ModInfo] -> Word32 -> [Word32]
      -> IO (Either PkgCasError [Word32])
    collect _ _ [] _ hits = return (Right hits)
    collect _ _ _ _ hits@(_ : _ : _) = return (Right hits)
    collect wantPkg wantMod (m : ms) mi hits = do
      pb <- strSlice pack (miPkg m)
      nb <- strSlice pack (miMod m)
      case (pb, nb) of
        (Left err, _) -> return (Left err)
        (_, Left err) -> return (Left err)
        (Right pbs, Right nbs)
          | pbs == wantPkg && nbs == wantMod -> collect wantPkg wantMod ms (mi + 1) (mi : hits)
          | otherwise -> collect wantPkg wantMod ms (mi + 1) hits

-- | Probe within a known module index.
lookupInModule
  :: Pack -> Word32 -> B.ByteString -> B.ByteString -> NsTag
  -> IO (Either PkgCasError (Maybe LookupResult))
lookupInModule pack mi modB occB ns =
  case Map.lookup occB (packStrIndex pack) of
    Nothing -> return (Right Nothing)
    Just oi -> do
      pr <- probe pack mi oi ns modB occB
      case pr of
        Left err -> return (Left err)
        Right Nothing -> return (Right Nothing)
        Right (Just (slot, steps)) -> do
          s <- readSlot pack slot
          case s of
            Left err -> return (Left err)
            Right (_smi, _soi, ri, _sns) -> do
              recE <- readSccRecord pack ri
              case recE of
                Left err -> return (Left err)
                Right rec -> return (Right (Just (LookupResult steps ri rec)))

-- | Read and bounds-check one 128 B Section 4 record.
readSccRecord :: Pack -> Word32 -> IO (Either PkgCasError SccRecord)
readSccRecord pack ri
  | ri >= packSccCount pack =
      return (Left (pkgCasCorrupt "SCC" 0 0 "record index out of range"))
  | otherwise = do
      raw <- packSlice pack (packSccBase pack + fromIntegral ri * sccRecordSize) sccRecordSize
      case raw of
        Left err -> return (Left err)
        Right bytes ->
          return $ do
            let hSig = B.take 32 bytes
                hSem = B.take 32 (B.drop 32 bytes)
                hMstg = B.take 32 (B.drop 64 bytes)
            kindVis <- getU32le bytes 96
            let arity = B.index bytes 100
                inline = B.index bytes 101
                fixity = B.index bytes 102
                safe = B.index bytes 103
            demand <- getU16le bytes 104
            cpr <- getU16le bytes 106
            typeOff <- getU32le bytes 108
            typeLen <- getU32le bytes 112
            unfoldOff <- getU32le bytes 116
            unfoldLen <- getU32le bytes 120
            doc <- getU32le bytes 124
            return
              (SccRecord hSig hSem hMstg kindVis arity inline fixity safe demand cpr typeOff typeLen unfoldOff unfoldLen doc)

-- | Read a TypeBlobSlice with per-item lazy verification (@H_sig@).
readTypeBlob :: Pack -> SccRecord -> IO (Either PkgCasError B.ByteString)
readTypeBlob pack rec = do
  raw <- packSlice pack (fromIntegral (srTypeOff rec)) (fromIntegral (srTypeLen rec))
  case raw of
    Left err -> return (Left err)
    Right bytes ->
      return $ do
        checkTypeBlob bytes
        if sha256 bytes /= srHSig rec
          then Left (pkgCasCorrupt "SCC.type" (fromIntegral (srTypeOff rec)) (fromIntegral (srTypeLen rec)) "H_sig mismatch")
          else Right ()
        return bytes

-- | Validate TypeBlobSlice framing (version, counts, exact length).
checkTypeBlob :: B.ByteString -> Either PkgCasError ()
checkTypeBlob bytes = do
  let n = B.length bytes
  if n < 8
    then Left (pkgCasCorrupt "SCC.type" 0 (fromIntegral n) "blob too short")
    else Right ()
  if B.index bytes 0 /= 1
    then Left (pkgCasCorrupt "SCC.type" 0 1 "bad blob version")
    else Right ()
  let roleCount = fromIntegral (B.index bytes 2) :: Int
      bangAt = 3 + roleCount
  if bangAt + 1 > n
    then Left (pkgCasCorrupt "SCC.type" 0 (fromIntegral n) "roles overrun blob")
    else Right ()
  let bangCount = fromIntegral (B.index bytes bangAt) :: Int
      headAt = bangAt + 1 + 2 * bangCount
  if headAt + 4 > n
    then Left (pkgCasCorrupt "SCC.type" 0 (fromIntegral n) "bangs overrun blob")
    else Right ()
  let refCount = fromIntegral (B.index bytes (headAt + 2)) :: Int
      payloadLenAt = headAt + 3 + 4 * refCount
  if payloadLenAt + 4 > n
    then Left (pkgCasCorrupt "SCC.type" 0 (fromIntegral n) "refs overrun blob")
    else Right ()
  payloadLen <-
    getU32le bytes (fromIntegral payloadLenAt)
  if payloadLenAt + 4 + fromIntegral payloadLen /= n
    then Left (pkgCasCorrupt "SCC.type" 0 (fromIntegral n) "payload length mismatch")
    else Right ()

-- | Read an UnfoldingBlobSlice with bounded-fuel validation.
readUnfolding :: Pack -> SccRecord -> IO (Either PkgCasError B.ByteString)
readUnfolding pack rec = do
  raw <- packSlice pack (fromIntegral (srUnfoldOff rec)) (fromIntegral (srUnfoldLen rec))
  case raw of
    Left err -> return (Left err)
    Right bytes ->
      return $ do
        checkUnfolding bytes
        return bytes

-- | Bounded unfolding framing: version, node count linear in slice length.
checkUnfolding :: B.ByteString -> Either PkgCasError ()
checkUnfolding bytes = do
  let n = B.length bytes
  if n < 5
    then Left (pkgCasCorrupt "SCC.unfold" 0 (fromIntegral n) "blob too short")
    else Right ()
  if B.index bytes 0 /= 1
    then Left (pkgCasCorrupt "SCC.unfold" 0 1 "bad blob version")
    else Right ()
  nodeCount <- getU32le bytes 1
  -- Fuel: one node costs >= 1 byte; decode steps stay linear in the slice.
  if 5 + fromIntegral nodeCount > n
    then Left (pkgCasCorrupt "SCC.unfold" 1 4 "node count exceeds fuel")
    else Right ()

-- ------------------------------------------------------------ coherence/code/cold access

-- | Look up a coherence bucket: only the matching @(class, kind)@ bucket's
-- member run is touched. Returns member record indices.
lookupCoherence
  :: Pack -> String -> String -> Word8 -> IO (Either PkgCasError [Word32])
lookupCoherence pack pkg name kind = do
  let pkgB = utf8Encode pkg
      nameB = utf8Encode name
  case (Map.lookup pkgB (packStrIndex pack), Map.lookup nameB (packStrIndex pack)) of
    (Just pIdx, Just nIdx) ->
      case [b | b <- packBuckets pack, biPkg b == pIdx, biStr b == nIdx, biKind b == kind] of
        [b] ->
          return
            (Right (take (fromIntegral (biCount b)) (drop (fromIntegral (biFirst b)) (packMembers pack))))
        [] -> return (Right [])
        _ -> return (Left (pkgCasCorrupt "COH" 0 0 "ambiguous bucket"))
    _ -> return (Right [])

-- | Look up an exported fixity declaration.
lookupFixity
  :: Pack -> String -> String -> IO (Either PkgCasError (Maybe (Word8, Word8)))
lookupFixity pack pkg name = do
  let pkgB = utf8Encode pkg
      nameB = utf8Encode name
  case (Map.lookup pkgB (packStrIndex pack), Map.lookup nameB (packStrIndex pack)) of
    (Just pIdx, Just nIdx) ->
      case [ (a, p) | (fp, fn, a, p) <- packFixities pack, fp == pIdx, fn == nIdx] of
        [fix] -> return (Right (Just fix))
        [] -> return (Right Nothing)
        _ -> return (Left (pkgCasCorrupt "COH" 0 0 "ambiguous fixity"))
    _ -> return (Right Nothing)

-- | Read one Section 5 code entry.
readCodeEntry :: Pack -> Word32 -> IO (Either PkgCasError CodeEntry)
readCodeEntry pack i = case packCodeBase pack of
  Nothing -> return (Left (pkgCasCorrupt "CODE" 0 0 "no CODE section"))
  Just base
    | i >= packCodeCount pack ->
        return (Left (pkgCasCorrupt "CODE" 0 0 "atom index out of range"))
    | otherwise -> do
        raw <- packSlice pack (base + 16 + fromIntegral i * codeEntrySize) codeEntrySize
        case raw of
          Left err -> return (Left err)
          Right bytes ->
            return $ do
              let mstg = B.take 32 bytes
                  arch = B.index bytes 32
              _ <- checkBoundEpochDigest "CODE" 0 "codeMstg" mstg
              checkRange "CODE" (fromIntegral (B.length bytes)) 40 32
              let epoch = B.take 32 (B.drop 40 bytes)
              _ <- checkBoundEpochDigest "CODE" 40 "codeEpoch" epoch
              codeOff <- getU64le bytes 72
              codeLen <- getU32le bytes 80
              rodataLen <- getU32le bytes 84
              rodataOff <- getU64le bytes 88
              relocOff <- getU64le bytes 96
              relocCount <- getU32le bytes 104
              return (CodeEntry mstg arch epoch codeOff codeLen rodataOff rodataLen relocOff relocCount)

-- | Read one atom's code and rodata slices (bounds-checked).
readCodeBytes :: Pack -> CodeEntry -> IO (Either PkgCasError (B.ByteString, B.ByteString))
readCodeBytes pack e = do
  codeE <- packSlice pack (ceCodeOff e) (fromIntegral (ceCodeLen e))
  case codeE of
    Left err -> return (Left err)
    Right code -> do
      roE <- packSlice pack (ceRodataOff e) (fromIntegral (ceRodataLen e))
      case roE of
        Left err -> return (Left err)
        Right rodata -> return (Right (code, rodata))

-- | Read one DOCS slice by entry position (single index walk: the
-- old version traversed the entry list twice per read).
readDocSlice :: Pack -> Word32 -> IO (Either PkgCasError B.ByteString)
readDocSlice pack i = walk (packDocs pack) (fromIntegral i)
  where
    walk :: [(Word32, Word64, Word32)] -> Int -> IO (Either PkgCasError B.ByteString)
    walk [] _ = return (Left (pkgCasCorrupt "DOCS" 0 0 "doc index out of range"))
    walk ((_, off, len) : _) 0 = packSlice pack off (fromIntegral len)
    walk (_ : rest) k = walk rest (k - 1)

-- | Read one HDRS slice by entry position (single index walk: the
-- old version traversed the entry list twice per read).
readHeaderSlice :: Pack -> Word32 -> IO (Either PkgCasError B.ByteString)
readHeaderSlice pack i = walk (packHdrs pack) (fromIntegral i)
  where
    walk :: [(Word32, Word64, Word32)] -> Int -> IO (Either PkgCasError B.ByteString)
    walk [] _ = return (Left (pkgCasCorrupt "HDRS" 0 0 "header index out of range"))
    walk ((_, off, len) : _) 0 = packSlice pack off (fromIntegral len)
    walk (_ : rest) k = walk rest (k - 1)

-- | LINK entries (parsed at open).
readLibs :: Pack -> [(Word32, Word8)]
readLibs = packLibs

-- | BKPK hole entries (parsed at open).
readHoles :: Pack -> [(Word32, Word32)]
readHoles = packHoles

-- | Follow one re-export edge, chasing alias chains up to
-- @MAX_REEXPORT_DEPTH@ (fail closed past the bound).
resolveExport
  :: Pack
  -> Word32
  -> Word32
  -> Word8
  -> IO (Either PkgCasError (Maybe (B.ByteString, Word32, Word32)))
resolveExport pack fromMod fromOcc fromNs = go 0 fromMod fromOcc
  where
    -- Local-target test uses the unit's self hash: 'aiTargetHash'
    -- carries @sha256(targetUnitId)@ (see 'PkgCasWriter.buildStrSec'),
    -- so comparing against the raw unit-id bytes would never fire and
    -- alias chains would return their first edge unchased.
    selfH = sha256 (packUnitId pack)
    -- Edges grouped once per call: chain chasing becomes one map
    -- lookup per depth level instead of a full-table scan per level.
    byFrom :: Map (Word32, Word32, Word8) [AvailInfo]
    byFrom =
      Map.fromListWith (++)
        [((aiFromMod a, aiFromOcc a, aiFromNs a), [a]) | a <- packAvails pack]
    go depth curMod curOcc
      | depth > maxReexportDepth =
          return (Left (pkgCasCorrupt "STR.avail" 0 0 "re-export depth exceeded"))
      | otherwise =
          case Map.lookup (curMod, curOcc, fromNs) byFrom of
            Nothing -> return (Right Nothing)
            Just [a] ->
              if aiTargetHash a == selfH
                then
                  -- Chase only within the queried name-space: a target that
                  -- re-exports in this name-space resolves by chasing, a
                  -- target with no same-name-space edge is terminal, and
                  -- several same-name-space edges are corrupt (open pins at
                  -- most one edge per key) and fail closed instead of
                  -- addressing the first edge unchased.
                  case Map.lookup (aiTargetMod a, aiTargetOcc a, fromNs) byFrom of
                    Just [_single] -> go (depth + 1) (aiTargetMod a) (aiTargetOcc a)
                    Just _ ->
                      return (Left (pkgCasCorrupt "STR.avail" 0 0 "ambiguous re-export target"))
                    Nothing ->
                      return
                        (Right (Just (aiTargetHash a, aiTargetMod a, aiTargetOcc a)))
                else return (Right (Just (aiTargetHash a, aiTargetMod a, aiTargetOcc a)))
            Just _ -> return (Left (pkgCasCorrupt "STR.avail" 0 0 "ambiguous re-export"))

-- ------------------------------------------------------------ full verification

-- | All @(recordIdx, H_sem, H_mstg)@ triples in a pack.
packSccHashes :: Pack -> IO (Either PkgCasError [(Word32, B.ByteString, B.ByteString)])
packSccHashes pack = go 0 []
  where
    -- Tail-recursive accumulator loop: constant stack for large packs
    -- (the old version held one frame per record) with a single
    -- 'reverse' at the end.
    n = packSccCount pack
    go i acc
      | i >= n = return (Right (reverse acc))
      | otherwise = do
          r <- readSccRecord pack i
          case r of
            Left err -> return (Left err)
            Right rec -> go (i + 1) ((i, srHSem rec, srHMstg rec) : acc)

-- | The @CoreSemCache@\/@DeclSccAbiCasStore@ pack projection check: every
-- expected @(recordIdx, H_sem, H_mstg)@ triple must match the pack.
checkProjection
  :: [(Word32, B.ByteString, B.ByteString)]
  -> [(Word32, B.ByteString, B.ByteString)]
  -> Either PkgCasError ()
checkProjection expected actual =
  -- One simultaneous traversal: length agreement falls out of the
  -- joint walk instead of two extra 'length' passes plus 'zip'.
  go (sortBy (comparing (\(i, _, _) -> i)) expected) (sortBy (comparing (\(i, _, _) -> i)) actual)
  where
    go [] [] = Right ()
    go (_ : _) [] = Left (pkgCasCorrupt "projection" 0 0 "projection length mismatch")
    go [] (_ : _) = Left (pkgCasCorrupt "projection" 0 0 "projection length mismatch")
    go ((ei, ehSem, ehMstg) : restE) ((ai, ahSem, ahMstg) : restA) = do
      if ei /= ai
        then Left (pkgCasCorrupt "projection" 0 0 "record index mismatch")
        else Right ()
      if ehSem /= ahSem
        then Left (pkgCasCorrupt "projection" 0 0 "H_sem mismatch")
        else Right ()
      if ehMstg /= ahMstg
        then Left (pkgCasCorrupt "projection" 0 0 "H_mstg mismatch")
        else Right ()
      go restE restA

-- | Canonical code-epoch root: @sha256@ over the sorted @(H_mstg, epoch)@
-- pairs of every Section 5 atom. The sort keeps the root identical for
-- atom sets stored in any section order; packs without a CODE section
-- bind the empty root (@sha256@ of no bytes), which is always 32 bytes.
-- 'snapshotPkgCasIndex' pins this root so a substituted archive built by
-- a different toolchain epoch fails the phase-hook epoch check even when
-- every @(H_sem, H_mstg)@ triple still matches.
packEpochRoot :: Pack -> IO (Either PkgCasError B.ByteString)
packEpochRoot pack = case packCodeBase pack of
  Nothing -> return (Right (sha256 B.empty))
  Just _ -> go 0 []
  where
    n = packCodeCount pack
    -- Tail-recursive strict-order accumulation: one frame per atom would
    -- overflow the stack on large code sections; the pairs sort once at
    -- the end and the digest covers exactly the sorted bytes.
    go i acc
      | i >= n =
          return (Right (sha256 (mconcat [m <> e | (m, e) <- sortBy (comparing fst) acc])))
      | otherwise = do
          e <- readCodeEntry pack i
          case e of
            Left err -> return (Left err)
            Right entry -> go (i + 1) ((ceMstg entry, ceEpoch entry) : acc)

-- | Fail closed unless the pack's header target tuple
-- @(backend, bits, purity, reserved)@ at @0x6C@ equals the caller's
-- expected target: a pack built for another target must never be
-- reused under this target's epoch, however well-formed its bytes.
checkPackTarget
  :: (Word8, Word8, Word8, Word8) -> Pack -> Either PkgCasError ()
checkPackTarget expected pack
  | packTarget pack == expected = Right ()
  | otherwise =
      Left (pkgCasCorrupt "target" 0x6C 4
        ("target mismatch: want " ++ show expected ++ " got " ++ show (packTarget pack)))

-- | Fail closed unless the pack's header target tuple is among
-- @expected@: the set form of 'checkPackTarget' for a multi-target
-- bundle, where a pack may legitimately carry any one of the
-- bundle's targets but never a target outside the set. An empty
-- expected set refuses every pack.
checkPackTargetAmong
  :: [(Word8, Word8, Word8, Word8)] -> Pack -> Either PkgCasError ()
checkPackTargetAmong expected pack
  | packTarget pack `elem` expected = Right ()
  | otherwise =
      Left (pkgCasCorrupt "target" 0x6C 4
        ("target not among expected set: got " ++ show (packTarget pack)))

-- | Combined epoch root over a pack bundle: @sha256@ over the
-- @(target-tuple, epoch-root)@ pairs of every pack, sorted by
-- target tuple so the root is independent of bundle order. Binds
-- every pack's Section 5 code epoch (via 'packEpochRoot') and its
-- header target into one digest: substituting a pack from another
-- toolchain epoch or another target changes the root even when
-- each pack verifies alone. The empty bundle is refused.
packBundleEpochRoot :: [Pack] -> IO (Either PkgCasError B.ByteString)
packBundleEpochRoot [] =
  return (Left (pkgCasCorrupt "target" 0 0 "empty pack bundle (epoch root refused)"))
packBundleEpochRoot packs = do
  roots <- mapM packRootOf packs
  case sequence roots of
    Left err -> return (Left err)
    Right pairs ->
      return
        (Right (sha256 (B.concat [B.pack [a, b, c, d] <> root | ((a, b, c, d), root) <- sortBy (comparing fst) pairs])))
  where
    packRootOf pack = do
      rootE <- packEpochRoot pack
      return (case rootE of
        Left err -> Left err
        Right root -> Right (packTarget pack, root))

-- | Fail closed unless @bytes@ carry the canonical @.bmstg@ magic and
-- version (@BMSTG\\x03\\x00\\x00@): a truncated (shorter than the magic),
-- flipped-magic, or empty pipe sidecar is refused before any digest or
-- lint work, so a corrupt stream can never be served as a module.
checkBmstgMagic :: B.ByteString -> Either PkgCasError ()
checkBmstgMagic bytes
  | B.unpack (B.take 8 bytes) == [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00] = Right ()
  | otherwise =
      Left (pkgCasCorrupt "bmstg" 0 (fromIntegral (B.length bytes))
        "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)")

-- | Bind a pack to one @.bmstg@ stream: magic\/version must be canonical
-- and the pack interface hash must equal @sha256@ of the exact stream
-- bytes. This is the epoch\/target-bound re-entry check for pipe stages
-- (@ghc | ghc@): a stream from another epoch, another target pack, or a
-- flipped sidecar fails closed here, never decoding downstream.
verifyPackBmstg :: Pack -> B.ByteString -> Either PkgCasError ()
verifyPackBmstg pack bytes = do
  checkBmstgMagic bytes
  if packIface pack == sha256 bytes
    then Right ()
    else Left (pkgCasCorrupt "bmstg" 0 (fromIntegral (B.length bytes))
      "pack interface hash does not match bmstg stream")

-- | All values of one @\<field\> \<value\>@ line kind in a CAS
-- @.meta@ commit marker, in file order.
casMetaValues :: String -> String -> [String]
casMetaValues field content = go (lines content)
  where
    go [] = []
    go (line : rest) = case break (== ' ') line of
      (k, ' ' : v) | k == field -> v : go rest
      _ -> go rest

-- | Fail closed unless the @.meta@ DAG binding matches the caller's
-- freshly derived epoch: exactly one @dagkey@ line equal to the
-- expected effective key hex, and the multiset of @depkey@ lines
-- equal to the expected effective dependency key hexes (order-free).
-- A tampered, truncated, duplicated, or pre-DAG (binding-less) marker
-- is refused, so a sidecar edited on disk can never resurrect a
-- stale-epoch entry under a current key.
checkCasMetaDag :: String -> String -> [String] -> Either PkgCasError ()
checkCasMetaDag metaText wantKey wantDeps
  -- Strict INV-COMP-008 expected-key shape: a non-hex or short
  -- expectation can never be a real derived key, and comparing
  -- against it would only ever manufacture refusals (or, for an
  -- empty expectation, alias the empty marker value). Refuse the
  -- expectation itself, before any marker bytes are trusted.
  -- See Note [PkgCas Strict SHA-256 Key Components] in PkgCasFormat.
  | not (isSha256HexDigest wantKey) || not (all isSha256HexDigest wantDeps) =
      Left (pkgCasCorrupt "cas-meta" 0 0 "expected key is not a 64-char SHA-256 hex digest")
  | casMetaValues "dagkey" metaText /= [wantKey] =
      Left (pkgCasCorrupt "cas-meta" 0 0 "dagkey binding mismatch")
  | sortBy compare (casMetaValues "depkey" metaText) /= sortBy compare wantDeps =
      Left (pkgCasCorrupt "cas-meta" 0 0 "depkey binding mismatch")
  | otherwise = Right ()

-- ------------------------------------------------------------ key profile

-- | Cross-host key profile (INV-COMP-008): canonical target triple
-- (@arch-os-environment@, e.g. @aarch64-apple-darwin@), RTS ABI
-- identity, and optimization level (0..3). Every @.pkg-cas@ store
-- key must cryptographically bind all three, so an entry built for
-- another triple, ABI, or opt level derives a different (missing)
-- key and can never be served cross-host or cross-profile.
data CasKeyProfile = CasKeyProfile
  { ckpTriple :: !String
  , ckpRtsAbi :: !String
  , ckpOptLevel :: !Word8
  } deriving (Eq, Show)

-- | Fail-closed profile shape: both identities non-empty and the
-- optimization level in the supported 0..3 range.
validCasKeyProfile :: CasKeyProfile -> Bool
validCasKeyProfile p =
  not (null (ckpTriple p)) && not (null (ckpRtsAbi p)) && ckpOptLevel p <= 3

profileLenPrefixed :: B.ByteString -> B.ByteString
profileLenPrefixed bs =
  BL.toStrict (BB.toLazyByteString (putU64le (fromIntegral (B.length bs)) <> BB.byteString bs))

-- | Domain-separated SHA-256 of a target triple string.
casTripleHash :: String -> B.ByteString
casTripleHash s = sha256 (utf8Encode "target-triple/" `B.append` profileLenPrefixed (utf8Encode s))

-- | Domain-separated SHA-256 of an RTS ABI identity string.
casRtsAbiHash :: String -> B.ByteString
casRtsAbiHash s = sha256 (utf8Encode "rts-abi/" `B.append` profileLenPrefixed (utf8Encode s))

-- | The cryptographic profile digest bound into every store key:
-- SHA-256 over the len-prefixed triple hash, the len-prefixed RTS
-- ABI hash, the single optimization-level byte, and the explicit
-- @ghc-jvm-link@ v3 format tag and schema version. Distinct
-- triples, ABIs, or levels always derive distinct digests, and
-- every pre-v3 profile digest derives a different (missing) key.
casKeyProfileHash :: CasKeyProfile -> B.ByteString
casKeyProfileHash p =
  sha256
    ( utf8Encode "pkg-cas-profile/2"
        `B.append` profileLenPrefixed (casTripleHash (ckpTriple p))
        `B.append` profileLenPrefixed (casRtsAbiHash (ckpRtsAbi p))
        `B.append` B.pack [ckpOptLevel p]
        `B.append` profileLenPrefixed pkgCasLinkFormatTag
        `B.append` BL.toStrict (BB.toLazyByteString (putU32le pkgCasLinkSchemaVersion))
    )

-- | Fail closed unless the @.meta@ marker carries exactly one
-- @triple@, one @rtsabi@, and one @optlevel@ line equal to the
-- expected profile hashes\/level. A marker from another profile
-- (or a pre-profile marker with the lines missing) is refused, so
-- a sidecar edit can never resurrect a stale-profile entry.
checkCasMetaProfile :: String -> B.ByteString -> B.ByteString -> Word8 -> Either PkgCasError ()
checkCasMetaProfile metaText tripleHash rtsAbiHash optLevel
  -- Strict INV-COMP-008 expected-profile shape: the expected
  -- triple/RTS-ABI digests must be bound 32-byte SHA-256 values
  -- and the opt level in 0..3. A short or zero expectation would
  -- compare against a marker line no honest store wrote, and an
  -- out-of-range level would accept a forged marker verbatim.
  -- See Note [PkgCas Strict SHA-256 Key Components] in PkgCasFormat.
  | not (isBoundEpochDigest tripleHash) || not (isBoundEpochDigest rtsAbiHash) || optLevel > 3 =
      Left (pkgCasCorrupt "cas-meta" 0 0 "expected profile is not bound 32-byte SHA-256 digests with opt level 0..3")
  | casMetaValues "triple" metaText /= [toHexLower tripleHash] =
      Left (pkgCasCorrupt "cas-meta" 0 0 "triple binding mismatch")
  | casMetaValues "rtsabi" metaText /= [toHexLower rtsAbiHash] =
      Left (pkgCasCorrupt "cas-meta" 0 0 "rtsabi binding mismatch")
  | casMetaValues "optlevel" metaText /= [show optLevel] =
      Left (pkgCasCorrupt "cas-meta" 0 0 "optlevel binding mismatch")
  | otherwise = Right ()

-- | Refuse a pack whose TOC index disagrees with itself: duplicate
-- section tags (the 'packSections' map would silently keep the last
-- row), an empty unit-id, or a unit-id\/section map that lost the UNIT
-- row. Open-built packs already satisfy this; the check guards
-- hand-assembled or corrupted records entering stacked resolution.
-- See Note [PkgCas Stacked Package-DB Shadowing] in PkgCasUnitLoader.
checkPackTocIndex :: Pack -> Either PkgCasError ()
checkPackTocIndex pk = do
  if B.null (packUnitId pk)
    then Left (pkgCasCorrupt "stacked" 0 0 "empty unitId index")
    else Right ()
  case firstDuplicate (map teTag (packToc pk)) of
    Just tg -> Left (pkgCasCorrupt "stacked" 0 0 ("duplicate TOC section tag: " ++ show tg))
    Nothing -> Right ()
  case Map.lookup tagUNIT (packSections pk) of
    Just _ -> Right ()
    Nothing -> Left (pkgCasCorrupt "stacked" 0 0 "missing UNIT section index")

-- | Resolve a stack of package-DB layers (head = topmost) over
-- file-backed packs: the highest layer carrying a unit-id wins, lower
-- copies are shadowed. Duplicates within one layer and corrupt TOC
-- indices refuse. Winners are returned sorted by unit-id bytes, a pure
-- function of the layer set. Mirrors 'PkgCasUnitLoader.resolveStackedUnitPacks'.
-- See Note [PkgCas Stacked Package-DB Shadowing] in PkgCasUnitLoader.
resolveStackedPacks :: [[Pack]] -> Either PkgCasError [Pack]
resolveStackedPacks layers = do
  mapM_ checkLayer layers
  Right (sortBy (comparing packUnitId) (winners layers))
  where
    checkLayer layer = do
      mapM_ checkPackTocIndex layer
      case firstDuplicate (map packUnitId layer) of
        Just uid -> Left (pkgCasCorrupt "stacked" 0 0 ("duplicate unit in layer: " ++ show uid))
        Nothing -> Right ()
    winners = go []
    go _ [] = []
    go seen (layer : rest) =
      let fresh = [pk | pk <- layer, packUnitId pk `notElem` seen]
       in fresh ++ go (seen ++ map packUnitId fresh) rest

-- | Full pack verification (@--verify-pack-full@): every section SHA-256,
-- every record, every index self-probe, every blob hash. This is the only
-- point that pays @O(arena)@.
verifyPackFull :: Pack -> IO (Either PkgCasError VerifyReport)
verifyPackFull pack = guardPkgCas (verifyPackFullInner pack)

verifyPackFullInner :: Pack -> IO (Either PkgCasError VerifyReport)
verifyPackFullInner pack = do
  secE <- mapM (verifySectionSha pack) (packToc pack)
  case sequence secE of
    Left err -> return (Left err)
    Right _ -> do
      tabE <- verifyIndexSelf pack
      case tabE of
        Left err -> return (Left err)
        Right symCount -> do
          sccE <- verifyAllSccs pack
          case sccE of
            Left err -> return (Left err)
            Right sccCount -> do
              cohE <- verifyCohMembers pack
              case cohE of
                Left err -> return (Left err)
                Right bucketCount -> do
                  codeE <- verifyAllCode pack
                  case codeE of
                    Left err -> return (Left err)
                    Right codeCount ->
                      return
                        (Right (VerifyReport (length (packToc pack)) symCount sccCount bucketCount codeCount))

-- | Verify one section's SHA-256 over its exact stored bytes.
verifySectionSha :: Pack -> TocEntry -> IO (Either PkgCasError ())
verifySectionSha pack e = do
  bodyE <- packSlice pack (teOff e) (teLen e)
  case bodyE of
    Left err -> return (Left err)
    Right body ->
      if sha256 body /= teSha e
        then return (Left (pkgCasCorrupt "verify" (teOff e) (teLen e) "section digest mismatch"))
        else return (Right ())

-- | Re-probe every filled slot (self-consistency) plus one provably-absent
-- key (probe-bound proof: it must terminate at EMPTY within @capacity@).
verifyIndexSelf :: Pack -> IO (Either PkgCasError Int)
verifyIndexSelf pack = do
  let cap = iiCap (packIndex pack)
  selfE <- mapM verifySlot (upto cap)
  case sequence selfE of
    Left err -> return (Left err)
    Right hits -> do
      absentE <- verifyAbsent pack
      case absentE of
        Left err -> return (Left err)
        Right () -> return (Right (length [() | Just _ <- hits]))
  where
    verifySlot slot = do
      h <- readH2 pack slot
      case h of
        Left err -> return (Left err)
        Right ctl
          | ctl == ctrlEmpty -> return (Right Nothing)
          | ctl == ctrlDeleted -> return (Right Nothing)
          | otherwise -> do
              s <- readSlot pack slot
              case s of
                Left err -> return (Left err)
                Right (mi, oi, ri, nsCode) -> do
                  occE <- strSlice pack oi
                  modE <- moduleName pack mi
                  case (occE, modE) of
                    (Right occB, Right modB) ->
                      case nsTagFromCode nsCode of
                        Nothing ->
                          return (Left (pkgCasCorrupt "TAB" 0 0 "bad slot name-space"))
                        Just ns -> do
                          pr <- probe pack mi oi ns modB occB
                          case pr of
                            Left err -> return (Left err)
                            Right Nothing ->
                              return (Left (pkgCasCorrupt "TAB" 0 0 "slot unreachable"))
                            Right (Just (found, _)) ->
                              if found /= slot
                                then return (Left (pkgCasCorrupt "TAB" 0 0 "slot probe mismatch"))
                                else checkTarget mi ri nsCode
                    (Left err, _) -> return (Left err)
                    (_, Left err) -> return (Left err)
    -- A symbol slot must name a live record; a module slot may name
    -- 0xFFFFFFFF only for an empty module.
    checkTarget mi ri nsCode
      | ri == 0xFFFFFFFF =
          if nsCode == nsCodeModule && moduleEmpty mi
            then return (Right (Just ()))
            else return (Left (pkgCasCorrupt "TAB" 0 0 "dangling slot index"))
      | ri >= packSccCount pack =
          return (Left (pkgCasCorrupt "TAB" 0 0 "slot record out of range"))
      | otherwise = return (Right (Just ()))
    -- Single index walk: the old version traversed the module list
    -- twice ('length' plus 'listAt') per module slot.
    moduleEmpty mi = walk (packMods pack) (fromIntegral mi)
      where
        walk :: [ModInfo] -> Int -> Bool
        walk [] _ = False
        walk (m : _) 0 = miNSccs m == 0
        walk (_ : ms) k = walk ms (k - 1)

-- | Probe a provably-absent key: the occurrence cannot name any interned
-- string, so the probe must end at EMPTY within the capacity bound.
verifyAbsent :: Pack -> IO (Either PkgCasError ())
verifyAbsent pack = derive 0
  where
    -- At most this many distinct probe candidates: each probe is itself
    -- capacity-bounded, so the whole derivation is bounded and the
    -- probe-bound proof always runs instead of skipping on a
    -- pathologically present first candidate.
    maxAbsentAttempts :: Int
    maxAbsentAttempts = 64
    derive n
      | n > maxAbsentAttempts =
          return (Left (pkgCasCorrupt "TAB" 0 0 "no absent probe within bound"))
      | otherwise = do
          let probeOcc =
                utf8Encode
                  ( ".absent-probe." ++ show n ++ "."
                      ++ concat (map show [0 .. 63 :: Int])
                  )
          case Map.lookup probeOcc (packStrIndex pack) of
            -- Pathologically present: derive a fresh candidate within bound.
            Just _ -> derive (n + 1)
            Nothing -> do
              pr <- probe pack 0 0 NsValue (packUnitId pack) probeOcc
              case pr of
                Left err -> return (Left err)
                Right _ -> return (Right ())

-- | Verify every Section 4 record: codes, slice containment, @H_sig@,
-- unfolding fuel, doc bounds.
verifyAllSccs :: Pack -> IO (Either PkgCasError Int)
verifyAllSccs pack = go 0
  where
    n = packSccCount pack
    -- Hoisted out of the per-record check: the old version paid one
    -- 'length' traversal of the DOCS table per record.
    docCount = length (packDocs pack)
    go i
      | i >= n = return (Right (fromIntegral n))
      | otherwise = do
          r <- readSccRecord pack i
          case r of
            Left err -> return (Left err)
            Right rec -> do
              v <- verifyOne rec
              case v of
                Left err -> return (Left err)
                Right () -> go (i + 1)
    verifyOne rec = do
      let kind = fromIntegral (srKindVis rec .&. 0xFF) :: Word8
          vis = fromIntegral ((srKindVis rec `shiftR` 8) .&. 0xFF) :: Word8
      if kind < kindValue || kind > kindRule
        then return (Left (pkgCasCorrupt "SCC" 0 0 "bad record kind"))
        else
          if vis < visExported || vis > visInstanceOnly
            then return (Left (pkgCasCorrupt "SCC" 0 0 "bad record visibility"))
            else do
              tb <- readTypeBlob pack rec
              case tb of
                Left err -> return (Left err)
                Right _ -> do
                  un <- readUnfolding pack rec
                  case un of
                    Left err -> return (Left err)
                    Right _ ->
                      if srDoc rec /= 0xFFFFFFFF
                        && toInteger (srDoc rec) >= toInteger docCount
                        then return (Left (pkgCasCorrupt "SCC" 0 0 "doc index out of range"))
                        else return (Right ())

-- | Verify coherence member runs (sorted, in range) — buckets validated
-- structurally at open; this pass re-checks range under the full report.
--
-- Members are indexed once: the old version re-dropped the member
-- prefix per bucket, which is quadratic in the bucket count.
verifyCohMembers :: Pack -> IO (Either PkgCasError Int)
verifyCohMembers pack = do
  let members = packMembers pack
      indexed :: Map Integer Word32
      indexed = Map.fromList (zip [0 ..] members)
      -- Every bucket run position must resolve to a live record: a missing
      -- entry is a truncated table and an out-of-range entry is corrupt.
      -- Either fails closed; neither is ever skipped.
      checkBucket b =
        mapM_ checkPos [toInteger (biFirst b) .. toInteger (biFirst b) + toInteger (biCount b) - 1]
        where
          checkPos k = case Map.lookup k indexed of
            Nothing ->
              Left (pkgCasCorrupt "COH" 0 0 "member run references missing entry")
            Just m
              | m >= packSccCount pack ->
                  Left (pkgCasCorrupt "COH" 0 0 "member out of range")
              | otherwise -> Right ()
  case mapM_ checkBucket (packBuckets pack) of
    Left err -> return (Left err)
    Right () -> return (Right (length (packBuckets pack)))

-- | Verify every Section 5 atom: payload containment, reloc bounds\/kinds.
verifyAllCode :: Pack -> IO (Either PkgCasError Int)
verifyAllCode pack = case packCodeBase pack of
  Nothing -> return (Right 0)
  Just _ -> go 0
  where
    n = packCodeCount pack
    go i
      | i >= n = return (Right (fromIntegral n))
      | otherwise = do
          e <- readCodeEntry pack i
          case e of
            Left err -> return (Left err)
            Right entry -> do
              both <- readCodeBytes pack entry
              case both of
                Left err -> return (Left err)
                Right _ -> do
                  relE <- verifyRelocs entry
                  case relE of
                    Left err -> return (Left err)
                    Right () -> go (i + 1)
    verifyRelocs entry = do
      raw <-
        packSlice pack (ceRelocOff entry) (fromIntegral (ceRelocCount entry) * relocEntrySize)
      case raw of
        Left err -> return (Left err)
        Right bytes ->
          return $ do
            mapM_
              ( \j -> do
                  let base = fromIntegral j * 16
                  off <- getU32le bytes base
                  let kind = B.index bytes (fromIntegral base + 4)
                  tgt <- getU32le bytes (base + 8)
                  if kind < 1 || kind > 6
                    then Left (pkgCasCorrupt "CODE.reloc" (ceRelocOff entry) 0 "bad reloc kind")
                    else Right ()
                  if tgt >= packCodeCount pack
                    then Left (pkgCasCorrupt "CODE.reloc" (ceRelocOff entry) 0 "reloc target out of range")
                    else Right ()
                  let width = if kind == 6 then 8 else 4
                  if toInteger off + width > toInteger (ceCodeLen entry)
                    then Left (pkgCasCorrupt "CODE.reloc" (ceRelocOff entry) 0 "reloc past end of code")
                    else Right ()
              )
              (upto (ceRelocCount entry))
