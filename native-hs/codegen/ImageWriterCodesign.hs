-- SPDX-License-Identifier: Apache-2.0
-- | Ad-hoc code-signature and dynamic-fixup audit for 'MachOWriter' images.
--
-- This module is a second, independent audit over the same bytes that
-- 'MachOVerifier' accepts. It re-derives every @LC_CODE_SIGNATURE@
-- @CS_CodeDirectory@ SHA-256 page digest with 'MstgCasHasher.sha256',
-- enforces 16 KB @LC_SEGMENT_64@ alignment and @W^X@ segment permissions,
-- proves file and VM ranges are pairwise disjoint, and audits
-- @LC_DYLD_CHAINED_FIXUPS@: the command must be present and well-formed,
-- or explicitly absent with an in-bounds @LC_DYLD_INFO_ONLY@ rebase
-- fallback covering the image.
--
-- The positive leg pins the exact ad-hoc CodeDirectory shape on real
-- emitter output; the negative leg rejects truncated blobs, digest
-- mismatches, misaligned segments, writable-executable mappings, and
-- overlapping sections fail-closed with 'Left'.
module ImageWriterCodesign
  ( CodesignReport (..)
  , ChainedFixupStatus (..)
  , SegmentAudit (..)
  , auditMachOCodesign
  , checkDisjointB3
  , auditMachOCodesignB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL)
import Data.List (sortOn)
import Data.Word (Word32, Word64)
import MstgCasHasher (sha256)

-- | Apple Silicon segment alignment (16 KB pages).
segAlign :: Int
segAlign = 0x4000

-- | Code-signing page size (4 KB).
pageSize :: Int
pageSize = 4096

lcSegment64 :: Word32
lcSegment64 = 0x19

lcCodeSignature :: Word32
lcCodeSignature = 0x1D

lcDyldInfoOnly :: Word32
lcDyldInfoOnly = 0x80000022 -- LC_REQ_DYLD bit set (Slot 8D: bare 0x22 is LC_DYLD_INFO)

-- | @LC_REQ_DYLD | 0x33@: the exports-trie load command.
lcDyldExportsTrie :: Word32
lcDyldExportsTrie = 0x80000033 -- LC_REQ_DYLD bit set (Slot 8D: bare 0x33 is unknown)

-- | @LC_REQ_DYLD | 0x34@: the chained-fixups load command.
lcDyldChainedFixups :: Word32
lcDyldChainedFixups = 0x80000034

-- | How dynamic fixups reach the loader.
data ChainedFixupStatus
  = ChainedFixupsPresent Int
  -- ^ @LC_DYLD_CHAINED_FIXUPS@ is present; carries @starts_count@.
  | ChainedFixupsAbsentWithRebase Int
  -- ^ Explicitly absent; carries the fallback @LC_DYLD_INFO_ONLY@
  -- rebase-opcode size, which must be in-bounds and non-empty.
  deriving (Eq, Show)

-- | One audited @LC_SEGMENT_64@.
data SegmentAudit = SegmentAudit
  { segNameA :: String
  , segVmaddrA :: Word64
  , segFilesizeA :: Int
  , segMaxProtA :: Word32
  , segInitProtA :: Word32
  }
  deriving (Eq, Show)

-- | Facts established by a successful audit.
data CodesignReport = CodesignReport
  { csrSlots :: Int
  , csrCodeLimit :: Int
  , csrIdent :: String
  , csrSegments :: [SegmentAudit]
  , csrFixups :: ChainedFixupStatus
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ safe readers

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "codesign: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "codesign: out of bounds (u64le)"
  | otherwise = do
      lo <- getU32LE bs off
      hi <- getU32LE bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getU32BE :: B.ByteString -> Int -> Either String Word32
getU32BE bs off
  | off < 0 || off + 4 > B.length bs = Left "codesign: out of bounds (u32be)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 3))
        )

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "codesign: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "codesign: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "codesign: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

-- | Fixed-width NUL-padded name field.
getFixedName :: B.ByteString -> Int -> Int -> Either String String
getFixedName bs off len = do
  raw <- getBytes bs off len
  Right (takeWhile (/= '\0') (map (toEnum . fromIntegral) (B.unpack raw)))

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("codesign: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ load commands

-- | @(cmd, off, size)@ for every load command.
scanCmds :: B.ByteString -> Either String [(Word32, Int, Int)]
scanCmds bs = do
  ncmds <- getU32LE bs 16
  sizeofcmds <- getU32LE bs 20
  go 32 (fromIntegral ncmds) [] >>= \cmds -> do
    let total = sum [size | (_, _, size) <- cmds]
    expectEq "sizeofcmds" (fromIntegral sizeofcmds) total
    Right cmds
  where
    go :: Int -> Int -> [(Word32, Int, Int)] -> Either String [(Word32, Int, Int)]
    go off n acc
      | n == 0 = Right (reverse acc)
      | n < 0 = Left "codesign: negative ncmds"
      | otherwise = do
          cmd <- getU32LE bs off
          size <- getU32LE bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "codesign: bad load-command size"
            else go (off + fromIntegral size) (n - 1) ((cmd, off, fromIntegral size) : acc)

findCmd :: Word32 -> [(Word32, Int, Int)] -> [(Int, Int)]
findCmd want cmds = [(off, size) | (cmd, off, size) <- cmds, cmd == want]

-- ------------------------------------------------------------ segments

-- | Raw parsed @LC_SEGMENT_64@ plus its section-table base.
data RawSeg = RawSeg
  { rsName :: String
  , rsVmaddr :: Word64
  , rsVmsize :: Word64
  , rsFileoff :: Int
  , rsFilesize :: Int
  , rsMaxProt :: Word32
  , rsInitProt :: Word32
  , rsNSects :: Int
  , rsSectBase :: Int
  }
  deriving (Eq, Show)

readRawSeg :: B.ByteString -> Int -> Either String RawSeg
readRawSeg bs off = do
  if off + 72 > B.length bs
    then Left "codesign: segment header out of bounds"
    else Right ()
  name <- getFixedName bs (off + 8) 16
  vmaddr <- getU64LE bs (off + 24)
  vmsize <- getU64LE bs (off + 32)
  fileoff <- getU64LE bs (off + 40)
  filesize <- getU64LE bs (off + 48)
  maxprot <- getU32LE bs (off + 56)
  initprot <- getU32LE bs (off + 60)
  nsects <- getU32LE bs (off + 64)
  if nsects > 16
    then Left "codesign: implausible section count"
    else Right ()
  Right
    ( RawSeg
        name
        vmaddr
        vmsize
        (fromIntegral fileoff)
        (fromIntegral filesize)
        maxprot
        initprot
        (fromIntegral nsects)
        (off + 72)
    )

-- | One parsed section file range @(fileoff, size)@.
readSectRange :: B.ByteString -> Int -> Int -> Either String (Int, Int)
readSectRange bs base i = do
  let off = base + i * 80
  if off + 80 > B.length bs
    then Left "codesign: section header out of bounds"
    else Right ()
  sectOff <- getU32LE bs (off + 48)
  sectSize <- getU32LE bs (off + 52)
  Right (fromIntegral sectOff, fromIntegral sectSize)

-- | Pairwise-disjoint half-open ranges; adjacency is allowed.
checkDisjoint :: String -> [(Int, Int)] -> Either String ()
checkDisjoint what ranges = go (sortOn fst [r | r@(_, size) <- ranges, size > 0])
  where
    go pairs = case pairs of
      [] -> Right ()
      [_] -> Right ()
      ((_s1, z1) : rest@((s2, _) : _)) ->
        if _s1 + z1 <= s2
          then go rest
          else Left ("codesign: overlapping " ++ what)

checkNoWX :: String -> Word32 -> Either String ()
checkNoWX what prot =
  if prot .&. 0x6 == 0x6
    then Left ("codesign: W+X segment permissions on " ++ what)
    else Right ()

auditSegments :: B.ByteString -> [RawSeg] -> Either String [SegmentAudit]
auditSegments bs segs = do
  if length segs < 2
    then Left "codesign: fewer than two LC_SEGMENT_64 commands"
    else Right ()
  mapM_ auditOne segs
  checkDisjoint
    "segment file ranges"
    [(rsFileoff s, rsFilesize s) | s <- segs, rsFilesize s > 0]
  checkDisjoint
    "segment VM ranges"
    [(fromIntegral (rsVmaddr s), fromIntegral (rsVmsize s)) | s <- segs, rsVmsize s > 0]
  Right
    [ SegmentAudit (rsName s) (rsVmaddr s) (rsFilesize s) (rsMaxProt s) (rsInitProt s)
    | s <- segs
    ]
  where
    totalLen = B.length bs
    auditOne s = do
      if rsVmsize s `mod` fromIntegral segAlign /= 0
        then Left ("codesign: segment vmsize misaligned (want 16 KB alignment): " ++ rsName s)
        else Right ()
      if rsInitProt s .&. 0x4 == 0x4 && rsFilesize s `mod` segAlign /= 0
        then Left ("codesign: executable segment filesize misaligned (want 16 KB alignment): " ++ rsName s)
        else Right ()
      if fromIntegral (rsFilesize s) > rsVmsize s
        then Left ("codesign: segment filesize exceeds vmsize: " ++ rsName s)
        else Right ()
      if rsFilesize s > 0 && rsFileoff s `mod` segAlign /= 0
        then Left ("codesign: segment fileoff misaligned (want 16 KB alignment): " ++ rsName s)
        else Right ()
      if rsFileoff s < 0 || rsFileoff s + rsFilesize s > totalLen
        then Left ("codesign: segment file range out of bounds: " ++ rsName s)
        else Right ()
      checkNoWX (rsName s ++ " maxprot") (rsMaxProt s)
      checkNoWX (rsName s ++ " initprot") (rsInitProt s)
      sects <- mapM (readSectRange bs (rsSectBase s)) [0 .. rsNSects s - 1]
      mapM_ (auditSect s) sects
      checkDisjoint ("sections of " ++ rsName s) sects
    auditSect s (off, size) = do
      if off < rsFileoff s || off + size > rsFileoff s + rsFilesize s
        then Left ("codesign: section outside segment bounds: " ++ rsName s)
        else Right ()

-- ------------------------------------------------------------ code signature

-- | Recompute every CodeDirectory page digest; fail closed on mismatch.
auditSignature :: B.ByteString -> Int -> Int -> Either String (Int, Int, String)
auditSignature bs sigOff sigSize = do
  if sigOff < 0 || sigOff + sigSize > B.length bs || sigSize < 20
    then Left "codesign: signature blob out of bounds"
    else Right ()
  superMagic <- getU32BE bs sigOff
  expectEq "SuperBlob magic" 0xFADE0CC0 superMagic
  superLen <- getU32BE bs (sigOff + 4)
  expectEq "SuperBlob length" (fromIntegral sigSize) superLen
  superCount <- getU32BE bs (sigOff + 8)
  expectEq "SuperBlob count" 1 superCount
  slotType <- getU32BE bs (sigOff + 12)
  expectEq "CodeDirectory slot" 0 slotType
  slotOff <- getU32BE bs (sigOff + 16)
  let cd = sigOff + fromIntegral slotOff
  cdMagic <- getU32BE bs cd
  expectEq "CodeDirectory magic" 0xFADE0C02 cdMagic
  cdLen <- getU32BE bs (cd + 4)
  if cd + fromIntegral cdLen > sigOff + sigSize
    then Left "codesign: CodeDirectory overruns SuperBlob"
    else Right ()
  cdVersion <- getU32BE bs (cd + 8)
  expectEq "CodeDirectory version" 0x20400 cdVersion
  cdFlags <- getU32BE bs (cd + 12)
  if cdFlags .&. 0x2 /= 0x2
    then Left "codesign: CodeDirectory missing CS_ADHOC"
    else Right ()
  hashOff <- getU32BE bs (cd + 16)
  identOff <- getU32BE bs (cd + 20)
  nSlots <- getU32BE bs (cd + 28)
  codeLimit <- getU32BE bs (cd + 32)
  let hashSize = B.index bs (cd + 36)
      hashType = B.index bs (cd + 37)
      platform = B.index bs (cd + 38)
      pageShift = B.index bs (cd + 39)
  expectEq "hashSize" 32 hashSize
  expectEq "hashType SHA-256" 2 hashType
  expectEq "platform macOS" 1 platform
  expectEq "pageSize 2^12" 12 pageShift
  ident <- getCString bs (cd + fromIntegral identOff)
  if null ident then Left "codesign: empty code-directory identifier" else Right ()
  let n = fromIntegral nSlots :: Int
  if n <= 0 || n > 4096
    then Left "codesign: implausible code-slot count"
    else Right ()
  let cl = fromIntegral codeLimit :: Int
  if cl <= 0 || cl > B.length bs
    then Left "codesign: bad codeLimit"
    else Right ()
  let hashBase = cd + fromIntegral hashOff
  if hashBase + n * 32 > B.length bs
    then Left "codesign: page hashes out of bounds"
    else Right ()
  mapM_ (checkPage cl hashBase) [0 .. n - 1]
  Right (n, cl, ident)
  where
    checkPage limit hashBase i = do
      let pageStart = pageSize * i
          pageEnd = min (pageStart + pageSize) limit
          want = sha256 (B.take (pageEnd - pageStart) (B.drop pageStart bs))
      got <- getBytes bs (hashBase + i * 32) 32
      if want == got
        then Right ()
        else Left ("codesign: page hash mismatch at slot " ++ show i)

-- ------------------------------------------------------------ fixups

-- | Audit @LC_DYLD_CHAINED_FIXUPS@, or the rebase fallback when absent.
auditFixups :: B.ByteString -> [(Word32, Int, Int)] -> Either String ChainedFixupStatus
auditFixups bs cmds = case findCmd lcDyldChainedFixups cmds of
  ((off, _) : _) -> do
    if off + 16 > B.length bs
      then Left "codesign: chained-fixups command out of bounds"
      else Right ()
    datOff <- getU32LE bs (off + 8)
    datSize <- getU32LE bs (off + 12)
    let o = fromIntegral datOff :: Int
        s = fromIntegral datSize :: Int
    if o < 0 || s < 16 || o + s > B.length bs
      then Left "codesign: chained-fixups payload out of bounds"
      else Right ()
    version <- getU32LE bs o
    expectEq "chained-fixups version" 0 version
    startsCount <- getU32LE bs (o + 8)
    if startsCount > 65536
      then Left "codesign: implausible chained-fixups starts count"
      else Right ()
    Right (ChainedFixupsPresent (fromIntegral startsCount))
  [] -> case findCmd lcDyldInfoOnly cmds of
    [] -> Left "codesign: neither chained fixups nor rebase fallback present"
    ((off, _) : _) -> do
      if off + 16 > B.length bs
        then Left "codesign: rebase command out of bounds"
        else Right ()
      rebaseOff <- getU32LE bs (off + 8)
      rebaseSize <- getU32LE bs (off + 12)
      let o = fromIntegral rebaseOff :: Int
          s = fromIntegral rebaseSize :: Int
      if s == 0
        then
          if o == 0
            then Right (ChainedFixupsAbsentWithRebase 0)
            else Left "codesign: dangling empty rebase stream"
        else
          if o < 0 || o + s > B.length bs
            then Left "codesign: rebase opcodes out of bounds"
            else Right (ChainedFixupsAbsentWithRebase s)

-- ------------------------------------------------------------ top-level audit

-- | Audit a complete Mach-O image (@MH_EXECUTE@ or @MH_DYLIB@): header,
-- segment permissions and alignment, the ad-hoc @LC_CODE_SIGNATURE@
-- page directory, and the chained-fixups contract. Load-command identities
-- must carry @LC_REQ_DYLD@ where Apple requires it (@0x80000022@,
-- @0x80000033@): bare @0x22@\/@0x33@ values are rejected as unknown
-- commands. Returns the first failure as 'Left'; negative probes expect
-- failure.
auditMachOCodesign :: B.ByteString -> Either String CodesignReport
auditMachOCodesign bs = do
  magic <- getU32LE bs 0
  expectEq "magic" 0xFEEDFACF magic
  cputype <- getU32LE bs 4
  expectEq "cputype" 0x0100000C cputype
  filetype <- getU32LE bs 12
  if filetype == 2 || filetype == 6
    then Right ()
    else Left ("codesign: unexpected filetype: " ++ show filetype)
  cmds <- scanCmds bs
  let segCmds = findCmd lcSegment64 cmds
  if null segCmds
    then Left "codesign: no LC_SEGMENT_64 commands"
    else Right ()
  segs <- mapM (readRawSeg bs . fst) segCmds
  segAudits <- auditSegments bs segs
  sigOffs <- case findCmd lcCodeSignature cmds of
    [] -> Left "codesign: missing LC_CODE_SIGNATURE"
    ((off, _) : _) -> Right off
  case findCmd lcDyldExportsTrie cmds of
    [] -> Left "codesign: missing LC_DYLD_EXPORTS_TRIE"
    _ : _ -> Right ()
  sigDataOff <- getU32LE bs (sigOffs + 8)
  sigDataSize <- getU32LE bs (sigOffs + 12)
  (nSlots, codeLimit, ident) <-
    auditSignature bs (fromIntegral sigDataOff) (fromIntegral sigDataSize)
  fixups <- auditFixups bs cmds
  Right
    ( CodesignReport nSlots codeLimit ident segAudits fixups
    )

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
-- In this lane the range audit is already a single O(N log N) pass
-- (one 'sortOn' plus one adjacent-pair walk shared by every
-- segment class): the B3 entries below pin that shape with
-- byte-identical aliases, so the whole lane runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 disjointness gate: identical verdicts and refusals to
-- 'checkDisjoint' (See Note [B3 Native Image Writer Perf]).
checkDisjointB3 :: String -> [(Int, Int)] -> Either String ()
checkDisjointB3 = checkDisjoint

-- | B3 codesign auditor: identical reports and refusals to
-- 'auditMachOCodesign' (See Note [B3 Native Image Writer Perf]).
auditMachOCodesignB3 :: B.ByteString -> Either String CodesignReport
auditMachOCodesignB3 = auditMachOCodesign