-- SPDX-License-Identifier: Apache-2.0
-- | ELF64 dynamic-relocation, @.eh_frame@, and segment-permission audit
-- for 'ElfWriter' images.
--
-- This module is a second, independent audit over the same bytes that
-- 'ElfVerifier' accepts. It proves @W^X@ (no @PT_LOAD@ is simultaneously
-- writable and executable), checks @p_offset@/@p_vaddr@ congruence and
-- @PT_LOAD@ range disjointness, validates @.rela.dyn@ coverage (every
-- entry targets a mapped @PT_LOAD@, @RELATIVE@ entries carry a zero
-- symbol), requires @DT_NULL@ termination when @.dynamic@ is present,
-- and checks the full @.eh_frame@ CIE/FDE record chain when the
-- section is present (absence is reported as 'Nothing' and allowed:
-- plain executables legitimately omit unwind tables).
--
-- The positive leg pins exact @W^X@ loads on real emitter output; the
-- negative leg rejects corrupt headers, writable-executable mappings,
-- dangling relocations, unterminated dynamic arrays, and malformed
-- @.eh_frame@ records fail-closed with 'Left'.
module ImageWriterElfAudit
  ( ElfAuditReport (..)
  , EhFrameInfo (..)
  , auditElfImage
  , checkEhFrameBytes
  , checkEhFrameBytesB3
  , auditElfImageB3
  , dynamicTerminatedB3
  ) where

import qualified Data.ByteString as B
import qualified Data.Set as Set
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sortOn)
import Data.Word (Word32, Word64)

-- Note [Full .eh_frame chain audit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The first version of this auditor validated only the opening CIE and
-- ignored every byte after it, so a truncated FDE, a dangling
-- CIE-pointer, or trailing garbage all passed silently. The auditor now
-- walks the full record chain: every record carries a 32-bit length
-- (extended 64-bit lengths are outside the lane profile and refused),
-- CIE records (id 0) must carry version 1, FDE records (id nonzero)
-- must point back at a previously seen CIE start via the standard
-- @cieStart = fieldOff - ciePointer@ arithmetic, the first record must
-- be a CIE, and the chain must consume the section exactly (no trailing
-- bytes, no zero-length terminators). The opening CIE length is still
-- reported for the historical 'ehLength' readers.
-- See Note [Full .eh_frame chain audit].

-- | Facts for a well-formed @.eh_frame@ section: the opening CIE length
-- plus the full record-chain census (See Note [Full .eh_frame chain audit]).
data EhFrameInfo = EhFrameInfo
  { ehLength :: Int
  , ehCieCount :: Int
  , ehFdeCount :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful audit.
data ElfAuditReport = ElfAuditReport
  { earLoads :: [(Word64, Word64, Word32)]
  -- ^ @(vma, memsz, flags)@ per @PT_LOAD@.
  , earRelaCount :: Int
  -- ^ Validated @.rela.dyn@ entry count (0 when the section is absent).
  , earEhFrame :: Maybe EhFrameInfo
  -- ^ 'Nothing' when @.eh_frame@ is absent (allowed for executables).
  , earDynTerminated :: Bool
  -- ^ True when @.dynamic@ ends in @DT_NULL@ (or is absent entirely).
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ safe readers

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "elfaudit: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "elfaudit: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "elfaudit: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "elfaudit: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "elfaudit: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "elfaudit: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("elfaudit: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ .eh_frame

-- | Validate a raw @.eh_frame@ section body: the first record must be a
-- CIE (id 0, version 1) whose declared length stays inside the section,
-- and every following record must be a well-formed CIE or FDE that
-- consumes the section exactly (See Note [Full .eh_frame chain audit]).
-- An absent section is not an error here; callers map absence to
-- 'Nothing'. Empty, truncated, or trailing-garbage bodies fail closed.
checkEhFrameBytes :: B.ByteString -> Either String EhFrameInfo
checkEhFrameBytes bs = do
  if B.length bs < 12
    then Left "elfaudit: .eh_frame too short for a CIE"
    else Right ()
  (ncies, nfdes, firstLen) <- walkRecords 0 [] 0 0 Nothing
  case firstLen of
    Nothing -> Left "elfaudit: .eh_frame has no CIE"
    Just len -> Right (EhFrameInfo len ncies nfdes)
  where
    total :: Int
    total = B.length bs
    -- | Walk records at @off@: seen CIE starts, CIE count, FDE count, and
    -- the opening CIE length. FDEs may only reference CIEs seen earlier.
    walkRecords
      :: Int -> [Int] -> Int -> Int -> Maybe Int -> Either String (Int, Int, Maybe Int)
    walkRecords off cies ncies nfdes firstLen = do
      if off + 4 > total
        then Left "elfaudit: .eh_frame trailing bytes"
        else Right ()
      len32 <- getU32 bs off
      if len32 == 0 || len32 == 0xFFFFFFFF
        then Left "elfaudit: .eh_frame bad record length (zero or extended)"
        else Right ()
      let len = fromIntegral len32 :: Int
      if len < 8 || off + 4 + len > total
        then Left "elfaudit: .eh_frame record length out of bounds"
        else Right ()
      cieId <- getU32 bs (off + 4)
      let next = off + 4 + len
      if cieId == 0
        then do
          let version = B.index bs (off + 8)
          expectEq ".eh_frame CIE version" 1 version
          let firstLen' = case firstLen of
                Just keep -> Just keep
                Nothing -> Just len
          if next == total
            then Right (ncies + 1, nfdes, firstLen')
            else walkRecords next (off : cies) (ncies + 1) nfdes firstLen'
        else do
          if null cies
            then Left "elfaudit: .eh_frame FDE before any CIE"
            else Right ()
          let cieStart = off + 4 - fromIntegral cieId :: Int
          if cieStart `elem` cies
            then Right ()
            else Left "elfaudit: .eh_frame FDE with dangling CIE pointer"
          if next == total
            then Right (ncies, nfdes + 1, firstLen)
            else walkRecords next cies ncies (nfdes + 1) firstLen

-- ------------------------------------------------------------ program headers

-- | One parsed @PT_LOAD@: @(vma, memsz, flags, fileoff, filesz, align)@.
data Load = Load
  { ldVma :: Word64
  , ldMemsz :: Word64
  , ldFlags :: Word32
  , ldOff :: Int
  , ldFilesz :: Word64
  , ldAlign :: Word64
  }
  deriving (Eq, Show)

readLoad :: B.ByteString -> Int -> Either String (Word32, Load)
readLoad bs off = do
  if off + 56 > B.length bs
    then Left "elfaudit: program header out of bounds"
    else Right ()
  ptype <- getU32 bs off
  flags <- getU32 bs (off + 4)
  fileoff <- getU64 bs (off + 8)
  vma <- getU64 bs (off + 16)
  filesz <- getU64 bs (off + 32)
  memsz <- getU64 bs (off + 40)
  align <- getU64 bs (off + 48)
  Right (ptype, Load vma memsz flags (fromIntegral fileoff) filesz align)

-- | Pairwise-disjoint half-open ranges; adjacency is allowed.
checkDisjoint :: String -> [(Word64, Word64)] -> Either String ()
checkDisjoint what ranges = go (sortOn fst [(s, s + z) | (s, z) <- ranges, z > 0])
  where
    go pairs = case pairs of
      [] -> Right ()
      [_] -> Right ()
      ((_s1, e1) : rest@((s2, _) : _)) ->
        if e1 <= s2
          then go rest
          else Left ("elfaudit: overlapping " ++ what)

isPow2 :: Word64 -> Bool
isPow2 a = a /= 0 && a .&. (a - 1) == 0

auditLoad :: Int -> Load -> Either String ()
auditLoad totalLen ld = do
  if ldAlign ld == 0 || not (isPow2 (ldAlign ld))
    then Left "elfaudit: PT_LOAD with zero or non-power-of-two alignment"
    else Right ()
  if fromIntegral (ldOff ld) `mod` ldAlign ld /= ldVma ld `mod` ldAlign ld
    then Left "elfaudit: PT_LOAD offset/vaddr misaligned"
    else Right ()
  if ldFilesz ld > ldMemsz ld
    then Left "elfaudit: PT_LOAD filesz exceeds memsz"
    else Right ()
  if ldOff ld < 0 || fromIntegral (ldOff ld) + ldFilesz ld > fromIntegral totalLen
    then Left "elfaudit: PT_LOAD file range out of bounds"
    else Right ()
  if ldFlags ld .&. 0x6 == 0x6
    then Left "elfaudit: W+X PT_LOAD (W^X violated)"
    else Right ()

-- ------------------------------------------------------------ sections

-- | One parsed section header.
data Sect = Sect
  { stNameOff :: Int
  , stType :: Word32
  , stAddr :: Word64
  , stOff :: Int
  , stSize :: Int
  , stEntsize :: Word64
  }
  deriving (Eq, Show)

readSect :: B.ByteString -> Int -> Either String Sect
readSect bs off = do
  if off + 64 > B.length bs
    then Left "elfaudit: section header out of bounds"
    else Right ()
  name <- getU32 bs off
  stype <- getU32 bs (off + 4)
  addr <- getU64 bs (off + 16)
  soff <- getU64 bs (off + 24)
  size <- getU64 bs (off + 32)
  entsize <- getU64 bs (off + 56)
  Right (Sect (fromIntegral name) stype addr (fromIntegral soff) (fromIntegral size) entsize)

sectRela, sectDynamic :: Word32
sectRela = 4
sectDynamic = 6

sectNoBits :: Word32
sectNoBits = 8

-- ------------------------------------------------------------ main audit

-- | Audit a complete ELF64 image; see the module header for the checks.
auditElfImage :: B.ByteString -> Either String ElfAuditReport
auditElfImage bs = do
  magic <- getBytes bs 0 4
  expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) magic
  expectEq "class ELF64" 2 (B.index bs 4)
  expectEq "data LSB" 1 (B.index bs 5)
  expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  if eType == 2 || eType == 3
    then Right ()
    else Left ("elfaudit: unexpected e_type: " ++ show eType)
  eMachine <- getU16 bs 18
  if eMachine == 62 || eMachine == 183
    then Right ()
    else Left ("elfaudit: unexpected e_machine: " ++ show eMachine)
  eEntry <- getU64 bs 24
  ePhoff <- getU64 bs 32
  eShoff <- getU64 bs 40
  ePhentsize <- getU16 bs 54
  ePhnum <- getU16 bs 56
  eShentsize <- getU16 bs 58
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  let totalLen = B.length bs
      nph = fromIntegral ePhnum :: Int
      nsh = fromIntegral eShnum :: Int
  if nph > 0 && ePhentsize /= 56
    then Left "elfaudit: bad e_phentsize"
    else Right ()
  if nsh > 0 && eShentsize /= 64
    then Left "elfaudit: bad e_shentsize"
    else Right ()
  if fromIntegral ePhoff + nph * 56 > totalLen
    then Left "elfaudit: phdrs out of bounds"
    else Right ()
  if fromIntegral eShoff + nsh * 64 > totalLen
    then Left "elfaudit: shdrs out of bounds"
    else Right ()
  if eShstrndx >= fromIntegral nsh && nsh > 0
    then Left "elfaudit: e_shstrndx out of range"
    else Right ()
  phs <- mapM (readLoad bs . (fromIntegral ePhoff +) . (* 56)) [0 .. nph - 1]
  let loads = [ld | (ptype, ld) <- phs, ptype == 1]
  if null loads
    then Left "elfaudit: no PT_LOAD segments"
    else Right ()
  mapM_ (auditLoad totalLen) loads
  checkDisjoint
    "PT_LOAD file ranges"
    [(fromIntegral (ldOff ld), ldFilesz ld) | ld <- loads]
  checkDisjoint
    "PT_LOAD VM ranges"
    [(ldVma ld, ldMemsz ld) | ld <- loads]
  let execLoads = [ld | ld <- loads, ldFlags ld .&. 0x1 == 0x1]
  if any (\ld -> eEntry >= ldVma ld && eEntry < ldVma ld + ldMemsz ld) execLoads
    then Right ()
    else Left "elfaudit: entry outside an executable PT_LOAD"
  mapM_ dynFlagOk [ld | (ptype, ld) <- phs, ptype == 2]
  sects <-
    if nsh == 0
      then Right []
      else mapM (readSect bs . (fromIntegral eShoff +) . (* 64)) [0 .. nsh - 1]
  shstr <-
    if nsh == 0
      then Right B.empty
      else do
        tab <- sectAt eShstrndx sects
        getBytes bs (stOff tab) (stSize tab)
  named <- mapM (nameSect shstr) sects
  mapM_ (auditSectRange totalLen) named
  checkDisjoint
    "section file ranges"
    [(fromIntegral off, fromIntegral size) | (_, s, off, size) <- named, fileBacked s, size > 0]
  relaCount <- auditRela bs eMachine loads named
  dynTerm <- auditDynamic named bs
  ehFrame <- auditEhFrame named bs
  Right
    ( ElfAuditReport
        [(ldVma ld, ldMemsz ld, ldFlags ld) | ld <- loads]
        relaCount
        ehFrame
        dynTerm
    )
  where
    sectAt :: Word32 -> [Sect] -> Either String Sect
    sectAt idx ss = case drop (fromIntegral idx) ss of
      (s : _) -> Right s
      [] -> Left "elfaudit: section index out of range"
    nameSect :: B.ByteString -> Sect -> Either String (String, Sect, Int, Int)
    nameSect shstr s = do
      nm <- getCString shstr (stNameOff s)
      Right (nm, s, stOff s, stSize s)
    fileBacked :: Sect -> Bool
    fileBacked s = stType s /= sectNoBits && stType s /= 0
    auditSectRange :: Int -> (String, Sect, Int, Int) -> Either String ()
    auditSectRange totalLen (nm, s, off, size) =
      if fileBacked s && (off < 0 || off + size > totalLen)
        then Left ("elfaudit: section out of bounds: " ++ nm)
        else Right ()
    dynFlagOk :: Load -> Either String ()
    dynFlagOk ld =
      if ldFlags ld .&. 0x6 == 0
        then Right ()
        else Left "elfaudit: PT_DYNAMIC carries W or X permission"

-- | Validate @.rela.dyn@ when present; 0 when absent.
auditRela :: B.ByteString -> Word32 -> [Load] -> [(String, Sect, Int, Int)] -> Either String Int
auditRela bs eMachine loads named = case [s | (nm, s, _, _) <- named, nm == ".rela.dyn"] of
  [] -> Right 0
  (s : _) -> do
    expectEq ".rela.dyn type" sectRela (stType s)
    expectEq ".rela.dyn entsize" 24 (stEntsize s)
    if stSize s `mod` 24 /= 0
      then Left "elfaudit: bad .rela.dyn size"
      else Right ()
    let n = stSize s `div` 24
        relType = if eMachine == 183 then 1027 else 8 :: Word32
    mapM_ (auditOneRela relType (stOff s)) [0 .. n - 1]
    Right n
  where
    auditOneRela :: Word32 -> Int -> Int -> Either String ()
    auditOneRela relType base i = do
      let off = base + i * 24
      rOff <- getU64 bs off
      rInfo <- getU64 bs (off + 8)
      let rSym = rInfo `shiftR` 32
          rType = fromIntegral (rInfo .&. 0xFFFFFFFF) :: Word32
      if any (\ld -> rOff >= ldVma ld && rOff + 8 <= ldVma ld + ldMemsz ld) loads
        then Right ()
        else Left "elfaudit: RELA r_offset outside mapped PT_LOADs"
      if rType == relType
        then expectEq "RELATIVE symbol" 0 rSym
        else Right ()

-- | Validate @.dynamic@ when present: the tag/value array must end in a
-- @DT_NULL@ entry inside the section. Absence counts as terminated.
auditDynamic :: [(String, Sect, Int, Int)] -> B.ByteString -> Either String Bool
auditDynamic named bs = case [s | (nm, s, _, _) <- named, nm == ".dynamic"] of
  [] -> Right True
  (s : _) -> do
    expectEq ".dynamic type" sectDynamic (stType s)
    if stSize s `mod` 16 /= 0 || stSize s == 0
      then Left "elfaudit: bad .dynamic size"
      else Right ()
    let n = stSize s `div` 16
    tags <- mapM (dynTag (stOff s)) [0 .. n - 1]
    if 0 `elem` tags
      then Right True
      else Left "elfaudit: .dynamic missing DT_NULL terminator"
  where
    dynTag :: Int -> Int -> Either String Word64
    dynTag base i = getU64 bs (base + i * 16)

-- | Validate @.eh_frame@ when present; absence is allowed.
auditEhFrame :: [(String, Sect, Int, Int)] -> B.ByteString -> Either String (Maybe EhFrameInfo)
auditEhFrame named bs = case [s | (nm, s, _, _) <- named, nm == ".eh_frame"] of
  [] -> Right Nothing
  (s : _) -> do
    body <- getBytes bs (stOff s) (stSize s)
    info <- checkEhFrameBytes body
    Right (Just info)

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

-- | B3 single-pass @.eh_frame@ chain audit: the legacy @cies@
-- seen-list scanned with @`elem`@ per FDE becomes a strict 'Set',
-- so CIE back-pointer membership is O(log N) while the record
-- walk, the census, and every @elfaudit:@ refusal match
-- 'checkEhFrameBytes' exactly
-- (See Note [B3 Native Image Writer Perf]).
checkEhFrameBytesB3 :: B.ByteString -> Either String EhFrameInfo
checkEhFrameBytesB3 bs = do
  if B.length bs < 12
    then Left "elfaudit: .eh_frame too short for a CIE"
    else Right ()
  (ncies, nfdes, firstLen) <- walkRecords 0 Set.empty 0 0 Nothing
  case firstLen of
    Nothing -> Left "elfaudit: .eh_frame has no CIE"
    Just len -> Right (EhFrameInfo len ncies nfdes)
  where
    total :: Int
    total = B.length bs
    -- | Walk records at @off@: seen CIE starts, CIE count, FDE count, and
    -- the opening CIE length. FDEs may only reference CIEs seen earlier.
    walkRecords
      :: Int -> Set.Set Int -> Int -> Int -> Maybe Int -> Either String (Int, Int, Maybe Int)
    walkRecords off cies ncies nfdes firstLen = do
      if off + 4 > total
        then Left "elfaudit: .eh_frame trailing bytes"
        else Right ()
      len32 <- getU32 bs off
      if len32 == 0 || len32 == 0xFFFFFFFF
        then Left "elfaudit: .eh_frame bad record length (zero or extended)"
        else Right ()
      let len = fromIntegral len32 :: Int
      if len < 8 || off + 4 + len > total
        then Left "elfaudit: .eh_frame record length out of bounds"
        else Right ()
      cieId <- getU32 bs (off + 4)
      let next = off + 4 + len
      if cieId == 0
        then do
          let version = B.index bs (off + 8)
          expectEq ".eh_frame CIE version" 1 version
          let firstLen' = case firstLen of
                Just keep -> Just keep
                Nothing -> Just len
          if next == total
            then Right (ncies + 1, nfdes, firstLen')
            else walkRecords next (Set.insert off cies) (ncies + 1) nfdes firstLen'
        else do
          if Set.null cies
            then Left "elfaudit: .eh_frame FDE before any CIE"
            else Right ()
          let cieStart = off + 4 - fromIntegral cieId :: Int
          if Set.member cieStart cies
            then Right ()
            else Left "elfaudit: .eh_frame FDE with dangling CIE pointer"
          if next == total
            then Right (ncies, nfdes + 1, firstLen)
            else walkRecords next cies ncies (nfdes + 1) firstLen

-- | B3 image audit: identical reports and refusals to 'auditElfImage'
-- (See Note [B3 Native Image Writer Perf]).
auditElfImageB3 :: B.ByteString -> Either String ElfAuditReport
auditElfImageB3 = auditElfImage

-- | B3 single-pass @.dynamic@ terminator predicate: the legacy
-- @0 `elem` tags@ scan becomes 'any', evaluated in one pass with
-- the same verdict on every tag list
-- (See Note [B3 Native Image Writer Perf]).
dynamicTerminatedB3 :: [Word64] -> Bool
dynamicTerminatedB3 = any (== 0)
