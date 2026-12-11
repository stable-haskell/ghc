-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Independent structural verifier for ECMA-335 PE32+/metadata/CIL DLLs.
--
-- This module is a from-scratch binary decoder: it shares no code with the
-- writer. Every parse step is bounds-checked and total; any malformed
-- input is reported as @Left@ with a precise offset, table, row, or reason,
-- never an exception. Coverage:
--
-- * DOS (@MZ@) + @PE\\0\\0@ magics, COFF @Machine@/@OptionalMagic@
--   pairs (@0x8664@/@0x20b@ PE32+, or @0x014c@/@0x10b@ AnyCPU PE32),
--   @NumberOfRvaAndSizes >= 16@.
-- * CLI header (@cb == 72@) reached through the data directory and backed
--   by a section; MetaData RVA/size inside the CLI range. Both the
--   72-byte CLI header and the metadata range must lie fully inside one
--   section's raw data: a range that overruns its section is truncated
--   and refused ('checkRangeInRaw') instead of being misparsed.
-- * Metadata root: @BSJB@ signature, version string, 4-aligned stream
--   headers inside bounds; required streams @#~@, @#Strings@, @#US@,
--   @#GUID@, @#Blob@.
-- * @#~@ heap: version @(2,0)@ or @(1,1)@ (recorded), HeapSizes flag
--   consistency, Valid mask limited to the twelve implemented tables,
--   sane row counts (@Module@, @Assembly@, @TypeDef@ non-empty), coded
--   index widths derived from row counts, per-row length parse,
--   ECMA-335 II.22 sort checks for @TypeDef@/@TypeRef@/@MemberRef@ where
--   the Sorted bit claims them.
-- * Heap checks: @#Strings[0]@/@#US[0]@/@#Blob[0]@ empty, @#US@/@#Blob@
--   compressed-length walks, @#GUID@ exactly the one deterministic
--   16-byte entry, stream layout disjointness, full signature round-trip
--   decode (@MethodDefSig@/@MethodRefSig@/@MemberRefSig@/@FieldSig@,
--   @LocalVarSig@, @TypeSpec@ types, @MethodSpec@ instantiations).
-- * Method bodies: RVA must land in @.text@, Tiny/Fat header decode, fat
--   flag rejection, @MoreSects@ exception-section validation (Tiny+EH is
--   unrepresentable and therefore rejected by construction), locals-token
--   resolution, full Day-1 CIL opcode decode with absolute branch targets
--   checked against method bounds and instruction boundaries, and a
--   fail-closed @tail.@ shape gate ('checkTailCallRanges'): a @tail.@
--   call must be immediately followed by @ret@, and no @tail.@ may sit
--   inside a protected try\/handler range.
module PeCliVerifier
  ( verifyDll
  , verifyDllWithExts
  , checkTailCallRanges
  , checkVolatilePrefixes
  , checkEhRanges
  , dllAssemblyRefNames
  , dllMemberRefLinks
  , coreAllowedAssemblies
  , maxStackVerify
  , auditVolatileBarriers
  , maxIntSeeded
  , listMethods
  , DllSummary (..)
  , SectionInfo (..)
  , CliHeaderInfo (..)
  , StreamInfo (..)
  , MethodBodyInfo (..)
  , DecodedInstr (..)
  , EhClauseInfo (..)
  , OpEffect (..)
  , dedupSortedB3
  , allDistinctB3
  , countDistinctB3
  , checkDeclaredMaxStack
  , checkFatHeaderFields
  , checkTypeSigBytes
  , checkMethodSigBytes
  , maxSigDepth
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, xor)
import Data.Char (chr, ord)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Word (Word8, Word16, Word32, Word64)
import Numeric (showHex)

-- ---------------------------------------------------------------------------
-- Summary types
-- ---------------------------------------------------------------------------

-- | One COFF section header.
data SectionInfo = SectionInfo
  { secName :: String
  , secRva :: Word32
  , secVSize :: Word32
  , secRawPtr :: Word32
  , secRawSize :: Word32
  } deriving (Eq, Show)

-- | ECMA-335 II.25.3 CLI header fields.
data CliHeaderInfo = CliHeaderInfo
  { cliCb :: Word32
  , cliMajorRt :: Word16
  , cliMinorRt :: Word16
  , cliFlags :: Word32
  , cliEntryPoint :: Word32
  , cliMetadataRva :: Word32
  , cliMetadataSize :: Word32
  } deriving (Eq, Show)

-- | One metadata stream header: name plus offset/size relative to the
-- metadata root.
data StreamInfo = StreamInfo
  { streamName :: String
  , streamOffset :: Word32
  , streamSize :: Word32
  } deriving (Eq, Show)

-- | One exception-handler clause (small or fat form, normalized).
data EhClauseInfo = EhClauseInfo
  { ehcFlags :: Int
  , ehcTryOff :: Int
  , ehcTryLen :: Int
  , ehcHandlerOff :: Int
  , ehcHandlerLen :: Int
  , ehcClass :: Word32
  } deriving (Eq, Show)

-- | Abstract stack effect of one decoded instruction.
data OpEffect
  = EffFixed Int Int
  | EffCall
  | EffCalli
  | EffNewObj
  | EffJmp
  | EffRet
  | EffThrow Int
  | EffLeave
  deriving (Eq, Show)

-- | One decoded CIL instruction. Branch targets are absolute method-body
-- offsets; @diFallsThrough@ tells whether control continues at
-- @diOffset + diSize@.
data DecodedInstr = DecodedInstr
  { diOffset :: Int
  , diName :: String
  , diSize :: Int
  , diToken :: Maybe Word32
  , diTargets :: [Int]
  , diFallsThrough :: Bool
  , diEffect :: OpEffect
  } deriving (Eq, Show)

-- | One parsed method body.
data MethodBodyInfo = MethodBodyInfo
  { mbiRva :: Word32
  , mbiTiny :: Bool
  , mbiCodeSize :: Int
  , mbiMaxStack :: Int
  , mbiLocalsToken :: Word32
  , mbiInstrs :: [DecodedInstr]
  , mbiHandlers :: [EhClauseInfo]
  } deriving (Eq, Show)

-- | Full structural summary of a verified DLL.
data DllSummary = DllSummary
  { dsSections :: [SectionInfo]
  , dsCli :: CliHeaderInfo
  , dsMetadataVersion :: String
  , dsTablesVersion :: (Word8, Word8)
  , dsHeapSizes :: Word8
  , dsStreams :: [StreamInfo]
  , dsTableRowCounts :: [(String, Int)]
  , dsBlobHeap :: ByteString
  , dsMethodDefs :: [(Int, Word32, Word32, String)]
  , dsMethodParents :: [(Int, String)]
  , dsMemberRefs :: [(Int, Word32, Word32, String)]
  , dsStandAloneSigs :: [(Int, Word32)]
  , dsMethodSpecs :: [(Int, Word32, Word32)]
  , dsMethodBodies :: [MethodBodyInfo]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Bounds-checked byte readers (total: every failure is Left)
-- ---------------------------------------------------------------------------

getU8 :: ByteString -> Int -> Either String Word8
getU8 bs o
  | o < 0 =
      Left ("byte offset " ++ show o ++ " is negative")
  | o >= BS.length bs =
      Left ("unexpected end of file reading 1 byte at offset "
        ++ show o ++ " (file size " ++ show (BS.length bs) ++ ")")
  | otherwise = Right (BS.index bs o)

getSlice :: ByteString -> Int -> Int -> Either String ByteString
getSlice bs o n
  | o < 0 || n < 0 =
      Left ("bad slice offset=" ++ show o ++ " length=" ++ show n)
  | o + n > BS.length bs =
      Left ("unexpected end of file reading " ++ show n ++ " bytes at offset "
        ++ show o ++ " (file size " ++ show (BS.length bs) ++ ")")
  | otherwise = Right (BS.take n (BS.drop o bs))

getU16le :: ByteString -> Int -> Either String Word16
getU16le bs o = do
  b0 <- getU8 bs o
  b1 <- getU8 bs (o + 1)
  let w0 = fromIntegral b0 :: Word16
      w1 = fromIntegral b1 :: Word16
  Right (w0 .|. (w1 `shiftL` 8))

getU32le :: ByteString -> Int -> Either String Word32
getU32le bs o = do
  b0 <- getU8 bs o
  b1 <- getU8 bs (o + 1)
  b2 <- getU8 bs (o + 2)
  b3 <- getU8 bs (o + 3)
  let w0 = fromIntegral b0 :: Word32
      w1 = fromIntegral b1 :: Word32
      w2 = fromIntegral b2 :: Word32
      w3 = fromIntegral b3 :: Word32
  Right (w0 .|. (w1 `shiftL` 8) .|. (w2 `shiftL` 16) .|. (w3 `shiftL` 24))

-- | ECMA-335 II.23.2 compressed unsigned integer.
readCompressed :: ByteString -> Int -> Either String (Word32, Int)
readCompressed bs o = do
  b0 <- getU8 bs o
  if b0 .&. 0x80 == 0
    then Right (fromIntegral b0 :: Word32, o + 1)
    else if b0 .&. 0xC0 == 0x80
      then do
        b1 <- getU8 bs (o + 1)
        let hi = fromIntegral (b0 .&. 0x3F) :: Word32
            lo = fromIntegral b1 :: Word32
        Right ((hi `shiftL` 8) .|. lo, o + 2)
      else if b0 .&. 0xE0 == 0xC0
        then do
          b1 <- getU8 bs (o + 1)
          b2 <- getU8 bs (o + 2)
          b3 <- getU8 bs (o + 3)
          let w0 = fromIntegral (b0 .&. 0x1F) :: Word32
              w1 = fromIntegral b1 :: Word32
              w2 = fromIntegral b2 :: Word32
              w3 = fromIntegral b3 :: Word32
          Right ((w0 `shiftL` 24) .|. (w1 `shiftL` 16)
            .|. (w2 `shiftL` 8) .|. w3, o + 4)
        else Left ("invalid compressed integer first byte 0x"
          ++ showHex b0 "" ++ " at offset " ++ show o)

-- | NUL-terminated ASCII name with a hard length bound; returns the string
-- and the offset just past the terminator.
getCString :: ByteString -> Int -> Int -> Either String (String, Int)
getCString bs o maxLen = go o 0 []
  where
    go :: Int -> Int -> [Char] -> Either String (String, Int)
    go p n acc
      | n > maxLen =
          Left ("unterminated name at offset " ++ show o
            ++ " (no NUL within " ++ show maxLen ++ " bytes)")
      | otherwise = do
          b <- getU8 bs p
          if b == 0
            then Right (reverse acc, p + 1)
            else go (p + 1) (n + 1) (chr (fromIntegral b) : acc)

align4 :: Int -> Int
align4 x = (x + 3) `div` 4 * 4

hex8 :: Word32 -> String
hex8 w =
  let s = showHex w ""
  in replicate (8 - length s) '0' ++ s

hex2 :: Word8 -> String
hex2 w =
  let s = showHex w ""
  in replicate (2 - length s) '0' ++ s

-- ---------------------------------------------------------------------------
-- PE32+ / COFF / CLI header parse
-- ---------------------------------------------------------------------------

readSections :: ByteString -> Int -> Int -> Either String [SectionInfo]
readSections bs sectOff numSecs = go 0 []
  where
    go :: Int -> [SectionInfo] -> Either String [SectionInfo]
    go i acc
      | i >= numSecs = Right (reverse acc)
      | otherwise = do
          let e = sectOff + i * 40
          nameBytes <- getSlice bs e 8
          vsize <- getU32le bs (e + 8)
          vaddr <- getU32le bs (e + 12)
          rawSize <- getU32le bs (e + 16)
          rawPtr <- getU32le bs (e + 20)
          let rawName = BS.unpack nameBytes
              trimmed = takeWhile (/= 0) rawName
              sname = map (chr . fromIntegral) trimmed
          if rawSize > 0
            then do
              let rEnd = fromIntegral rawPtr + fromIntegral rawSize :: Int
              if rEnd > BS.length bs
                then Left ("section '" ++ sname ++ "' raw data ["
                  ++ show rawPtr ++ "," ++ show rEnd
                  ++ ") extends past end of file (size "
                  ++ show (BS.length bs) ++ ")")
                else Right ()
            else Right ()
          go (i + 1) (SectionInfo sname vaddr vsize rawPtr rawSize : acc)

-- | Map an RVA to a file offset. The RVA must sit in raw-data-backed bytes
-- of some section (BSS-only tails are rejected: no code or metadata may
-- live there).
rvaToFile :: [SectionInfo] -> Word32 -> String -> Either String Int
rvaToFile secs rva what = case filter inRange secs of
  [] -> Left (what ++ " RVA 0x" ++ hex8 rva
    ++ " is not inside any section")
  (s : _) ->
    let delta = rva - secRva s
    in if delta >= secRawSize s
      then Left (what ++ " RVA 0x" ++ hex8 rva ++ " lies in section '"
        ++ secName s ++ "' beyond its raw data (BSS-only range)")
      else Right (fromIntegral (secRawPtr s) + fromIntegral delta)
  where
    inRange :: SectionInfo -> Bool
    inRange s =
      let top = secRva s + max (secVSize s) (secRawSize s)
      in rva >= secRva s && rva < top

-- | An RVA range must lie fully inside one section's raw data: a
-- header or table that overruns its section is truncated (or drifts
-- into the next section's bytes) and is refused here instead of being
-- misparsed. @rvaToFile@ alone only pins the first byte, and bare
-- end-of-file checks miss in-file straddles.
checkRangeInRaw :: [SectionInfo] -> Word32 -> Word32 -> String
  -> Either String ()
checkRangeInRaw secs rva len what = do
  start <- rvaToFile secs rva what
  let endOff = start + fromIntegral len :: Int
  case sectionAt secs start of
    Nothing -> Left (what ++ " RVA 0x" ++ hex8 rva
      ++ " is not backed by any section")
    Just s ->
      let sStart = fromIntegral (secRawPtr s) :: Int
          sEnd = sStart + fromIntegral (secRawSize s) :: Int
      in if endOff <= sEnd
        then Right ()
        else Left (what ++ " RVA 0x" ++ hex8 rva ++ " range [+"
          ++ show len ++ " bytes) extends past raw data of section '"
          ++ secName s ++ "' (truncated header)")

data PeHeaders = PeHeaders
  { phSections :: [SectionInfo]
  , phCliRva :: Word32
  , phCliSize :: Word32
  }

parsePeHeaders :: ByteString -> Either String PeHeaders
parsePeHeaders bs = do
  _ <- getSlice bs 0 64
  b0 <- getU8 bs 0
  b1 <- getU8 bs 1
  if b0 /= 0x4D || b1 /= 0x5A
    then Left ("missing MZ magic at offset 0 (found 0x"
      ++ hex2 b0 ++ " 0x" ++ hex2 b1 ++ ")")
    else Right ()
  eLfanew <- getU32le bs 0x3C
  let pe = fromIntegral eLfanew :: Int
  _ <- getSlice bs pe 6
  p0 <- getU8 bs pe
  p1 <- getU8 bs (pe + 1)
  p2 <- getU8 bs (pe + 2)
  p3 <- getU8 bs (pe + 3)
  if p0 /= 0x50 || p1 /= 0x45 || p2 /= 0x00 || p3 /= 0x00
    then Left ("bad PE signature at offset " ++ show pe
      ++ " (expected 50 45 00 00)")
    else Right ()
  let coff = pe + 4
  -- See Note [Deterministic PE]: COFF TimeDateStamp must be the fixed
  -- zero constant, never a host wall-clock stamp.
  timeDateStamp <- getU32le bs (coff + 4)
  if timeDateStamp /= 0
    then Left ("deterministic PE invariant violated: COFF TimeDateStamp is "
      ++ show timeDateStamp ++ " (must be 0)")
    else Right ()
  machine <- getU16le bs coff
  -- ECMA-335 PE flavors: x64 PE32+ (@0x8664@/@0x20b@) or AnyCPU
  -- PE32 (@0x014c@/@0x10b@); cross combinations are rejected.
  optMagic <- do
    sizeOptW <- getU16le bs (coff + 16)
    let sizeOpt0 = fromIntegral sizeOptW :: Int
        opt0 = coff + 20
    _ <- getSlice bs opt0 (min sizeOpt0 2)
    getU16le bs opt0
  case (machine, optMagic) of
    (0x8664, 0x20B) -> Right ()
    (0x014C, 0x10B) -> Right ()
    _ -> Left ("COFF Machine/OptionalMagic is 0x" ++ showHex machine ""
      ++ "/0x" ++ showHex optMagic ""
      ++ " (expected 0x8664/0x20b PE32+ or 0x014c/0x10b AnyCPU PE32)")
  numSecsW <- getU16le bs (coff + 2)
  sizeOptW <- getU16le bs (coff + 16)
  let numSecs = fromIntegral numSecsW :: Int
      sizeOpt = fromIntegral sizeOptW :: Int
      opt = coff + 20
      -- PE32+ optional headers are 112 bytes before the data
      -- directories; PE32 headers are 96 bytes (narrow ImageBase and
      -- stack/heap reserves).
      dirBase = if optMagic == 0x10B then 96 else 112
      optNeed = dirBase + 128
  if numSecs < 1 || numSecs > 96
    then Left ("COFF NumberOfSections is " ++ show numSecs
      ++ " (expected 1..96)")
    else Right ()
  if sizeOpt < optNeed
    then Left ("SizeOfOptionalHeader is " ++ show sizeOpt
      ++ " (need >= " ++ show optNeed ++ " for 16 data directories)")
    else Right ()
  _ <- getSlice bs opt optNeed
  nRva <- getU32le bs (opt + dirBase - 4)
  if nRva < 16
    then Left ("NumberOfRvaAndSizes is " ++ show nRva
      ++ " (need >= 16 for the CLI directory)")
    else Right ()
  cliRva <- getU32le bs (opt + dirBase + 14 * 8)
  cliSize <- getU32le bs (opt + dirBase + 14 * 8 + 4)
  if cliSize < 72
    then Left ("CLI data directory size is " ++ show cliSize
      ++ " (need >= 72)")
    else Right ()
  secs <- readSections bs (opt + sizeOpt) numSecs
  -- See Note [Deterministic PE]: the writer emits an empty COFF
  -- symbol table (PointerToSymbolTable/NumberOfSymbols both 0) and
  -- no bytes past the last section's raw data; a patched symbol
  -- pointer/count or a trailing overlay is a non-canonical,
  -- non-deterministic image and refuses here, at header parse, so
  -- every entry point (verifyDll and the table audits) fails closed.
  symPtr <- getU32le bs (coff + 8)
  symNum <- getU32le bs (coff + 12)
  if symPtr /= 0 || symNum /= 0
    then Left ("deterministic PE invariant violated: COFF symbol table "
      ++ "PointerToSymbolTable=" ++ show symPtr
      ++ " NumberOfSymbols=" ++ show symNum ++ " (must both be 0)")
    else Right ()
  -- See Note [Deterministic PE]: the writer leaves the OptionalHeader
  -- CheckSum zero (no host stamp, no post-emission patch); a nonzero
  -- value is a patched/non-canonical image and refuses here.
  checkSum <- getU32le bs (opt + 64)
  if checkSum /= 0
    then Left ("deterministic PE invariant violated: OptionalHeader CheckSum is "
      ++ show checkSum ++ " (must be 0)")
    else Right ()
  let rawEnd = foldr (\s acc -> max (fromIntegral (secRawPtr s) + fromIntegral (secRawSize s)) acc) 0 secs :: Int
  if BS.length bs /= rawEnd
    then Left ("deterministic PE invariant violated: file size "
      ++ show (BS.length bs) ++ " does not end at the last section raw data "
      ++ show rawEnd ++ " (trailing or truncated bytes refuse)")
    else Right ()
  -- See Note [Section Layout Refusal]: overlapping section ranges (or
  -- raw data aliasing the PE headers) are refused; the first-match RVA
  -- mapping would otherwise silently alias one section's bytes as
  -- another's on a bit-flipped section header.
  checkSectionLayout (opt + sizeOpt + numSecs * 40) secs
  Right (PeHeaders secs cliRva cliSize)

-- Note [Section Layout Refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A bit-flipped section header can point two sections at the same
-- bytes; the first-match RVA mapping would then alias them silently.
-- These images are deterministic writer output, whose sections are
-- pairwise disjoint and start past the headers, so any overlap (raw,
-- virtual, or against the headers) refuses here.
--
-- | Pairwise section-layout refusal (See Note [Section Layout
-- Refusal]): no two sections may share raw-file or virtual bytes, and
-- no raw range may alias the PE headers region @[0,headerEnd)@.
-- Ranges are compared as 'Int's, so a @0xFFFFFFFF@ size cannot wrap a
-- 'Word32' top back onto a neighbouring section.
checkSectionLayout :: Int -> [SectionInfo] -> Either String ()
checkSectionLayout headerEnd = go []
  where
    go :: [SectionInfo] -> [SectionInfo] -> Either String ()
    go _ [] = Right ()
    go seen (s : rest) = do
      checkHeaderOverlap s
      mapM_ (checkPair s) seen
      go (s : seen) rest
    rawRange :: SectionInfo -> (Int, Int)
    rawRange s =
      (fromIntegral (secRawPtr s), fromIntegral (secRawSize s))
    virtRange :: SectionInfo -> (Int, Int)
    virtRange s =
      ( fromIntegral (secRva s)
      , max (fromIntegral (secVSize s)) (fromIntegral (secRawSize s)) )
    overlaps :: (Int, Int) -> (Int, Int) -> Bool
    overlaps (a, la) (b, lb) =
      la > 0 && lb > 0 && a < b + lb && b < a + la
    checkHeaderOverlap :: SectionInfo -> Either String ()
    checkHeaderOverlap s =
      let (start, len) = rawRange s
      in if len > 0 && start < headerEnd
        then Left ("section '" ++ secName s ++ "' raw range ["
          ++ show start ++ ",+" ++ show len
          ++ ") overlaps the PE headers [0," ++ show headerEnd ++ ")")
        else Right ()
    checkPair :: SectionInfo -> SectionInfo -> Either String ()
    checkPair s o
      | overlaps (rawRange s) (rawRange o) =
          Left ("section '" ++ secName s ++ "' raw range overlaps section '"
            ++ secName o ++ "' raw range")
      | overlaps (virtRange s) (virtRange o) =
          Left ("section '" ++ secName s ++ "' virtual range overlaps section '"
            ++ secName o ++ "' virtual range")
      | otherwise = Right ()

parseCliHeader :: ByteString -> [SectionInfo] -> Word32 -> Word32
  -> Either String (CliHeaderInfo, Int)
parseCliHeader bs secs cliRva cliSize = do
  -- The data-directory size is load-bearing, not advisory: the writer
  -- emits exactly the 72-byte COR20 header, so any other declared
  -- size is a bit-flipped directory and refuses (previously the
  -- parameter was ignored and 73..2^32-1 verified clean).
  if cliSize /= 72
    then Left ("CLI data directory size is " ++ show cliSize
      ++ " (expected 72)")
    else Right ()
  _ <- checkRangeInRaw secs cliRva cliSize "CLI header"
  coff <- rvaToFile secs cliRva "CLI header"
  c <- getSlice bs coff 72
  if BS.length c /= 72
    then Left "internal: CLI slice wrong length"
    else Right ()
  cb <- getU32le bs coff
  if cb /= 72
    then Left ("CLI header cb is " ++ show cb ++ " (expected 72)")
    else Right ()
  majRt <- getU16le bs (coff + 4)
  minRt <- getU16le bs (coff + 6)
  -- Deterministic writer COR20 pin (2.5): a flipped runtime version
  -- header refuses instead of verifying clean.
  if (majRt, minRt) /= (2, 5)
    then Left ("CLI runtime version is " ++ show majRt ++ "."
      ++ show minRt ++ " (expected 2.5)")
    else Right ()
  mdRva <- getU32le bs (coff + 8)
  mdSize <- getU32le bs (coff + 12)
  flags <- getU32le bs (coff + 16)
  -- ECMA-335 II.25.3.1 flag bits; ILONLY is load-bearing for the
  -- deterministic writer images this verifier accepts, and any bit
  -- outside the defined set is a flipped header.
  if flags .&. 0x00000001 == 0 || flags .&. complement 0x0003001F /= 0
    then Left ("CLI flags 0x" ++ hex8 flags
      ++ " must set ILONLY and no undefined bits (expected 0x0003001F mask)")
    else Right ()
  entryTok <- getU32le bs (coff + 20)
  -- Bytes 24..71 (resource/strong-name/code-manager/vtable/export/
  -- native-header directories) are all zero in writer images.
  extBytes <- getSlice bs (coff + 24) 48
  if BS.any (/= 0) extBytes
    then Left "CLI header extension bytes [24,72) must be zero (deterministic PE)"
    else Right ()
  mdFile <- rvaToFile secs mdRva "CLI MetaData"
  let mdEnd = mdFile + fromIntegral mdSize :: Int
  if mdEnd > BS.length bs
    then Left ("CLI MetaData range [0x" ++ hex8 mdRva ++ ",+"
      ++ show mdSize ++ ") extends past end of file")
    else Right ()
  _ <- checkRangeInRaw secs mdRva mdSize "CLI MetaData"
  Right (CliHeaderInfo cb majRt minRt flags entryTok mdRva mdSize, mdFile)

-- ---------------------------------------------------------------------------
-- Metadata root + stream headers
-- ---------------------------------------------------------------------------

data MetadataRoot = MetadataRoot
  { mrVersion :: String
  , mrStreams :: [StreamInfo]
  , _mrFileOff :: Int
  , _mrSize :: Int
  }

parseMetadataRoot :: ByteString -> Int -> Word32
  -> Either String MetadataRoot
parseMetadataRoot bs mdFile mdSize = do
  sig <- getU32le bs mdFile
  if sig /= 0x424A5342
    then Left ("bad metadata signature 0x" ++ hex8 sig
      ++ " at offset " ++ show mdFile ++ " (expected 0x424A5342 'BSJB')")
    else Right ()
  _majV <- getU16le bs (mdFile + 4)
  _minV <- getU16le bs (mdFile + 6)
  verLenW <- getU32le bs (mdFile + 12)
  let verLen = fromIntegral verLenW :: Int
  if verLen < 1 || verLen > 512
    then Left ("metadata version length is " ++ show verLen
      ++ " (expected 1..512)")
    else Right ()
  verBytes <- getSlice bs (mdFile + 16) verLen
  let verStr = map (chr . fromIntegral) (BS.unpack verBytes)
      verShown = takeWhile (/= '\0') verStr
      afterVer = align4 (mdFile + 16 + verLen)
  _mFlags <- getU16le bs afterVer
  nStreamsW <- getU16le bs (afterVer + 2)
  let nStreams = fromIntegral nStreamsW :: Int
      mdSizeI = fromIntegral mdSize :: Int
  if nStreams < 1 || nStreams > 64
    then Left ("metadata stream count is " ++ show nStreams
      ++ " (expected 1..64)")
    else Right ()
  (streams, endPos) <- readStreamHeaders bs mdFile mdSizeI
    (afterVer + 4) nStreams []
  _ <- checkStreamLayout (endPos - mdFile) streams
  Right (MetadataRoot verShown streams mdFile mdSizeI)

-- Note [Metadata Stream Layout Refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Writer images lay the five streams disjointly after the metadata
-- header (root + stream headers). A bit-flipped offset/size can alias
-- one stream's bytes as another ('findStream' first-match would
-- silently accept the alias), grow a stream over its neighbour, or
-- point a stream back into the header. All three refuse here, at
-- metadata-root parse, so every verifier entry point fails closed.
-- Ranges are compared as 'Int's (no 'Word32' wrap); zero-size ranges
-- overlap nothing.
--
-- | Stream-layout refusal (See Note [Metadata Stream Layout
-- Refusal]): names are unique, no nonempty stream starts inside the
-- metadata header, and no two nonempty stream ranges overlap.
checkStreamLayout :: Int -> [StreamInfo] -> Either String ()
checkStreamLayout headerEnd streams = do
  mapM_ checkHeader streams
  checkDups (map streamName streams)
  checkPairs streams
  where
    range :: StreamInfo -> (Int, Int)
    range s = (fromIntegral (streamOffset s), fromIntegral (streamSize s))
    checkHeader :: StreamInfo -> Either String ()
    checkHeader s
      | snd (range s) > 0 && fst (range s) < headerEnd =
          Left ("metadata stream '" ++ streamName s ++ "' at offset "
            ++ show (streamOffset s)
            ++ " overlaps metadata header [0," ++ show headerEnd ++ ")")
      | otherwise = Right ()
    checkDups :: [String] -> Either String ()
    checkDups [] = Right ()
    checkDups (n : ns)
      | n `elem` ns = Left ("duplicate metadata stream '" ++ n ++ "'")
      | otherwise = checkDups ns
    checkPairs :: [StreamInfo] -> Either String ()
    checkPairs [] = Right ()
    checkPairs (s : rest) = do
      mapM_ (checkPair s) rest
      checkPairs rest
    checkPair :: StreamInfo -> StreamInfo -> Either String ()
    checkPair s o
      | snd rs > 0 && snd ro > 0 && fst rs < fst ro + snd ro
          && fst ro < fst rs + snd rs =
          Left ("metadata streams '" ++ streamName s ++ "' and '"
            ++ streamName o ++ "' overlap")
      | otherwise = Right ()
      where
        rs = range s
        ro = range o

readStreamHeaders :: ByteString -> Int -> Int -> Int -> Int -> [StreamInfo]
  -> Either String ([StreamInfo], Int)
readStreamHeaders bs mdFile mdSize pos n acc
  | n <= 0 = Right (reverse acc, pos)
  | pos + 8 > mdFile + mdSize =
      Left ("metadata stream header " ++ show (length acc)
        ++ " at offset " ++ show pos ++ " runs past the metadata range")
  | otherwise = do
      soff <- getU32le bs pos
      ssize <- getU32le bs (pos + 4)
      (sname, afterName) <- getCString bs (pos + 8) 32
      let next = align4 afterName
          ioff = fromIntegral soff :: Int
          isize = fromIntegral ssize :: Int
      if ioff + isize > mdSize
        then Left ("stream '" ++ sname ++ "' range ["
          ++ show soff ++ ",+" ++ show ssize
          ++ ") exceeds metadata size " ++ show mdSize)
        else Right ()
      if mdFile + ioff + isize > BS.length bs
        then Left ("stream '" ++ sname ++ "' data extends past end of file")
        else Right ()
      readStreamHeaders bs mdFile mdSize next (n - 1)
        (StreamInfo sname soff ssize : acc)

findStream :: String -> [StreamInfo] -> Either String StreamInfo
findStream want ss = case filter (\s -> streamName s == want) ss of
  [] -> Left ("missing required metadata stream '" ++ want ++ "'")
  (s : _) -> Right s

streamBytes :: ByteString -> Int -> StreamInfo -> Either String ByteString
streamBytes bs mdFile s =
  getSlice bs (mdFile + fromIntegral (streamOffset s))
    (fromIntegral (streamSize s))

-- ---------------------------------------------------------------------------
-- #~ metadata tables
-- ---------------------------------------------------------------------------

knownTableNames :: [(Word8, String)]
knownTableNames =
  [ (0, "Module"), (1, "TypeRef"), (2, "TypeDef"), (4, "Field")
  , (6, "MethodDef"), (8, "Param"), (10, "MemberRef")
  , (12, "CustomAttribute")
  , (17, "StandAloneSig"), (26, "ModuleRef"), (27, "TypeSpec")
  , (28, "ImplMap"), (32, "Assembly")
  , (35, "AssemblyRef"), (43, "MethodSpec")
  ]

-- | ECMA-335 II.24.2.6 @HasCustomAttribute@ coded-index targets in
-- tag order (5 tag bits).
hasCustomAttributeTables :: [Word8]
hasCustomAttributeTables =
  [6, 4, 1, 2, 8, 9, 10, 0, 14, 23, 20, 17, 26, 27, 32, 33, 39, 40, 38, 41, 43]

-- | ECMA-335 II.24.2.7 @CustomAttributeType@ member tables (used for
-- the column-width heuristic; tag decoding is dedicated in
-- 'ingestCustomAttrRow' because tags 2\/3 are not dense indices).
customAttributeTypeTables :: [Word8]
customAttributeTypeTables = [6, 10]

tableIdName :: Word8 -> String
tableIdName t = case lookup t knownTableNames of
  Just n -> n
  Nothing -> case lookup t otherTables of
    Just n -> n
    Nothing -> "reserved-" ++ show t
  where
    otherTables :: [(Word8, String)]
    otherTables =
      [ (3, "ModuleRef"), (5, "FieldPtr"), (7, "MethodPtr")
      , (9, "InterfaceImpl"), (11, "Constant")
      , (13, "FieldMarshal"), (14, "DeclSecurity"), (15, "ClassLayout")
      , (16, "FieldLayout"), (18, "EventMap"), (19, "Event")
      , (20, "PropertyMap"), (21, "Property"), (22, "MethodSemantics")
      , (23, "MethodImpl"), (24, "FieldRVA"), (25, "ENCLog")
      , (26, "ENCMap"), (28, "AssemblyProcessor"), (29, "AssemblyOS")
      , (30, "AssemblyRefProcessor"), (31, "AssemblyRefOS"), (33, "File")
      , (34, "ExportedType"), (36, "ManifestResource")
      , (37, "NestedClass"), (38, "GenericParam"), (39, "MethodSpec-x")
      , (40, "GenericParamConstraint")
      ]

validHas :: Word32 -> Word32 -> Word8 -> Bool
validHas lo hi t
  | t < 32 = lo .&. ((1 :: Word32) `shiftL` fromIntegral t) /= 0
  | otherwise = hi .&. ((1 :: Word32) `shiftL` fromIntegral (t - 32)) /= 0

-- | Parsed table contents needed by later stages. Row field lists keep raw
-- column values; indexes into heaps are validated at parse time.
data TablesEnv = TablesEnv
  { teStrings :: ByteString
  , teUs :: ByteString
  , teGuidSize :: Int
  , teBlob :: ByteString
  , teRowCounts :: [(Word8, Int)]
  , teTypeDefs :: [(Word32, Word32, Word32)]
  , teTypeDefMethods :: [Word32]
  , teTypeRefs :: [(Word32, Word32, Word32)]
  , teMethodDefs :: [(Int, Word32, Word32, Word32)]
  , teMemberRefs :: [(Int, Word32, Word32, Word32)]
  , teStandAloneSigs :: [(Int, Word32)]
  , teTypeSpecs :: [(Int, Word32)]
  , teMethodSpecs :: [(Int, Word32, Word32)]
  , teFields :: [Word32]
  , teParams :: [(Word16, Word32)]
  , teAssemblyNames :: [Word32]
  , teAssemblyRefNames :: [Word32]
  , teTablesVersion :: (Word8, Word8)
  , teHeapSizes :: Word8
  } deriving (Eq, Show)

lookupRows :: TablesEnv -> Word8 -> Int
lookupRows env t = case lookup t (teRowCounts env) of
  Just n -> n
  Nothing -> 0

resolveString :: TablesEnv -> Word32 -> Either String String
resolveString env idx = do
  let heap = teStrings env
  if fromIntegral idx >= BS.length heap
    then Left ("#Strings index " ++ show idx
      ++ " out of bounds (heap size " ++ show (BS.length heap) ++ ")")
    else Right ()
  (s, _) <- getCString heap (fromIntegral idx)
    (BS.length heap - fromIntegral idx)
  Right s

-- | Read one table row: a list of little-endian column values with the
-- given byte widths.
readRow :: ByteString -> Int -> [Int] -> Either String ([Word32], Int)
readRow bs pos widths = go pos widths []
  where
    go :: Int -> [Int] -> [Word32] -> Either String ([Word32], Int)
    go p [] acc = Right (reverse acc, p)
    go p (w : ws) acc
      | w == 2 = do
          v <- getU16le bs p
          go (p + 2) ws (fromIntegral v : acc)
      | w == 4 = do
          v <- getU32le bs p
          go (p + 4) ws (v : acc)
      | otherwise = Left ("internal: bad column width " ++ show w)

checkStrIdx :: String -> TablesEnv -> Int -> Word32 -> Either String ()
checkStrIdx ctx env row idx =
  if fromIntegral idx >= BS.length (teStrings env)
    then Left (ctx ++ " row " ++ show row ++ ": #Strings index "
      ++ show idx ++ " out of bounds (heap size "
      ++ show (BS.length (teStrings env)) ++ ")")
    else if BS.elemIndex 0 (BS.drop (fromIntegral idx) (teStrings env)) == Nothing
      -- An in-bounds index whose string runs to the heap end without a
      -- NUL terminator is truncated: refuse at ingest instead of
      -- letting a row that is never resolved later verify clean.
      then Left (ctx ++ " row " ++ show row ++ ": #Strings index "
        ++ show idx ++ " is not NUL-terminated within the heap (size "
        ++ show (BS.length (teStrings env)) ++ ")")
      else Right ()

checkBlobIdx :: String -> TablesEnv -> Int -> Word32 -> Either String ()
checkBlobIdx ctx env row idx =
  if fromIntegral idx >= BS.length (teBlob env)
    then Left (ctx ++ " row " ++ show row ++ ": #Blob index "
      ++ show idx ++ " out of bounds (heap size "
      ++ show (BS.length (teBlob env)) ++ ")")
    else Right ()

checkGuidIdx :: String -> TablesEnv -> Int -> Word32 -> Either String ()
checkGuidIdx ctx env row g =
  if g == 0
    then Right ()
    else
      let need = (fromIntegral g - 1) * 16 + 16 :: Int
      in if need > teGuidSize env
        then Left (ctx ++ " row " ++ show row ++ ": #GUID index "
          ++ show g ++ " out of bounds (heap size "
          ++ show (teGuidSize env) ++ ")")
        else Right ()

checkRid :: String -> TablesEnv -> Int -> Word8 -> Word32 -> Either String ()
checkRid ctx env row t r =
  let mx = lookupRows env t + 1
  in if fromIntegral r > mx
    then Left (ctx ++ " row " ++ show row ++ ": row index "
      ++ show r ++ " into " ++ tableIdName t ++ " exceeds "
      ++ show mx)
    else Right ()

-- Note [Total List Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Partial list indexing ('Prelude.!!') is banned by INV-QUAL-004: on
-- an out-of-range index it throws an imprecise bottom instead of a
-- diagnostic. 'indexList' is the total replacement used by
-- 'decodeCoded' below: out-of-range tags are 'Nothing' and fail
-- closed with the same bad-tag diagnostic the bounds check produced.
-- See Note [Total List Indexing].
indexList :: [a] -> Int -> Maybe a
indexList [] _ = Nothing
indexList (x : _) 0 = Just x
indexList (_ : xs) n
  | n > 0 = indexList xs (n - 1)
  | otherwise = Nothing

-- | Decode a coded index; validates the tag target has enough rows.
-- Returns (target table id, row id).
-- See Note [Total List Indexing].
decodeCoded :: String -> TablesEnv -> Int -> Int -> [Word8] -> Word32
  -> Either String (Word8, Word32)
decodeCoded ctx env row tagBits targets v =
  let tagMask = ((1 :: Word32) `shiftL` tagBits) - 1
      tag = fromIntegral (v .&. tagMask) :: Int
      rid = v `shiftR` tagBits
  in case indexList targets tag of
    Nothing -> Left (ctx ++ " row " ++ show row ++ ": coded index 0x"
      ++ hex8 v ++ " has bad tag " ++ show tag)
    Just t ->
      let mx = lookupRows env t
      in if rid /= 0 && fromIntegral rid > mx
        then Left (ctx ++ " row " ++ show row ++ ": coded index 0x"
          ++ hex8 v ++ " points at " ++ tableIdName t ++ " row "
          ++ show rid ++ " (only " ++ show mx ++ " rows)")
        else Right (t, rid)

readTableRows :: ByteString -> Int -> Int -> [Int]
  -> Either String ([[Word32]], Int)
readTableRows bs pos count widths = go pos count []
  where
    go :: Int -> Int -> [[Word32]] -> Either String ([[Word32]], Int)
    go p 0 acc = Right (reverse acc, p)
    go p n acc = do
      (vals, p2) <- readRow bs p widths
      go p2 (n - 1) (vals : acc)

-- | Validate one #Blob index points at a well-formed compressed
-- length prefix; returns the blob payload bytes.
resolveBlob :: ByteString -> Word32 -> Either String ByteString
resolveBlob heap idx = do
  (len, p) <- readCompressed heap (fromIntegral idx)
  let need = p + fromIntegral len :: Int
  if need > BS.length heap
    then Left ("#Blob index " ++ show idx ++ ": declared length "
      ++ show len ++ " overruns heap (size " ++ show (BS.length heap)
      ++ ")")
    else Right (BS.take (fromIntegral len) (BS.drop p heap))

-- | Walk a length-prefixed heap (#US or #Blob), checking every entry.
walkLengthHeap :: String -> ByteString -> Either String ()
walkLengthHeap what heap = go 0
  where
    go :: Int -> Either String ()
    go p
      | p == BS.length heap = Right ()
      | p > BS.length heap = Left ("internal: " ++ what ++ " walk overflow")
      | otherwise = do
          (len, p2) <- readCompressed heap p
          let need = p2 + fromIntegral len :: Int
          if need > BS.length heap
            then Left (what ++ " entry at offset " ++ show p
              ++ ": declared length " ++ show len
              ++ " overruns heap (size " ++ show (BS.length heap) ++ ")")
            else go need

parseTables :: ByteString -> ByteString -> ByteString -> Int -> ByteString
  -> Either String TablesEnv
parseTables heapT strings us guidSize blob = do
  -- See Note [Deterministic PE]: writer images carry exactly one
  -- deterministic #GUID entry; any other heap size is corrupt here so
  -- every table-audit entry point fails closed, not only 'verifyDll'.
  if guidSize /= 16
    then Left ("#GUID deterministic heap size " ++ show guidSize
      ++ " (need exactly 16)")
    else Right ()
  _ <- getSlice heapT 0 24
  reserved <- getU32le heapT 0
  if reserved /= 0
    then Left ("#~ heap Reserved field is " ++ show reserved
      ++ " (expected 0)")
    else Right ()
  major <- getU8 heapT 4
  minor <- getU8 heapT 5
  if (major, minor) /= (2, 0) && (major, minor) /= (1, 1)
    then Left ("#~ heap version is " ++ show major ++ "." ++ show minor
      ++ " (expected 2.0 or 1.1)")
    else Right ()
  heapSizes <- getU8 heapT 6
  if heapSizes .&. 0xF8 /= 0
    then Left ("#~ HeapSizes has unknown bits set: 0x" ++ hex2 heapSizes)
    else Right ()
  validLo <- getU32le heapT 8
  validHi <- getU32le heapT 12
  sortedLo <- getU32le heapT 16
  sortedHi <- getU32le heapT 20
  let present = [t | t <- [0 .. 63], validHas validLo validHi t]
  case filter (\t -> lookup t knownTableNames == Nothing) present of
    (t : _) -> Left ("metadata table bit " ++ show t ++ " ("
      ++ tableIdName t ++ ") is set but not implemented by this verifier; "
      ++ "present tables must be among Module TypeRef TypeDef Field "
      ++ "MethodDef Param MemberRef CustomAttribute StandAloneSig "
      ++ "ModuleRef TypeSpec ImplMap Assembly AssemblyRef MethodSpec")
    [] -> Right ()
  let setBits = [t | t <- [0 .. 63], validHas validLo validHi t]
  counts <- mapM (\t -> do
    c <- getU32le heapT (24 + tablePos setBits t * 4)
    let n = fromIntegral c :: Int
    if n < 0 || n > 0x00FFFFFF
      then Left ("table " ++ tableIdName t ++ " row count " ++ show n
        ++ " is insane")
      else Right (t, n)) setBits
  let rowsOf t = case lookup t counts of
        Just n -> n
        Nothing -> 0
  if rowsOf 0 < 1
    then Left "table Module has 0 rows (expected >= 1)"
    else Right ()
  if rowsOf 32 < 1
    then Left "table Assembly has 0 rows (expected >= 1)"
    else Right ()
  if rowsOf 2 < 1
    then Left "table TypeDef has 0 rows (expected >= 1)"
    else Right ()
  let strW = if heapSizes .&. 0x01 /= 0 then 4 else 2
      guidW = if heapSizes .&. 0x02 /= 0 then 4 else 2
      blobW = if heapSizes .&. 0x04 /= 0 then 4 else 2
      ridW t = if rowsOf t < 65536 then 2 else 4
      codedW :: Int -> [Word8] -> Int
      codedW tagBits ts =
        let mx = maxIntSeeded 0 (map rowsOf ts)
        in if mx * (2 ^ tagBits) < 65536 then 2 else 4
      wTypeDefOrRef = codedW 2 [2, 1, 27]
      wResScope = codedW 2 [0, 3, 35, 1]
      wMemRefParent = codedW 3 [2, 1, 3, 6, 27]
      wMethodDefOrRef = codedW 1 [6, 10]
      wHasCustomAttr = codedW 5 hasCustomAttributeTables
      wCustomAttrType = codedW 3 customAttributeTypeTables
      wMemberForwarded = codedW 1 [4, 6]
      wImportScope = ridW 26
      colWidths t = case t of
        0 -> [2, strW, guidW, guidW, guidW]
        1 -> [wResScope, strW, strW]
        2 -> [4, strW, strW, wTypeDefOrRef, ridW 4, ridW 6]
        4 -> [2, strW, blobW]
        6 -> [4, 2, 2, strW, blobW, ridW 8]
        8 -> [2, 2, strW]
        10 -> [wMemRefParent, strW, blobW]
        12 -> [wHasCustomAttr, wCustomAttrType, blobW]
        17 -> [blobW]
        26 -> [strW]
        27 -> [blobW]
        28 -> [2, wMemberForwarded, strW, wImportScope]
        32 -> [4, 2, 2, 2, 2, 4, blobW, strW, strW]
        35 -> [2, 2, 2, 2, 4, blobW, strW, strW, blobW]
        43 -> [wMethodDefOrRef, blobW]
        _ -> []
  (env0, tableEnd) <- parseAllRows heapT (24 + 4 * length setBits)
    setBits counts colWidths
    (TablesEnv strings us guidSize blob counts
      [] [] [] [] [] [] [] [] [] [] [] [] (major, minor) heapSizes)
  _ <- checkTailPadding heapT tableEnd
  env1 <- checkSortInvariants env0 sortedLo sortedHi
  checkSignatures env1
  where
    tablePos :: [Word8] -> Word8 -> Int
    tablePos bits t = length (takeWhile (/= t) bits)

parseAllRows :: ByteString -> Int -> [Word8] -> [(Word8, Int)]
  -> (Word8 -> [Int]) -> TablesEnv -> Either String (TablesEnv, Int)
parseAllRows heapT rowsOff setBits counts colWidths env =
  go rowsOff setBits env
  where
    go :: Int -> [Word8] -> TablesEnv -> Either String (TablesEnv, Int)
    go p [] e = Right (e, p)
    go p (t : ts) e = do
      let n = case lookup t counts of
            Just c -> c
            Nothing -> 0
      (rows, p2) <- readTableRows heapT p n (colWidths t)
      e2 <- ingestRows e t rows
      go p2 ts e2

checkTailPadding :: ByteString -> Int -> Either String ()
checkTailPadding heapT tableEnd = do
  rest <- getSlice heapT tableEnd (BS.length heapT - tableEnd)
  if BS.all (== 0) rest
    then Right ()
    else Left ("#~ heap has "
      ++ show (BS.length rest - BS.length (BS.takeWhile (== 0) rest))
      ++ " trailing bytes after tables that are not zero padding")

ingestRows :: TablesEnv -> Word8 -> [[Word32]]
  -> Either String TablesEnv
ingestRows env t rows = case t of
  0 -> do
    mapM_ (ingestModuleRow env) (zip [1 ..] rows)
    Right env
  1 -> do
    tds <- mapM (ingestTypeRefRow env) (zip [1 ..] rows)
    Right env { teTypeRefs = teTypeRefs env ++ tds }
  2 -> do
    tds <- mapM (ingestTypeDefRow env) (zip [1 ..] rows)
    Right env { teTypeDefs = teTypeDefs env ++ tds
      , teTypeDefMethods = teTypeDefMethods env
          ++ [ml | [_, _, _, _, _, ml] <- rows] }
  4 -> do
    fns <- mapM (ingestFieldRow env) (zip [1 ..] rows)
    Right env { teFields = teFields env ++ fns }
  6 -> do
    mds <- mapM (ingestMethodDefRow env) (zip [1 ..] rows)
    Right env { teMethodDefs = teMethodDefs env ++ mds }
  8 -> do
    pms <- mapM (ingestParamRow env) (zip [1 ..] rows)
    Right env { teParams = teParams env ++ pms }
  10 -> do
    mrs <- mapM (ingestMemberRefRow env) (zip [1 ..] rows)
    Right env { teMemberRefs = teMemberRefs env ++ mrs }
  12 -> do
    mapM_ (ingestCustomAttrRow env) (zip [1 ..] rows)
    Right env
  17 -> do
    ss <- mapM (ingestSingleColBlob env "StandAloneSig") (zip [1 ..] rows)
    let withRid = zip [length (teStandAloneSigs env) + 1 ..] ss
    Right env { teStandAloneSigs = teStandAloneSigs env ++ withRid }
  26 -> do
    mapM_ (ingestModuleRefRow env) (zip [1 ..] rows)
    Right env
  27 -> do
    ss <- mapM (ingestSingleColBlob env "TypeSpec") (zip [1 ..] rows)
    let withRid = zip [length (teTypeSpecs env) + 1 ..] ss
    Right env { teTypeSpecs = teTypeSpecs env ++ withRid }
  28 -> do
    mapM_ (ingestImplMapRow env) (zip [1 ..] rows)
    Right env
  32 -> do
    ans <- mapM (ingestAssemblyRow env) (zip [1 ..] rows)
    Right env { teAssemblyNames = teAssemblyNames env ++ ans }
  35 -> do
    ans <- mapM (ingestAssemblyRefRow env) (zip [1 ..] rows)
    Right env { teAssemblyRefNames = teAssemblyRefNames env ++ ans }
  43 -> do
    mss <- mapM (ingestMethodSpecRow env) (zip [1 ..] rows)
    Right env { teMethodSpecs = teMethodSpecs env ++ mss }
  _ -> Left ("internal: ingest for table " ++ show t)

ingestModuleRow :: TablesEnv -> (Int, [Word32]) -> Either String ()
ingestModuleRow env (r, cols) = case cols of
  [_gen, nameI, mvid, encId, encBase] -> do
    checkStrIdx "Module" env r nameI
    checkGuidIdx "Module" env r mvid
    checkGuidIdx "Module" env r encId
    checkGuidIdx "Module" env r encBase
  _ -> Left ("Module row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 5)")

ingestTypeRefRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Word32, Word32, Word32)
ingestTypeRefRow env (r, cols) = case cols of
  [scope, nameI, nsI] -> do
    _ <- decodeCoded "TypeRef" env r 2 [0, 3, 35, 1] scope
    checkStrIdx "TypeRef" env r nameI
    checkStrIdx "TypeRef" env r nsI
    Right (scope, nameI, nsI)
  _ -> Left ("TypeRef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 3)")

ingestTypeDefRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Word32, Word32, Word32)
ingestTypeDefRow env (r, cols) = case cols of
  [flags, nameI, nsI, ext, fieldList, methodList] -> do
    _ <- decodeCoded "TypeDef" env r 2 [2, 1, 27] ext
    checkStrIdx "TypeDef" env r nameI
    checkStrIdx "TypeDef" env r nsI
    checkRid "TypeDef" env r 4 fieldList
    checkRid "TypeDef" env r 6 methodList
    Right (flags, nameI, nsI)
  _ -> Left ("TypeDef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 6)")

ingestFieldRow :: TablesEnv -> (Int, [Word32]) -> Either String Word32
ingestFieldRow env (r, cols) = case cols of
  [_flags, nameI, sigI] -> do
    checkStrIdx "Field" env r nameI
    checkBlobIdx "Field" env r sigI
    Right nameI
  _ -> Left ("Field row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 3)")

ingestMethodDefRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Int, Word32, Word32, Word32)
ingestMethodDefRow env (r, cols) = case cols of
  [rva, _impl, _fl, nameI, sigI, paramList] -> do
    checkStrIdx "MethodDef" env r nameI
    checkBlobIdx "MethodDef" env r sigI
    checkRid "MethodDef" env r 8 paramList
    Right (r, rva, nameI, sigI)
  _ -> Left ("MethodDef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 6)")

ingestParamRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Word16, Word32)
ingestParamRow env (r, cols) = case cols of
  [_flags, seq_, nameI] -> do
    checkStrIdx "Param" env r nameI
    Right (fromIntegral seq_, nameI)
  _ -> Left ("Param row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 3)")

ingestMemberRefRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Int, Word32, Word32, Word32)
ingestMemberRefRow env (r, cols) = case cols of
  [cls, nameI, sigI] -> do
    _ <- decodeCoded "MemberRef" env r 3 [2, 1, 3, 6, 27] cls
    checkStrIdx "MemberRef" env r nameI
    checkBlobIdx "MemberRef" env r sigI
    Right (r, cls, nameI, sigI)
  _ -> Left ("MemberRef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 3)")

-- | Validate one CustomAttribute row (ECMA-335 II.22.10): the
-- parent must resolve through @HasCustomAttribute@, the type through
-- @CustomAttributeType@, and the value must sit inside #Blob.
ingestCustomAttrRow :: TablesEnv -> (Int, [Word32]) -> Either String ()
ingestCustomAttrRow env (r, cols) = case cols of
  [parent, typ, valI] -> do
    _ <- decodeCoded "CustomAttribute" env r 5 hasCustomAttributeTables parent
    -- @CustomAttributeType@ tags (MethodDef = 2, MemberRef = 3) are
    -- not dense indices, so they decode outside 'decodeCoded'.
    _ <- case typ .&. 7 of
      2 -> checkRid "CustomAttribute" env r 6 (typ `shiftR` 3)
      3 -> checkRid "CustomAttribute" env r 10 (typ `shiftR` 3)
      t -> Left ("CustomAttribute row " ++ show r
        ++ ": CustomAttributeType tag " ++ show t
        ++ " is not MethodDef (2) or MemberRef (3)")
    checkBlobIdx "CustomAttribute" env r valI
  _ -> Left ("CustomAttribute row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 3)")

ingestSingleColBlob :: TablesEnv -> String -> (Int, [Word32])
  -> Either String Word32
ingestSingleColBlob env ctx (r, cols) = case cols of
  [sigI] -> do
    checkBlobIdx ctx env r sigI
    Right sigI
  _ -> Left (ctx ++ " row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 1)")

-- | Validate one @ModuleRef@ row (ECMA-335 II.22.31): a single
-- @#Strings@ module-name index.
ingestModuleRefRow :: TablesEnv -> (Int, [Word32]) -> Either String ()
ingestModuleRefRow env (r, cols) = case cols of
  [nameI] -> checkStrIdx "ModuleRef" env r nameI
  _ -> Left ("ModuleRef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 1)")

-- | Validate one @ImplMap@ row (ECMA-335 II.22.20): MappingFlags,
-- forwarded @MethodDef@ row, import name in @#Strings@, and @ModuleRef@
-- simple RID scope.
ingestImplMapRow :: TablesEnv -> (Int, [Word32]) -> Either String ()
ingestImplMapRow env (r, cols) = case cols of
  [_flags, member, nameI, scope] -> do
    (t, _) <- decodeCoded "ImplMap" env r 1 [4, 6] member
    if t /= 6
      then Left ("ImplMap row " ++ show r
        ++ " forwards a non-MethodDef target")
      else Right ()
    checkStrIdx "ImplMap" env r nameI
    let modCount = lookupRows env 26
    if scope >= 1 && fromIntegral scope <= modCount
      then Right ()
      else Left ("ImplMap row " ++ show r
        ++ " has an out-of-range ModuleRef import scope")
  _ -> Left ("ImplMap row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 4)")

ingestAssemblyRow :: TablesEnv -> (Int, [Word32]) -> Either String Word32
ingestAssemblyRow env (r, cols) = case cols of
  [_hash, _maj, _min, _bld, _rev, _fl, pkI, nameI, _cult] -> do
    checkBlobIdx "Assembly" env r pkI
    checkStrIdx "Assembly" env r nameI
    Right nameI
  _ -> Left ("Assembly row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 9)")

ingestAssemblyRefRow :: TablesEnv -> (Int, [Word32]) -> Either String Word32
ingestAssemblyRefRow env (r, cols) = case cols of
  [_maj, _min, _bld, _rev, _fl, pkI, nameI, _cult, _hash] -> do
    checkBlobIdx "AssemblyRef" env r pkI
    checkStrIdx "AssemblyRef" env r nameI
    Right nameI
  _ -> Left ("AssemblyRef row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 9)")

ingestMethodSpecRow :: TablesEnv -> (Int, [Word32])
  -> Either String (Int, Word32, Word32)
ingestMethodSpecRow env (r, cols) = case cols of
  [meth, instI] -> do
    _ <- decodeCoded "MethodSpec" env r 1 [6, 10] meth
    checkBlobIdx "MethodSpec" env r instI
    Right (r, meth, instI)
  _ -> Left ("MethodSpec row " ++ show r ++ " has "
    ++ show (length cols) ++ " columns (expected 2)")

-- ---------------------------------------------------------------------------
-- ECMA-335 II.22 sort invariants (only where the Sorted bit claims them)
-- ---------------------------------------------------------------------------

checkSortedPairs :: String -> TablesEnv -> [(String, Int)] -> Either String ()
checkSortedPairs what _env pairs = go pairs
  where
    go :: [(String, Int)] -> Either String ()
    go [] = Right ()
    go [_] = Right ()
    go ((k1, r1) : rest@((k2, _r2) : _)) =
      if k1 <= k2
        then go rest
        else Left ("table " ++ what ++ " claims Sorted but row " ++ show r1
          ++ " sorts after row " ++ show (r1 + 1))

-- | Resolve (namespace, name) keys for TypeDef/TypeRef rows in row order.
nsNameKeys :: TablesEnv -> [(Word32, Word32, Word32)] -> String
  -> Either String [(String, Int)]
nsNameKeys env rows what = mapM key (zip [1 ..] rows)
  where
    key :: (Int, (Word32, Word32, Word32)) -> Either String (String, Int)
    key (r, (_scope, nameI, nsI)) = do
      ns <- resolveString env nsI
      nm <- resolveString env nameI
      if null nm && what == "TypeDef" && r == 1
        then Right ("\0module", r)
        else Right (ns ++ "\0" ++ nm, r)

checkSortInvariants :: TablesEnv -> Word32 -> Word32 -> Either String TablesEnv
checkSortInvariants env sortedLo sortedHi = do
  if validHas sortedLo sortedHi 2
    then do
      keys <- nsNameKeys env (teTypeDefs env) "TypeDef"
      checkSortedPairs "TypeDef" env keys
    else Right ()
  if validHas sortedLo sortedHi 1
    then do
      keys <- nsNameKeys env (teTypeRefs env) "TypeRef"
      checkSortedPairs "TypeRef" env keys
    else Right ()
  if validHas sortedLo sortedHi 10
    then do
      keys <- mapM memberKey (zip [1 ..] (teMemberRefs env))
      checkSortedPairs "MemberRef" env keys
    else Right ()
  Right env
  where
    memberKey :: (Int, (Int, Word32, Word32, Word32))
      -> Either String (String, Int)
    memberKey (r, (_rid, cls, nameI, _sig)) = do
      nm <- resolveString env nameI
      Right (show cls ++ "\0" ++ nm, r)

-- ---------------------------------------------------------------------------
-- Blob signatures: parse + canonical re-encode (round-trip check)
-- ---------------------------------------------------------------------------

data SigType
  = STVoid
  | STBool
  | STChar
  | STI1
  | STU1
  | STI2
  | STU2
  | STI4
  | STU4
  | STI8
  | STU8
  | STR4
  | STR8
  | STString
  | STObject
  | STTypedRef
  | STInt
  | STUInt
  | STPtr SigType
  | STByRef SigType
  | STValueType Word32
  | STClass Word32
  | STVar Word32
  | STMVar Word32
  | STSzArray SigType
  | STArray SigType Word32 [Word32] [Int]
  | STGenericInst Bool Word32 Word32 [SigType]
  | STFnPtr MethodSig
  | STMod Bool Word32 SigType
  deriving (Eq, Show)

data RetType
  = RetVoid
  | RetTypedRef
  | RetByRef SigType
  | RetType SigType
  deriving (Eq, Show)

data SigParam
  = SPSentinel
  | SPType SigType
  deriving (Eq, Show)

data MethodSig = MethodSig
  { msCc :: Word8
  , msGenParams :: Word32
  , msRet :: RetType
  , msParams :: [SigParam]
  } deriving (Eq, Show)

data LocalVar = LocalVar
  { lvPinned :: Bool
  , lvByRef :: Bool
  , lvType :: SigType
  } deriving (Eq, Show)

-- Compressed unsigned integer over a byte list.
decComp :: [Word8] -> Either String (Word32, [Word8])
decComp [] = Left "truncated compressed integer in signature"
decComp (b0 : rest)
  | b0 .&. 0x80 == 0 = Right (fromIntegral b0 :: Word32, rest)
  | b0 .&. 0xC0 == 0x80 = case rest of
      (b1 : rest2) ->
        let hi = fromIntegral (b0 .&. 0x3F) :: Word32
            lo = fromIntegral b1 :: Word32
        in Right ((hi `shiftL` 8) .|. lo, rest2)
      [] -> Left "truncated 2-byte compressed integer in signature"
  | b0 .&. 0xE0 == 0xC0 = case rest of
      (b1 : b2 : b3 : rest4) ->
        let w0 = fromIntegral (b0 .&. 0x1F) :: Word32
            w1 = fromIntegral b1 :: Word32
            w2 = fromIntegral b2 :: Word32
            w3 = fromIntegral b3 :: Word32
        in Right ((w0 `shiftL` 24) .|. (w1 `shiftL` 16)
          .|. (w2 `shiftL` 8) .|. w3, rest4)
      _ -> Left "truncated 4-byte compressed integer in signature"
  | otherwise = Left "invalid compressed integer first byte in signature"

-- Compressed signed integer (ECMA-335 II.23.2 zigzag-ish form).
decCompSigned :: [Word8] -> Either String (Int, [Word8])
decCompSigned bs = do
  (u, rest) <- decComp bs
  let v = fromIntegral (u `shiftR` 1) :: Int
  if u .&. 1 == 0
    then Right (v, rest)
    else Right (-v, rest)

isCustomMod :: Word8 -> Bool
isCustomMod b = b == 0x1F || b == 0x20

-- | Maximum structural nesting of a decoded signature type. A blob of
-- @SZARRAY@/@PTR@/@GENERICINST@ prefixes can otherwise force recursion
-- proportional to the blob length (stack exhaustion on hostile input);
-- every nesting step now consumes one unit of this budget and refuses
-- fail-closed. Legitimate writer types nest far shallower.
maxSigDepth :: Int
maxSigDepth = 64

-- | Maximum CustomMod prefix run on one type (same rationale: the
-- modifier spine becomes nested @STMod@ nodes of that depth).
maxCustomMods :: Int
maxCustomMods = 32

checkSigDepth :: Int -> Either String ()
checkSigDepth depth
  | depth > maxSigDepth =
      Left ("signature type exceeds maximum nesting depth "
        ++ show maxSigDepth)
  | otherwise = Right ()

-- | A declared element count larger than the remaining byte count is
-- certainly truncated (every element consumes at least one byte), so
-- refuse before recursing count-many times over a short blob.
checkCountFits :: String -> Word32 -> [Word8] -> Either String ()
checkCountFits what n bs
  | fromIntegral n > length bs =
      Left ("truncated " ++ what ++ ": declared count " ++ show n
        ++ " exceeds remaining signature bytes " ++ show (length bs))
  | otherwise = Right ()

decCustomMods :: [Word8] -> Either String ([(Bool, Word32)], [Word8])
decCustomMods bs = go bs []
  where
    go :: [Word8] -> [(Bool, Word32)] -> Either String ([(Bool, Word32)], [Word8])
    go [] acc = Right (reverse acc, [])
    go allBs@(b : rest) acc
      | isCustomMod b =
          if length acc >= maxCustomMods
            then Left ("signature type exceeds maximum CustomMod count "
              ++ show maxCustomMods)
            else case rest of
              [] -> Left "truncated CustomMod in signature"
              _ -> do
                (coded, rest2) <- decComp rest
                go rest2 ((b == 0x20, coded) : acc)
      | otherwise = Right (reverse acc, allBs)

applyMods :: [(Bool, Word32)] -> SigType -> SigType
applyMods [] t = t
applyMods ((req, c) : ms) t = STMod req c (applyMods ms t)

-- | Parse one type, consuming CustomMod* prefixes.
decType :: [Word8] -> Either String (SigType, [Word8])
decType = decTypeD 0

decTypeD :: Int -> [Word8] -> Either String (SigType, [Word8])
decTypeD depth bs = do
  checkSigDepth depth
  (mods, rest0) <- decCustomMods bs
  checkSigDepth (depth + length mods)
  (base, rest1) <- decTypeBaseD depth rest0
  Right (applyMods mods base, rest1)

decTypeBaseD :: Int -> [Word8] -> Either String (SigType, [Word8])
decTypeBaseD _depth [] = Left "truncated type in signature"
decTypeBaseD depth (b : rest) = case b of
  0x01 -> Right (STVoid, rest)
  0x02 -> Right (STBool, rest)
  0x03 -> Right (STChar, rest)
  0x04 -> Right (STI1, rest)
  0x05 -> Right (STU1, rest)
  0x06 -> Right (STI2, rest)
  0x07 -> Right (STU2, rest)
  0x08 -> Right (STI4, rest)
  0x09 -> Right (STU4, rest)
  0x0A -> Right (STI8, rest)
  0x0B -> Right (STU8, rest)
  0x0C -> Right (STR4, rest)
  0x0D -> Right (STR8, rest)
  0x0E -> Right (STString, rest)
  0x0F -> do
    (t, r) <- decTypeD (depth + 1) rest
    Right (STPtr t, r)
  0x10 -> do
    (t, r) <- decTypeD (depth + 1) rest
    Right (STByRef t, r)
  0x11 -> do
    (c, r) <- decComp rest
    Right (STValueType c, r)
  0x12 -> do
    (c, r) <- decComp rest
    Right (STClass c, r)
  0x13 -> do
    (n, r) <- decComp rest
    Right (STVar n, r)
  0x14 -> do
    (t, r1) <- decTypeD (depth + 1) rest
    (rank, r2) <- decComp r1
    if rank == 0
      then Left "ARRAY signature has rank 0"
      else Right ()
    (nSizes, r3) <- decComp r2
    (sizes, r4) <- decN nSizes r3
    (nLo, r5) <- decComp r4
    (los, r6) <- decNSigned nLo r5
    Right (STArray t rank sizes los, r6)
  0x15 -> do
    -- ECMA-335 II.23.2.12 @GENERICINST@: CLASS\/VALUETYPE marker,
    -- then the generic type's own @TypeDefOrRefOrSpecEncoded@ token,
    -- then the argument count and arguments. The token is
    -- load-bearing (it names the generic type), so it is kept.
    (kind, r1) <- decComp rest
    _ <- if kind == 0x11 || kind == 0x12
      then Right ()
      else Left ("GENERICINST has bad CLASS/VALUETYPE marker "
        ++ show kind ++ " (expected 0x11 or 0x12)")
    (headCoded, r2) <- decComp r1
    (genArgCount, r3) <- decComp r2
    if genArgCount == 0
      then Left "GENERICINST signature has zero generic arguments"
      else Right ()
    (args, r4) <- decNTypesD (depth + 1) genArgCount r3
    Right (STGenericInst (kind == 0x11) kind headCoded args, r4)
  0x16 -> Right (STTypedRef, rest)
  0x18 -> Right (STInt, rest)
  0x19 -> Right (STUInt, rest)
  -- ECMA-335 II.23.1.16: @FNPTR@ is 0x1B, @OBJECT@ is 0x1C,
  -- @SZARRAY@ is 0x1D; 0x1A is unused.
  0x1B -> do
    (ms, r) <- decMethodSigD (depth + 1) rest
    Right (STFnPtr ms, r)
  0x1C -> Right (STObject, rest)
  0x1D -> do
    (t, r) <- decTypeD (depth + 1) rest
    Right (STSzArray t, r)
  0x1E -> do
    (n, r) <- decComp rest
    Right (STMVar n, r)
  _ -> Left ("unknown ELEMENT_TYPE 0x" ++ hex2 b ++ " in signature")

decN :: Word32 -> [Word8] -> Either String ([Word32], [Word8])
decN n bs = do
  checkCountFits "ARRAY size count" n bs
  go n bs []
  where
    go :: Word32 -> [Word8] -> [Word32] -> Either String ([Word32], [Word8])
    go 0 r acc = Right (reverse acc, r)
    go k r acc = do
      (v, r1) <- decComp r
      go (k - 1) r1 (v : acc)

decNSigned :: Word32 -> [Word8] -> Either String ([Int], [Word8])
decNSigned n bs = do
  checkCountFits "ARRAY lower-bound count" n bs
  go n bs []
  where
    go :: Word32 -> [Word8] -> [Int] -> Either String ([Int], [Word8])
    go 0 r acc = Right (reverse acc, r)
    go k r acc = do
      (v, r1) <- decCompSigned r
      go (k - 1) r1 (v : acc)

decNTypesD :: Int -> Word32 -> [Word8] -> Either String ([SigType], [Word8])
decNTypesD depth n bs = do
  checkCountFits "generic argument count" n bs
  go n bs []
  where
    go :: Word32 -> [Word8] -> [SigType] -> Either String ([SigType], [Word8])
    go 0 r acc = Right (reverse acc, r)
    go k r acc = do
      (t, r1) <- decTypeD depth r
      go (k - 1) r1 (t : acc)

-- | Parse a return type. CustomMod* prefixes are consumed exactly once;
-- the plain-type fallback uses decTypeBase (not decType) so the same mod
-- bytes are never parsed twice (which would break re-encoding).
decRetTypeD :: Int -> [Word8] -> Either String (RetType, [Word8])
decRetTypeD depth bs = do
  checkSigDepth depth
  (mods, rest0) <- decCustomMods bs
  checkSigDepth (depth + length mods)
  case rest0 of
    [] -> Left "truncated return type in signature"
    (0x01 : r) ->
      Right (if null mods then RetVoid else RetType (applyMods mods STVoid), r)
    (0x16 : r) ->
      Right (if null mods then RetTypedRef
        else RetType (applyMods mods STTypedRef), r)
    (0x10 : r) -> do
      (t, r2) <- decTypeD (depth + 1) r
      Right (RetByRef (applyMods mods t), r2)
    _ -> do
      (base, r) <- decTypeBaseD depth rest0
      Right (RetType (applyMods mods base), r)

decMethodSig :: [Word8] -> Either String (MethodSig, [Word8])
decMethodSig = decMethodSigD 0

decMethodSigD :: Int -> [Word8] -> Either String (MethodSig, [Word8])
decMethodSigD _depth [] = Left "truncated method signature"
decMethodSigD depth (cc : rest0) = do
  checkSigDepth depth
  let low = cc .&. 0x0F
  if low /= 0x00 && low /= 0x05
    then Left ("bad method calling convention 0x" ++ hex2 cc)
    else Right ()
  (genP, rest1) <-
    if cc .&. 0x10 /= 0
      then decComp rest0
      else Right (0, rest0)
  (paramCount, rest2) <- decComp rest1
  (ret, rest3) <- decRetTypeD depth rest2
  (params, rest4) <- decParamsD depth paramCount (low == 0x05) rest3
  Right (MethodSig cc genP ret params, rest4)

decParamsD :: Int -> Word32 -> Bool -> [Word8]
  -> Either String ([SigParam], [Word8])
decParamsD depth n vararg bs = do
  checkCountFits "method parameter count" n bs
  go n bs []
  where
    go :: Word32 -> [Word8] -> [SigParam] -> Either String ([SigParam], [Word8])
    go 0 r acc = Right (reverse acc, r)
    go _k [] _acc = Left ("method signature declares " ++ show n
      ++ " more parameter(s) than present")
    go k (0x41 : rest) acc
      | vararg = go (k - 1) rest (SPSentinel : acc)
      | otherwise = Left "SENTINEL marker in non-vararg method signature"
    go k r acc = do
      (t, r1) <- decTypeD depth r
      go (k - 1) r1 (SPType t : acc)

decFieldSig :: [Word8] -> Either String (SigType, [Word8])
decFieldSig [] = Left "truncated field signature"
decFieldSig (0x06 : rest) = decTypeD 0 rest
decFieldSig _ = Left "field signature does not start with 0x06"

decLocalVarD :: Int -> [Word8] -> Either String (LocalVar, [Word8])
decLocalVarD depth bs = do
  checkSigDepth depth
  (mods, rest0) <- decCustomMods bs
  checkSigDepth (depth + length mods)
  let (pinned, rest1) = case rest0 of
        (0x45 : r) -> (True, r)
        _ -> (False, rest0)
      (byref, rest2) = case rest1 of
        (0x10 : r) -> (True, r)
        _ -> (False, rest1)
  (t, rest3) <- decTypeD depth rest2
  Right (LocalVar pinned byref (applyMods mods t), rest3)

decNLocals :: Word32 -> [Word8] -> Either String ([LocalVar], [Word8])
decNLocals n bs = do
  checkCountFits "local-var count" n bs
  go n bs []
  where
    go :: Word32 -> [Word8] -> [LocalVar] -> Either String ([LocalVar], [Word8])
    go 0 r acc = Right (reverse acc, r)
    go k r acc = do
      (l, r1) <- decLocalVarD 0 r
      go (k - 1) r1 (l : acc)

decLocalVarSig :: [Word8] -> Either String ([LocalVar], [Word8])
decLocalVarSig [] = Left "truncated local-var signature"
decLocalVarSig (0x07 : rest) = do
  (count, r1) <- decComp rest
  decNLocals count r1
decLocalVarSig _ = Left "local-var signature does not start with 0x07"

decInstantiation :: [Word8] -> Either String ([SigType], [Word8])
decInstantiation [] = Left "truncated generic instantiation"
decInstantiation (0x0A : rest) = do
  (count, r1) <- decComp rest
  decNTypesD 0 count r1
decInstantiation _ = Left "generic instantiation does not start with 0x0A"

-- ---------------------------------------------------------------------------
-- Canonical signature re-encoding (byte-exact round-trip)
-- ---------------------------------------------------------------------------

-- | Canonical minimal compressed-unsigned encoding.
encComp :: Word32 -> Either String [Word8]
encComp v
  | v < 0x80 = Right [fromIntegral v]
  | v < 0x4000 = Right
      [ fromIntegral (0x80 .|. (v `shiftR` 8) :: Word32)
      , fromIntegral (v .&. 0xFF :: Word32) ]
  | v < 0x20000000 = Right
      [ fromIntegral (0xC0 .|. (v `shiftR` 24) :: Word32)
      , fromIntegral ((v `shiftR` 16) .&. 0xFF :: Word32)
      , fromIntegral ((v `shiftR` 8) .&. 0xFF :: Word32)
      , fromIntegral (v .&. 0xFF :: Word32) ]
  | otherwise = Left ("value " ++ show v
    ++ " out of range for compressed integer")

encCompSigned :: Int -> Either String [Word8]
encCompSigned v
  | v >= 0 =
      if v > 0x1FFFFFFF
        then Left ("signed value " ++ show v
          ++ " out of range for compressed integer")
        else encComp (fromIntegral v * 2)
  | otherwise =
      if v < -0x20000000
        then Left ("signed value " ++ show v
          ++ " out of range for compressed integer")
        else encComp (fromIntegral (-v) * 2 + 1)

encMods :: [(Bool, Word32)] -> Either String [Word8]
encMods [] = Right []
encMods ((req, c) : ms) = do
  rest <- encMods ms
  ci <- encComp c
  Right ((if req then 0x20 else 0x1F) : ci ++ rest)

splitMods :: SigType -> ([(Bool, Word32)], SigType)
splitMods (STMod req c t) =
  let (ms, base) = splitMods t
  in ((req, c) : ms, base)
splitMods t = ([], t)

encType :: SigType -> Either String [Word8]
encType t = do
  let (mods, base) = splitMods t
  mp <- encMods mods
  bp <- encTypeBase base
  Right (mp ++ bp)

encTypeBase :: SigType -> Either String [Word8]
encTypeBase t = case t of
  STVoid -> Right [0x01]
  STBool -> Right [0x02]
  STChar -> Right [0x03]
  STI1 -> Right [0x04]
  STU1 -> Right [0x05]
  STI2 -> Right [0x06]
  STU2 -> Right [0x07]
  STI4 -> Right [0x08]
  STU4 -> Right [0x09]
  STI8 -> Right [0x0A]
  STU8 -> Right [0x0B]
  STR4 -> Right [0x0C]
  STR8 -> Right [0x0D]
  STString -> Right [0x0E]
  STObject -> Right [0x1C]
  STTypedRef -> Right [0x16]
  STInt -> Right [0x18]
  STUInt -> Right [0x19]
  STPtr e -> do
    ep <- encType e
    Right (0x0F : ep)
  STByRef e -> do
    ep <- encType e
    Right (0x10 : ep)
  STValueType c -> do
    cp <- encComp c
    Right (0x11 : cp)
  STClass c -> do
    cp <- encComp c
    Right (0x12 : cp)
  STVar n -> do
    np <- encComp n
    Right (0x13 : np)
  STMVar n -> do
    np <- encComp n
    Right (0x1E : np)
  STSzArray e -> do
    ep <- encType e
    Right (0x1D : ep)
  STArray e rank sizes los -> do
    ep <- encType e
    rp <- encComp rank
    sp <- encComp (fromIntegral (length sizes) :: Word32)
    sps <- mapM encComp sizes
    lp <- encComp (fromIntegral (length los) :: Word32)
    lps <- mapM encCompSigned los
    Right (0x14 : ep ++ rp ++ sp ++ concat sps ++ lp ++ concat lps)
  STGenericInst _ kind headCoded args -> do
    kp <- encComp kind
    hp <- encComp headCoded
    ap <- encComp (fromIntegral (length args) :: Word32)
    aps <- mapM encType args
    Right (0x15 : kp ++ hp ++ ap ++ concat aps)
  STFnPtr ms -> do
    mp <- encMethodSig ms
    Right (0x1B : mp)
  STMod req c inner -> do
    mp <- encMods [(req, c)]
    ip <- encType inner
    Right (mp ++ ip)

encRetType :: RetType -> Either String [Word8]
encRetType r = case r of
  RetVoid -> Right [0x01]
  RetTypedRef -> Right [0x16]
  RetByRef t -> do
    tp <- encType t
    Right (0x10 : tp)
  RetType t -> encType t

encSigParam :: SigParam -> Either String [Word8]
encSigParam SPSentinel = Right [0x41]
encSigParam (SPType t) = encType t

encMethodSig :: MethodSig -> Either String [Word8]
encMethodSig ms = do
  gp <- if msCc ms .&. 0x10 /= 0
    then encComp (msGenParams ms)
    else Right []
  pc <- encComp (fromIntegral (length (msParams ms)) :: Word32)
  rp <- encRetType (msRet ms)
  pps <- mapM encSigParam (msParams ms)
  Right ([msCc ms] ++ gp ++ pc ++ rp ++ concat pps)

encFieldSig :: SigType -> Either String [Word8]
encFieldSig t = do
  tp <- encType t
  Right (0x06 : tp)

encLocalVar :: LocalVar -> Either String [Word8]
encLocalVar lv = do
  let (mods, base) = splitMods (lvType lv)
  mp <- encMods mods
  bp <- encTypeBase base
  Right (mp
    ++ (if lvPinned lv then [0x45] else [])
    ++ (if lvByRef lv then [0x10] else [])
    ++ bp)

encLocalVarSig :: [LocalVar] -> Either String [Word8]
encLocalVarSig lvs = do
  cp <- encComp (fromIntegral (length lvs) :: Word32)
  lps <- mapM encLocalVar lvs
  Right (0x07 : cp ++ concat lps)

encInstantiation :: [SigType] -> Either String [Word8]
encInstantiation args = do
  cp <- encComp (fromIntegral (length args) :: Word32)
  aps <- mapM encType args
  Right (0x0A : cp ++ concat aps)

-- | Decode a blob fully and require the canonical re-encoding to match
-- byte-for-byte, with no trailing bytes.
fullDecode :: String -> ([Word8] -> Either String (a, [Word8]))
  -> (a -> Either String [Word8]) -> ByteString -> Either String ()
fullDecode what dec enc raw = do
  _ <- fullDecodeAst what dec enc raw
  Right ()

fullDecodeAst :: String -> ([Word8] -> Either String (a, [Word8]))
  -> (a -> Either String [Word8]) -> ByteString -> Either String a
fullDecodeAst what dec enc raw = do
  let bytes = BS.unpack raw
  (ast, rest) <- case dec bytes of
    Left err -> Left (what ++ ": " ++ err)
    Right parsed -> Right parsed
  if not (null rest)
    then Left (what ++ ": " ++ show (length rest)
      ++ " trailing byte(s) after signature")
    else Right ()
  encBytes <- enc ast
  if encBytes == bytes
    then Right ast
    else Left (what ++ ": signature does not round-trip "
      ++ "(decode/re-encode mismatch)")

-- | Validate one @TypeDefOrRefOrSpec@ coded index from a signature
-- against the actual table row counts: tag 0/1/2 name TypeDef (2),
-- TypeRef (1) and TypeSpec (27); row 0 and rows past the table end
-- refuse. Decode alone cannot see this, so a bit-flipped coded byte
-- that still round-trips byte-exactly was previously accepted.
checkCodedType :: TablesEnv -> String -> Word32 -> Either String ()
checkCodedType env what coded =
  let tag = coded .&. 3
      rid = coded `shiftR` 2
      checkRow :: Word8 -> String -> Either String ()
      checkRow t name
        | rid == 0 = Left (what ++ ": TypeDefOrRefOrSpec coded index 0x"
            ++ hex8 coded ++ " names " ++ name ++ " row 0 (invalid)")
        | fromIntegral rid > lookupRows env t =
            Left (what ++ ": TypeDefOrRefOrSpec coded index 0x" ++ hex8 coded
              ++ " points at " ++ name ++ " row " ++ show rid
              ++ " out of range (only " ++ show (lookupRows env t) ++ " rows)")
        | otherwise = Right ()
  in case tag of
    0 -> checkRow 2 "TypeDef"
    1 -> checkRow 1 "TypeRef"
    2 -> checkRow 27 "TypeSpec"
    _ -> Left (what ++ ": TypeDefOrRefOrSpec coded index 0x" ++ hex8 coded
      ++ " has bad tag " ++ show tag)

validateSigType :: TablesEnv -> String -> SigType -> Either String ()
validateSigType env what t = case t of
  STPtr e -> validateSigType env what e
  STByRef e -> validateSigType env what e
  STValueType c -> checkCodedType env what c
  STClass c -> checkCodedType env what c
  STSzArray e -> validateSigType env what e
  STArray e _ _ _ -> validateSigType env what e
  STGenericInst _ _ headCoded args -> do
    checkCodedType env what headCoded
    mapM_ (validateSigType env what) args
  STFnPtr ms -> validateMethodSig env what ms
  STMod _ c e -> do
    checkCodedType env what c
    validateSigType env what e
  STVoid -> Right ()
  STBool -> Right ()
  STChar -> Right ()
  STI1 -> Right ()
  STU1 -> Right ()
  STI2 -> Right ()
  STU2 -> Right ()
  STI4 -> Right ()
  STU4 -> Right ()
  STI8 -> Right ()
  STU8 -> Right ()
  STR4 -> Right ()
  STR8 -> Right ()
  STString -> Right ()
  STObject -> Right ()
  STTypedRef -> Right ()
  STInt -> Right ()
  STUInt -> Right ()
  STVar _ -> Right ()
  STMVar _ -> Right ()

validateRetType :: TablesEnv -> String -> RetType -> Either String ()
validateRetType env what r = case r of
  RetVoid -> Right ()
  RetTypedRef -> Right ()
  RetByRef t -> validateSigType env what t
  RetType t -> validateSigType env what t

validateMethodSig :: TablesEnv -> String -> MethodSig -> Either String ()
validateMethodSig env what ms = do
  validateRetType env what (msRet ms)
  mapM_ validateParam (msParams ms)
  where
    validateParam :: SigParam -> Either String ()
    validateParam SPSentinel = Right ()
    validateParam (SPType t) = validateSigType env what t

-- | Bounded standalone type-signature check (decode, depth cap and
-- canonical round-trip) for fuzz corpora that are not whole DLLs.
checkTypeSigBytes :: ByteString -> Either String ()
checkTypeSigBytes raw =
  fullDecode "type signature" decType encType raw

-- | Bounded standalone method-signature check (see 'checkTypeSigBytes').
checkMethodSigBytes :: ByteString -> Either String ()
checkMethodSigBytes raw =
  fullDecode "method signature" decMethodSig encMethodSig raw

checkSignatures :: TablesEnv -> Either String TablesEnv
checkSignatures env = do
  mapM_ (checkMethodDefSigBlob env) (teMethodDefs env)
  mapM_ (checkMemberRefSigBlob env) (teMemberRefs env)
  mapM_ (checkStandAloneSigBlob env) (teStandAloneSigs env)
  mapM_ (checkTypeSpecSigBlob env) (teTypeSpecs env)
  mapM_ (checkMethodSpecBlob env) (teMethodSpecs env)
  Right env

checkMethodDefSigBlob :: TablesEnv -> (Int, Word32, Word32, Word32)
  -> Either String ()
checkMethodDefSigBlob env (rid, _rva, _name, sigI) = do
  raw <- resolveBlob (teBlob env) sigI
  let ctx = "MethodDef row " ++ show rid ++ " MethodDefSig"
  ms <- fullDecodeAst ctx decMethodSig encMethodSig raw
  validateMethodSig env ctx ms

checkMemberRefSigBlob :: TablesEnv -> (Int, Word32, Word32, Word32)
  -> Either String ()
checkMemberRefSigBlob env (rid, _cls, _name, sigI) = do
  raw <- resolveBlob (teBlob env) sigI
  let ctx = "MemberRef row " ++ show rid ++ " signature"
  case BS.unpack raw of
    (0x06 : _) -> do
      t <- fullDecodeAst ctx decFieldSig encFieldSig raw
      validateSigType env ctx t
    _ -> do
      ms <- fullDecodeAst ctx decMethodSig encMethodSig raw
      validateMethodSig env ctx ms

checkStandAloneSigBlob :: TablesEnv -> (Int, Word32) -> Either String ()
checkStandAloneSigBlob env (rid, sigI) = do
  raw <- resolveBlob (teBlob env) sigI
  let ctx = "StandAloneSig row " ++ show rid ++ " signature"
  case BS.unpack raw of
    (0x07 : _) -> do
      lvs <- fullDecodeAst ctx decLocalVarSig encLocalVarSig raw
      mapM_ (validateSigType env ctx . lvType) lvs
    (0x06 : _) -> do
      t <- fullDecodeAst ctx decFieldSig encFieldSig raw
      validateSigType env ctx t
    _ -> do
      ms <- fullDecodeAst ctx decMethodSig encMethodSig raw
      validateMethodSig env ctx ms

checkTypeSpecSigBlob :: TablesEnv -> (Int, Word32) -> Either String ()
checkTypeSpecSigBlob env (rid, sigI) = do
  raw <- resolveBlob (teBlob env) sigI
  let ctx = "TypeSpec row " ++ show rid ++ " type"
  t <- fullDecodeAst ctx decType encType raw
  validateSigType env ctx t

checkMethodSpecBlob :: TablesEnv -> (Int, Word32, Word32) -> Either String ()
checkMethodSpecBlob env (rid, _meth, instI) = do
  raw <- resolveBlob (teBlob env) instI
  let ctx = "MethodSpec row " ++ show rid ++ " instantiation"
  args <- fullDecodeAst ctx decInstantiation encInstantiation raw
  mapM_ (validateSigType env ctx) args

-- ---------------------------------------------------------------------------
-- CIL opcode table (grounded against ECMA-335 III; unassigned bytes are
-- rejected, never guessed)
-- ---------------------------------------------------------------------------

data Operand
  = OpNone
  | OpU8
  | OpI8
  | OpU16
  | OpI32
  | OpI64
  | OpF32
  | OpF64
  | OpToken
  | OpBr8
  | OpBr32
  | OpSwitch
  deriving (Eq, Show)

data OpFlow
  = FNext
  | FJump
  | FCondJump
  | FSwitch
  | FReturn
  | FLeave
  deriving (Eq, Show)

-- | Full opcode info keyed by (firstByte * 256 + secondByte) for 0xFE
-- prefixes, or just the single byte value.
opInfo :: Word16 -> Maybe (String, Operand, OpEffect, OpFlow)
opInfo w = case w of
  0x00 -> Just ("nop", OpNone, EffFixed 0 0, FNext)
  0x01 -> Just ("break", OpNone, EffFixed 0 0, FNext)
  0x02 -> Just ("ldarg.0", OpNone, EffFixed 0 1, FNext)
  0x03 -> Just ("ldarg.1", OpNone, EffFixed 0 1, FNext)
  0x04 -> Just ("ldarg.2", OpNone, EffFixed 0 1, FNext)
  0x05 -> Just ("ldarg.3", OpNone, EffFixed 0 1, FNext)
  0x06 -> Just ("ldloc.0", OpNone, EffFixed 0 1, FNext)
  0x07 -> Just ("ldloc.1", OpNone, EffFixed 0 1, FNext)
  0x08 -> Just ("ldloc.2", OpNone, EffFixed 0 1, FNext)
  0x09 -> Just ("ldloc.3", OpNone, EffFixed 0 1, FNext)
  0x0A -> Just ("stloc.0", OpNone, EffFixed 1 0, FNext)
  0x0B -> Just ("stloc.1", OpNone, EffFixed 1 0, FNext)
  0x0C -> Just ("stloc.2", OpNone, EffFixed 1 0, FNext)
  0x0D -> Just ("stloc.3", OpNone, EffFixed 1 0, FNext)
  0x0E -> Just ("ldarg.s", OpU8, EffFixed 0 1, FNext)
  0x0F -> Just ("ldarga.s", OpU8, EffFixed 0 1, FNext)
  0x10 -> Just ("starg.s", OpU8, EffFixed 1 0, FNext)
  0x11 -> Just ("ldloc.s", OpU8, EffFixed 0 1, FNext)
  -- ECMA-335 overloads 0x12\/0x13\/0x14 as the @unaligned.\/@volatile.\/
  -- @tail.@ prefixes. The Day-1 emitter never produces those prefixes
  -- (@volatile.@ is invalid on @call@, and no Day-1 body needs
  -- @unaligned.\/@tail.@), so these bytes always decode as the base
  -- instructions here. A future emitter change would fail loudly in
  -- branch validation, not silently.
  0x12 -> Just ("ldloca.s", OpU8, EffFixed 0 1, FNext)
  0x13 -> Just ("stloc.s", OpU8, EffFixed 1 0, FNext)
  0x14 -> Just ("ldnull", OpNone, EffFixed 0 1, FNext)
  0x15 -> Just ("ldc.i4.m1", OpNone, EffFixed 0 1, FNext)
  0x16 -> Just ("ldc.i4.0", OpNone, EffFixed 0 1, FNext)
  0x17 -> Just ("ldc.i4.1", OpNone, EffFixed 0 1, FNext)
  0x18 -> Just ("ldc.i4.2", OpNone, EffFixed 0 1, FNext)
  0x19 -> Just ("ldc.i4.3", OpNone, EffFixed 0 1, FNext)
  0x1A -> Just ("ldc.i4.4", OpNone, EffFixed 0 1, FNext)
  0x1B -> Just ("ldc.i4.5", OpNone, EffFixed 0 1, FNext)
  0x1C -> Just ("ldc.i4.6", OpNone, EffFixed 0 1, FNext)
  0x1D -> Just ("ldc.i4.7", OpNone, EffFixed 0 1, FNext)
  0x1E -> Just ("ldc.i4.8", OpNone, EffFixed 0 1, FNext)
  0x1F -> Just ("ldc.i4.s", OpI8, EffFixed 0 1, FNext)
  0x20 -> Just ("ldc.i4", OpI32, EffFixed 0 1, FNext)
  0x21 -> Just ("ldc.i8", OpI64, EffFixed 0 1, FNext)
  0x22 -> Just ("ldc.r4", OpF32, EffFixed 0 1, FNext)
  0x23 -> Just ("ldc.r8", OpF64, EffFixed 0 1, FNext)
  0x25 -> Just ("dup", OpNone, EffFixed 0 1, FNext)
  0x26 -> Just ("pop", OpNone, EffFixed 1 0, FNext)
  0x27 -> Just ("jmp", OpToken, EffJmp, FReturn)
  0x28 -> Just ("call", OpToken, EffCall, FNext)
  0x29 -> Just ("calli", OpToken, EffCalli, FNext)
  0x2A -> Just ("ret", OpNone, EffRet, FReturn)
  0x2B -> Just ("br.s", OpBr8, EffFixed 0 0, FJump)
  0x2C -> Just ("brfalse.s", OpBr8, EffFixed 1 0, FCondJump)
  0x2D -> Just ("brtrue.s", OpBr8, EffFixed 1 0, FCondJump)
  0x2E -> Just ("beq.s", OpBr8, EffFixed 2 0, FCondJump)
  0x2F -> Just ("bge.s", OpBr8, EffFixed 2 0, FCondJump)
  0x30 -> Just ("bgt.s", OpBr8, EffFixed 2 0, FCondJump)
  0x31 -> Just ("ble.s", OpBr8, EffFixed 2 0, FCondJump)
  0x32 -> Just ("blt.s", OpBr8, EffFixed 2 0, FCondJump)
  0x33 -> Just ("bne.un.s", OpBr8, EffFixed 2 0, FCondJump)
  0x34 -> Just ("bge.un.s", OpBr8, EffFixed 2 0, FCondJump)
  0x35 -> Just ("bgt.un.s", OpBr8, EffFixed 2 0, FCondJump)
  0x36 -> Just ("ble.un.s", OpBr8, EffFixed 2 0, FCondJump)
  0x37 -> Just ("blt.un.s", OpBr8, EffFixed 2 0, FCondJump)
  0x38 -> Just ("br", OpBr32, EffFixed 0 0, FJump)
  0x39 -> Just ("brfalse", OpBr32, EffFixed 1 0, FCondJump)
  0x3A -> Just ("brtrue", OpBr32, EffFixed 1 0, FCondJump)
  0x3B -> Just ("beq", OpBr32, EffFixed 2 0, FCondJump)
  0x3C -> Just ("bge", OpBr32, EffFixed 2 0, FCondJump)
  0x3D -> Just ("bgt", OpBr32, EffFixed 2 0, FCondJump)
  0x3E -> Just ("ble", OpBr32, EffFixed 2 0, FCondJump)
  0x3F -> Just ("blt", OpBr32, EffFixed 2 0, FCondJump)
  0x40 -> Just ("bne.un", OpBr32, EffFixed 2 0, FCondJump)
  0x41 -> Just ("bge.un", OpBr32, EffFixed 2 0, FCondJump)
  0x42 -> Just ("bgt.un", OpBr32, EffFixed 2 0, FCondJump)
  0x43 -> Just ("ble.un", OpBr32, EffFixed 2 0, FCondJump)
  0x44 -> Just ("blt.un", OpBr32, EffFixed 2 0, FCondJump)
  0x45 -> Just ("switch", OpSwitch, EffFixed 1 0, FSwitch)
  0x46 -> Just ("ldind.i1", OpNone, EffFixed 1 1, FNext)
  0x47 -> Just ("ldind.u1", OpNone, EffFixed 1 1, FNext)
  0x48 -> Just ("ldind.i2", OpNone, EffFixed 1 1, FNext)
  0x49 -> Just ("ldind.u2", OpNone, EffFixed 1 1, FNext)
  0x4A -> Just ("ldind.i4", OpNone, EffFixed 1 1, FNext)
  0x4B -> Just ("ldind.u4", OpNone, EffFixed 1 1, FNext)
  0x4C -> Just ("ldind.i8", OpNone, EffFixed 1 1, FNext)
  0x4D -> Just ("ldind.i", OpNone, EffFixed 1 1, FNext)
  0x4E -> Just ("ldind.r4", OpNone, EffFixed 1 1, FNext)
  0x4F -> Just ("ldind.r8", OpNone, EffFixed 1 1, FNext)
  0x50 -> Just ("ldind.ref", OpNone, EffFixed 1 1, FNext)
  0x51 -> Just ("stind.ref", OpNone, EffFixed 2 0, FNext)
  0x52 -> Just ("stind.i1", OpNone, EffFixed 2 0, FNext)
  0x53 -> Just ("stind.i2", OpNone, EffFixed 2 0, FNext)
  0x54 -> Just ("stind.i4", OpNone, EffFixed 2 0, FNext)
  0x55 -> Just ("stind.i8", OpNone, EffFixed 2 0, FNext)
  0x56 -> Just ("stind.r4", OpNone, EffFixed 2 0, FNext)
  0x57 -> Just ("stind.r8", OpNone, EffFixed 2 0, FNext)
  0x58 -> Just ("add", OpNone, EffFixed 2 1, FNext)
  0x59 -> Just ("sub", OpNone, EffFixed 2 1, FNext)
  0x5A -> Just ("mul", OpNone, EffFixed 2 1, FNext)
  0x5B -> Just ("div", OpNone, EffFixed 2 1, FNext)
  0x5C -> Just ("div.un", OpNone, EffFixed 2 1, FNext)
  0x5D -> Just ("rem", OpNone, EffFixed 2 1, FNext)
  0x5E -> Just ("rem.un", OpNone, EffFixed 2 1, FNext)
  0x5F -> Just ("and", OpNone, EffFixed 2 1, FNext)
  0x60 -> Just ("or", OpNone, EffFixed 2 1, FNext)
  0x61 -> Just ("xor", OpNone, EffFixed 2 1, FNext)
  0x62 -> Just ("shl", OpNone, EffFixed 2 1, FNext)
  0x63 -> Just ("shr", OpNone, EffFixed 2 1, FNext)
  0x64 -> Just ("shr.un", OpNone, EffFixed 2 1, FNext)
  0x65 -> Just ("neg", OpNone, EffFixed 1 1, FNext)
  0x66 -> Just ("not", OpNone, EffFixed 1 1, FNext)
  0x67 -> Just ("conv.i1", OpNone, EffFixed 1 1, FNext)
  0x68 -> Just ("conv.i2", OpNone, EffFixed 1 1, FNext)
  0x69 -> Just ("conv.i4", OpNone, EffFixed 1 1, FNext)
  0x6A -> Just ("conv.i8", OpNone, EffFixed 1 1, FNext)
  0x6B -> Just ("conv.r4", OpNone, EffFixed 1 1, FNext)
  0x6C -> Just ("conv.r8", OpNone, EffFixed 1 1, FNext)
  0x6D -> Just ("conv.u4", OpNone, EffFixed 1 1, FNext)
  0x6E -> Just ("conv.u8", OpNone, EffFixed 1 1, FNext)
  0x6F -> Just ("callvirt", OpToken, EffCall, FNext)
  0x70 -> Just ("cpobj", OpToken, EffFixed 2 0, FNext)
  0x71 -> Just ("ldobj", OpToken, EffFixed 1 1, FNext)
  0x72 -> Just ("ldstr", OpToken, EffFixed 0 1, FNext)
  0x73 -> Just ("newobj", OpToken, EffNewObj, FNext)
  0x74 -> Just ("castclass", OpToken, EffFixed 1 1, FNext)
  0x75 -> Just ("isinst", OpToken, EffFixed 1 1, FNext)
  0x76 -> Just ("conv.r.un", OpNone, EffFixed 1 1, FNext)
  0x79 -> Just ("unbox", OpToken, EffFixed 1 1, FNext)
  0x7A -> Just ("throw", OpNone, EffThrow 1, FReturn)
  0x7B -> Just ("ldfld", OpToken, EffFixed 1 1, FNext)
  0x7C -> Just ("ldflda", OpToken, EffFixed 1 1, FNext)
  0x7D -> Just ("stfld", OpToken, EffFixed 2 0, FNext)
  0x7E -> Just ("ldsfld", OpToken, EffFixed 0 1, FNext)
  0x7F -> Just ("ldsflda", OpToken, EffFixed 0 1, FNext)
  0x80 -> Just ("stsfld", OpToken, EffFixed 1 0, FNext)
  0x81 -> Just ("stobj", OpToken, EffFixed 2 0, FNext)
  0x82 -> Just ("conv.ovf.i1.un", OpNone, EffFixed 1 1, FNext)
  0x83 -> Just ("conv.ovf.i2.un", OpNone, EffFixed 1 1, FNext)
  0x84 -> Just ("conv.ovf.i4.un", OpNone, EffFixed 1 1, FNext)
  0x85 -> Just ("conv.ovf.i8.un", OpNone, EffFixed 1 1, FNext)
  0x86 -> Just ("conv.ovf.u1.un", OpNone, EffFixed 1 1, FNext)
  0x87 -> Just ("conv.ovf.u2.un", OpNone, EffFixed 1 1, FNext)
  0x88 -> Just ("conv.ovf.u4.un", OpNone, EffFixed 1 1, FNext)
  0x89 -> Just ("conv.ovf.u8.un", OpNone, EffFixed 1 1, FNext)
  0x8A -> Just ("conv.ovf.i.un", OpNone, EffFixed 1 1, FNext)
  0x8B -> Just ("conv.ovf.u.un", OpNone, EffFixed 1 1, FNext)
  0x8C -> Just ("box", OpToken, EffFixed 1 1, FNext)
  0x8D -> Just ("newarr", OpToken, EffFixed 1 1, FNext)
  0x8E -> Just ("ldlen", OpNone, EffFixed 1 1, FNext)
  0x8F -> Just ("ldelema", OpToken, EffFixed 2 1, FNext)
  0x90 -> Just ("ldelem.i1", OpNone, EffFixed 2 1, FNext)
  0x91 -> Just ("ldelem.u1", OpNone, EffFixed 2 1, FNext)
  0x92 -> Just ("ldelem.i2", OpNone, EffFixed 2 1, FNext)
  0x93 -> Just ("ldelem.u2", OpNone, EffFixed 2 1, FNext)
  0x94 -> Just ("ldelem.i4", OpNone, EffFixed 2 1, FNext)
  0x95 -> Just ("ldelem.u4", OpNone, EffFixed 2 1, FNext)
  0x96 -> Just ("ldelem.i8", OpNone, EffFixed 2 1, FNext)
  0x97 -> Just ("ldelem.i", OpNone, EffFixed 2 1, FNext)
  0x98 -> Just ("ldelem.r4", OpNone, EffFixed 2 1, FNext)
  0x99 -> Just ("ldelem.r8", OpNone, EffFixed 2 1, FNext)
  0x9A -> Just ("ldelem.ref", OpNone, EffFixed 2 1, FNext)
  0x9B -> Just ("stelem.i", OpNone, EffFixed 3 0, FNext)
  0x9C -> Just ("stelem.i1", OpNone, EffFixed 3 0, FNext)
  0x9D -> Just ("stelem.i2", OpNone, EffFixed 3 0, FNext)
  0x9E -> Just ("stelem.i4", OpNone, EffFixed 3 0, FNext)
  0x9F -> Just ("stelem.i8", OpNone, EffFixed 3 0, FNext)
  0xA0 -> Just ("stelem.r4", OpNone, EffFixed 3 0, FNext)
  0xA1 -> Just ("stelem.r8", OpNone, EffFixed 3 0, FNext)
  0xA2 -> Just ("stelem.ref", OpNone, EffFixed 3 0, FNext)
  0xA3 -> Just ("ldelem", OpToken, EffFixed 2 1, FNext)
  0xA4 -> Just ("stelem", OpToken, EffFixed 3 0, FNext)
  0xA5 -> Just ("unbox.any", OpToken, EffFixed 1 1, FNext)
  0xB3 -> Just ("conv.ovf.i1", OpNone, EffFixed 1 1, FNext)
  0xB4 -> Just ("conv.ovf.u1", OpNone, EffFixed 1 1, FNext)
  0xB5 -> Just ("conv.ovf.i2", OpNone, EffFixed 1 1, FNext)
  0xB6 -> Just ("conv.ovf.u2", OpNone, EffFixed 1 1, FNext)
  0xB7 -> Just ("conv.ovf.i4", OpNone, EffFixed 1 1, FNext)
  0xB8 -> Just ("conv.ovf.u4", OpNone, EffFixed 1 1, FNext)
  0xB9 -> Just ("conv.ovf.i8", OpNone, EffFixed 1 1, FNext)
  0xBA -> Just ("conv.ovf.u8", OpNone, EffFixed 1 1, FNext)
  0xC2 -> Just ("refanyval", OpToken, EffFixed 1 1, FNext)
  0xC3 -> Just ("ckfinite", OpNone, EffFixed 1 1, FNext)
  0xC6 -> Just ("mkrefany", OpToken, EffFixed 1 1, FNext)
  0xD0 -> Just ("ldtoken", OpToken, EffFixed 0 1, FNext)
  0xD1 -> Just ("conv.u2", OpNone, EffFixed 1 1, FNext)
  0xD2 -> Just ("conv.u1", OpNone, EffFixed 1 1, FNext)
  0xD3 -> Just ("conv.i", OpNone, EffFixed 1 1, FNext)
  0xD4 -> Just ("conv.ovf.i", OpNone, EffFixed 1 1, FNext)
  0xD5 -> Just ("conv.ovf.u", OpNone, EffFixed 1 1, FNext)
  0xD6 -> Just ("add.ovf", OpNone, EffFixed 2 1, FNext)
  0xD7 -> Just ("add.ovf.un", OpNone, EffFixed 2 1, FNext)
  0xD8 -> Just ("mul.ovf", OpNone, EffFixed 2 1, FNext)
  0xD9 -> Just ("mul.ovf.un", OpNone, EffFixed 2 1, FNext)
  0xDA -> Just ("sub.ovf", OpNone, EffFixed 2 1, FNext)
  0xDB -> Just ("sub.ovf.un", OpNone, EffFixed 2 1, FNext)
  0xDC -> Just ("endfinally", OpNone, EffFixed 0 0, FReturn)
  0xDD -> Just ("leave", OpBr32, EffFixed 0 0, FLeave)
  0xDE -> Just ("leave.s", OpBr8, EffFixed 0 0, FLeave)
  0xDF -> Just ("stind.i", OpNone, EffFixed 2 0, FNext)
  0xE0 -> Just ("conv.u", OpNone, EffFixed 1 1, FNext)
  0xFE00 -> Just ("arglist", OpNone, EffFixed 0 1, FNext)
  0xFE01 -> Just ("ceq", OpNone, EffFixed 2 1, FNext)
  0xFE02 -> Just ("cgt", OpNone, EffFixed 2 1, FNext)
  0xFE03 -> Just ("cgt.un", OpNone, EffFixed 2 1, FNext)
  0xFE04 -> Just ("clt", OpNone, EffFixed 2 1, FNext)
  0xFE05 -> Just ("clt.un", OpNone, EffFixed 2 1, FNext)
  0xFE06 -> Just ("ldftn", OpToken, EffFixed 0 1, FNext)
  0xFE07 -> Just ("ldvirtftn", OpToken, EffFixed 1 1, FNext)
  0xFE09 -> Just ("ldarg", OpU16, EffFixed 0 1, FNext)
  0xFE0A -> Just ("ldarga", OpU16, EffFixed 0 1, FNext)
  0xFE0B -> Just ("starg", OpU16, EffFixed 1 0, FNext)
  0xFE0C -> Just ("ldloc", OpU16, EffFixed 0 1, FNext)
  0xFE0D -> Just ("ldloca", OpU16, EffFixed 0 1, FNext)
  0xFE0E -> Just ("stloc", OpU16, EffFixed 1 0, FNext)
  0xFE0F -> Just ("localloc", OpNone, EffFixed 1 1, FNext)
  0xFE11 -> Just ("endfilter", OpNone, EffFixed 1 0, FReturn)
  0xFE12 -> Just ("unaligned.", OpU8, EffFixed 0 0, FNext)
  0xFE13 -> Just ("volatile.", OpNone, EffFixed 0 0, FNext)
  0xFE14 -> Just ("tail.", OpNone, EffFixed 0 0, FNext)
  0xFE15 -> Just ("initobj", OpToken, EffFixed 1 0, FNext)
  0xFE16 -> Just ("constrained.", OpToken, EffFixed 0 0, FNext)
  0xFE17 -> Just ("cpblk", OpNone, EffFixed 3 0, FNext)
  0xFE18 -> Just ("initblk", OpNone, EffFixed 3 0, FNext)
  0xFE19 -> Just ("no.", OpU8, EffFixed 0 0, FNext)
  0xFE1A -> Just ("rethrow", OpNone, EffThrow 0, FReturn)
  0xFE1C -> Just ("sizeof", OpToken, EffFixed 0 1, FNext)
  0xFE1D -> Just ("refanytype", OpNone, EffFixed 1 1, FNext)
  0xFE1E -> Just ("readonly.", OpNone, EffFixed 0 0, FNext)
  _ -> Nothing

-- | Validate one metadata token operand against the tables present.
checkToken :: TablesEnv -> Word32 -> Int -> Word32 -> Either String ()
checkToken env rva off tok =
  case tok `shiftR` 24 of
    0x70 ->
      let uoff = fromIntegral (tok .&. 0x00FFFFFF) :: Int
      in if uoff < BS.length (teUs env)
        then Right ()
        else Left ("CIL at body RVA 0x" ++ hex8 rva ++ " offset " ++ show off
          ++ ": ldstr #US offset " ++ show uoff ++ " out of bounds (heap size "
          ++ show (BS.length (teUs env)) ++ ")")
    tb -> case tokenTable tb of
      Nothing -> Left ("CIL at body RVA 0x" ++ hex8 rva ++ " offset "
        ++ show off ++ ": bad metadata token 0x" ++ hex8 tok)
      Just t ->
        let rid = tok .&. 0x00FFFFFF
            n = lookupRows env t
        in if rid >= 1 && fromIntegral rid <= n
          then Right ()
          else Left ("CIL at body RVA 0x" ++ hex8 rva ++ " offset "
            ++ show off ++ ": token 0x" ++ hex8 tok ++ " row " ++ show rid
            ++ " out of range (" ++ tableIdName t ++ " has " ++ show n
            ++ " rows)")
  where
    tokenTable :: Word32 -> Maybe Word8
    tokenTable tb = case tb of
      0x01 -> Just 1
      0x02 -> Just 2
      0x04 -> Just 4
      0x06 -> Just 6
      0x08 -> Just 8
      0x0A -> Just 10
      0x11 -> Just 17
      0x1B -> Just 27
      0x20 -> Just 32
      0x23 -> Just 35
      0x2B -> Just 43
      _ -> Nothing

sext8 :: Word8 -> Int
sext8 v =
  let d = fromIntegral v :: Int
  in if d < 128 then d else d - 256

sext32 :: Word32 -> Int
sext32 w =
  let d = fromIntegral w :: Int
  in if d < 0x80000000 then d else d - 0x100000000

-- | Fail-closed @tail.@ shape gate over one decoded method body (see
-- the module header): every @tail.@ prefix must be followed (past any
-- further prefixes) by @call@\/@calli@\/@callvirt@, that call must be
-- immediately followed by @ret@ (ECMA-335 I.12.4.2.8.2.3), and no
-- @tail.@ may sit inside a protected try\/handler range (a tail call
-- must not discard a live handler frame). Ranges are @(offset,
-- length)@ pairs over method-body code offsets.
checkTailCallRanges :: Word32 -> [(Int, Int)] -> [DecodedInstr]
  -> Either String ()
checkTailCallRanges rva protected = goTail
  where
    isPrefix :: DecodedInstr -> Bool
    isPrefix i = diName i `elem` ["volatile.", "unaligned.", "tail.",
      "constrained.", "no.", "readonly."]
    inProtected :: Int -> Bool
    inProtected off =
      any (\(o, l) -> off >= o && off < o + l) protected
    at :: Int -> String
    at off = "tail. prefix at body RVA 0x" ++ hex8 rva
      ++ " offset " ++ show off
    goTail :: [DecodedInstr] -> Either String ()
    goTail [] = Right ()
    goTail (i : rest)
      | diName i /= "tail." = goTail rest
      | inProtected (diOffset i) =
          Left (at (diOffset i)
            ++ " is inside a protected try/handler range")
      | otherwise = case dropWhile isPrefix rest of
          (nxt : after)
            | diName nxt `elem` ["call", "calli", "callvirt"] ->
                case after of
                  (r : _)
                    | diName r == "ret" -> goTail rest
                    | otherwise -> Left ("tail. call at body RVA 0x"
                        ++ hex8 rva ++ " offset " ++ show (diOffset nxt)
                        ++ " is followed by " ++ diName r ++ " (need ret)")
                  [] -> Left ("tail. call at body RVA 0x" ++ hex8 rva
                    ++ " offset " ++ show (diOffset nxt)
                    ++ " has no following ret")
            | otherwise ->
                Left (at (diOffset i) ++ " is followed by "
                  ++ diName nxt ++ " (need call/calli/callvirt)")
          [] -> Left (at (diOffset i) ++ " has no following call")

-- | Fail-closed @volatile.@ shape gate (w265-09, see Note [EH
-- Clause Validation]): ECMA-335 admits the prefix only on memory
-- accesses (@ldfld@\/@stfld@\/@ldsfld@\/@stsfld@\/@ldind.*@\/
-- @stind.*@); on a call or anything else it is unverifiable, and a
-- trailing prefix with no following instruction is refused.
checkVolatilePrefixes :: Word32 -> [DecodedInstr] -> Either String ()
checkVolatilePrefixes rva = go
  where
    at :: Int -> String
    at off = "volatile. prefix at body RVA 0x" ++ hex8 rva
      ++ " offset " ++ show off
    isMem :: String -> Bool
    isMem n = n `elem` ["ldfld", "stfld", "ldsfld", "stsfld"]
      || "ldind." `isPrefixOf` n || "stind." `isPrefixOf` n
    go :: [DecodedInstr] -> Either String ()
    go [] = Right ()
    go (i : rest)
      | diName i /= "volatile." = go rest
      | otherwise = case rest of
          (nxt : _)
            | isMem (diName nxt) -> go rest
            | otherwise -> Left (at (diOffset i)
                ++ " is on non-memory-access instruction " ++ diName nxt)
          [] -> Left (at (diOffset i)
            ++ " has no following instruction (missing volatile. operand)")

-- | EH clause range gate (w265-09, see Note [EH Clause
-- Validation]): every try\/handler range is non-empty, inside the
-- code, and starts\/ends on instruction boundaries (end may equal
-- the code size); try ranges nest or are disjoint; handler ranges
-- meet no other range. @(codeSize, boundaryOffsets, clauses)@.
checkEhRanges :: Int -> [Int] -> [EhClauseInfo] -> Either String ()
checkEhRanges codeSize boundaries clauses = do
  mapM_ checkOne clauses
  mapM_ (uncurry pair) pairs
  where
    bset = Map.fromList [(b, ()) | b <- boundaries]
    pairs = [(a, b) | (i, a) <- zip [0 :: Int ..] clauses
                    , (j, b) <- zip [0 :: Int ..] clauses, i < j]
    isBnd :: Int -> Bool
    isBnd off = off == codeSize || Map.member off bset
    rangeOf :: EhClauseInfo -> (Int, Int)
    rangeOf h = (ehcTryOff h, ehcTryLen h)
    handlerOf :: EhClauseInfo -> (Int, Int)
    handlerOf h = (ehcHandlerOff h, ehcHandlerLen h)
    overlaps :: (Int, Int) -> (Int, Int) -> Bool
    overlaps (o1, l1) (o2, l2) = o1 < o2 + l2 && o2 < o1 + l1
    nested :: (Int, Int) -> (Int, Int) -> Bool
    nested (o1, l1) (o2, l2) =
      (o1 <= o2 && o2 + l2 <= o1 + l1) || (o2 <= o1 && o1 + l1 <= o2 + l2)
    checkOne :: EhClauseInfo -> Either String ()
    checkOne h = do
      checkB "try" (ehcTryOff h) (ehcTryLen h)
      checkB "handler" (ehcHandlerOff h) (ehcHandlerLen h)
      if overlaps (rangeOf h) (handlerOf h)
        then Left "EH handler range overlaps its own try range"
        else Right ()
      if ehcFlags h == 1
        then if isBnd (fromIntegral (ehcClass h) :: Int)
          then Right ()
          else Left ("EH filter offset " ++ show (ehcClass h)
            ++ " is not an instruction boundary (code size "
            ++ show codeSize ++ ")")
        else Right ()
      where
        checkB :: String -> Int -> Int -> Either String ()
        checkB what off len
          | len <= 0 = Left ("EH " ++ what ++ " range at offset " ++ show off
              ++ " is empty")
          | off < 0 || off + len > codeSize = Left ("EH " ++ what
              ++ " range [" ++ show off ++ ",+" ++ show len
              ++ ") is out of bounds (code size " ++ show codeSize ++ ")")
          | not (isBnd off) = Left ("EH " ++ what ++ " offset " ++ show off
              ++ " is not an instruction boundary (code size "
              ++ show codeSize ++ ")")
          | not (isBnd (off + len)) = Left ("EH " ++ what ++ " end offset "
              ++ show (off + len)
              ++ " is not an instruction boundary (code size "
              ++ show codeSize ++ ")")
          | otherwise = Right ()
    pair :: EhClauseInfo -> EhClauseInfo -> Either String ()
    pair a b = do
      if overlaps (rangeOf a) (rangeOf b) && not (nested (rangeOf a) (rangeOf b))
        then Left ("EH try ranges partially overlap: ["
          ++ show (ehcTryOff a) ++ ",+" ++ show (ehcTryLen a) ++ ") vs ["
          ++ show (ehcTryOff b) ++ ",+" ++ show (ehcTryLen b) ++ ")")
        else Right ()
      if overlaps (handlerOf a) (rangeOf b) || overlaps (rangeOf b) (handlerOf a)
        then Left "EH handler range overlaps another try range"
        else Right ()
      if overlaps (handlerOf a) (handlerOf b)
        then Left "EH handler ranges overlap"
        else Right ()

-- | Catch-token gate for one clause (w265-09): a type-catch
-- (flags 0) class token must be a TypeRef (0x01) or TypeDef (0x02)
-- row that exists; filter clauses carry an offset (checked by
-- 'checkEhRanges'); finally\/fault carry no token (must be 0).
checkEhCatchToken :: TablesEnv -> EhClauseInfo -> Either String ()
checkEhCatchToken env h
  | ehcFlags h == 0 =
      let tag = ehcClass h `shiftR` 24
          rid = fromIntegral (ehcClass h .&. 0x00FFFFFF) :: Int
      in case tag of
        0x01
          | rid >= 1 && rid <= lookupRows env 0x01 -> Right ()
          | otherwise -> Left ("EH catch class token 0x" ++ hex8 (ehcClass h)
              ++ " names TypeRef row " ++ show rid ++ " which does not exist"
              ++ " (rows " ++ show (lookupRows env 0x01) ++ ")")
        0x02
          | rid >= 1 && rid <= lookupRows env 0x02 -> Right ()
          | otherwise -> Left ("EH catch class token 0x" ++ hex8 (ehcClass h)
              ++ " names TypeDef row " ++ show rid ++ " which does not exist"
              ++ " (rows " ++ show (lookupRows env 0x02) ++ ")")
        _ -> Left ("EH catch class token 0x" ++ hex8 (ehcClass h)
          ++ " is not a TypeRef/TypeDef token (missing signature token)")
  | ehcFlags h == 1 = Right ()
  | ehcClass h == 0 = Right ()
  | otherwise = Left ("EH clause flags " ++ show (ehcFlags h)
      ++ " must carry class token 0, got 0x" ++ hex8 (ehcClass h))

-- Note [EH Clause Validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseEhClause' checks flags and raw bounds while decoding; the
-- gates above run on the decoded body in 'parseFat' so
-- 'verifyDll' itself (not only 'maxStackVerify') refuses: empty,
-- out-of-bounds, or mid-instruction try\/handler ranges; partially
-- overlapping try ranges (nesting and disjointness are the only
-- legal relations, ECMA-335 II.25.4.9); handler ranges meeting any
-- other range; and catch tokens naming no TypeRef\/TypeDef row.
-- 'checkVolatilePrefixes' is the decoded-body twin of the
-- writer-side @volatile.@ discipline: the prefix is refused on
-- calls and every other non-memory instruction, so a patched or
-- hand-built image fails closed instead of silently dropping the
-- acquire\/release ordering the atomic lanes depend on.

-- | Decode one full method body code range.
decodeCode :: [(Int, Int)] -> TablesEnv -> Word32 -> ByteString -> Int
  -> Either String [DecodedInstr]
decodeCode protected env rva code size = go 0 []
  where
    go :: Int -> [DecodedInstr] -> Either String [DecodedInstr]
    go off acc
      | off == size = do
          let instrs = reverse acc
          checkBoundaries instrs
          checkTailCallRanges rva protected instrs
          checkVolatilePrefixes rva instrs
          Right instrs
      | off > size = Left "internal: decode offset overshoot"
      | otherwise = do
          b <- getByte off
          (key, hdrLen) <-
            if b == 0xFE
              then do
                b2 <- getByte (off + 1)
                Right ((0xFE00 :: Word16) .|. fromIntegral b2, 2)
              else Right (fromIntegral b :: Word16, 1)
          (name, operand, eff, flow) <- case opInfo key of
            Nothing -> Left ("unknown CIL opcode 0x"
              ++ showHex key "" ++ " at body RVA 0x" ++ hex8 rva
              ++ " offset " ++ show off)
            Just info -> Right info
          (opSize, mTok, targets) <- decodeOperand operand off hdrLen
          let total = hdrLen + opSize
              falls = case flow of
                FNext -> True
                FCondJump -> True
                FSwitch -> True
                FJump -> False
                FReturn -> False
                FLeave -> False
          case mTok of
            Just tok -> checkToken env rva off tok
            Nothing -> Right ()
          go (off + total) (DecodedInstr off name total mTok targets
            falls eff : acc)

    getByte :: Int -> Either String Word8
    getByte p =
      if p < 0 || p >= BS.length code
        then Left ("truncated CIL operand at body RVA 0x" ++ hex8 rva
          ++ " offset " ++ show p ++ " (code size " ++ show size ++ ")")
        else Right (BS.index code p)

    need :: Int -> Int -> Either String ()
    need p n =
      if p + n <= size
        then Right ()
        else Left ("truncated CIL operand at body RVA 0x" ++ hex8 rva
          ++ " offset " ++ show p ++ " (need " ++ show n
          ++ " byte(s), code size " ++ show size ++ ")")

    getU32c :: Int -> Either String Word32
    getU32c p = do
      _ <- need p 4
      b0 <- getByte p
      b1 <- getByte (p + 1)
      b2 <- getByte (p + 2)
      b3 <- getByte (p + 3)
      Right ((fromIntegral b0 :: Word32)
        .|. ((fromIntegral b1 :: Word32) `shiftL` 8)
        .|. ((fromIntegral b2 :: Word32) `shiftL` 16)
        .|. ((fromIntegral b3 :: Word32) `shiftL` 24))

    checkTarget :: Int -> Int -> Either String Int
    checkTarget off t =
      if t < 0 || t > size
        then Left ("branch target " ++ show t ++ " at body RVA 0x"
          ++ hex8 rva ++ " offset " ++ show off
          ++ " is outside the method body (code size " ++ show size ++ ")")
        else Right t

    decodeOperand :: Operand -> Int -> Int
      -> Either String (Int, Maybe Word32, [Int])
    decodeOperand operand off hdrLen = case operand of
      OpNone -> Right (0, Nothing, [])
      OpU8 -> do
        _ <- need (off + hdrLen) 1
        Right (1, Nothing, [])
      OpI8 -> do
        _ <- need (off + hdrLen) 1
        Right (1, Nothing, [])
      OpU16 -> do
        _ <- need (off + hdrLen) 2
        Right (2, Nothing, [])
      OpI32 -> do
        _ <- need (off + hdrLen) 4
        Right (4, Nothing, [])
      OpI64 -> do
        _ <- need (off + hdrLen) 8
        Right (8, Nothing, [])
      OpF32 -> do
        _ <- need (off + hdrLen) 4
        Right (4, Nothing, [])
      OpF64 -> do
        _ <- need (off + hdrLen) 8
        Right (8, Nothing, [])
      OpToken -> do
        tok <- getU32c (off + hdrLen)
        Right (4, Just tok, [])
      OpBr8 -> do
        _ <- need (off + hdrLen) 1
        v <- getByte (off + hdrLen)
        t <- checkTarget off (off + hdrLen + 1 + sext8 v)
        Right (1, Nothing, [t])
      OpBr32 -> do
        w <- getU32c (off + hdrLen)
        t <- checkTarget off (off + hdrLen + 4 + sext32 w)
        Right (4, Nothing, [t])
      OpSwitch -> do
        nW <- getU32c (off + hdrLen)
        let n = fromIntegral nW :: Int
        if n < 0 || n > 0x10000
          then Left ("switch at body RVA 0x" ++ hex8 rva ++ " offset "
            ++ show off ++ " declares insane case count " ++ show n)
          else Right ()
        _ <- need (off + hdrLen + 4) (n * 4)
        let base = off + hdrLen + 4 + n * 4
        deltas <- mapM (\i -> getU32c (off + hdrLen + 4 + i * 4))
          [0 .. n - 1]
        targets <- mapM (checkTarget off . (base +) . sext32) deltas
        Right (4 + n * 4, Nothing, targets)

    checkBoundaries :: [DecodedInstr] -> Either String ()
    checkBoundaries instrs = do
      let startMap = Map.fromDistinctAscList [(diOffset i, ()) | i <- instrs]
      mapM_ (checkInstr startMap) instrs
      where
        checkInstr :: Map Int () -> DecodedInstr -> Either String ()
        checkInstr sts i = mapM_ (checkOne sts i) (diTargets i)
        checkOne :: Map Int () -> DecodedInstr -> Int -> Either String ()
        checkOne sts i t =
          if t == size || Map.member t sts
            then Right ()
            else Left ("branch target " ++ show t ++ " of " ++ diName i
              ++ " at body RVA 0x" ++ hex8 rva ++ " offset "
              ++ show (diOffset i)
              ++ " is not an instruction boundary (code size "
              ++ show size ++ ")")

-- ---------------------------------------------------------------------------
-- Method bodies (Tiny/Fat headers + exception sections)
-- ---------------------------------------------------------------------------

-- | Containing section name for a file offset, if any.
sectionAt :: [SectionInfo] -> Int -> Maybe SectionInfo
sectionAt secs foff = case filter inSec secs of
  [] -> Nothing
  (s : _) -> Just s
  where
    inSec :: SectionInfo -> Bool
    inSec s =
      let start = fromIntegral (secRawPtr s) :: Int
          end_ = start + fromIntegral (secRawSize s) :: Int
      in foff >= start && foff < end_

parseEhClause :: Bool -> ByteString -> Int -> Int
  -> Either String EhClauseInfo
parseEhClause isFat bs pos codeSize = do
  (flagsW, tryOffW, tryLenW, hOffW, hLenW, cls) <-
    if isFat
      then do
        f <- getU32le bs pos
        t <- getU32le bs (pos + 4)
        tl <- getU32le bs (pos + 8)
        h <- getU32le bs (pos + 12)
        hl <- getU32le bs (pos + 16)
        c <- getU32le bs (pos + 20)
        Right (f, t, tl, h, hl, c)
      else do
        f <- getU16le bs pos
        t <- getU16le bs (pos + 2)
        tl <- getU8 bs (pos + 4)
        h <- getU16le bs (pos + 5)
        hl <- getU8 bs (pos + 7)
        c <- getU32le bs (pos + 8)
        Right (fromIntegral f, fromIntegral t, fromIntegral tl,
          fromIntegral h, fromIntegral hl, c)
  let flags = fromIntegral flagsW :: Int
      tryOff = fromIntegral tryOffW :: Int
      tryLen = fromIntegral tryLenW :: Int
      hOff = fromIntegral hOffW :: Int
      hLen = fromIntegral hLenW :: Int
  if flags `notElem` [0, 1, 2, 4]
    then Left ("bad EH clause flags " ++ show flags
      ++ " at offset " ++ show pos ++ " (expected 0/1/2/4)")
    else Right ()
  if tryOff + tryLen > codeSize
    then Left ("EH try range [" ++ show tryOff ++ ",+"
      ++ show tryLen ++ ") exceeds code size " ++ show codeSize)
    else Right ()
  if hOff + hLen > codeSize
    then Left ("EH handler range [" ++ show hOff ++ ",+"
      ++ show hLen ++ ") exceeds code size " ++ show codeSize)
    else Right ()
  Right (EhClauseInfo flags tryOff tryLen hOff hLen cls)

-- | Parse one method data section (EH table only) plus any chained
-- MoreSects sections. Returns the clauses and the end offset.
parseMethodSections :: ByteString -> Int -> Int
  -> Either String ([EhClauseInfo], Int)
parseMethodSections bs pos codeSize = do
  kind <- getU8 bs pos
  let isFat = kind .&. 0x40 /= 0
      more = kind .&. 0x80 /= 0
      tag = kind .&. 0x3F
  if tag /= 0x01
    then Left ("unknown method data section kind 0x" ++ hex2 kind
      ++ " at offset " ++ show pos
      ++ " (only EHTable 0x01 is accepted)")
    else Right ()
  (dataSize, hdrLen) <-
    if isFat
      then do
        b1 <- getU8 bs (pos + 1)
        b2 <- getU8 bs (pos + 2)
        b3 <- getU8 bs (pos + 3)
        Right (fromIntegral b1 + fromIntegral b2 * 256
          + fromIntegral b3 * 65536 :: Int, 4)
      else do
        d <- getU8 bs (pos + 1)
        _ <- getU16le bs (pos + 2)
        Right (fromIntegral d :: Int, 4)
  if dataSize < hdrLen
    then Left ("method data section at offset " ++ show pos
      ++ " has size " ++ show dataSize ++ " smaller than its header")
    else Right ()
  _ <- getSlice bs pos dataSize
  let clauseSize = if isFat then 24 else 12
      area = dataSize - hdrLen
      (nClauses, rem_) = area `divMod` clauseSize
  if rem_ /= 0
    then Left ("method data section at offset " ++ show pos
      ++ " has a clause area of " ++ show area
      ++ " bytes (not a multiple of " ++ show clauseSize ++ ")")
    else Right ()
  clauses <- mapM (\i -> parseEhClause isFat bs
    (pos + hdrLen + i * clauseSize) codeSize) [0 .. nClauses - 1]
  if more
    then do
      (rest, endPos) <- parseMethodSections bs (align4 (pos + dataSize))
        codeSize
      Right (clauses ++ rest, endPos)
    else Right (clauses, pos + dataSize)

-- | Parse one method body at the given RVA.
parseBody :: ByteString -> [SectionInfo] -> TablesEnv -> (Int, Map Int Word32) -> Word32
  -> Either String MethodBodyInfo
parseBody bs secs env (saCount, saMap) rva = do
  fileOff <- rvaToFile secs rva "method body"
  case sectionAt secs fileOff of
    Nothing -> Left ("method body RVA 0x" ++ hex8 rva
      ++ " is not backed by any section")
    Just s ->
      if secName s /= ".text"
        then Left ("method body RVA 0x" ++ hex8 rva ++ " is in section '"
          ++ secName s ++ "' (expected .text)")
        else Right ()
  b <- getU8 bs fileOff
  if b .&. 0x3 == 0x2
    then parseTiny fileOff (fromIntegral (b `shiftR` 2) :: Int)
    else if b .&. 0x3 == 0x3
      then parseFat fileOff
      else Left ("invalid method header byte 0x" ++ hex2 b
        ++ " at body RVA 0x" ++ hex8 rva ++ " (low bits must be 10 or 11)")
  where
    checkContained :: Int -> Int -> Either String ()
    checkContained start end_ =
      case sectionAt secs start of
        Nothing -> Left ("method body RVA 0x" ++ hex8 rva
          ++ " is not backed by any section")
        Just s ->
          let sStart = fromIntegral (secRawPtr s) :: Int
              sEnd = sStart + fromIntegral (secRawSize s) :: Int
          in if end_ <= sEnd
            then Right ()
            else Left ("method body RVA 0x" ++ hex8 rva ++ " range ["
              ++ show start ++ "," ++ show end_ ++ ") overruns section '"
              ++ secName s ++ "'")

    -- | Protected code ranges for the @tail.@ gate: every try region
    -- plus every handler region of the method's EH clauses.
    ehRanges :: [EhClauseInfo] -> [(Int, Int)]
    ehRanges hs = concatMap
      (\h -> [(ehcTryOff h, ehcTryLen h)
             , (ehcHandlerOff h, ehcHandlerLen h)]) hs

    parseTiny :: Int -> Int -> Either String MethodBodyInfo
    parseTiny foff codeSize = do
      -- ECMA-335 II.25.4.2: Tiny format bodies are under 64 bytes.
      -- (The placeholder maxStack 8 below is only a tag: Tiny
      -- headers declare no maxstack, so 'maxStackVerify' checks the
      -- computed height against the Tiny limit instead of agreeing
      -- it with a declaration.)
      if codeSize >= 64
        then Left ("tiny method header at body RVA 0x" ++ hex8 rva
          ++ " claims code size " ++ show codeSize ++ " (>= 64)")
        else Right ()
      code <- getSlice bs (foff + 1) codeSize
      checkContained foff (foff + 1 + codeSize)
      -- A Tiny header has no flags field, so MoreSects/EH is
      -- unrepresentable: no protected ranges.
      instrs <- decodeCode [] env rva code codeSize
      -- A Tiny header has no flags field, so MoreSects/EH is
      -- unrepresentable: Tiny+EH is rejected by construction.
      Right (MethodBodyInfo rva True codeSize 8 0 instrs [])

    parseFat :: Int -> Either String MethodBodyInfo
    parseFat foff = do
      flags <- getU16le bs foff
      -- Mask out the header-size nibble (bits 12-15): it is layout,
      -- not flags. ECMA-335 II.25.4.3 puts the DWORD count there.
      if (flags .&. 0x0FFF) .&. complement 0x1B /= 0
        then do
          glimpse <- getSlice bs foff (min 16 (BS.length bs - foff))
          Left ("fat method header at body RVA 0x" ++ hex8 rva
            ++ " has unknown flags 0x" ++ showHex flags ""
            ++ " (allowed: 0x3 format, 0x8 MoreSects, 0x10 InitLocals)"
            ++ "; bytes: " ++ show (BS.unpack glimpse))
        else Right ()
      maxStackW <- getU16le bs (foff + 2)
      codeSizeW <- getU32le bs (foff + 4)
      -- ECMA-335 II.25.4.3 fat-header field gate (see Note [Fat
      -- Header Fields]): header size 3 and a non-empty code body.
      _ <- checkFatHeaderFields rva flags codeSizeW
      localsTok <- getU32le bs (foff + 8)
      let codeSize = fromIntegral codeSizeW :: Int
          maxStack = fromIntegral maxStackW :: Int
          codeOff = foff + 12
      code <- getSlice bs codeOff codeSize
      checkContained foff (codeOff + codeSize)
      (handlers, _endPos) <-
        if flags .&. 0x8 /= 0
          then parseMethodSections bs (align4 (codeOff + codeSize)) codeSize
          else Right ([], codeOff + codeSize)
      _ <- checkLocalsToken localsTok
      instrs <- decodeCode (ehRanges handlers) env rva code codeSize
      checkEhRanges codeSize (map diOffset instrs) handlers
      mapM_ (checkEhCatchToken env) handlers
      Right (MethodBodyInfo rva False codeSize maxStack localsTok
        instrs handlers)

    checkLocalsToken :: Word32 -> Either String ()
    checkLocalsToken tok
      | tok == 0 = Right ()
      | tok `shiftR` 24 /= 0x11 =
          Left ("method body RVA 0x" ++ hex8 rva ++ " has locals token 0x"
            ++ hex8 tok ++ " (expected StandAloneSig 0x11......)")
      | otherwise = do
          let rid = fromIntegral (tok .&. 0x00FFFFFF) :: Int
              n = saCount
          if rid < 1 || rid > n
            then Left ("method body RVA 0x" ++ hex8 rva
              ++ " has locals token 0x" ++ hex8 tok ++ " (StandAloneSig has "
              ++ show n ++ " rows)")
            else Right ()
          sigI <- case Map.lookup rid saMap of
            Nothing -> Left ("internal: StandAloneSig row " ++ show rid
              ++ " missing")
            Just s -> Right s
          raw <- resolveBlob (teBlob env) sigI
          let lctx = "method body RVA 0x" ++ hex8 rva ++ " LocalVarSig"
          lvs <- fullDecodeAst lctx decLocalVarSig encLocalVarSig raw
          mapM_ (validateSigType env lctx . lvType) lvs

-- ---------------------------------------------------------------------------
-- Top-level entry points
-- ---------------------------------------------------------------------------

-- Note [Deterministic PE]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Every image this toolchain emits is byte-deterministic: the COFF
-- @TimeDateStamp@ in 'parsePeHeaders' is the fixed constant @0@ and
-- the @#GUID@ heap's first 16 bytes are 'deterministicGuid' of the
-- @Assembly@ row name (two FNV-1a 64-bit hashes, little-endian).
-- 'verifyDll' re-derives both here (independently of the writer, See
-- Note [Deterministic PE] helpers below) and refuses any image whose
-- timestamp or @#GUID deterministic@ bytes were patched or stamped
-- from a host clock, so a non-deterministic PE cannot pass as the
-- verified output of a deterministic resume (corrupt @.bmstg@ door).
-- | UTF-8 encode a heap string for the deterministic GUID derivation.
encodeUtf8Det :: String -> [Word8]
encodeUtf8Det = concatMap encChar
  where
    encChar :: Char -> [Word8]
    encChar c
      | n < 0x80 = [fromIntegral n]
      | n < 0x800 = [0xC0 .|. fromIntegral (n `shiftR` 6), cont n]
      | n < 0x10000 = [0xE0 .|. fromIntegral (n `shiftR` 12), cont (n `shiftR` 6), cont n]
      | otherwise = [0xF0 .|. fromIntegral (n `shiftR` 18), cont (n `shiftR` 12), cont (n `shiftR` 6), cont n]
      where
        n = ord c
        cont :: Int -> Word8
        cont v = 0x80 .|. fromIntegral (v .&. 0x3F)
-- | FNV-1a 64-bit hash (the writer's content-hash shape, re-derived
-- here so the verifier stays code-independent from 'CilDllWriter').
fnv1a64Det :: [Word8] -> Word64
fnv1a64Det = go 14695981039346656037
  where
    go :: Word64 -> [Word8] -> Word64
    go acc [] = acc
    go acc (b : bs) = let acc' = (acc `xor` fromIntegral b) * 1099511628211 in acc' `seq` go acc' bs
-- | The deterministic 16-byte @#GUID@ for an assembly name: two
-- FNV-1a hashes (plain and @0xFE@-prefixed name bytes), little-endian.
deterministicGuid :: String -> ByteString
deterministicGuid name = BS.pack (u64le h1 ++ u64le h2)
  where
    bs = encodeUtf8Det name
    h1 = fnv1a64Det bs
    h2 = fnv1a64Det (0xFE : bs)
    u64le :: Word64 -> [Word8]
    u64le v = [fromIntegral ((v `shiftR` s) .&. 0xFF) | s <- [0, 8, 16, 24, 32, 40, 48, 56]]
-- | Full structural parse. Never crashes: every malformed input is @Left@
-- with a precise offset/table/row reason.
verifyDll :: ByteString -> Either String DllSummary
verifyDll bs = do
  ph <- parsePeHeaders bs
  let secs = phSections ph
  (cli, mdFile) <- parseCliHeader bs secs (phCliRva ph) (phCliSize ph)
  root <- parseMetadataRoot bs mdFile (cliMetadataSize cli)
  let streams = mrStreams root
  sHash <- findStream "#~" streams
  sStrings <- findStream "#Strings" streams
  sUs <- findStream "#US" streams
  sGuid <- findStream "#GUID" streams
  sBlob <- findStream "#Blob" streams
  heapT <- streamBytes bs mdFile sHash
  heapS <- streamBytes bs mdFile sStrings
  heapU <- streamBytes bs mdFile sUs
  heapG <- streamBytes bs mdFile sGuid
  heapB <- streamBytes bs mdFile sBlob
  if BS.length heapS < 1
    then Left "#Strings stream is empty"
    else Right ()
  b0 <- getU8 heapS 0
  if b0 /= 0
    then Left "#Strings index 0 is not empty (first byte must be 0)"
    else Right ()
  -- ECMA-335 heap index 0 is the empty entry in every heap (a single
  -- zero byte): #Strings (checked above), #US and #Blob alike. A
  -- nonzero first byte means the heap start was bit-flipped or the
  -- stream aliases other bytes; refuse before the length walks, which
  -- would otherwise walk the shifted entries as if well-formed.
  case BS.uncons heapU of
    Nothing -> Left "#US stream is empty"
    Just (0, _) -> Right ()
    Just (u0, _) -> Left ("#US index 0 is not empty (first byte is "
      ++ show u0 ++ ", must be 0)")
  case BS.uncons heapB of
    Nothing -> Left "#Blob stream is empty"
    Just (0, _) -> Right ()
    Just (b0', _) -> Left ("#Blob index 0 is not empty (first byte is "
      ++ show b0' ++ ", must be 0)")
  walkLengthHeap "#US" heapU
  if BS.length heapG /= 16
    then Left ("#GUID deterministic heap size " ++ show (BS.length heapG)
      ++ " (need exactly 16)")
    else Right ()
  walkLengthHeap "#Blob" heapB
  env <- parseTables heapT heapS heapU (BS.length heapG) heapB
  -- CLI entry point (when present) must be a MethodDef token naming
  -- an existing row; a flipped token byte otherwise verified clean.
  let epTok = cliEntryPoint cli
      epRow = epTok .&. 0xFFFFFF
  if epTok == 0
      || (epTok `shiftR` 24 == 0x06 && epRow >= 1
        && epRow <= fromIntegral (lookupRows env 6))
    then Right ()
    else Left ("CLI entry point token 0x" ++ hex8 epTok
      ++ " is not zero or a MethodDef row in 1.."
      ++ show (lookupRows env 6))
  -- See Note [Deterministic PE]: first #GUID entry must equal the
  -- deterministicGuid of the Assembly row name.
  asmName <- case teAssemblyNames env of
    (nameI : _) -> resolveString env nameI
    [] -> Left "#GUID deterministic check needs an Assembly row"
  if BS.length heapG < 16
    then Left ("#GUID deterministic heap size " ++ show (BS.length heapG) ++ " (need >= 16)")
    else if BS.take 16 heapG /= deterministicGuid asmName
      then Left "#GUID deterministic bytes do not match assembly name content hash"
      else Right ()
  let bodyRvas = [rva | (_, rva, _, _) <- teMethodDefs env, rva /= 0]
      saPair = (length (teStandAloneSigs env), Map.fromList (teStandAloneSigs env))
  bodies <- mapM (parseBody bs secs env saPair) bodyRvas
  mNames <- mapM (resolveMethodName env) (teMethodDefs env)
  mrNames <- mapM (resolveMemberName env) (teMemberRefs env)
  methodParents <- resolveMethodParents env
  let methodRows = zipWith (\(rid, rva, _, sigI) nm -> (rid, rva, sigI, nm))
        (teMethodDefs env) mNames
      memberRows = zipWith (\(rid, cls, _, sigI) nm -> (rid, cls, sigI, nm))
        (teMemberRefs env) mrNames
  let ds = DllSummary
        { dsSections = secs
        , dsCli = cli
        , dsMetadataVersion = mrVersion root
        , dsTablesVersion = teTablesVersion env
        , dsHeapSizes = teHeapSizes env
        , dsStreams = streams
        , dsTableRowCounts = [(tableIdName t, n) | (t, n) <- teRowCounts env]
        , dsBlobHeap = heapB
        , dsMethodDefs = methodRows
        , dsMethodParents = methodParents
        , dsMemberRefs = memberRows
        , dsStandAloneSigs = teStandAloneSigs env
        , dsMethodSpecs = teMethodSpecs env
        , dsMethodBodies = bodies
        }
  -- See Note [Stack Balance In VerifyDll]: the abstract stack pass
  -- is part of verification itself, not an optional follow-up.
  _ <- methodStackTriples ds
  Right ds
  where
    resolveMethodName :: TablesEnv -> (Int, Word32, Word32, Word32)
      -> Either String String
    resolveMethodName env (_, _, nameI, _) = resolveString env nameI
    resolveMemberName :: TablesEnv -> (Int, Word32, Word32, Word32)
      -> Either String String
    resolveMemberName env (_, _, nameI, _) = do
      nm <- resolveString env nameI
      Right nm

-- | The locked Day-1 core external-assembly allowlist (ADR 0032 §3):
-- the legacy @mscorlib@ scope plus the .NET 10 framework assemblies
-- carrying type-forwarded core types.
coreAllowedAssemblies :: [String]
coreAllowedAssemblies =
  ["mscorlib", "System.Runtime", "System.Console", "System.Runtime.Numerics"]

-- | Parsed @#~@ tables environment for a DLL image (shared by the
-- assembly-name and cross-module link audits below).
dllTablesEnv :: ByteString -> Either String TablesEnv
dllTablesEnv bs = do
  ph <- parsePeHeaders bs
  let secs = phSections ph
  (cli, mdFile) <- parseCliHeader bs secs (phCliRva ph) (phCliSize ph)
  root <- parseMetadataRoot bs mdFile (cliMetadataSize cli)
  let streams = mrStreams root
  sHash <- findStream "#~" streams
  sStrings <- findStream "#Strings" streams
  sUs <- findStream "#US" streams
  sGuid <- findStream "#GUID" streams
  sBlob <- findStream "#Blob" streams
  heapT <- streamBytes bs mdFile sHash
  heapS <- streamBytes bs mdFile sStrings
  heapU <- streamBytes bs mdFile sUs
  heapG <- streamBytes bs mdFile sGuid
  heapB <- streamBytes bs mdFile sBlob
  parseTables heapT heapS heapU (BS.length heapG) heapB

-- | List every @AssemblyRef@ name in the DLL's @#~@ tables. Purely
-- structural: never throws, reports malformed input as @Left@.
dllAssemblyRefNames :: ByteString -> Either String [String]
dllAssemblyRefNames bs = do
  env <- dllTablesEnv bs
  mapM (resolveString env) (teAssemblyRefNames env)

-- | Resolve every @MemberRef@ row to its cross-module link:
-- @(row, assembly name, qualified parent type, member name)@,
-- following @MemberRefParent@ (ECMA-335 II.24.2.8) to a @TypeRef@
-- whose @ResolutionScope@ (II.24.2.6) names the @AssemblyRef@ row,
-- or to a local @TypeDef@ (assembly = this assembly's own name).
-- A @Module@ scope reports @"<module>"@. Any other parent tag is
-- refused fail-closed: this audit covers exactly the parent shapes
-- the writer emits, and a shape it cannot resolve must not silently
-- pass as unlinked. Purely structural; malformed input is @Left@.
dllMemberRefLinks :: ByteString -> Either String [(Int, String, String, String)]
dllMemberRefLinks bs = do
  env <- dllTablesEnv bs
  mapM (linkOf env) (teMemberRefs env)
  where
    linkOf :: TablesEnv -> (Int, Word32, Word32, Word32)
      -> Either String (Int, String, String, String)
    linkOf env (rid, cls, nameI, _sigI) = do
      member <- resolveString env nameI
      (tbl, prow) <- decodeCoded "MemberRef" env rid 3 [2, 1, 3, 6, 27] cls
      case tbl of
        1 -> do
          (scope, tNameI, tNsI) <- pickRow "TypeRef" rid (teTypeRefs env) prow
          tNs <- resolveString env tNsI
          tName <- resolveString env tNameI
          asm <- scopeAssembly env rid scope
          Right (rid, asm, qualify tNs tName, member)
        2 -> do
          (_flags, tNameI, tNsI) <- pickRow "TypeDef" rid (teTypeDefs env) prow
          tNs <- resolveString env tNsI
          tName <- resolveString env tNameI
          asm <- ownAssembly env
          Right (rid, asm, qualify tNs tName, member)
        t -> Left ("MemberRef row " ++ show rid
          ++ ": unsupported MemberRefParent table " ++ show t
          ++ " for cross-module link audit (expected TypeRef or TypeDef)")
    qualify :: String -> String -> String
    qualify ns name = if null ns then name else ns ++ "." ++ name
    pickRow :: String -> Int -> [a] -> Word32 -> Either String a
    pickRow ctx rid rows prow =
      let i = fromIntegral prow :: Int
      in case indexList rows (i - 1) of
        Just r | i >= 1 -> Right r
        _ -> Left (ctx ++ " row for MemberRef " ++ show rid
          ++ ": row " ++ show prow ++ " does not exist")
    scopeAssembly :: TablesEnv -> Int -> Word32 -> Either String String
    scopeAssembly env rid scope = do
      (tbl, srow) <- decodeCoded "TypeRef" env rid 2 [0, 3, 35, 1] scope
      case tbl of
        35 -> do
          nameI <- pickRow "AssemblyRef" rid (teAssemblyRefNames env) srow
          resolveString env nameI
        0 -> Right "<module>"
        t -> Left ("TypeRef for MemberRef " ++ show rid
          ++ ": unsupported ResolutionScope table " ++ show t
          ++ " (expected AssemblyRef or Module)")
    ownAssembly :: TablesEnv -> Either String String
    ownAssembly env = case teAssemblyNames env of
      (nameI : _) -> resolveString env nameI
      [] -> Right ""

-- | Opt-in structural verification for managed host-VM FFI
-- (ADR 0032 §3): runs the full 'verifyDll' table/heap/signature/
-- method-body/max-stack checks, then admits external @AssemblyRef@
-- names only when they belong to the locked core set or the
-- explicitly passed allowlist. Anything else is refused fail-closed.
verifyDllWithExts :: [String] -> ByteString -> Either String DllSummary
verifyDllWithExts extraAllowed bs = do
  ds <- verifyDll bs
  names <- dllAssemblyRefNames bs
  let allowed = coreAllowedAssemblies ++ extraAllowed
      bad = filter (`notElem` allowed) names
  case bad of
    [] -> Right ds
    (b : _) -> Left ("PeCliVerifier: external assembly '" ++ b
      ++ "' is not allowlisted (fail-closed: pass it explicitly"
      ++ " to verifyDllWithExts)")

-- | Map every MethodDef row to its declaring TypeDef's dotted name,
-- derived from the TypeDef @methodList@ ranges (ECMA-335 II.22.37:
-- each TypeDef owns the contiguous MethodDef run starting at its
-- @methodList@). Out-of-range lists contribute no rows; the module
-- table's pseudo-class resolves as @"\<Module\>"@.
resolveMethodParents :: TablesEnv -> Either String [(Int, String)]
resolveMethodParents env = do
  qualified <- mapM qual (zip [1 ..] (teTypeDefs env))
  let nMethods = length (teMethodDefs env)
      lists = take (length qualified) (teTypeDefMethods env ++ repeat 0)
      nexts = drop 1 lists ++ [fromIntegral nMethods + 1]
      ranges = zip3 qualified lists nexts
  return
    [ (rid, name)
    | (name, loW, hiW) <- ranges
    , let lo = max 1 (fromIntegral loW :: Int)
          hi = min nMethods (fromIntegral hiW - 1 :: Int)
    , rid <- [lo .. hi]
    ]
  where
    qual :: (Int, (Word32, Word32, Word32)) -> Either String String
    qual (r, (_, nameI, nsI)) = do
      ns <- resolveString env nsI
      nm <- resolveString env nameI
      if null nm && r == 1
        then Right "<Module>"
        else Right (ns ++ "." ++ nm)

-- | Count @volatile.@ prefixes in one decoded method body.
countVolatile :: MethodBodyInfo -> Int
countVolatile b = length [() | i <- mbiInstrs b, diName i == "volatile."]

-- | Total strict seeded integer maximum: explicit tail recursion
-- with an evaluated accumulator, never partial 'maximum'
-- (INV-QUAL-004). The seed matches the old @maximum (0 : ...)@
-- shape on every input, and callers that seed with their first
-- element keep the exact old @maximum@-on-nonempty semantics.
maxIntSeeded :: Int -> [Int] -> Int
maxIntSeeded acc [] = acc
maxIntSeeded acc (x : xs) =
  let acc' = if x > acc then x else acc in acc' `seq` maxIntSeeded acc' xs

-- | Audit @volatile.@ (ARM64 @0xFE 0x13@) barriers over named RTS
-- methods: for each @(type, method, minimum)@ expectation, report the
-- misses as @(type, method, want, got)@. Method identity is the
-- declaring TypeDef's dotted name (via 'dsMethodParents') plus the
-- MethodDef name; the maximum prefix count across same-named bodies
-- is compared (shared expectations cover overloads), and a method
-- with no decoded body counts as zero. An empty result means every
-- shared-publication site carries its barrier; a stripped assembly
-- surfaces here, which is how the Phase-2B negative plant proves
-- detection.
auditVolatileBarriers :: DllSummary -> [(String, String, Int)]
  -> [(String, String, Int, Int)]
auditVolatileBarriers ds wants =
  [(ty, meth, want, got) | (ty, meth, want) <- wants
    , let got = bestOf ty meth, got < want]
  where
    parentMap :: Map Int String
    parentMap = Map.fromList (dsMethodParents ds)
    bestOf :: String -> String -> Int
    bestOf ty meth = maxIntSeeded 0
      [countVolatile b | b <- dsMethodBodies ds, bodyOf ty meth b]
    bodyOf :: String -> String -> MethodBodyInfo -> Bool
    bodyOf ty meth b =
      any (matchRva (mbiRva b)) (dsMethodDefs ds)
      where
        matchRva :: Word32 -> (Int, Word32, Word32, String) -> Bool
        matchRva rva (rid, r, _, nm) = r == rva && nm == meth
          && Map.lookup rid parentMap == Just ty

-- | Best-effort (name, token) list for MethodDef and MemberRef rows.
-- Never fails: odd names fall back to a placeholder.
listMethods :: DllSummary -> [(String, Word32)]
listMethods ds =
  [(nm, (0x06000000 :: Word32) .|. fromIntegral rid)
    | (rid, _, _, nm) <- dsMethodDefs ds]
  ++ [(nm, (0x0A000000 :: Word32) .|. fromIntegral rid)
    | (rid, _, _, nm) <- dsMemberRefs ds]

-- ---------------------------------------------------------------------------
-- Abstract stack-height verification
-- ---------------------------------------------------------------------------

data CallEnv = CallEnv
  { ceBlob :: ByteString
  , ceMethodSigs :: Map Int Word32
  , ceMemberSigs :: Map Int Word32
  , ceStandAlone :: Map Int Word32
  , ceMethodSpecs :: Map Int (Word32, Word32)
  }

callEnvOf :: DllSummary -> CallEnv
callEnvOf ds = CallEnv
  { ceBlob = dsBlobHeap ds
  , ceMethodSigs = Map.fromList [(rid, sigI) | (rid, _, sigI, _) <- dsMethodDefs ds]
  , ceMemberSigs = Map.fromList [(rid, sigI) | (rid, _, sigI, _) <- dsMemberRefs ds]
  , ceStandAlone = Map.fromList (dsStandAloneSigs ds)
  , ceMethodSpecs = Map.fromList [(r, (m, i)) | (r, m, i) <- dsMethodSpecs ds]
  }

lookupSig :: String -> Map Int Word32 -> Int -> Either String Word32
lookupSig what assocs rid = case Map.lookup rid assocs of
  Nothing -> Left (what ++ " row " ++ show rid ++ " does not exist")
  Just s -> Right s

-- | Pops/pushes for a resolved method signature (excluding the sentinel
-- marker, which pushes nothing).
sigPopsPushes :: MethodSig -> Bool -> (Int, Int)
sigPopsPushes ms isNewObj =
  let nParams = length [() | SPType _ <- msParams ms]
      pops = nParams + (if msCc ms .&. 0x20 /= 0 && not isNewObj then 1 else 0)
      pushes = case msRet ms of
        RetVoid -> 0
        _ -> 1
  in (pops, pushes)

parseMethodSigBlob :: ByteString -> Word32 -> String
  -> Either String MethodSig
parseMethodSigBlob blob sigI what = do
  raw <- resolveBlob blob sigI
  let bytes = BS.unpack raw
  (ms, rest) <- decMethodSig bytes
  if not (null rest)
    then Left (what ++ ": " ++ show (length rest)
      ++ " trailing byte(s) after signature")
    else Right ms

-- | Resolve a call/calli/newobj/jmp token to (pops, pushes).
resolveCall :: CallEnv -> Bool -> Word32 -> Either String (Int, Int)
resolveCall ce isNewObj tok =
  let rid = fromIntegral (tok .&. 0x00FFFFFF) :: Int
  in case tok `shiftR` 24 of
    0x06 -> do
      sigI <- lookupSig "MethodDef" (ceMethodSigs ce) rid
      ms <- parseMethodSigBlob (ceBlob ce) sigI
        ("call target MethodDef row " ++ show rid)
      Right (sigPopsPushes ms isNewObj)
    0x0A -> do
      sigI <- lookupSig "MemberRef" (ceMemberSigs ce) rid
      raw <- resolveBlob (ceBlob ce) sigI
      case BS.unpack raw of
        (0x06 : _) -> Left ("call target MemberRef row " ++ show rid
          ++ " has a field signature (not a method)")
        _ -> do
          ms <- parseMethodSigBlob (ceBlob ce) sigI
            ("call target MemberRef row " ++ show rid)
          Right (sigPopsPushes ms isNewObj)
    0x2B -> do
      (methCoded, _inst) <- case Map.lookup rid (ceMethodSpecs ce) of
        Nothing -> Left ("MethodSpec row " ++ show rid ++ " does not exist")
        Just p -> Right p
      let tag = methCoded .&. 0x01
          r2 = methCoded `shiftR` 1
          inner = (if tag == 0 then 0x06 else 0x0A) `shiftL` 24 .|. r2
      resolveCall ce isNewObj inner
    0x11 | not isNewObj -> do
      sigI <- lookupSig "StandAloneSig" (ceStandAlone ce) rid
      raw <- resolveBlob (ceBlob ce) sigI
      case BS.unpack raw of
        (0x07 : _) -> Left ("calli target StandAloneSig row " ++ show rid
          ++ " is a LocalVarSig (need a callsite signature)")
        (0x06 : _) -> Left ("calli target StandAloneSig row " ++ show rid
          ++ " is a FieldSig (need a callsite signature)")
        _ -> do
          ms <- parseMethodSigBlob (ceBlob ce) sigI
            ("calli target StandAloneSig row " ++ show rid)
          let (pops, pushes) = sigPopsPushes ms False
          Right (pops + 1, pushes)
    _ -> Left ("call target token 0x" ++ hex8 tok
      ++ " is not a MethodDef/MemberRef/MethodSpec"
      ++ " (or StandAloneSig for calli)")

-- | Abstract-interpret one method body, returning the computed max stack.
runStack :: CallEnv -> Bool -> [DecodedInstr] -> [EhClauseInfo] -> Int
  -> Word32 -> Either String Int
runStack ce hasRet instrs handlers codeSize rva = do
  let imap = Map.fromList [(diOffset i, i) | i <- instrs]
  case Map.lookup 0 imap of
    Nothing -> Left ("method body RVA 0x" ++ hex8 rva
      ++ " has no instruction at offset 0")
    Just _ -> Right ()
  seeds <- fmap concat (mapM (handlerSeed imap) handlers)
  let startHeights = Map.fromList ((0, 0) : seeds)
      work = (0, 0) : seeds
  go imap work startHeights 0
  where
    handlerSeed :: Map Int DecodedInstr -> EhClauseInfo -> Either String [(Int, Int)]
    handlerSeed startMap eh = do
      let atBoundary :: String -> Int -> Either String (Maybe (Int, Int))
          atBoundary what off
            | off == codeSize = Right Nothing
            | off < 0 || off > codeSize =
                Left ("EH " ++ what ++ " offset " ++ show off
                  ++ " is outside the method body (code size "
                  ++ show codeSize ++ ") at body RVA 0x" ++ hex8 rva)
            | Map.member off startMap = Right (Just (off, 1))
            | otherwise = Left ("EH " ++ what ++ " offset " ++ show off
                ++ " is not an instruction boundary at body RVA 0x"
                ++ hex8 rva)
      hSeed <- atBoundary "handler" (ehcHandlerOff eh)
      fSeed <-
        if ehcFlags eh == 1
          then atBoundary "filter" (fromIntegral (ehcClass eh) :: Int)
          else Right Nothing
      Right [s | Just s <- [hSeed, fSeed]]

    go :: Map Int DecodedInstr -> [(Int, Int)] -> Map Int Int -> Int
      -> Either String Int
    go _imap [] _ maxH = Right maxH
    go imap ((off, h) : wl) heights maxH = do
      i <- case Map.lookup off imap of
        Nothing -> Left ("internal: no instruction at offset " ++ show off
          ++ " in body RVA 0x" ++ hex8 rva)
        Just x -> Right x
      (pops, pushes, succs) <- stepInstr imap i h
      if h < pops
        then Left ("stack underflow at " ++ diName i ++ " (body RVA 0x"
          ++ hex8 rva ++ " offset " ++ show off ++ "): needs " ++ show pops
          ++ " slot(s), has " ++ show h ++ ")")
        else Right ()
      let h2 = h - pops + pushes
          maxH2 = max maxH (max h h2)
      (wl2, heights2) <- addSuccs succs wl heights
      go imap wl2 heights2 maxH2

    addSuccs :: [(Int, Int)] -> [(Int, Int)] -> Map Int Int
      -> Either String ([(Int, Int)], Map Int Int)
    addSuccs [] wl heights = Right (wl, heights)
    addSuccs ((t, th) : rest) wl heights
      | t == codeSize = addSuccs rest wl heights
      | otherwise = case Map.lookup t heights of
          Just h0 ->
            if h0 == th
              then addSuccs rest wl heights
              else Left ("unbalanced stack at body RVA 0x" ++ hex8 rva
                ++ " offset " ++ show t ++ ": " ++ show h0
                ++ " vs " ++ show th)
          Nothing -> addSuccs rest ((t, th) : wl)
            (Map.insert t th heights)

    stepInstr :: Map Int DecodedInstr -> DecodedInstr -> Int
      -> Either String (Int, Int, [(Int, Int)])
    stepInstr imap i h = do
      (pops, pushes) <- effPopsPushes i
      case diEffect i of
        EffRet -> do
          let want = if hasRet then 1 else 0
          if h /= want
            then Left ("ret at body RVA 0x" ++ hex8 rva ++ " offset "
              ++ show (diOffset i) ++ " with stack height " ++ show h
              ++ " (expected " ++ show want ++ ")")
            else Right ()
          Right (pops, pushes, [])
        EffThrow _ -> Right (pops, pushes, [])
        EffLeave -> Right (pops, pushes,
          [(t, 0) | t <- diTargets i])
        _ -> do
          succs <- nextSuccs imap i h pops pushes
          Right (pops, pushes, succs)

    effPopsPushes :: DecodedInstr -> Either String (Int, Int)
    effPopsPushes i = case diEffect i of
      EffFixed p q -> Right (p, q)
      EffCall -> case diToken i of
        Nothing -> Left "internal: call without token"
        Just tok -> resolveCall ce False tok
      EffCalli -> case diToken i of
        Nothing -> Left "internal: calli without token"
        Just tok -> resolveCall ce False tok
      EffNewObj -> case diToken i of
        Nothing -> Left "internal: newobj without token"
        Just tok -> do
          -- Constructors return void in their signature, but @newobj@
          -- itself pushes the new object reference (ECMA-335 III.4.21).
          (pops, _) <- resolveCall ce True tok
          Right (pops, 1)
      EffJmp -> case diToken i of
        Nothing -> Left "internal: jmp without token"
        Just tok -> resolveCall ce False tok
      EffRet -> Right (if hasRet then 1 else 0, 0)
      EffThrow n -> Right (n, 0)
      EffLeave -> Right (0, 0)

    nextSuccs :: Map Int DecodedInstr -> DecodedInstr -> Int -> Int -> Int
      -> Either String [(Int, Int)]
    nextSuccs imap i h pops pushes = do
      let h2 = h - pops + pushes
          fall = diOffset i + diSize i
      fallSuccs <-
        if diFallsThrough i
          then
            if fall == codeSize
              then Left ("control falls off the end of the method body "
                ++ "(body RVA 0x" ++ hex8 rva ++ " offset "
                ++ show (diOffset i) ++ ")")
              else case Map.lookup fall imap of
                Nothing -> Left ("internal: no instruction at offset "
                  ++ show fall ++ " in body RVA 0x" ++ hex8 rva)
                Just _ -> Right [(fall, h2)]
          else Right []
      Right (fallSuccs ++ [(t, h2) | t <- diTargets i])

-- Note [Fat MaxStack Declaration]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A fat header carries an explicit @MaxStack@ field, and
-- ECMA-335 III.1.8 requires it to be at least the maximum stack
-- depth the body actually reaches: the runtime allocates the
-- declared depth, so a body whose abstract interpretation
-- ('runStack') exceeds it underflows its frame slot even when
-- every instruction decodes and balances. 'maxStackVerify'
-- therefore refuses (@checkDeclaredMaxStack@) any fat body with
-- @computed > declared@, naming the body RVA and both depths.
-- Declared-above-computed stays legal (the writer pins exact
-- equality, but an over-declaring foreign image wastes frame
-- space, it does not corrupt it); declared zero under a pushing
-- body is the same refusal. Tiny bodies declare nothing and
-- keep the fixed limit of 8.

-- Note [Negative Stack Depth]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkDeclaredMaxStack' compared depths with a bare @<=@: a
-- negative computed depth (impossible from 'runStack', but this
-- gate is exported and unit-driven) satisfied @computed <=
-- declared@ against any non-negative declaration, and a negative
-- declaration was misreported as merely below-computed. Both
-- depths are stack slot counts and must be non-negative; the
-- gate now refuses either negative depth by name before the
-- order comparison (see Note [Fat MaxStack Declaration]).

-- | Fat-header declaration gate (see Note [Fat MaxStack
-- Declaration] and Note [Negative Stack Depth]): refuse when
-- either depth is negative, or when the computed stack depth
-- exceeds the depth the fat header declares.
checkDeclaredMaxStack :: Word32 -> Int -> Int -> Either String ()
checkDeclaredMaxStack rva computed declared
  | computed < 0 || declared < 0 =
      Left ("negative stack depth at body RVA 0x" ++ hex8 rva
        ++ ": computed " ++ show computed
        ++ ", declared " ++ show declared)
  | computed <= declared = Right ()
  | otherwise = Left ("declared maxstack " ++ show declared
      ++ " at body RVA 0x" ++ hex8 rva
      ++ " is below computed stack depth " ++ show computed)

-- Note [Fat Header Fields]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- ECMA-335 II.25.4.3 defines the fat header as three DWORDs: the
-- flags word's high nibble is the header size in DWORDs and must
-- be @3@ (the 12-byte header this parser walks), and the code-size
-- field must name at least one instruction byte -- a zero-size fat
-- body has no @ret@ and can never return. 'parseFat' masked the
-- size nibble out as layout and accepted both corruptions, so a
-- patched header size or zeroed code size verified clean while
-- desynchronising every field after it. 'checkFatHeaderFields'
-- refuses both, naming the body RVA and the offending field.

-- Note [Fat Header Format Bits]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The fat gate checked the header-size nibble and code size but
-- never the format field itself: flags @0x3000@ (size 3, format
-- 0) passed the exported gate even though ECMA-335 II.25.4.3
-- defines bits 0-2 as the format tag and fat is exactly @3@
-- (@parseFat@ only ever sees that value because its dispatch
-- pre-filters, but direct callers of this gate did not). The
-- gate now refuses any format tag other than 3 by name, beside
-- the header-size and code-size refusals (see Note [Fat Header
-- Fields]).

-- | Fat-header field gate (see Note [Fat Header Fields] and
-- Note [Fat Header Format Bits]): the header-size nibble must
-- be @3@, the format tag must be @3@, and the code size must
-- be positive.
checkFatHeaderFields :: Word32 -> Word16 -> Word32 -> Either String ()
checkFatHeaderFields rva flags codeSizeW
  | headerSize /= 3 =
      Left ("fat method header at body RVA 0x" ++ hex8 rva
        ++ " has header size " ++ show headerSize
        ++ " (want 3 DWORDs, 12 bytes)")
  | formatTag /= 3 =
      Left ("fat method header at body RVA 0x" ++ hex8 rva
        ++ " has format " ++ show formatTag
        ++ " (want 3)")
  | codeSizeW == 0 =
      Left ("fat method header at body RVA 0x" ++ hex8 rva
        ++ " has code size 0 (want at least 1 byte)")
  | otherwise = Right ()
  where
    headerSize = fromIntegral ((flags `shiftR` 12) .&. 0xF) :: Int
    formatTag = fromIntegral (flags .&. 0x7) :: Int

-- Note [Stack Balance In VerifyDll]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The abstract stack pass ('runStack', plus the Tiny limit and
-- 'checkDeclaredMaxStack') used to live only in 'maxStackVerify',
-- which 'verifyDll' never called. Every caller that gated on
-- 'verifyDll' alone -- notably the resume door in
-- "ClrFromMstg" -- therefore accepted bodies with underflowing or
-- unbalanced stacks and fat headers declaring less than the
-- computed depth, even though each such image decodes cleanly.
-- 'verifyDll' now runs 'methodStackTriples' over every parsed
-- body before returning its summary, and 'maxStackVerify' is the
-- same pass re-exported over raw bytes for callers that want the
-- @(RVA, computed, declared)@ triples.

-- | Abstract-interpret every parsed body: (RVA, computed, declared).
methodStackTriples :: DllSummary -> Either String [(Word32, Int, Int)]
methodStackTriples ds = mapM (checkOne ce ds) (dsMethodBodies ds)
  where
    ce = callEnvOf ds
    checkOne :: CallEnv -> DllSummary -> MethodBodyInfo
      -> Either String (Word32, Int, Int)
    checkOne ce2 ds2 body = do
      let rva = mbiRva body
      sigI <- case [s | (_, r, s, _) <- dsMethodDefs ds2, r == rva] of
        (s : _) -> Right s
        [] -> Left ("internal: no MethodDef row for body RVA 0x"
          ++ hex8 rva)
      ms <- parseMethodSigBlob (ceBlob ce2) sigI
        ("MethodDef signature for body RVA 0x" ++ hex8 rva)
      let hasRet = case msRet ms of
            RetVoid -> False
            _ -> True
      computed <- runStack ce2 hasRet (mbiInstrs body)
        (mbiHandlers body) (mbiCodeSize body) rva
      -- Tiny headers declare no maxstack: the computed height must
      -- fit the Tiny limit (8) instead of agreeing with a field.
      if mbiTiny body
        then if computed <= 8
          then Right (rva, computed, computed)
          else Left ("tiny method body at RVA 0x" ++ hex8 rva
            ++ " needs stack " ++ show computed ++ " (> 8)")
        else do
          -- See Note [Fat MaxStack Declaration]: the declared
          -- depth must cover the computed depth.
          checkDeclaredMaxStack rva computed (mbiMaxStack body)
          Right (rva, computed, mbiMaxStack body)

-- | Compute max stack per method body: (RVA, computed, declared).
-- 'verifyDll' already runs this pass (see Note [Stack Balance In
-- VerifyDll]); this spelling re-derives the triples over raw bytes.
maxStackVerify :: ByteString -> Either String [(Word32, Int, Int)]
maxStackVerify bs = verifyDll bs >>= methodStackTriples

-- ------------------------------------------------------------ B3 live driver
--
-- B3 sorted-census helpers for verifier-side offset and token sets:
-- branch targets, RVA tables, and row sets are decided in @O(N log
-- N)@ by sorting once and scanning adjacent elements, replacing
-- pairwise 'elem' scans
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Sorted unique elements in @O(N log N)@ (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly @sort (nub xs)@ with no
-- quadratic 'nub'.
dedupSortedB3 :: Ord a => [a] -> [a]
dedupSortedB3 = dedupAdj . sort
  where
    dedupAdj :: Eq a => [a] -> [a]
    dedupAdj [] = []
    dedupAdj [x] = [x]
    dedupAdj (x : rest@(y : _))
      | x == y = dedupAdj rest
      | otherwise = x : dedupAdj rest

-- | True when no element repeats, decided in @O(N log N)@ by sorting
-- once and comparing adjacent elements (see Note [B3 CLR Live Driver
-- Perf] in 'JstgToCil'): exactly @length (nub xs) == length xs@ with
-- no pairwise scan.
allDistinctB3 :: Ord a => [a] -> Bool
allDistinctB3 = goAdj . sort
  where
    goAdj :: Eq a => [a] -> Bool
    goAdj [] = True
    goAdj [_] = True
    goAdj (x : rest@(y : _)) = x /= y && goAdj rest

-- | Distinct element count in @O(N log N)@ (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly @length (nub xs)@ with no
-- quadratic 'nub'.
countDistinctB3 :: Ord a => [a] -> Int
countDistinctB3 = length . dedupSortedB3



