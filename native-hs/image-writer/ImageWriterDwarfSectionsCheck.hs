-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B Slice 2 DWARF section lane.
--
-- Builds the deterministic DWARF v5 @.debug_abbrev@, @.debug_info@ (one
-- Compile Unit plus the Haskell SRT\/closure subprogram DIE tree),
-- @.debug_str@, @.debug_str_offsets@, and @.debug_rnglists@ sections with
-- 'ImageWriterDwarfSections', audits them back, embeds the sections in
-- minimal Mach-O\/ELF\/COFF objects for third-party readers
-- (@llvm-dwarfdump --verify@, @dsymutil@) whenever they are installed, and
-- writes the samples to the emit directory for the Python triad oracle.
--
-- INV-QUAL-007 triad for the Slot 8B Slice 2 defect class (missing
-- @.debug_info@\/abbrev\/str-offsets\/rnglists coverage):
--
-- Regression: the exact @.debug_abbrev@ declaration bytes, the
-- @.debug_info@ CU header (version 5, @DW_UT_compile@, address size 8,
-- @abbrev_offset@ 0), the @.debug_str@ sorted layout, the
-- @.debug_str_offsets@ v5 header, the @.debug_rnglists@ base-address
-- header, and byte-identical re-emission are all pinned.
--
-- Positive (+): valid boundary inputs verify through an independent
-- audit, namely the four-code abbrev table, the CU DIE tree with its
-- subprogram\/block\/variable children, ascending string offsets, sorted
-- ascending range pairs, Mach-O\/ELF\/COFF round-trip section bytes, and
-- clean third-party verifier runs.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely a non-zero-terminated @.debug_abbrev@, a truncated
-- @unit_length@, an illegal @DW_UT_*@ unit type, a dangling
-- @str_offsets@ index past @.debug_str@, a non-ascending
-- @.debug_rnglists@ offset pair, and a wrong address size.
--
-- The lane profile lives in 'ImageWriterDwarfSections':
-- See Note [DWARF5 abbreviations] in ImageWriterDwarfSections,
-- See Note [DWARF5 string tables] in ImageWriterDwarfSections,
-- See Note [DWARF5 string offsets] in ImageWriterDwarfSections,
-- See Note [DWARF5 compile unit] in ImageWriterDwarfSections, and
-- See Note [DWARF5 range lists] in ImageWriterDwarfSections.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word16, Word32, Word64)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import ImageWriterDwarfSections

-- ------------------------------------------------------------ harness

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p + 1, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then return ()
    else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Left _failure -> bump ref True
  Right _unexpected -> do
    bump ref False
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right val -> bump ref True >> return val
  Left errMsg -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ errMsg)
    error ("fatal: " ++ name)

-- ------------------------------------------------------------ fixtures

bytesOf :: String -> B.ByteString
bytesOf chars = B.pack (map (\c -> fromIntegral (fromEnum c) :: Word8) chars)

producerName :: B.ByteString
producerName = bytesOf "ghc-jvm-9.14"

compDirName :: B.ByteString
compDirName = bytesOf "/build/jvm-ghc"

cuFileName :: B.ByteString
cuFileName = bytesOf "Closure.hs"

subInfoTable :: Subprogram
subInfoTable =
  Subprogram
    { spName = bytesOf "stg_ap_p"
    , spLow = 0x1000
    , spHigh = 0x1030
    , spExternal = True
    , spBlocks = [BlkRange 0x1000 0x1018]
    , spVars = [VarDecl (bytesOf "stg_ap_closure") 0x3000]
    }

subClosure :: Subprogram
subClosure =
  Subprogram
    { spName = bytesOf "stg_sel"
    , spLow = 0x2000
    , spHigh = 0x2010
    , spExternal = True
    , spBlocks = []
    , spVars = [VarDecl (bytesOf "stg_sel_closure") 0x3010]
    }

cuFixture :: CuInfo
cuFixture =
  CuInfo
    { cuProducer = producerName
    , cuName = cuFileName
    , cuCompDir = compDirName
    , cuLanguage = 0x0018
    , cuLowPc = 0x1000
    , cuRngIndex = 0
    , cuSubs = [subInfoTable, subClosure]
    }

strNamesFixture :: [B.ByteString]
strNamesFixture =
  [ producerName
  , compDirName
  , cuFileName
  , spName subInfoTable
  , spName subClosure
  , bytesOf "stg_ap_closure"
  , bytesOf "stg_sel_closure"
  ]

rngBaseFixture :: Word64
rngBaseFixture = 0x1000

rngPairsFixture :: [(Word64, Word64)]
rngPairsFixture = [(0x1000, 0x1030), (0x2000, 0x2010)]

-- ------------------------------------------------------------ readers

getU8c :: B.ByteString -> Int -> Either String Word8
getU8c bs off
  | off < 0 || off + 1 > B.length bs = Left "check: out of bounds (u8)"
  | otherwise = Right (B.index bs off)

getU16LEc :: B.ByteString -> Int -> Either String Word16
getU16LEc bs off = do
  lo <- getU8c bs off
  hi <- getU8c bs (off + 1)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 8))

getU32LEc :: B.ByteString -> Int -> Either String Word32
getU32LEc bs off = do
  b0 <- getU8c bs off
  b1 <- getU8c bs (off + 1)
  b2 <- getU8c bs (off + 2)
  b3 <- getU8c bs (off + 3)
  Right
    ( fromIntegral b0
        .|. (fromIntegral b1 `shiftL` 8)
        .|. (fromIntegral b2 `shiftL` 16)
        .|. (fromIntegral b3 `shiftL` 24)
    )

getU64LEc :: B.ByteString -> Int -> Either String Word64
getU64LEc bs off = do
  lo <- getU32LEc bs off
  hi <- getU32LEc bs (off + 4)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

putU16LEc :: Word16 -> [Word8]
putU16LEc w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  ]

putU32LEc :: Word32 -> [Word8]
putU32LEc w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 24) .&. 0xFF)
  ]

putU64LEc :: Word64 -> [Word8]
putU64LEc w =
  putU32LEc (fromIntegral (w .&. 0xFFFFFFFF))
    ++ putU32LEc (fromIntegral (w `shiftR` 32))

encodeUlebC :: Word64 -> B.ByteString
encodeUlebC w = B.pack (go w)
  where
    go :: Word64 -> [Word8]
    go v =
      let low = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
       in if rest == 0
            then [low]
            else (low .|. 0x80) : go rest

flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat [B.take off bs, B.singleton (B.index bs off `xor` 0xFF), B.drop (off + 1) bs]

patchU8 :: B.ByteString -> Int -> Word8 -> Either String B.ByteString
patchU8 bs off w
  | off < 0 || off + 1 > B.length bs = Left "patchU8: out of bounds"
  | otherwise =
      Right (B.concat [B.take off bs, B.singleton w, B.drop (off + 1) bs])

patchU32LE :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchU32LE bs off w
  | off < 0 || off + 4 > B.length bs = Left "patchU32LE: out of bounds"
  | otherwise =
      Right
        ( B.concat
            [ B.take off bs
            , B.pack (putU32LEc w)
            , B.drop (off + 4) bs
            ]
        )

-- ------------------------------------------------------------ abbrev unit

unitAbbrev :: Counts -> IO B.ByteString
unitAbbrev ref = do
  let abbrev = emitDebugAbbrev
  -- Regression: the pinned four-code table closes with the single @0@
  -- code, and every declaration carries its (0,0) attribute terminator.
  ok ref "abbrev-terminator" (B.index abbrev (B.length abbrev - 1) == 0)
  rep <- expectRight ref "abbrev-audit" (auditDebugAbbrev abbrev)
  ok ref "abbrev-codes" (abrCodes rep == [1, 2, 3, 4])
  ok ref "abbrev-size" (abrByteSize rep == B.length abbrev)
  ok ref "abbrev-nonempty" (B.length abbrev > 16)
  ok ref "abbrev-first-code" (B.index abbrev 0 == 1)
  -- Positive: the independent audit pins tags and children flags.
  -- Declaration 1 is 17 bytes (code, tag, kids, 12 pair bytes, 0, 0),
  -- so declaration 2 (code 2, DW_TAG_subprogram) starts at offset 17.
  ok ref "abbrev-cu-tag" (B.index abbrev 1 == 0x11)
  ok ref "abbrev-decl1-len" (B.index abbrev 17 == 2)
  ok ref "abbrev-sub-tag" (B.index abbrev 18 == 0x2E)
  -- Negative: emission is a pure constant, so every negative probe
  -- truncates or tampers the audited bytes fail-closed.
  okFails ref "abbrev-neg-truncated" (auditDebugAbbrev (B.take (B.length abbrev - 1) abbrev))
  okFails ref "abbrev-neg-nonzero-term" (auditDebugAbbrev (flipByte (B.length abbrev - 1) abbrev))
  okFails ref "abbrev-neg-tampered-tag" (auditDebugAbbrev (flipByte 1 abbrev))
  okFails ref "abbrev-neg-trailing" (auditDebugAbbrev (abbrev `B.append` B.singleton 0))
  okFails ref "abbrev-neg-empty" (auditDebugAbbrev B.empty)
  return abbrev

-- ------------------------------------------------------------ str units

unitStr :: Counts -> IO (B.ByteString, B.ByteString, [(B.ByteString, Word32)])
unitStr ref = do
  str <- expectRight ref "str-emit" (emitDebugStr strNamesFixture)
  -- Regression: leading NUL plus the globally sorted unique names.
  ok ref "str-leading-nul" (B.index str 0 == 0)
  rep <- expectRight ref "str-audit" (auditDebugStr str strNamesFixture)
  ok ref "str-report-size" (strByteSize rep == B.length str)
  ok ref "str-report-count" (length (strNames rep) == length strNamesFixture)
  str2 <- expectRight ref "str-emit-again" (emitDebugStr strNamesFixture)
  ok ref "str-deterministic" (str == str2)
  table <- expectRight ref "str-table" (strOffsetTable str)
  ok ref "str-table-count" (length table == length strNamesFixture)
  offs <- expectRight ref "stroffsets-emit" (emitDebugStrOffsets str strNamesFixture)
  -- Regression: exact v5 str_offsets header (version 5, zero padding).
  ver <- expectRight ref "stroffsets-version" (getU16LEc offs 4)
  ok ref "stroffsets-version-val" (ver == dwarfVersion5)
  pad <- expectRight ref "stroffsets-pad" (getU16LEc offs 6)
  ok ref "stroffsets-pad-val" (pad == 0)
  orep <- expectRight ref "stroffsets-audit" (auditDebugStrOffsets offs str)
  ok ref "stroffsets-count" (length (soOffsets orep) == length strNamesFixture)
  ok ref "stroffsets-size" (soByteSize orep == B.length offs)
  offs2 <- expectRight ref "stroffsets-emit-again" (emitDebugStrOffsets str strNamesFixture)
  ok ref "stroffsets-deterministic" (offs == offs2)
  -- Negative: emission refuses empty, duplicate, and unknown names.
  okFails ref "str-neg-empty" (emitDebugStr [])
  okFails ref "str-neg-duplicate" (emitDebugStr [producerName, producerName])
  okFails ref "str-neg-unknown" (emitDebugStrOffsets str [bytesOf "no_such_symbol"])
  okFails ref "str-neg-noname-table" (auditDebugStr (B.take (B.length str - 1) str) strNamesFixture)
  return (str, offs, table)

-- ------------------------------------------------------------ info unit

unitInfo :: Counts -> B.ByteString -> B.ByteString -> [(B.ByteString, Word32)] -> IO B.ByteString
unitInfo ref abbrev str table = do
  info <- expectRight ref "info-emit" (emitDebugInfo cuFixture table)
  -- Regression: exact CU header prefix (version 5, DW_UT_compile,
  -- address size 8, abbrev_offset 0) and the root code-1 DIE.
  ver <- expectRight ref "info-version" (getU16LEc info 4)
  ok ref "info-version-val" (ver == dwarfVersion5)
  ok ref "info-unit-type" (B.index info 6 == dwarfUnitCompile)
  ok ref "info-addrsize" (B.index info 7 == dwarfAddrSize8)
  aboff <- expectRight ref "info-abbrev-off" (getU32LEc info 8)
  ok ref "info-abbrev-off-val" (aboff == 0)
  ok ref "info-root-code" (B.index info 12 == 1)
  rep <- expectRight ref "info-audit" (auditDebugInfo info abbrev str cuFixture table)
  ok ref "info-subs" (infoSubs rep == [(bytesOf "stg_ap_p", 0x1000, 0x1030), (bytesOf "stg_sel", 0x2000, 0x2010)])
  ok ref "info-size" (infoByteSize rep == B.length info)
  info2 <- expectRight ref "info-emit-again" (emitDebugInfo cuFixture table)
  ok ref "info-deterministic" (info == info2)
  -- Negative: emission refuses overlapping subprograms, inverted
  -- ranges, and names outside the string table at emission time.
  let overlap =
        cuFixture
          { cuSubs =
              [ subInfoTable
              , subClosure {spLow = 0x1020, spHigh = 0x1040}
              ]
          }
  okFails ref "info-neg-overlap" (emitDebugInfo overlap table)
  okFails ref "info-neg-inverted" (emitDebugInfo (cuFixture {cuSubs = [subClosure {spLow = 0x2010, spHigh = 0x2000}]}) table)
  okFails ref "info-neg-unknown-name" (emitDebugInfo (cuFixture {cuProducer = bytesOf "ghost"}) table)
  okFails ref "info-neg-no-subs" (emitDebugInfo (cuFixture {cuSubs = []}) table)
  return info

-- ------------------------------------------------------------ rnglists unit

unitRnglists :: Counts -> IO B.ByteString
unitRnglists ref = do
  rng <- expectRight ref "rnglists-emit" (emitDebugRnglists rngBaseFixture rngPairsFixture)
  -- Regression: exact v5 header (version 5, address size 8, zero
  -- segment size, zero offset entries) plus the base-address entry.
  ver <- expectRight ref "rnglists-version" (getU16LEc rng 4)
  ok ref "rnglists-version-val" (ver == dwarfVersion5)
  ok ref "rnglists-addrsize" (B.index rng 6 == 8)
  ok ref "rnglists-segsize" (B.index rng 7 == 0)
  offCount <- expectRight ref "rnglists-offcount" (getU32LEc rng 8)
  ok ref "rnglists-offcount-val" (offCount == 0)
  ok ref "rnglists-base-op" (B.index rng 12 == dwRleBaseAddress)
  base <- expectRight ref "rnglists-base" (getU64LEc rng 13)
  ok ref "rnglists-base-val" (base == rngBaseFixture)
  rep <- expectRight ref "rnglists-audit" (auditDebugRnglists rng)
  ok ref "rnglists-pairs" (rngPairs rep == rngPairsFixture)
  ok ref "rnglists-report-base" (rngBase rep == rngBaseFixture)
  ok ref "rnglists-size" (rngByteSize rep == B.length rng)
  rng2 <- expectRight ref "rnglists-emit-again" (emitDebugRnglists rngBaseFixture rngPairsFixture)
  ok ref "rnglists-deterministic" (rng == rng2)
  -- Negative: emission refuses empty, inverted, unsorted, and
  -- below-base pairs at emission time.
  okFails ref "rnglists-neg-empty" (emitDebugRnglists rngBaseFixture [])
  okFails ref "rnglists-neg-inverted" (emitDebugRnglists rngBaseFixture [(0x1000, 0x1000)])
  okFails ref "rnglists-neg-unsorted" (emitDebugRnglists rngBaseFixture [(0x2000, 0x2010), (0x1000, 0x1030)])
  okFails ref "rnglists-neg-below-base" (emitDebugRnglists rngBaseFixture [(0x0800, 0x0900)])
  return rng

-- ------------------------------------------------------------ negative unit

unitNegative
  :: Counts
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> IO ()
unitNegative ref abbrev str offs info rng = do
  -- Negative: a non-zero-terminated .debug_abbrev (final @0@ code
  -- flipped) overruns the declaration walk fail-closed.
  okFails ref "neg-abbrev-nonzero-term" (auditDebugAbbrev (flipByte (B.length abbrev - 1) abbrev))
  -- Negative: a .debug_info whose unit_length overshoots the input is
  -- a truncation fail-closed.
  grown <- expectRight ref "neg-info-grow" (patchU32LE info 0 (fromIntegral (B.length info - 4 + 64)))
  okFails ref "neg-info-unit-length" (auditDebugInfo grown abbrev str cuFixture (tableOf str))
  -- Negative: an illegal DW_UT_* unit type is refused fail-closed.
  badUnit <- expectRight ref "neg-info-unit" (patchU8 info 6 2)
  okFails ref "neg-info-unit-type" (auditDebugInfo badUnit abbrev str cuFixture (tableOf str))
  -- Negative: a dangling str_offsets index past .debug_str fails closed.
  badOff <- expectRight ref "neg-stroffsets-patch" (patchU32LE offs 8 0xFFFFFF)
  okFails ref "neg-stroffsets-dangling" (auditDebugStrOffsets badOff str)
  -- Negative: a hand-built non-ascending range pair (start > end)
  -- fails closed.
  okFails ref "neg-rnglists-descending" (auditDebugRnglists descendingRng)
  -- Negative: a wrong address size (4 instead of 8) fails closed in
  -- both the Compile Unit and the range-list headers.
  badAddr <- expectRight ref "neg-info-addrsize" (patchU8 info 7 4)
  okFails ref "neg-info-addrsize" (auditDebugInfo badAddr abbrev str cuFixture (tableOf str))
  badRngAddr <- expectRight ref "neg-rnglists-addrsize" (patchU8 rng 6 4)
  okFails ref "neg-rnglists-addrsize" (auditDebugRnglists badRngAddr)
  -- Negative: a truncated abbrev, info DIE body, str_offsets body,
  -- and rnglists body each fail closed.
  okFails ref "neg-abbrev-truncated" (auditDebugAbbrev (B.take (B.length abbrev - 8) abbrev))
  okFails ref "neg-info-truncated" (auditDebugInfo (B.take (B.length info - 4) info) abbrev str cuFixture (tableOf str))
  okFails ref "neg-stroffsets-truncated" (auditDebugStrOffsets (B.take (B.length offs - 4) offs) str)
  okFails ref "neg-rnglists-truncated" (auditDebugRnglists (B.take (B.length rng - 2) rng))
  -- Negative: trailing bytes after any section fail closed.
  okFails ref "neg-info-trailing" (auditDebugInfo (info `B.append` B.singleton 0) abbrev str cuFixture (tableOf str))
  okFails ref "neg-rnglists-trailing" (auditDebugRnglists (rng `B.append` B.singleton 0))
  okFails ref "neg-stroffsets-trailing" (auditDebugStrOffsets (offs `B.append` B.singleton 0) str)
  where
    tableOf :: B.ByteString -> [(B.ByteString, Word32)]
    tableOf strBytes =
      case strOffsetTable strBytes of
        Right table -> table
        Left _failure -> []
    descendingRng :: B.ByteString
    descendingRng =
      B.pack (putU32LEc (fromIntegral (B.length descendingBody)))
        `B.append` descendingBody
    descendingBody :: B.ByteString
    descendingBody =
      B.pack (putU16LEc dwarfVersion5 ++ [8, 0] ++ putU32LEc 0)
        `B.append` B.singleton dwRleBaseAddress
        `B.append` B.pack (putU64LEc rngBaseFixture)
        `B.append` B.singleton dwRleOffsetPair
        `B.append` encodeUlebC 0x30
        `B.append` encodeUlebC 0x10
        `B.append` B.singleton dwRleEndOfList

-- ------------------------------------------------------------ ELF object

-- | Assemble a minimal @ET_REL@ file embedding the five lane sections
-- plus one @ret@ @.text@ byte, so @llvm-dwarfdump --verify@ accepts the
-- emitted sections cleanly.
emitElfObject :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
emitElfObject abbrev info str offs rng =
  B.concat [ehdr, shdrs, textPad, code, abbrev, info, str, offs, rng, shstr]
  where
    code = B.singleton 0xC3
    shstr =
      B.concat
        [ B.singleton 0
        , bytesOf ".text" `B.append` B.singleton 0
        , bytesOf ".debug_abbrev" `B.append` B.singleton 0
        , bytesOf ".debug_info" `B.append` B.singleton 0
        , bytesOf ".debug_str" `B.append` B.singleton 0
        , bytesOf ".debug_str_offsets" `B.append` B.singleton 0
        , bytesOf ".debug_rnglists" `B.append` B.singleton 0
        , bytesOf ".shstrtab" `B.append` B.singleton 0
        ]
    blobs =
      [ (code, 16)
      , (abbrev, 1)
      , (info, 1)
      , (str, 1)
      , (offs, 1)
      , (rng, 1)
      , (shstr, 1)
      ]
    shoff = 64
    base = shoff + 8 * 64
    offsets = placeBlobs blobs base
    textOff = indexOff offsets 0
    abbrevOff = indexOff offsets 1
    infoOff = indexOff offsets 2
    strOff = indexOff offsets 3
    offsOff = indexOff offsets 4
    rngOff = indexOff offsets 5
    shstrOff = indexOff offsets 6
    textPad = B.pack (replicate (textOff - base) 0)
    ehdr =
      B.pack
        ( [0x7F, 0x45, 0x4C, 0x46, 0x02, 0x01, 0x01, 0x00, 0, 0, 0, 0, 0, 0, 0, 0]
            ++ putU16LEc 1
            ++ putU16LEc 62
            ++ putU32LEc 1
            ++ putU64LEc 0
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral shoff)
            ++ putU32LEc 0
            ++ putU16LEc 64
            ++ putU16LEc 0
            ++ putU16LEc 0
            ++ putU16LEc 64
            ++ putU16LEc 8
            ++ putU16LEc 7
        )
    shdrs =
      B.concat
        [ B.pack (replicate 64 0)
        , section 1 1 6 textOff 1 0 0 16 0
        , section 7 1 0 abbrevOff (B.length abbrev) 0 0 1 0
        , section 21 1 0 infoOff (B.length info) 0 0 1 0
        , section 33 1 0 strOff (B.length str) 0 0 1 0
        , section 44 1 0 offsOff (B.length offs) 0 0 1 0
        , section 63 1 0 rngOff (B.length rng) 0 0 1 0
        , section 79 3 0 shstrOff (B.length shstr) 0 0 1 0
        ]
    section :: Int -> Word32 -> Word64 -> Int -> Int -> Word32 -> Word32 -> Word64 -> Word64 -> B.ByteString
    section name typ flags off size link infoEnt align entsize =
      B.pack
        ( putU32LEc (fromIntegral name)
            ++ putU32LEc typ
            ++ putU64LEc flags
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral off)
            ++ putU64LEc (fromIntegral size)
            ++ putU32LEc link
            ++ putU32LEc infoEnt
            ++ putU64LEc align
            ++ putU64LEc entsize
        )
    indexOff :: [Int] -> Int -> Int
    indexOff offsList i = goIdx offsList i
    goIdx :: [Int] -> Int -> Int
    goIdx rest j =
      case rest of
        [] -> 0
        (o : more) ->
          if j == 0
            then o
            else goIdx more (j - 1)
    placeBlobs :: [(B.ByteString, Int)] -> Int -> [Int]
    placeBlobs rest off =
      case rest of
        [] -> []
        ((blob, align) : more) ->
          let aligned = ((off + align - 1) `div` align) * align
           in aligned : placeBlobs more (aligned + B.length blob)

-- | Round-trip the ELF sample: parse its headers, resolve section names,
-- and compare every section byte against the emitted lane sections.
auditElfSample
  :: Counts
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> IO ()
auditElfSample ref obj abbrev info str offs rng = do
  ok ref "elf-magic" (B.take 4 obj == B.pack [0x7F, 0x45, 0x4C, 0x46])
  shnum <- expectRight ref "elf-shnum" (getU16LEc obj 60)
  ok ref "elf-shnum-val" (shnum == 8)
  shstrndx <- expectRight ref "elf-shstrndx" (getU16LEc obj 62)
  ok ref "elf-shstrndx-val" (shstrndx == 7)
  shoff <- expectRight ref "elf-shoff" (getU64LEc obj 40)
  ok ref "elf-shoff-val" (shoff == 64)
  shstrOff <- expectRight ref "elf-shstr-off" (getU64LEc obj (64 + 7 * 64 + 24))
  shstrSize <- expectRight ref "elf-shstr-size" (getU64LEc obj (64 + 7 * 64 + 32))
  let shstr = B.take (fromIntegral shstrSize) (B.drop (fromIntegral shstrOff) obj)
  checkSection ref obj shstr 2 (bytesOf ".debug_abbrev") abbrev
  checkSection ref obj shstr 3 (bytesOf ".debug_info") info
  checkSection ref obj shstr 4 (bytesOf ".debug_str") str
  checkSection ref obj shstr 5 (bytesOf ".debug_str_offsets") offs
  checkSection ref obj shstr 6 (bytesOf ".debug_rnglists") rng
  where
    checkSection :: Counts -> B.ByteString -> B.ByteString -> Int -> B.ByteString -> B.ByteString -> IO ()
    checkSection refCounts blob shstrTab idx wantName wantBytes = do
      let base = 64 + idx * 64
      nameOff <- expectRight refCounts "elf-sec-nameoff" (getU32LEc blob base)
      let actualName = B.takeWhile (/= 0) (B.drop (fromIntegral nameOff) shstrTab)
      ok refCounts "elf-sec-name" (actualName == wantName)
      secOff <- expectRight refCounts "elf-sec-off" (getU64LEc blob (base + 24))
      secSize <- expectRight refCounts "elf-sec-size" (getU64LEc blob (base + 32))
      ok refCounts "elf-sec-size" (secSize == fromIntegral (B.length wantBytes))
      let actual = B.take (fromIntegral secSize) (B.drop (fromIntegral secOff) blob)
      ok refCounts "elf-sec-bytes" (actual == wantBytes)

-- ------------------------------------------------------------ Mach-O object

-- | Pad a section or segment name to 16 bytes for Mach-O headers.
pad16 :: B.ByteString -> B.ByteString
pad16 name = name `B.append` B.pack (replicate (16 - B.length name) 0)

-- | Mach-O section names for the five lane sections; 16-byte headers
-- truncate @"__debug_str_offsets"@ to @"__debug_str_offs"@.
machoSectNames :: [B.ByteString]
machoSectNames =
  [ bytesOf "__debug_abbrev"
  , bytesOf "__debug_info"
  , bytesOf "__debug_str"
  , bytesOf "__debug_str_offs"
  , bytesOf "__debug_rnglists"
  ]

-- | The one local @__text@ symbol carried by the Mach-O sample, so the
-- @LC_SYMTAB@ debug map gives @dsymutil@ a symbol to anchor on.
machSymName :: B.ByteString
machSymName = bytesOf "_stg_ap_p"

-- | Assemble a minimal @MH_OBJECT@ file carrying one @ret@ @__text@ byte,
-- the lane sections in one @__DWARF@ segment, and a one-symbol
-- @LC_SYMTAB@\/@LC_DYSYMTAB@ pair, so @llvm-dwarfdump --verify@ and
-- @dsymutil@ accept the emitted sections cleanly.
emitMachObject :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
emitMachObject abbrev info str offs rng =
  B.concat [header, segText, segDwarf, symCmd, dysCmd, code, nlist, strtab, abbrev, info, str, offs, rng]
  where
    code = B.singleton 0xC3
    nlist =
      B.pack
        ( putU32LEc 1
            ++ [0x0E, 1]
            ++ putU16LEc 0
            ++ putU64LEc 0
        )
    strtab = B.singleton 0 `B.append` machSymName `B.append` B.singleton 0
    textSegSize = 72 + 80
    dwarfSegSize = 72 + 5 * 80
    cmdsSize = textSegSize + dwarfSegSize + 24 + 80
    fileBase = 32 + cmdsSize
    textOff = fileBase
    symOff = textOff + B.length code
    strOff = symOff + B.length nlist
    dwarfBase = strOff + B.length strtab
    header =
      B.pack
        ( putU32LEc 0xFEEDFACF
            ++ putU32LEc 0x01000007
            ++ putU32LEc 3
            ++ putU32LEc 1
            ++ putU32LEc 4
            ++ putU32LEc (fromIntegral cmdsSize)
            ++ putU32LEc 0
            ++ putU32LEc 0
        )
    segText =
      B.pack
        ( putU32LEc 0x19
            ++ putU32LEc (fromIntegral textSegSize)
            ++ B.unpack (pad16 (bytesOf "__TEXT"))
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral (B.length code))
            ++ putU64LEc (fromIntegral textOff)
            ++ putU64LEc (fromIntegral (B.length code))
            ++ putU32LEc 7
            ++ putU32LEc 5
            ++ putU32LEc 1
            ++ putU32LEc 0
        )
        `B.append` textSect
    textSect =
      B.pack (B.unpack (pad16 (bytesOf "__text")) ++ B.unpack (pad16 (bytesOf "__TEXT")))
        `B.append` B.pack
          ( putU64LEc 0
              ++ putU64LEc (fromIntegral (B.length code))
              ++ putU32LEc (fromIntegral textOff)
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
          )
    segDwarf =
      B.pack
        ( putU32LEc 0x19
            ++ putU32LEc (fromIntegral dwarfSegSize)
            ++ B.unpack (pad16 (bytesOf "__DWARF"))
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral dwarfSize)
            ++ putU64LEc (fromIntegral dwarfBase)
            ++ putU64LEc (fromIntegral dwarfSize)
            ++ putU32LEc 1
            ++ putU32LEc 1
            ++ putU32LEc 5
            ++ putU32LEc 0
        )
        `B.append` B.concat (zipWith sectBlob machoSectNames (offsetsFrom dwarfBase blobs))
    blobs = [abbrev, info, str, offs, rng]
    dwarfSize = sumLens blobs
    sumLens :: [B.ByteString] -> Int
    sumLens rest =
      case rest of
        [] -> 0
        (b : more) -> B.length b + sumLens more
    offsetsFrom :: Int -> [B.ByteString] -> [Int]
    offsetsFrom off rest =
      case rest of
        [] -> []
        (b : more) -> off : offsetsFrom (off + B.length b) more
    sectBlob :: B.ByteString -> Int -> B.ByteString
    sectBlob name off =
      let size = sectionSize name
       in B.pack (B.unpack (pad16 name) ++ B.unpack (pad16 (bytesOf "__DWARF")))
            `B.append` B.pack
              ( putU64LEc 0
                  ++ putU64LEc (fromIntegral size)
                  ++ putU32LEc (fromIntegral off)
                  ++ putU32LEc 0
                  ++ putU32LEc 0
                  ++ putU32LEc 0
                  ++ putU32LEc 0
                  ++ putU32LEc 0
                  ++ putU32LEc 0
                  ++ putU32LEc 0
              )
    sectionSize :: B.ByteString -> Int
    sectionSize name
      | name == bytesOf "__debug_abbrev" = B.length abbrev
      | name == bytesOf "__debug_info" = B.length info
      | name == bytesOf "__debug_str" = B.length str
      | name == bytesOf "__debug_str_offs" = B.length offs
      | otherwise = B.length rng
    symCmd =
      B.pack
        ( putU32LEc 0x2
            ++ putU32LEc 24
            ++ putU32LEc (fromIntegral symOff)
            ++ putU32LEc 1
            ++ putU32LEc (fromIntegral strOff)
            ++ putU32LEc (fromIntegral (B.length strtab))
        )
    dysCmd =
      B.pack
        ( putU32LEc 0xB
            ++ putU32LEc 80
            ++ putU32LEc 0
            ++ putU32LEc 1
            ++ putU32LEc 1
            ++ putU32LEc 0
            ++ putU32LEc 1
            ++ putU32LEc 0
            ++ replicate 48 0
        )

-- | Round-trip the Mach-O sample: parse both segments plus the symbol
-- commands, and compare every section byte against the emitted sections.
auditMachSample
  :: Counts
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> IO ()
auditMachSample ref obj abbrev info str offs rng = do
  ok ref "mach-magic" (B.take 4 obj == B.pack [0xCF, 0xFA, 0xED, 0xFE])
  cputype <- expectRight ref "mach-cputype" (getU32LEc obj 4)
  ok ref "mach-cputype-val" (cputype == 0x01000007)
  ncmds <- expectRight ref "mach-ncmds" (getU32LEc obj 16)
  ok ref "mach-ncmds-val" (ncmds == 4)
  cmdText <- expectRight ref "mach-cmd-text" (getU32LEc obj 32)
  ok ref "mach-cmd-text-val" (cmdText == 0x19)
  nsectsText <- expectRight ref "mach-nsects-text" (getU32LEc obj (32 + 64))
  ok ref "mach-nsects-text-val" (nsectsText == 1)
  let dwarfCmd = 32 + 72 + 80
  cmdDwarf <- expectRight ref "mach-cmd-dwarf" (getU32LEc obj dwarfCmd)
  ok ref "mach-cmd-dwarf-val" (cmdDwarf == 0x19)
  nsects <- expectRight ref "mach-nsects" (getU32LEc obj (dwarfCmd + 64))
  ok ref "mach-nsects-val" (nsects == 5)
  checkMachSection ref obj dwarfCmd 0 (bytesOf "__debug_abbrev") abbrev
  checkMachSection ref obj dwarfCmd 1 (bytesOf "__debug_info") info
  checkMachSection ref obj dwarfCmd 2 (bytesOf "__debug_str") str
  checkMachSection ref obj dwarfCmd 3 (bytesOf "__debug_str_offs") offs
  checkMachSection ref obj dwarfCmd 4 (bytesOf "__debug_rnglists") rng
  let symCmdOff = dwarfCmd + 72 + 5 * 80
  symCmd <- expectRight ref "mach-symtab-cmd" (getU32LEc obj symCmdOff)
  ok ref "mach-symtab-cmd-val" (symCmd == 0x2)
  nsyms <- expectRight ref "mach-nsyms" (getU32LEc obj (symCmdOff + 12))
  ok ref "mach-nsyms-val" (nsyms == 1)
  dysCmd <- expectRight ref "mach-dysymtab-cmd" (getU32LEc obj (symCmdOff + 24))
  ok ref "mach-dysymtab-cmd-val" (dysCmd == 0xB)
  where
    checkMachSection :: Counts -> B.ByteString -> Int -> Int -> B.ByteString -> B.ByteString -> IO ()
    checkMachSection refCounts blob segOff idx wantName wantBytes = do
      let base = segOff + 72 + idx * 80
      let actualName = B.takeWhile (/= 0) (B.take 16 (B.drop base blob))
      ok refCounts "mach-sec-name" (actualName == wantName)
      size <- expectRight refCounts "mach-sec-size" (getU64LEc blob (base + 40))
      ok refCounts "mach-sec-size-val" (size == fromIntegral (B.length wantBytes))
      off <- expectRight refCounts "mach-sec-off" (getU32LEc blob (base + 48))
      let actual = B.take (fromIntegral size) (B.drop (fromIntegral off) blob)
      ok refCounts "mach-sec-bytes" (actual == wantBytes)

-- ------------------------------------------------------------ COFF object

-- | COFF string-table offsets for the five long debug section names.
coffStrTab :: B.ByteString
coffStrTab =
  B.pack (putU32LEc (fromIntegral (4 + B.length names)))
    `B.append` names
  where
    names =
      B.concat
        [ bytesOf ".debug_abbrev" `B.append` B.singleton 0
        , bytesOf ".debug_info" `B.append` B.singleton 0
        , bytesOf ".debug_str" `B.append` B.singleton 0
        , bytesOf ".debug_str_offsets" `B.append` B.singleton 0
        , bytesOf ".debug_rnglists" `B.append` B.singleton 0
        ]

-- | Assemble a minimal AMD64 @.obj@ file carrying the lane sections with
-- string-table section names, so @llvm-dwarfdump --verify@ accepts the
-- emitted sections cleanly.
emitCoffObject :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
emitCoffObject abbrev info str offs rng =
  B.concat [header, secText, secAbbrev, secInfo, secStr, secOffs, secRng, code, abbrev, info, str, offs, rng, coffStrTab]
  where
    code = B.singleton 0xC3
    textOff = 20 + 6 * 40
    abbrevOff = textOff + B.length code
    infoOff = abbrevOff + B.length abbrev
    strOff = infoOff + B.length info
    offsOff = strOff + B.length str
    rngOff = offsOff + B.length offs
    header =
      B.pack
        ( putU16LEc 0x8664
            ++ putU16LEc 6
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU16LEc 0
            ++ putU16LEc 0
        )
    secText = coffSection (bytesOf ".text" `B.append` B.pack [0, 0, 0]) 1 (fromIntegral textOff) (B.length code) (fromIntegral textOff) 0x60000020
    secAbbrev = coffSection (bytesOf "/4") 0 (fromIntegral abbrevOff) (B.length abbrev) (fromIntegral abbrevOff) 0x40000040
    secInfo = coffSection (bytesOf "/18") 0 (fromIntegral infoOff) (B.length info) (fromIntegral infoOff) 0x40000040
    secStr = coffSection (bytesOf "/30") 0 (fromIntegral strOff) (B.length str) (fromIntegral strOff) 0x40000040
    secOffs = coffSection (bytesOf "/41") 0 (fromIntegral offsOff) (B.length offs) (fromIntegral offsOff) 0x40000040
    secRng = coffSection (bytesOf "/60") 0 (fromIntegral rngOff) (B.length rng) (fromIntegral rngOff) 0x40000040
    coffSection :: B.ByteString -> Int -> Word32 -> Int -> Word32 -> Word32 -> B.ByteString
    coffSection name vsize vaddr rawsize rawptr chars =
      B.pack (B.unpack (pad8 name))
        `B.append` B.pack
          ( putU32LEc (fromIntegral vsize)
              ++ putU32LEc vaddr
              ++ putU32LEc (fromIntegral rawsize)
              ++ putU32LEc rawptr
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU16LEc 0
              ++ putU16LEc 0
              ++ putU32LEc chars
          )
    pad8 :: B.ByteString -> B.ByteString
    pad8 name = name `B.append` B.pack (replicate (8 - B.length name) 0)

-- | Round-trip the COFF sample: resolve string-table section names and
-- compare every section byte against the emitted lane sections.
auditCoffSample
  :: Counts
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> IO ()
auditCoffSample ref obj abbrev info str offs rng = do
  machine <- expectRight ref "coff-machine" (getU16LEc obj 0)
  ok ref "coff-machine-val" (machine == 0x8664)
  nsecs <- expectRight ref "coff-nsecs" (getU16LEc obj 2)
  ok ref "coff-nsecs-val" (nsecs == 6)
  let strTabOff = 20 + 6 * 40 + 1 + B.length abbrev + B.length info + B.length str + B.length offs + B.length rng
  strTabSize <- expectRight ref "coff-strtab-size" (getU32LEc obj strTabOff)
  ok ref "coff-strtab-size-val" (strTabSize == fromIntegral (B.length coffStrTab))
  checkCoffSection ref obj strTabOff 1 (bytesOf ".debug_abbrev") abbrev
  checkCoffSection ref obj strTabOff 2 (bytesOf ".debug_info") info
  checkCoffSection ref obj strTabOff 3 (bytesOf ".debug_str") str
  checkCoffSection ref obj strTabOff 4 (bytesOf ".debug_str_offsets") offs
  checkCoffSection ref obj strTabOff 5 (bytesOf ".debug_rnglists") rng
  where
    checkCoffSection :: Counts -> B.ByteString -> Int -> Int -> B.ByteString -> B.ByteString -> IO ()
    checkCoffSection refCounts blob strTab idx wantName wantBytes = do
      let base = 20 + idx * 40
      let rawName = B.take 8 (B.drop base blob)
      actualName <-
        if B.index rawName 0 == 0x2F
          then do
            let digits = B.takeWhile (\w -> w >= 0x30 && w <= 0x39) (B.drop 1 rawName)
                strOff = readDigits digits
            return (B.takeWhile (/= 0) (B.drop (strTab + strOff) blob))
          else return (B.takeWhile (/= 0) rawName)
      ok refCounts "coff-sec-name" (actualName == wantName)
      rawptr <- expectRight refCounts "coff-rawptr" (getU32LEc blob (base + 20))
      rawsize <- expectRight refCounts "coff-rawsize" (getU32LEc blob (base + 16))
      ok refCounts "coff-sec-size" (rawsize == fromIntegral (B.length wantBytes))
      let actual = B.take (fromIntegral rawsize) (B.drop (fromIntegral rawptr) blob)
      ok refCounts "coff-sec-bytes" (actual == wantBytes)
    readDigits :: B.ByteString -> Int
    readDigits digits = goD (B.unpack digits) 0
    goD :: [Word8] -> Int -> Int
    goD rest acc =
      case rest of
        [] -> acc
        (d : more) -> goD more (acc * 10 + fromIntegral d - 0x30)

-- ------------------------------------------------------------ external oracles

runToolVerify :: Counts -> String -> FilePath -> [String] -> IO ()
runToolVerify ref name tool args = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just _toolPath -> do
      (code, out, err) <- readProcessWithExitCode tool args ""
      let pass = code == ExitSuccess
      ok ref ("ext-" ++ name) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 (out ++ err))

runToolContains :: Counts -> String -> FilePath -> [String] -> [String] -> IO ()
runToolContains ref name tool args needles = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just _toolPath -> do
      (code, out, err) <- readProcessWithExitCode tool args ""
      let pass = code == ExitSuccess && all (`isIn` out) needles
      ok ref ("ext-" ++ name) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 (out ++ err))
  where
    isIn needle haystack =
      let (_, after) = B.breakSubstring (packStr needle) (packStr haystack)
       in not (B.null after)
    packStr = B.pack . map (fromIntegral . fromEnum)

unitExternal :: Counts -> FilePath -> FilePath -> FilePath -> IO ()
unitExternal ref elfPath machPath coffPath = do
  -- llvm-dwarfdump --verify must report zero verifier errors on every
  -- container whenever the toolchain is installed (INV-QUAL-002).
  runToolVerify ref "dwarfdump-verify-elf" "llvm-dwarfdump" ["--verify", elfPath]
  runToolVerify ref "dwarfdump-verify-macho" "llvm-dwarfdump" ["--verify", machPath]
  runToolVerify ref "dwarfdump-verify-coff" "llvm-dwarfdump" ["--verify", coffPath]
  -- The rendered DIE tree must name the subprogram and variable DIEs.
  runToolContains ref "dwarfdump-info" "llvm-dwarfdump" ["--debug-info", elfPath] ["DW_TAG_subprogram", "DW_TAG_variable", "stg_ap_p"]
  runToolContains ref "dwarfdump-abbrev" "llvm-dwarfdump" ["--debug-abbrev", elfPath] ["DW_TAG_compile_unit", "DW_TAG_lexical_block"]
  -- Apple dSYM integration: dsymutil must accept the Mach-O sample and
  -- produce a bundle whenever it is installed.
  found <- findExecutable "dsymutil"
  case found of
    Nothing -> putStrLn "SKIP: dsymutil not on PATH (oracle deferred)"
    Just _toolPath -> do
      let dsymDir = machPath ++ ".dSYM"
      (code, out, err) <- readProcessWithExitCode "dsymutil" [machPath, "-o", dsymDir] ""
      let pass = code == ExitSuccess
      ok ref "ext-dsymutil" pass
      if pass
        then putStrLn ("dsymutil bundle: " ++ dsymDir)
        else hPutStrLn stderr ("FAIL: dsymutil output: " ++ take 500 (out ++ err))

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  abbrev <- unitAbbrev ref
  (str, offs, table) <- unitStr ref
  info <- unitInfo ref abbrev str table
  rng <- unitRnglists ref
  unitNegative ref abbrev str offs info rng
  let elf = emitElfObject abbrev info str offs rng
  auditElfSample ref elf abbrev info str offs rng
  let mach = emitMachObject abbrev info str offs rng
  auditMachSample ref mach abbrev info str offs rng
  let coff = emitCoffObject abbrev info str offs rng
  auditCoffSample ref coff abbrev info str offs rng
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/debug-abbrev.bin") abbrev
      B.writeFile (dir ++ "/debug-str.bin") str
      B.writeFile (dir ++ "/debug-str-offsets.bin") offs
      B.writeFile (dir ++ "/debug-info.bin") info
      B.writeFile (dir ++ "/debug-rnglists.bin") rng
      B.writeFile (dir ++ "/sample-elf-dwarf.o") elf
      B.writeFile (dir ++ "/sample-macho-dwarf.o") mach
      B.writeFile (dir ++ "/sample-coff-dwarf.obj") coff
      -- The object files embed the audited sections, so the external
      -- verifiers re-verify exactly what the lane audits prove.
      unitExternal ref (dir ++ "/sample-elf-dwarf.o") (dir ++ "/sample-macho-dwarf.o") (dir ++ "/sample-coff-dwarf.obj")
      machExists <- doesFileExist (dir ++ "/sample-macho-dwarf.o")
      ok ref "ext-samples-present" (machExists && B.length abbrev > 16 && B.length info > 12 && B.length rng > 12)

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_first : _second : _rest) -> do
      hPutStrLn stderr "usage: image-writer-dwarf-sections-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-DWARF-SECTIONS: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
