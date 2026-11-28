-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B DWARF\/symbol-table lane.
--
-- Builds deterministic DWARF v5 @.debug_line@\/@.debug_aranges@ sections,
-- Mach-O @LC_SYMTAB@\/@LC_DYSYMTAB@ tables, ELF @.dynsym@\/@.dynstr@\/
-- @.gnu.hash@ triples, and PE @CODEVIEW@\/@.idata@\/delay-load tables with
-- 'ImageWriterDwarfDebug', audits them back, embeds the sections in minimal
-- Mach-O\/ELF\/COFF objects for third-party readers (@nm@, @otool@,
-- @llvm-readobj@, @llvm-dwarfdump@) whenever they are installed, and writes
-- the samples to the emit directory for the Python triad oracle.
--
-- INV-QUAL-007 triad for the Slot 8B defect class (missing debug-info and
-- dynamic-symbol coverage):
--
-- Regression: the exact @.debug_line@ v5 header bytes, the @.debug_aranges@
-- v2 header, the @LC_SYMTAB@\/@LC_DYSYMTAB@ command numbers and partition
-- equation, the @.gnu.hash@ pinned header, the single @CODEVIEW@ entry with
-- its zero timestamp and @RSDS@ magic, and byte-identical re-emission are
-- all pinned.
--
-- Positive (+): valid boundary inputs verify through an independent
-- audit, namely multi-function line sequences, sorted address ranges,
-- local\/extdef\/undef partitioning, bucket-major @.gnu.hash@ chains with
-- full coverage, in-section debug RVAs, and clean third-party reader runs.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely line-program overruns, non-monotonic or overlapping
-- ranges, zero bloom masks, malformed hash shifts, overlapping symbol
-- counts, debug RVAs outside section bounds, and unterminated strings.
--
-- The lane profile lives in 'ImageWriterDwarfDebug':
-- See Note [DWARF5 line program] in ImageWriterDwarfDebug,
-- See Note [Address-range table] in ImageWriterDwarfDebug,
-- See Note [Deterministic symbol tables] in ImageWriterDwarfDebug,
-- See Note [ELF dynamic symbols] in ImageWriterDwarfDebug,
-- See Note [PE debug directory] in ImageWriterDwarfDebug, and
-- See Note [PE import tables] in ImageWriterDwarfDebug.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word16, Word32, Word64)
import System.Directory (findExecutable)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import ImageWriterDwarfDebug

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

okContains :: Counts -> String -> String -> String -> IO ()
okContains ref name needle haystack = ok ref name (contains needle haystack)
  where
    contains nd hs =
      let (_, after) = B.breakSubstring (packStr nd) (packStr hs)
       in not (B.null after)
    packStr = B.pack . map (fromIntegral . fromEnum)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right val -> bump ref True >> return val
  Left errMsg -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ errMsg)
    error ("fatal: " ++ name)

-- ------------------------------------------------------------ fixtures

fileClosure :: B.ByteString
fileClosure = B.pack [0x63, 0x6C, 0x6F, 0x73, 0x75, 0x72, 0x65, 0x2E, 0x68, 0x73]

fileStg :: B.ByteString
fileStg = B.pack [0x73, 0x74, 0x67, 0x2E, 0x68, 0x73]

seqInfoTable :: [LineRow]
seqInfoTable =
  [ LineRow 0x1000 1 10 0
  , LineRow 0x1010 1 11 0
  , LineRow 0x1020 2 5 2
  ]

seqClosure :: [LineRow]
seqClosure =
  [ LineRow 0x2000 2 30 0
  , LineRow 0x2004 2 31 4
  ]

arangesFixture :: [(Word64, Word64)]
arangesFixture = [(0x1000, 0x30), (0x2000, 0x10)]

symLocal1 :: SymEntry
symLocal1 = SymEntry (B.pack [0x4C, 0x31]) 0x0E 1 0 0x1000

symLocal2 :: SymEntry
symLocal2 = SymEntry (B.pack [0x4C, 0x32]) 0x0E 1 0 0x1010

symExtDef :: SymEntry
symExtDef = SymEntry (B.pack [0x68, 0x73, 0x5F, 0x65, 0x6E, 0x74, 0x72, 0x79]) 0x0F 1 0 0x1100

symUndef :: SymEntry
symUndef = SymEntry (B.pack [0x5F, 0x6D, 0x61, 0x6C, 0x6C, 0x6F, 0x63]) 0x01 0 0 0

dynFunc :: DynSym
dynFunc = DynSym (B.pack [0x73, 0x74, 0x67, 0x5F, 0x61, 0x70, 0x5F, 0x70]) 1 2 1 0x1000 8

dynObj :: DynSym
dynObj = DynSym (B.pack [0x73, 0x74, 0x67, 0x5F, 0x73, 0x65, 0x6C]) 1 1 2 0x2000 8

dynUndef :: DynSym
dynUndef = DynSym (B.pack [0x6D, 0x61, 0x6C, 0x6C, 0x6F, 0x63]) 1 0 0 0 0

dynWeak :: DynSym
dynWeak = DynSym (B.pack [0x77, 0x65, 0x61, 0x6B, 0x5F, 0x68, 0x6F, 0x6F, 0x6B]) 2 0 1 0x3000 0

pdbName :: B.ByteString
pdbName = B.pack [0x67, 0x68, 0x63, 0x2D, 0x72, 0x74, 0x73, 0x2E, 0x70, 0x64, 0x62]

codeStub :: B.ByteString
codeStub = B.pack [0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6]

-- ------------------------------------------------------------ readers

getU32LEc :: B.ByteString -> Int -> Either String Word32
getU32LEc bs off
  | off < 0 || off + 4 > B.length bs = Left "check: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU16LEc :: B.ByteString -> Int -> Either String Word16
getU16LEc bs off
  | off < 0 || off + 2 > B.length bs = Left "check: out of bounds (u16le)"
  | otherwise =
      Right (fromIntegral (B.index bs off) .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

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

flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat [B.take off bs, B.singleton (B.index bs off `xor` 0xFF), B.drop (off + 1) bs]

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

-- ------------------------------------------------------------ line unit

unitLine :: Counts -> IO B.ByteString
unitLine ref = do
  let files = [fileClosure, fileStg]
      seqs = [seqInfoTable, seqClosure]
  line <- expectRight ref "line-emit" (emitDebugLine files seqs)
  -- Regression: exact DWARF v5 header prefix (unit_length, version 5,
  -- address_size 8, segment_selector_size 0, header_length).
  ok ref "line-version-bytes" (B.take 2 (B.drop 4 line) == B.pack [0x05, 0x00])
  addrSize <- expectRight ref "line-addrsize" (Right (B.index line 6))
  ok ref "line-addrsize-val" (addrSize == 8)
  segSize <- expectRight ref "line-segsize" (Right (B.index line 7))
  ok ref "line-segsize-val" (segSize == 0)
  ok ref "line-opcode-base" (B.index line 17 == 13)
  rep <- expectRight ref "line-audit" (auditDebugLine line files seqs)
  ok ref "line-report-files" (lrpFiles rep == files)
  ok ref "line-report-seqs" (lrpSequences rep == seqs)
  ok ref "line-report-size" (lrpByteSize rep == B.length line)
  -- Determinism: two runs over identical inputs stay byte-identical.
  line2 <- expectRight ref "line-emit-again" (emitDebugLine files seqs)
  ok ref "line-deterministic" (line == line2)
  -- Positive: an independent decode matches the fixtures.
  (gotFiles, gotSeqs) <- expectRight ref "line-decode" (decodeDebugLine line)
  ok ref "line-decode-files" (gotFiles == files)
  ok ref "line-decode-seqs" (gotSeqs == seqs)
  -- Negative: emission refuses empty files, empty sequences, inverted
  -- rows, and out-of-range file registers at emission time.
  okFails ref "line-neg-no-files" (emitDebugLine [] seqs)
  okFails ref "line-neg-no-seqs" (emitDebugLine files [])
  okFails ref "line-neg-empty-seq" (emitDebugLine files [[]])
  okFails ref "line-neg-unsorted" (emitDebugLine files [[LineRow 0x1010 1 11 0, LineRow 0x1000 1 10 0]])
  okFails ref "line-neg-bad-file" (emitDebugLine files [[LineRow 0x1000 9 10 0]])
  okFails ref "line-neg-overlap-seq" (emitDebugLine files [seqInfoTable, [LineRow 0x1010 1 1 0]])
  return line

-- ------------------------------------------------------------ aranges unit

unitAranges :: Counts -> IO B.ByteString
unitAranges ref = do
  ar <- expectRight ref "aranges-emit" (emitAranges arangesFixture)
  -- Regression: exact v2 header (unit_length, version 2,
  -- debug_info_offset 0, address_size 8, segment_size 0, zero pad).
  ver <- expectRight ref "aranges-version" (getU16LEc ar 4)
  ok ref "aranges-version-val" (ver == arangesVersion)
  infoOff <- expectRight ref "aranges-infooff" (getU32LEc ar 6)
  ok ref "aranges-infooff-val" (infoOff == 0)
  ok ref "aranges-addrsize" (B.index ar 10 == 8)
  ok ref "aranges-segsize" (B.index ar 11 == 0)
  ok ref "aranges-pad" (B.take 4 (B.drop 12 ar) == B.pack [0, 0, 0, 0])
  ok ref "aranges-terminator" (B.take 16 (B.drop (B.length ar - 16) ar) == B.pack (replicate 16 0))
  rep <- expectRight ref "aranges-audit" (auditAranges ar arangesFixture)
  ok ref "aranges-report" (arpRanges rep == arangesFixture)
  ok ref "aranges-size" (arpByteSize rep == B.length ar)
  ar2 <- expectRight ref "aranges-emit-again" (emitAranges arangesFixture)
  ok ref "aranges-deterministic" (ar == ar2)
  -- Negative: emission refuses unsorted, overlapping, and zero-length
  -- ranges at emission time.
  okFails ref "aranges-neg-unsorted" (emitAranges [(0x2000, 0x10), (0x1000, 0x30)])
  okFails ref "aranges-neg-overlap" (emitAranges [(0x1000, 0x30), (0x1010, 0x10)])
  okFails ref "aranges-neg-zero-len" (emitAranges [(0x1000, 0)])
  return ar

-- ------------------------------------------------------------ symtab unit

unitSymtab :: Counts -> IO SymtabImage
unitSymtab ref = do
  let syms = [symLocal1, symLocal2, symExtDef, symUndef]
  img <- expectRight ref "symtab-emit" (emitSymtab syms)
  -- Regression: four 16-byte entries, the leading-NUL sorted string
  -- table, and the 2/1/1 local/extdef/undef partition.
  ok ref "symtab-entry-size" (B.length (siSymtab img) == 64)
  ok ref "symtab-partition" (siLocals img == 2 && siExtDefs img == 1 && siUndefs img == 1)
  ok ref "symtab-strtab-nul" (B.index (siStrtab img) 0 == 0)
  rep <- expectRight ref "symtab-audit" (auditSymtab (siSymtab img) (siStrtab img) 2 1 1)
  ok ref "symtab-report-nsyms" (sbrNsyms rep == 4)
  ok ref "symtab-report-part" (sbrLocals rep == 2 && sbrExtDefs rep == 1 && sbrUndefs rep == 1)
  ok ref "symtab-report-names" (length (sbrNames rep) == 4)
  -- Regression: the load-command numbers and sizes, pinned to the
  -- object offsets (8-byte stub at 288, 64-byte table at 296).
  let symCmd = symtabCommand 296 360 img
  cmd <- expectRight ref "symtab-cmd" (getU32LEc symCmd 0)
  ok ref "symtab-cmd-val" (cmd == lcSymtab)
  cmdSize <- expectRight ref "symtab-cmdsize" (getU32LEc symCmd 4)
  ok ref "symtab-cmdsize-val" (cmdSize == 24)
  nsyms <- expectRight ref "symtab-nsyms" (getU32LEc symCmd 12)
  ok ref "symtab-nsyms-val" (nsyms == 4)
  let dysCmd = dysymtabCommand img
  dcmd <- expectRight ref "dysymtab-cmd" (getU32LEc dysCmd 0)
  ok ref "dysymtab-cmd-val" (dcmd == lcDysymtab)
  dsize <- expectRight ref "dysymtab-size" (getU32LEc dysCmd 4)
  ok ref "dysymtab-size-val" (dsize == 80)
  nloc <- expectRight ref "dysymtab-nloc" (getU32LEc dysCmd 12)
  ok ref "dysymtab-nloc-val" (nloc == 2)
  img2 <- expectRight ref "symtab-emit-again" (emitSymtab syms)
  ok ref "symtab-deterministic" (siSymtab img == siSymtab img2 && siStrtab img == siStrtab img2)
  -- Negative: emission refuses duplicates, stab entries, and
  -- section-less N_SECT entries at emission time.
  okFails ref "symtab-neg-duplicate" (emitSymtab [symLocal1, symLocal1])
  okFails ref "symtab-neg-stab" (emitSymtab [SymEntry (B.pack [0x53]) 0xE0 1 0 0])
  okFails ref "symtab-neg-nosect" (emitSymtab [SymEntry (B.pack [0x53]) 0x0E 0 0 0])
  okFails ref "symtab-neg-empty" (emitSymtab [])
  return img

-- ------------------------------------------------------------ dynsym unit

unitDyn :: Counts -> IO DynImage
unitDyn ref = do
  let dyns = [dynFunc, dynObj, dynUndef, dynWeak]
  dimg <- expectRight ref "dynsym-emit" (emitDynSym dyns)
  -- Regression: five 24-byte entries (null plus four hashed symbols),
  -- the pinned 4-bucket/2-word bloom header, and the exact recomputed
  -- triple length.
  ok ref "dynsym-entry-size" (B.length (diDynsym dimg) == 120)
  ok ref "dynsym-null" (B.take 24 (diDynsym dimg) == B.pack (replicate 24 0))
  nbuckets <- expectRight ref "gnuhash-nbuckets" (getU32LEc (diGnuHash dimg) 0)
  ok ref "gnuhash-nbuckets-val" (nbuckets == 4)
  symoff <- expectRight ref "gnuhash-symoff" (getU32LEc (diGnuHash dimg) 4)
  ok ref "gnuhash-symoff-val" (symoff == 1)
  bloomSize <- expectRight ref "gnuhash-bloomsize" (getU32LEc (diGnuHash dimg) 8)
  ok ref "gnuhash-bloomsize-val" (bloomSize == 2)
  bloomShift <- expectRight ref "gnuhash-shift" (getU32LEc (diGnuHash dimg) 12)
  ok ref "gnuhash-shift-val" (bloomShift == 6)
  ok ref "gnuhash-len" (B.length (diGnuHash dimg) == 48 + 4 * 4)
  rep <- expectRight ref "dynsym-audit" (auditDynSym dimg dyns)
  ok ref "dynsym-report-names" (length (dyrNames rep) == 4)
  ok ref "dynsym-report-buckets" (dyrNBuckets rep == 4)
  ok ref "dynsym-report-bloom" (dyrBloomSize rep == 2)
  dimg2 <- expectRight ref "dynsym-emit-again" (emitDynSym dyns)
  ok ref "dynsym-deterministic" (diDynsym dimg == diDynsym dimg2 && diDynstr dimg == diDynstr dimg2 && diGnuHash dimg == diGnuHash dimg2)
  -- Negative: emission refuses duplicates, bad bindings, and empty
  -- tables at emission time.
  okFails ref "dynsym-neg-duplicate" (emitDynSym [dynFunc, dynFunc])
  okFails ref "dynsym-neg-bind" (emitDynSym [DynSym (B.pack [0x71]) 7 2 1 0 0])
  okFails ref "dynsym-neg-empty" (emitDynSym [])
  return dimg

-- ------------------------------------------------------------ PE unit

dllKernel :: ImportDll
dllKernel =
  ImportDll
    (B.pack [0x4B, 0x45, 0x52, 0x4E, 0x45, 0x4C, 0x33, 0x32, 0x2E, 0x64, 0x6C, 0x6C])
    [ B.pack [0x45, 0x78, 0x69, 0x74, 0x50, 0x72, 0x6F, 0x63, 0x65, 0x73, 0x73]
    , B.pack [0x47, 0x65, 0x74, 0x4D, 0x6F, 0x64, 0x75, 0x6C, 0x65, 0x48, 0x61, 0x6E, 0x64, 0x6C, 0x65, 0x41]
    ]

dllMsvcrt :: ImportDll
dllMsvcrt =
  ImportDll
    (B.pack [0x6D, 0x73, 0x76, 0x63, 0x72, 0x74, 0x2E, 0x64, 0x6C, 0x6C])
    [B.pack [0x6D, 0x61, 0x6C, 0x6C, 0x6F, 0x63]]

dllUser32 :: ImportDll
dllUser32 =
  ImportDll
    (B.pack [0x55, 0x53, 0x45, 0x52, 0x33, 0x32, 0x2E, 0x64, 0x6C, 0x6C])
    [B.pack [0x4D, 0x65, 0x73, 0x73, 0x61, 0x67, 0x65, 0x42, 0x6F, 0x78, 0x41]]

unitPE :: Counts -> IO (B.ByteString, B.ByteString, B.ByteString, B.ByteString)
unitPE ref = do
  (dirB, rawB) <- expectRight ref "codeview-emit" (emitCodeView pdbName codeStub 0x4000 0x200)
  -- Regression: one 28-byte CODEVIEW entry, zero timestamp, @RSDS@
  -- magic, and a recomputed GUID baked into the record.
  ok ref "codeview-dirsize" (B.length dirB == 28)
  dtype <- expectRight ref "codeview-type" (getU32LEc dirB 12)
  ok ref "codeview-type-val" (dtype == debugTypeCodeview)
  timestamp <- expectRight ref "codeview-ts" (getU32LEc dirB 4)
  ok ref "codeview-ts-val" (timestamp == 0)
  ok ref "codeview-rsds" (B.take 4 rawB == B.pack [0x52, 0x53, 0x44, 0x53])
  age <- expectRight ref "codeview-age" (getU32LEc rawB 20)
  ok ref "codeview-age-val" (age == 1)
  rep <- expectRight ref "codeview-audit" (auditDebugDir dirB rawB [(0x1000, 0x5000)] codeStub)
  ok ref "codeview-report-pdb" (dbrPdbPath rep == pdbName)
  ok ref "codeview-report-guid" (dbrGuid rep == codeviewGuid codeStub pdbName)
  ok ref "codeview-report-guidlen" (B.length (dbrGuid rep) == 16)
  (dirB2, rawB2) <- expectRight ref "codeview-emit-again" (emitCodeView pdbName codeStub 0x4000 0x200)
  ok ref "codeview-deterministic" (dirB == dirB2 && rawB == rawB2)
  okFails ref "codeview-neg-empty-code" (emitCodeView pdbName B.empty 0x4000 0x200)
  okFails ref "codeview-neg-empty-pdb" (emitCodeView B.empty codeStub 0x4000 0x200)
  idata <- expectRight ref "idata-emit" (emitIdata 0x1000 [dllKernel, dllMsvcrt])
  irep <- expectRight ref "idata-audit" (auditIdata idata 0x1000)
  ok ref "idata-report-dlls" (length (idrDlls irep) == 2)
  ok ref "idata-report-size" (idrByteSize irep == B.length idata)
  idata2 <- expectRight ref "idata-emit-again" (emitIdata 0x1000 [dllKernel, dllMsvcrt])
  ok ref "idata-deterministic" (idata == idata2)
  okFails ref "idata-neg-empty" (emitIdata 0x1000 [])
  okFails ref "idata-neg-noimports" (emitIdata 0x1000 [ImportDll (B.pack [0x51]) []])
  delay <- expectRight ref "delay-emit" (emitDelayLoad 0x2000 [dllUser32])
  drep <- expectRight ref "delay-audit" (auditDelayLoad delay 0x2000)
  ok ref "delay-report-dlls" (length (idrDlls drep) == 1)
  ok ref "delay-report-size" (idrByteSize drep == B.length delay)
  delay2 <- expectRight ref "delay-emit-again" (emitDelayLoad 0x2000 [dllUser32])
  ok ref "delay-deterministic" (delay == delay2)
  okFails ref "delay-neg-empty" (emitDelayLoad 0x2000 [])
  return (dirB, rawB, idata, delay)

-- ------------------------------------------------------------ negative unit

unitNegative :: Counts -> B.ByteString -> B.ByteString -> SymtabImage -> DynImage -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString -> IO ()
unitNegative ref line ar img dimg dirB rawB idata delay = do
  -- Negative: a line program truncated inside the final extended
  -- opcode overruns the program end fail-closed.
  case auditDebugLine (B.take (B.length line - 1) line) [fileClosure, fileStg] [seqInfoTable, seqClosure] of
    Left errMsg -> okContains ref "neg-line-overrun" "overrun" errMsg
    Right _unexpected -> ok ref "neg-line-overrun" False
  -- Negative: a truncated aranges table with no terminator fails closed.
  okFails ref "neg-aranges-truncated" (auditAranges (B.take (B.length ar - 8) ar) arangesFixture)
  -- Negative: overlapping address ranges fail closed.
  okFails ref "neg-aranges-overlap" (auditAranges (B.take 16 ar `B.append` B.pack (putU64LEc 0x1000 ++ putU64LEc 0x30) `B.append` B.pack (putU64LEc 0x1010 ++ putU64LEc 0x10) `B.append` B.pack (replicate 16 0)) arangesFixture)
  -- Negative: a zero bloom mask fails closed.
  zeroBloom <- expectRight ref "neg-gnuhash-zerobloom" (patchU32LE (diGnuHash dimg) 8 0)
  okFails ref "neg-gnuhash-zerobloom-audit" (auditDynSym (dimg {diGnuHash = zeroBloom}) [dynFunc, dynObj, dynUndef, dynWeak])
  -- Negative: a malformed hash shift (64) fails closed.
  badShift <- expectRight ref "neg-gnuhash-badshift" (patchU32LE (diGnuHash dimg) 12 64)
  okFails ref "neg-gnuhash-badshift-audit" (auditDynSym (dimg {diGnuHash = badShift}) [dynFunc, dynObj, dynUndef, dynWeak])
  -- Negative: LC_DYSYMTAB counts that do not sum to nsyms fail closed.
  okFails ref "neg-dysymtab-counts" (auditSymtab (siSymtab img) (siStrtab img) 2 2 1)
  -- Negative: a debug directory RVA outside every section bound fails closed.
  okFails ref "neg-debug-rva" (auditDebugDir dirB rawB [(0x1000, 0x1100)] codeStub)
  -- Negative: a string table without its trailing NUL fails closed.
  okFails ref "neg-strtab-nonul" (auditSymtab (siSymtab img) (B.take (B.length (siStrtab img) - 1) (siStrtab img)) 2 1 1)
  -- Negative: a tampered string-table byte breaks the sorted-table
  -- recomputation fail-closed.
  okFails ref "neg-strtab-tamper" (auditSymtab (siSymtab img) (flipByte 5 (siStrtab img)) 2 1 1)
  -- Negative: an import table truncated mid-descriptor fails closed.
  okFails ref "neg-idata-truncated" (auditIdata (B.take 20 idata) 0x1000)
  okFails ref "neg-delay-truncated" (auditDelayLoad (B.take 32 delay) 0x2000)
  -- Negative: a delay table with its terminator removed fails closed.
  okFails ref "neg-delay-noterm" (auditDelayLoad (B.drop 32 delay) 0x2000)

-- ------------------------------------------------------------ Mach-O object

-- | Assemble a minimal @MH_OBJECT@ file carrying the lane @__text@
-- section plus @LC_SYMTAB@\/@LC_DYSYMTAB@ over the audited tables, so
-- @nm@ and @otool@ accept the emitted sections cleanly. The symbol and
-- string tables sit at 296 and 360, matching the pinned unit offsets.
emitMachOObject :: B.ByteString -> SymtabImage -> B.ByteString
emitMachOObject code img =
  B.concat [header, segCmd, symCmd, dysCmd, code, siSymtab img, siStrtab img]
  where
    codeLen = B.length code
    symOff = 288 + codeLen
    strOff = symOff + B.length (siSymtab img)
    header =
      B.pack
        ( putU32LEc 0xFEEDFACF
            ++ putU32LEc 0x01000007
            ++ putU32LEc 3
            ++ putU32LEc 1
            ++ putU32LEc 3
            ++ putU32LEc 256
            ++ putU32LEc 0
            ++ putU32LEc 0
        )
    segCmd =
      B.pack
        ( putU32LEc 0x19
            ++ putU32LEc 152
            ++ textName
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral codeLen)
            ++ putU64LEc 288
            ++ putU64LEc (fromIntegral codeLen)
            ++ putU32LEc 7
            ++ putU32LEc 5
            ++ putU32LEc 1
            ++ putU32LEc 0
            ++ sectName
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral codeLen)
            ++ putU32LEc 288
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU32LEc 0
        )
    textName = [0x5F, 0x5F, 0x54, 0x45, 0x58, 0x54, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    sectName =
      [0x5F, 0x5F, 0x74, 0x65, 0x78, 0x74, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
        ++ [0x5F, 0x5F, 0x54, 0x45, 0x58, 0x54, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    symCmd = symtabCommand (fromIntegral symOff) (fromIntegral strOff) img
    dysCmd = dysymtabCommand img

-- ------------------------------------------------------------ ELF object

alignUp :: Int -> Int -> Int
alignUp off align = ((off + align - 1) `div` align) * align

-- | Assemble a minimal @ET_REL@ file embedding the lane @.debug_line@,
-- @.debug_aranges@, @.dynsym@, @.dynstr@, and @.gnu.hash@ sections, so
-- @llvm-readobj@ and @llvm-dwarfdump@ accept the emitted sections cleanly.
emitElfObject :: B.ByteString -> B.ByteString -> B.ByteString -> DynImage -> B.ByteString
emitElfObject code line ar dimg =
  B.concat [ehdr, shdrs, textPad, code, line, ar, dynPad, diDynsym dimg, diDynstr dimg, gnuPad, diGnuHash dimg, shstr]
  where
    blobs =
      [ (code, 16)
      , (line, 1)
      , (ar, 1)
      , (diDynsym dimg, 8)
      , (diDynstr dimg, 1)
      , (diGnuHash dimg, 8)
      , (shstr, 1)
      ]
    shstr =
      B.concat
        ( B.singleton 0
            : map (`B.append` B.singleton 0) [textN, lineN, arangesN, dynsymN, dynstrN, gnuhashN, shstrtabN]
        )
    textN = B.pack [0x2E, 0x74, 0x65, 0x78, 0x74]
    lineN = B.pack [0x2E, 0x64, 0x65, 0x62, 0x75, 0x67, 0x5F, 0x6C, 0x69, 0x6E, 0x65]
    arangesN = B.pack [0x2E, 0x64, 0x65, 0x62, 0x75, 0x67, 0x5F, 0x61, 0x72, 0x61, 0x6E, 0x67, 0x65, 0x73]
    dynsymN = B.pack [0x2E, 0x64, 0x79, 0x6E, 0x73, 0x79, 0x6D]
    dynstrN = B.pack [0x2E, 0x64, 0x79, 0x6E, 0x73, 0x74, 0x72]
    gnuhashN = B.pack [0x2E, 0x67, 0x6E, 0x75, 0x2E, 0x68, 0x61, 0x73, 0x68]
    shstrtabN = B.pack [0x2E, 0x73, 0x68, 0x73, 0x74, 0x72, 0x74, 0x61, 0x62]
    shoff = 64
    base = shoff + 8 * 64
    offsets = placeBlobs blobs base
    textOff = indexOff offsets 0
    lineOff = indexOff offsets 1
    arangesOff = indexOff offsets 2
    dynsymOff = indexOff offsets 3
    dynstrOff = indexOff offsets 4
    gnuhashOff = indexOff offsets 5
    shstrOff = indexOff offsets 6
    textPad = B.pack (replicate (textOff - base) 0)
    dynPad = B.pack (replicate (dynsymOff - (lineOff + B.length line + B.length ar)) 0)
    gnuPad = B.pack (replicate (gnuhashOff - (dynstrOff + B.length (diDynstr dimg))) 0)
    nameOff :: B.ByteString -> Int
    nameOff n = lookupName n [(textN, 1), (lineN, 7), (arangesN, 19), (dynsymN, 34), (dynstrN, 42), (gnuhashN, 50), (shstrtabN, 60)]
    lookupName :: B.ByteString -> [(B.ByteString, Int)] -> Int
    lookupName want rest =
      case rest of
        [] -> 0
        ((n, off) : more) ->
          if n == want
            then off
            else lookupName want more
    indexOff :: [Int] -> Int -> Int
    indexOff offs i = goIdx offs i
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
          let aligned = alignUp off align
           in aligned : placeBlobs more (aligned + B.length blob)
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
        , section (nameOff textN) 1 6 textOff (B.length code) 0 0 16 0
        , section (nameOff lineN) 1 0 lineOff (B.length line) 0 0 1 0
        , section (nameOff arangesN) 1 0 arangesOff (B.length ar) 0 0 1 0
        , section (nameOff dynsymN) 11 0 dynsymOff (B.length (diDynsym dimg)) 5 1 8 24
        , section (nameOff dynstrN) 3 0 dynstrOff (B.length (diDynstr dimg)) 0 0 1 0
        , section (nameOff gnuhashN) 0x6FFFFFF6 0 gnuhashOff (B.length (diGnuHash dimg)) 4 0 8 0
        , section (nameOff shstrtabN) 3 0 shstrOff (B.length shstr) 0 0 1 0
        ]
    section :: Int -> Word32 -> Word64 -> Int -> Int -> Word32 -> Word32 -> Word64 -> Word64 -> B.ByteString
    section name typ flags off size link info align entsize =
      B.pack
        ( putU32LEc (fromIntegral name)
            ++ putU32LEc typ
            ++ putU64LEc flags
            ++ putU64LEc 0
            ++ putU64LEc (fromIntegral off)
            ++ putU64LEc (fromIntegral size)
            ++ putU32LEc link
            ++ putU32LEc info
            ++ putU64LEc align
            ++ putU64LEc entsize
        )

-- ------------------------------------------------------------ COFF object

-- | Assemble a minimal AMD64 @.obj@ file carrying the lane @.idata@
-- and @CODEVIEW@ debug directory, so @llvm-readobj@ accepts the emitted
-- tables cleanly. Import RVAs are the section file offsets, per the
-- relocatable-object convention.
emitCoffObject :: Either String B.ByteString
emitCoffObject = do
  let codeLen = B.length codeStub
      textOff = 140
      idataOff = textOff + codeLen
  idata <- emitIdata (fromIntegral idataOff) [dllKernel, dllMsvcrt]
  let debugOff = idataOff + B.length idata
      debugRva = fromIntegral (debugOff + 28)
  (dirB, rawB) <- emitCodeView pdbName codeStub debugRva (fromIntegral (debugOff + 28))
  _ <- auditIdata idata (fromIntegral idataOff)
  _ <- auditDebugDir dirB rawB [(fromIntegral debugOff, fromIntegral (debugOff + 28 + B.length rawB))] codeStub
  let debugBlob = dirB `B.append` rawB
      nsecs = 3
      secText = coffSection textName (fromIntegral codeLen) (fromIntegral textOff) (fromIntegral codeLen) (fromIntegral textOff) 0x60000020
      secIdata = coffSection idataName (fromIntegral (B.length idata)) (fromIntegral idataOff) (fromIntegral (B.length idata)) (fromIntegral idataOff) 0x40000040
      secDebug = coffSection debugName (fromIntegral (B.length debugBlob)) (fromIntegral debugOff) (fromIntegral (B.length debugBlob)) (fromIntegral debugOff) 0x40000040
      header =
        B.pack
          ( putU16LEc 0x8664
              ++ putU16LEc nsecs
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU32LEc 0
              ++ putU16LEc 0
              ++ putU16LEc 0
          )
  Right (B.concat [header, secText, secIdata, secDebug, codeStub, idata, debugBlob])
  where
    textName = [0x2E, 0x74, 0x65, 0x78, 0x74, 0, 0, 0]
    idataName = [0x2E, 0x69, 0x64, 0x61, 0x74, 0x61, 0, 0]
    debugName = [0x2E, 0x64, 0x65, 0x62, 0x75, 0x67, 0, 0]
    coffSection name vsize vaddr rawsize rawptr chars =
      B.pack
        ( name
            ++ putU32LEc vsize
            ++ putU32LEc vaddr
            ++ putU32LEc rawsize
            ++ putU32LEc rawptr
            ++ putU32LEc 0
            ++ putU32LEc 0
            ++ putU16LEc 0
            ++ putU16LEc 0
            ++ putU32LEc chars
        )

-- ------------------------------------------------------------ external oracles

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
unitExternal ref machPath elfPath coffPath = do
  -- Mach-O oracles run on this host: @nm@ lists the extdef and
  -- undefined symbols, @otool@ renders the symbol load commands.
  runToolContains ref "nm" "nm" ["-a", machPath] ["hs_entry", "_malloc"]
  runToolContains ref "otool" "otool" ["-l", machPath] ["LC_SYMTAB", "LC_DYSYMTAB"]
  -- LLVM oracles run wherever the toolchain is installed; @codesign@
  -- stays out because these test objects are unsigned by design (ad-hoc
  -- signing belongs to the codesign lane).
  runToolContains ref "llvm-readobj-elf" "llvm-readobj" ["--sections", elfPath] ["Name: .debug_line", "Name: .gnu.hash"]
  runToolContains ref "llvm-dwarfdump" "llvm-dwarfdump" ["--debug-line", elfPath] ["debug_line"]
  runToolContains ref "llvm-readobj-imports" "llvm-readobj" ["--coff-imports", coffPath] ["KERNEL32"]
  runToolContains ref "llvm-readobj-debug" "llvm-readobj" ["--coff-debug-directory", coffPath] ["CodeView"]

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  line <- unitLine ref
  ar <- unitAranges ref
  img <- unitSymtab ref
  dimg <- unitDyn ref
  (dirB, rawB, idata, delay) <- unitPE ref
  unitNegative ref line ar img dimg dirB rawB idata delay
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/debug-line.bin") line
      B.writeFile (dir ++ "/debug-aranges.bin") ar
      B.writeFile (dir ++ "/symtab.bin") (siSymtab img)
      B.writeFile (dir ++ "/strtab.bin") (siStrtab img)
      B.writeFile (dir ++ "/dynsym.bin") (diDynsym dimg)
      B.writeFile (dir ++ "/dynstr.bin") (diDynstr dimg)
      B.writeFile (dir ++ "/gnuhash.bin") (diGnuHash dimg)
      B.writeFile (dir ++ "/codeview-dir.bin") dirB
      B.writeFile (dir ++ "/codeview-raw.bin") rawB
      B.writeFile (dir ++ "/idata.bin") idata
      B.writeFile (dir ++ "/delay.bin") delay
      -- The object files embed the audited sections, so the external
      -- oracles re-verify exactly what the lane audits prove.
      let mach = emitMachOObject codeStub img
      B.writeFile (dir ++ "/sample-macho.o") mach
      B.writeFile (dir ++ "/sample-elf.o") (emitElfObject (B.singleton 0xC3) line ar dimg)
      coff <- case emitCoffObject of
        Right obj -> return obj
        Left errMsg -> do
          hPutStrLn stderr ("FAIL: coff-object: " ++ errMsg)
          bump ref False
          return B.empty
      B.writeFile (dir ++ "/sample-coff.obj") coff
      unitExternal ref (dir ++ "/sample-macho.o") (dir ++ "/sample-elf.o") (dir ++ "/sample-coff.obj")
      ok ref "ext-samples-present" (B.length line > 32 && B.length mach > 288 && B.length idata > 40)

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_first : _second : _rest) -> do
      hPutStrLn stderr "usage: image-writer-dwarf-debug-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-DWARF-DEBUG: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure


