-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgAbiOps': exact NEON shuffle and
-- widening-multiply goldens, Darwin versus ELF64 variadic packing, the
-- 32-byte @va_list@ layout, simulated shuffle execution, Mach-O\/ELF64
-- header classification, and fail-closed refusal vectors, plus a
-- canonical word blob container with @VERIFY-OK@\/@VERIFY-REJECT@ file
-- verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- See Note [AArch64 NCG Slice 5 ABI split] in AArch64NcgAbiOps.
-- See Note [AArch64 NCG Slice 5 NEON permutes] in AArch64NcgAbiOps.
-- See Note [AArch64 NCG Slice 5 object headers] in AArch64NcgAbiOps.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgAbiOps
import Data.Bits ((.&.))
import Data.Either (isLeft)
import Data.Word (Word8, Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p + 1, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = do
  if isLeft r
    then return (bump ref True)
    else do
      hPutStrLn stderr ("FAIL (expected failure): " ++ name)
      return (bump ref False)

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r =
  case r of
    Right a -> return (bump ref True, a)
    Left e -> do
      hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
      exitFailure

-- ------------------------------------------------------------ fixtures

-- | Canonical NEON words: four @TBL@ lengths, @ZIP1@, @UZP1@, three @EXT@
-- indices, and the six widening multiplies.
goodWords :: Either String [Word32]
goodWords = do
  t1 <- encTbl W128 0 1 2 0
  t2 <- encTbl W128 0 1 3 1
  t3 <- encTbl W128 0 1 4 2
  t4 <- encTbl W128 0 1 5 3
  z1 <- encZip1 W128 0 1 2
  u1 <- encUzp1 W128 0 1 2
  e3 <- encExt W128 0 1 2 3
  e0 <- encExt W128 0 1 2 0
  e15 <- encExt W128 0 1 2 15
  um8 <- encUmull WidenB 0 1 2
  sm8 <- encSmull WidenB 3 4 5
  um4 <- encUmull WidenH 6 7 8
  sm4 <- encSmull WidenH 9 10 11
  um2 <- encUmull WidenS 12 13 14
  sm2 <- encSmull WidenS 15 16 17
  Right [t1, t2, t3, t4, z1, u1, e3, e0, e15, um8, sm8, um4, sm4, um2, sm2]

-- | Canonical 16-byte test vectors.
vecA :: [Word8]
vecA = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]

vecB :: [Word8]
vecB = [16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31]

-- | Minimal 64-bit little-endian Mach-O header prefix.
machoHdr :: B.ByteString
machoHdr = B.pack [0xCF, 0xFA, 0xED, 0xFE, 0x0C, 0x00]

-- | Minimal ELF64 little-endian header prefix.
elfHdr :: B.ByteString
elfHdr = B.pack [0x7F, 0x45, 0x4C, 0x46, 0x02, 0x01]

-- | ELF32 little-endian header prefix (refused: not 64-bit).
elf32Hdr :: B.ByteString
elf32Hdr = B.pack [0x7F, 0x45, 0x4C, 0x46, 0x01, 0x01]

-- | ELF64 big-endian header prefix (refused: not little-endian).
elfBeHdr :: B.ByteString
elfBeHdr = B.pack [0x7F, 0x45, 0x4C, 0x46, 0x02, 0x02]

-- | Unknown-magic header prefix (refused).
badHdr :: B.ByteString
badHdr = B.pack [0x00, 0x01, 0x02, 0x03, 0x04, 0x05]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, re-derived from the ARM ARM field layout
  -- and pinned against the Apple toolchain disassembly.
  (ref1, wT1) <- expectRight ref0 "reg-tbl-1" (encTbl W128 0 1 2 0)
  ref2 <- ok ref1 "reg-tbl-1-word" (wT1 == 0x4E020020)
  (ref3, wT2) <- expectRight ref2 "reg-tbl-2" (encTbl W128 0 1 3 1)
  ref4 <- ok ref3 "reg-tbl-2-word" (wT2 == 0x4E032020)
  (ref5, wT3) <- expectRight ref4 "reg-tbl-3" (encTbl W128 0 1 4 2)
  ref6 <- ok ref5 "reg-tbl-3-word" (wT3 == 0x4E044020)
  (ref7, wT4) <- expectRight ref6 "reg-tbl-4" (encTbl W128 0 1 5 3)
  ref8 <- ok ref7 "reg-tbl-4-word" (wT4 == 0x4E056020)
  (ref9, wZ1) <- expectRight ref8 "reg-zip1" (encZip1 W128 0 1 2)
  ref10 <- ok ref9 "reg-zip1-word" (wZ1 == 0x4E023820)
  (ref11, wU1) <- expectRight ref10 "reg-uzp1" (encUzp1 W128 0 1 2)
  ref12 <- ok ref11 "reg-uzp1-word" (wU1 == 0x4E021820)
  (ref13, wE3) <- expectRight ref12 "reg-ext-3" (encExt W128 0 1 2 3)
  ref14 <- ok ref13 "reg-ext-3-word" (wE3 == 0x6E021820)
  (ref15, wE0) <- expectRight ref14 "reg-ext-0" (encExt W128 0 1 2 0)
  ref16 <- ok ref15 "reg-ext-0-word" (wE0 == 0x6E020020)
  (ref17, wE15) <- expectRight ref16 "reg-ext-15" (encExt W128 0 1 2 15)
  ref18 <- ok ref17 "reg-ext-15-word" (wE15 == 0x6E027820)
  (ref19, wUm8) <- expectRight ref18 "reg-umull-8h" (encUmull WidenB 0 1 2)
  ref20 <- ok ref19 "reg-umull-8h-word" (wUm8 == 0x2E22C020)
  (ref21, wSm8) <- expectRight ref20 "reg-smull-8h" (encSmull WidenB 3 4 5)
  ref22 <- ok ref21 "reg-smull-8h-word" (wSm8 == 0x0E25C083)
  (ref23, wUm4) <- expectRight ref22 "reg-umull-4s" (encUmull WidenH 6 7 8)
  ref24 <- ok ref23 "reg-umull-4s-word" (wUm4 == 0x2E68C0E6)
  (ref25, wSm4) <- expectRight ref24 "reg-smull-4s" (encSmull WidenH 9 10 11)
  ref26 <- ok ref25 "reg-smull-4s-word" (wSm4 == 0x0E6BC149)
  (ref27, wUm2) <- expectRight ref26 "reg-umull-2d" (encUmull WidenS 12 13 14)
  ref28 <- ok ref27 "reg-umull-2d-word" (wUm2 == 0x2EAEC1AC)
  (ref29, wSm2) <- expectRight ref28 "reg-smull-2d" (encSmull WidenS 15 16 17)
  ref30 <- ok ref29 "reg-smull-2d-word" (wSm2 == 0x0EB1C20F)
  ref31 <- ok ref30 "reg-macho-magic" (machoMagic64 == 0xFEEDFACF)
  ref32 <- ok ref31 "reg-elf-magic" (elfMagic == B.pack [0x7F, 0x45, 0x4C, 0x46])
  ref33 <- ok ref32 "reg-va-bytes" (vaListBytes == 32)
  ref34 <- ok ref33 "reg-va-offs" (vaFieldOff VaStack == 0 && vaFieldOff VaGrTop == 8 && vaFieldOff VaVrTop == 16 && vaFieldOff VaGrOffs == 24 && vaFieldOff VaVrOffs == 28)
  ref35 <- ok ref34 "reg-va-sizes" (vaFieldSize VaStack == 8 && vaFieldSize VaGrTop == 8 && vaFieldSize VaVrTop == 8 && vaFieldSize VaGrOffs == 4 && vaFieldSize VaVrOffs == 4)
  ref36 <- ok ref35 "reg-profiles" (profileName AbiDarwin == "darwin" && profileName AbiElf64 == "elf64")
  ref37 <- ok ref36 "reg-platreg" (platReg == 18)
  -- Positive (+): valid boundary inputs and differential links.
  (ref38, wTblHi) <- expectRight ref37 "pos-tbl-hi" (encTbl W128 30 31 29 3)
  ref39 <- ok ref38 "pos-tbl-hi-word" (wTblHi == 0x4E1D63FE)
  (ref40, wZipHi) <- expectRight ref39 "pos-zip1-hi" (encZip1 W128 31 30 29)
  ref41 <- ok ref40 "pos-zip1-hi-word" (wZipHi == 0x4E1D3BDF)
  (ref42, wExtHi) <- expectRight ref41 "pos-ext-hi" (encExt W128 31 30 29 15)
  ref43 <- ok ref42 "pos-ext-hi-word" (wExtHi == 0x6E1D7BDF)
  (ref44, wUmHi) <- expectRight ref43 "pos-umull-hi" (encUmull WidenS 30 31 29)
  ref45 <- ok ref44 "pos-umull-hi-word" (wUmHi == 0x2EBDC3FE)
  ref46 <- ok ref45 "pos-darwin-pack" (darwinSlotBytes 1 == Right 1 && darwinSlotBytes 2 == Right 2 && darwinSlotBytes 4 == Right 4 && darwinSlotBytes 8 == Right 8)
  ref47 <- ok ref46 "pos-elf-slots" (elfSlotBytes 1 == Right 8 && elfSlotBytes 2 == Right 8 && elfSlotBytes 4 == Right 8 && elfSlotBytes 8 == Right 8)
  ref48 <- ok ref47 "pos-darwin-off" (checkStackOffset AbiDarwin 4 4 == Right 4 && checkStackOffset AbiDarwin 6 2 == Right 6)
  ref49 <- ok ref48 "pos-elf-off" (checkStackOffset AbiElf64 0 1 == Right 0 && checkStackOffset AbiElf64 8 4 == Right 8)
  (ref50, laidD) <- expectRight ref49 "pos-darwin-layout" (layoutVariadicArea AbiDarwin [1, 1, 2, 4])
  ref51 <- ok ref50 "pos-darwin-layout-words" (laidD == [(0, 1), (1, 1), (2, 2), (4, 4)])
  (ref52, laidE) <- expectRight ref51 "pos-elf-layout" (layoutVariadicArea AbiElf64 [1, 1, 2, 4])
  ref53 <- ok ref52 "pos-elf-layout-words" (laidE == [(0, 1), (8, 1), (16, 2), (24, 4)])
  (ref54, bytesD) <- expectRight ref53 "pos-darwin-bytes" (variadicAreaBytes AbiDarwin [1, 1, 2, 4])
  ref55 <- ok ref54 "pos-darwin-bytes-total" (bytesD == 8)
  (ref56, bytesE) <- expectRight ref55 "pos-elf-bytes" (variadicAreaBytes AbiElf64 [1, 1, 2, 4])
  ref57 <- ok ref56 "pos-elf-bytes-total" (bytesE == 32)
  ref58 <- ok ref57 "pos-x18-elf" (checkX18Use AbiElf64 18 == Right 18)
  ref59 <- ok ref58 "pos-x18-darwin-other" (checkX18Use AbiDarwin 17 == Right 17 && checkX18Use AbiDarwin 19 == Right 19)
  ref60 <- ok ref59 "pos-va-size" (checkVaListSize 32 == Right 32)
  ref61 <- ok ref60 "pos-mull-bit30-clear" ((wUm8 .&. 0x40000000) == 0 && (wSm8 .&. 0x40000000) == 0 && (wUm4 .&. 0x40000000) == 0 && (wSm4 .&. 0x40000000) == 0 && (wUm2 .&. 0x40000000) == 0 && (wSm2 .&. 0x40000000) == 0)
  ref62 <- ok ref61 "pos-widen-esz" (widenSrcEsz WidenB == 0 && widenSrcEsz WidenH == 1 && widenSrcEsz WidenS == 2)
  (ref63, simZ) <- expectRight ref62 "pos-sim-zip1" (simZip1 vecA vecB)
  ref64 <- ok ref63 "pos-sim-zip1-words" (simZ == [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23])
  (ref65, simU) <- expectRight ref64 "pos-sim-uzp1" (simUzp1 vecA vecB)
  ref66 <- ok ref65 "pos-sim-uzp1-words" (simU == [0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 28, 30])
  (ref67, simE) <- expectRight ref66 "pos-sim-ext" (simExt vecA vecB 3)
  ref68 <- ok ref67 "pos-sim-ext-words" (simE == [3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18])
  (ref69, simT) <- expectRight ref68 "pos-sim-tbl" (simTbl [vecA] [0, 1, 15, 16, 255, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 2])
  ref70 <- ok ref69 "pos-sim-tbl-words" (simT == [0, 1, 15, 0, 0, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 2])
  (ref71, simM) <- expectRight ref70 "pos-sim-umull" (simWidenMul False [255, 2] [255, 3])
  ref72 <- ok ref71 "pos-sim-umull-words" (simM == [65025, 6])
  (ref73, simS) <- expectRight ref72 "pos-sim-smull" (simWidenMul True [-1, 2] [2, -3])
  ref74 <- ok ref73 "pos-sim-smull-words" (simS == [-2, -6])
  ref75 <- ok ref74 "pos-hdr-macho" (classifyHeader machoHdr == Right ObjMachO)
  ref76 <- ok ref75 "pos-hdr-elf" (classifyHeader elfHdr == Right ObjElf64)
  (ref77, gw) <- expectRight ref76 "pos-good-words" goodWords
  ref78 <- ok ref77 "pos-blob-roundtrip" (verifyAbiBlob (encodeAbiBlob gw) == Right gw)
  ref79 <- ok ref78 "pos-blob-deterministic" (encodeAbiBlob gw == encodeAbiBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref80 <- okFails ref79 "neg-x18-darwin" (checkX18Use AbiDarwin 18)
  ref81 <- okFails ref80 "neg-elf-unaligned" (checkStackOffset AbiElf64 4 4)
  ref82 <- okFails ref81 "neg-elf-unaligned-1" (checkStackOffset AbiElf64 1 1)
  ref83 <- okFails ref82 "neg-darwin-badsize" (darwinSlotBytes 3)
  ref84 <- okFails ref83 "neg-elf-badsize" (elfSlotBytes 16)
  ref85 <- okFails ref84 "neg-offset-negative" (checkStackOffset AbiDarwin (-8) 8)
  ref86 <- okFails ref85 "neg-packed-darwin-under-elf" (checkStackOffset AbiElf64 4 1)
  ref87 <- okFails ref86 "neg-ext-16" (encExt W128 0 1 2 16)
  ref88 <- okFails ref87 "neg-ext-neg" (encExt W128 0 1 2 (-1))
  ref89 <- okFails ref88 "neg-tbl-len-4" (encTbl W128 0 1 2 4)
  ref90 <- okFails ref89 "neg-tbl-len-neg" (encTbl W128 0 1 2 (-1))
  ref91 <- okFails ref90 "neg-tbl-64" (encTbl W64 0 1 2 0)
  ref92 <- okFails ref91 "neg-zip1-64" (encZip1 W64 0 1 2)
  ref93 <- okFails ref92 "neg-uzp1-64" (encUzp1 W64 0 1 2)
  ref94 <- okFails ref93 "neg-ext-64" (encExt W64 0 1 2 3)
  ref95 <- okFails ref94 "neg-vecreg-32" (encZip1 W128 32 1 2)
  ref96 <- okFails ref95 "neg-sim-vec-short" (simZip1 [0, 1] vecB)
  ref97 <- okFails ref96 "neg-sim-tbl-5regs" (simTbl [vecA, vecA, vecA, vecA, vecA] vecA)
  ref98 <- okFails ref97 "neg-sim-tbl-0regs" (simTbl [] vecA)
  ref99 <- okFails ref98 "neg-sim-ext-16" (simExt vecA vecB 16)
  ref100 <- okFails ref99 "neg-sim-lane-range" (simWidenMul False [256] [1])
  ref101 <- okFails ref100 "neg-sim-lane-signed" (simWidenMul True [128] [1])
  ref102 <- okFails ref101 "neg-sim-lane-count" (simWidenMul False [1, 2] [1])
  ref103 <- okFails ref102 "neg-sim-lane-empty" (simWidenMul False [] [])
  ref104 <- okFails ref103 "neg-va-size" (checkVaListSize 24)
  ref105 <- okFails ref104 "neg-hdr-truncated" (classifyHeader (B.take 3 machoHdr))
  ref106 <- okFails ref105 "neg-hdr-badmagic" (classifyHeader badHdr)
  ref107 <- okFails ref106 "neg-hdr-elf32" (classifyHeader elf32Hdr)
  ref108 <- okFails ref107 "neg-hdr-elfbe" (classifyHeader elfBeHdr)
  ref109 <- okFails ref108 "neg-blob-truncated" (verifyAbiBlob (B.take 10 (encodeAbiBlob gw)))
  ref110 <- okFails ref109 "neg-blob-magic" (verifyAbiBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref111 <- okFails ref110 "neg-blob-trailing" (verifyAbiBlob (B.snoc (encodeAbiBlob gw) 0))
  let (passed, failed) = ref111
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeAbiBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyAbiBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice5Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice5Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
