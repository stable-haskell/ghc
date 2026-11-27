-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgReloc': exact encoder goldens, valid
-- boundary inputs, and fail-closed refusal vectors, plus a canonical word
-- blob container with @VERIFY-OK@\/@VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way, mirroring the unwinding checks).
--
-- See Note [AArch64 NCG reloc parity] in AArch64NcgReloc.
module Main (main) where

import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import AArch64NcgReloc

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

-- ------------------------------------------------------------ canonical words

goodPlace :: Word64
goodPlace = 0x100000000

goodTarget :: Word64
goodTarget = 0x100002040

goodWords :: Either String [Word32]
goodWords = do
  wBl <- encBranch True 0
  wB <- encBranch False (-8)
  wAdrp <- encAdrp 0 goodPlace goodTarget
  wAdd <- encAddImm 0 0 0x040
  wLdr <- encLdrU64 1 2 8
  wStr <- encStrU64 3 31 16
  wMovz <- encMovz 4 0x1234 0
  wRet <- encRet 30
  wBlr <- encBlr 9
  Right [wBl, wB, wAdrp, wAdd, wLdr, wStr, wMovz, encNop, wRet, wBlr]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, independently re-derived from the ARM ARM
  -- field layout (opcode base OR shifted offset field).
  (ref1, wBl0) <- expectRight ref0 "reg-bl-zero" (encBranch True 0)
  ref2 <- ok ref1 "reg-bl-zero-word" (wBl0 == 0x94000000)
  (ref3, wBm8) <- expectRight ref2 "reg-b-neg8" (encBranch False (-8))
  ref4 <- ok ref3 "reg-b-neg8-word" (wBm8 == 0x17FFFFFE)
  (ref5, wBp4) <- expectRight ref4 "reg-b-plus4" (encBranch False 4)
  ref6 <- ok ref5 "reg-b-plus4-word" (wBp4 == 0x14000001)
  (ref7, wAdrp1) <- expectRight ref6 "reg-adrp-pd1" (encAdrp 1 0x100000000 0x100001000)
  ref8 <- ok ref7 "reg-adrp-pd1-word" (wAdrp1 == 0xB0000001)
  (ref9, wAdr0) <- expectRight ref8 "reg-adr-zero" (encAdr 0 0)
  ref10 <- ok ref9 "reg-adr-zero-word" (wAdr0 == 0x10000000)
  (ref11, wAdd) <- expectRight ref10 "reg-add-imm" (encAddImm 0 0 0x123)
  ref12 <- ok ref11 "reg-add-imm-word" (wAdd == 0x91048C00)
  (ref13, wLdr) <- expectRight ref12 "reg-ldr" (encLdrU64 0 1 8)
  ref14 <- ok ref13 "reg-ldr-word" (wLdr == 0xF9400420)
  (ref15, wStr) <- expectRight ref14 "reg-str-sp" (encStrU64 2 31 16)
  ref16 <- ok ref15 "reg-str-sp-word" (wStr == 0xF9000BE2)
  (ref17, wMovz) <- expectRight ref16 "reg-movz" (encMovz 0 0x1234 0)
  ref18 <- ok ref17 "reg-movz-word" (wMovz == 0xD2824680)
  ref19 <- ok ref18 "reg-nop-word" (encNop == 0xD503201F)
  (ref20, wRet) <- expectRight ref19 "reg-ret" (encRet 30)
  ref21 <- ok ref20 "reg-ret-word" (wRet == 0xD65F03C0)
  (ref22, wBlr) <- expectRight ref21 "reg-blr" (encBlr 9)
  ref23 <- ok ref22 "reg-blr-word" (wBlr == 0xD63F0120)
  -- Positive (+): valid boundary inputs.
  (ref24, wBmax) <- expectRight ref23 "pos-branch-max" (encBranch True 134217724)
  ref25 <- ok ref24 "pos-branch-max-word" (wBmax == 0x95FFFFFF)
  (ref26, wBmin) <- expectRight ref25 "pos-branch-min" (encBranch False (-134217728))
  ref27 <- ok ref26 "pos-branch-min-word" (wBmin == 0x16000000)
  (ref28, wPmax) <- expectRight ref27 "pos-page-max" (encAdrp 0 0 (1048575 * 4096 + 0xABC))
  ref29 <- ok ref28 "pos-page-max-shape" (wPmax /= 0)
  (ref30, wPmin) <- expectRight ref29 "pos-page-min" (encAdrp 0 (1048576 * 4096) 0)
  ref31 <- ok ref30 "pos-page-min-shape" (wPmin /= 0)
  ref32 <- ok ref31 "pos-aapcs-x0" (regClass 0 == ClsArg)
  ref33 <- ok ref32 "pos-aapcs-x7" (regClass 7 == ClsArg)
  ref34 <- ok ref33 "pos-aapcs-x8" (regClass 8 == ClsIndirectResult)
  ref35 <- ok ref34 "pos-aapcs-x15" (regClass 15 == ClsTemp)
  ref36 <- ok ref35 "pos-aapcs-x16" (regClass 16 == ClsIP)
  ref37 <- ok ref36 "pos-aapcs-x18" (regClass 18 == ClsPlatform)
  ref38 <- ok ref37 "pos-aapcs-x19" (regClass 19 == ClsCalleeSaved)
  ref39 <- ok ref38 "pos-aapcs-x28" (regClass 28 == ClsCalleeSaved)
  ref40 <- ok ref39 "pos-aapcs-x29" (regClass 29 == ClsFramePointer)
  ref41 <- ok ref40 "pos-aapcs-x30" (regClass 30 == ClsLinkRegister)
  ref42 <- ok ref41 "pos-aapcs-x31" (regClass 31 == ClsSpOrZr)
  ref43 <- ok ref42 "pos-isarg" (isArgReg 7 && not (isArgReg 8))
  ref44 <- ok ref43 "pos-calleesaved" (isCalleeSaved 19 && not (isCalleeSaved 18))
  ref45 <- ok ref44 "pos-sp-align" (spAlignmentBytes == 16)
  ref46 <- ok ref45 "pos-macho-numbers" (machoRelocNumber RelBranch26 == 2 && machoRelocNumber RelPage21 == 3 && machoRelocNumber RelPageOff12Add == 4 && machoRelocNumber RelGotLoadPage21 == 5 && machoRelocNumber RelPageOff12Ldr == 4)
  ref47 <- ok ref46 "pos-macho-got-numbers" (machoRelocNumber RelGotLoadPage21 == arm64RelocGotLoadPage21 && arm64RelocGotLoadPageOff12 == 6 && arm64RelocPointerToGot == 7 && arm64RelocUnsigned == 0 && arm64RelocSubtractor == 1)
  ref48 <- ok ref47 "pos-elf-numbers" (elfRelocNumber RelBranch26 == 283 && elfRelocNumber RelPage21 == 275 && elfRelocNumber RelPageOff12Add == 277 && elfRelocNumber RelPageOff12Ldr == 285 && rAarch64Jump26 == 282 && rAarch64Call26 == 283 && rAarch64AdrPrelLo21 == 274 && rAarch64AdrPrelPgHi21 == 275)
  (ref49, pairAdrp) <- expectRight ref48 "pos-pair-adrp" (encAdrp 0 goodPlace goodTarget)
  (ref50, pairAdd) <- expectRight ref49 "pos-pair-add" (encAddImm 0 0 0x040)
  ref51 <- ok ref50 "pos-pair-adrp-add" (verifyAdrpAddPair goodPlace goodTarget pairAdrp pairAdd == Right ())
  (ref52a, pairLdr) <- expectRight ref51 "pos-pair-ldr" (encLdrU64 1 2 64)
  ref52 <- ok ref52a "pos-pair-adrp-ldr" (verifyAdrpLdrPair goodPlace goodTarget pairAdrp pairLdr == Right ())
  (ref53, gw) <- expectRight ref52 "pos-good-words" goodWords
  ref54 <- ok ref53 "pos-blob-roundtrip" (verifyBlob (encodeBlob gw) == Right gw)
  ref55 <- ok ref54 "pos-blob-deterministic" (encodeBlob gw == encodeBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref56 <- okFails ref55 "neg-branch-overflow" (encBranch True 134217728)
  ref57 <- okFails ref56 "neg-branch-misaligned" (encBranch True 2)
  ref58 <- okFails ref57 "neg-branch-min-overflow" (encBranch False (-134217732))
  ref59 <- okFails ref58 "neg-page-overflow" (encAdrp 0 0 0x1000000000)
  ref60 <- okFails ref59 "neg-ldr-unaligned" (encLdrU64 0 1 4)
  ref61 <- okFails ref60 "neg-str-unaligned" (encStrU64 0 1 12)
  ref62 <- okFails ref61 "neg-ldr-range" (encLdrU64 0 1 32768)
  ref63 <- okFails ref62 "neg-movz-xzr" (encMovz 31 0 0)
  ref64 <- okFails ref63 "neg-ret-xzr" (encRet 31)
  ref65 <- okFails ref64 "neg-blr-sp" (encBlr 31)
  ref66 <- okFails ref65 "neg-ldr-xzr-dest" (encLdrU64 31 0 0)
  ref67 <- okFails ref66 "neg-cond-overflow" (checkCondBranch19Range 1048576)
  ref68 <- okFails ref67 "neg-adr-overflow" (checkAdr21Range 1048576)
  ref69 <- okFails ref68 "neg-pageoff-ldr" (checkPageOff12Ldr 5)
  ref70 <- okFails ref69 "neg-pair-add-mismatch" (verifyAdrpAddPair goodPlace goodTarget pairAdrp wLdr)
  ref70b <- okFails ref70 "neg-pair-ldr-add-word" (verifyAdrpLdrPair goodPlace goodTarget pairAdrp pairAdd)
  ref71 <- okFails ref70b "neg-blob-truncated" (verifyBlob (B.take 10 (encodeBlob gw)))
  ref72 <- okFails ref71 "neg-blob-magic" (verifyBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref73 <- okFails ref72 "neg-blob-trailing" (verifyBlob (B.snoc (encodeBlob gw) 0))
  let (passed, failed) = ref73
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgAbiCheck [--dump-good PATH | PATH]"
  exitFailure

isDumpGood :: [String] -> Bool
isDumpGood args = take 1 args == ["--dump-good"] && length args == 2

dumpPath :: [String] -> String
dumpPath args = concat (drop 1 args)

isSingle :: [String] -> Bool
isSingle args = length args == 1

singlePath :: [String] -> String
singlePath args = concat args

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgAbiCheck [--dump-good PATH | PATH]"
        else
          if isDumpGood args
            then doDump (dumpPath args)
            else
              if isSingle args
                then doVerify (singlePath args)
                else usageFail
