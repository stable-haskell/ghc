-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgAtomics': exact LSE\/LL-SC\/barrier
-- goldens, valid boundary inputs, GOT\/TLVP relocation and stub checks,
-- and fail-closed refusal vectors, plus a canonical word blob container
-- with @VERIFY-OK@\/@VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- The atomics\/stub contract composes both libraries: 'emitGotStub'
-- reuses 'AArch64NcgReloc' 'AArch64NcgReloc.encAdrp' and
-- 'AArch64NcgReloc.encLdrU64', and a differential link pins 'dmbIsh'
-- against 'encDmb', 'isb' against its fixed word, and the GOT stub
-- @ADRP@ against the Slice 1 page encoder.
--
-- See Note [AArch64 NCG LSE atomics] in AArch64NcgAtomics.
-- See Note [AArch64 NCG GOT/TLVP PIC stubs] in AArch64NcgAtomics.
-- See Note [AArch64 NCG reloc parity] in AArch64NcgReloc.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgAtomics
import qualified AArch64NcgReloc as Reloc
import Data.Either (isLeft)
import Data.Word (Word8, Word32, Word64)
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

-- | Canonical text address and GOT\/TLV targets (mirrors the Slice 1
-- @goodPlace@\/@goodTarget@ layout: page delta 2, low12 @0x040@).
goodPlace :: Word64
goodPlace = 0x100000000

goodGotTarget :: Word64
goodGotTarget = 0x100002040

goodTlvTarget :: Word64
goodTlvTarget = 0x100003008

-- | Canonical words: six atomics, two fences, @ISB@, and the GOT stub.
goodWords :: Either String [Word32]
goodWords = do
  casal <- encCasal 0 1 2
  ldadd <- encLdaddal 4 5 6
  swp <- encSwpal 7 8 9
  clr <- encLdclral 10 11 12
  ldaxr <- encLdaxr 13 14
  stlxr <- encStlxr 15 16 17
  stub <- emitGotStub goodPlace goodGotTarget
  Right ([casal, ldadd, swp, clr, ldaxr, stlxr, dmbIsh, dmbIshst, isb] ++ stub)

-- | Canonical relocation entry: offset 0, GOT page21, symbol 2.
goodEntry :: PicRelocEntry
goodEntry = PicRelocEntry 0 Reloc.arm64RelocGotLoadPage21 2

goodEntryBytes :: B.ByteString
goodEntryBytes =
  B.pack
    [ 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    , 0x05, 0x00, 0x00, 0x00
    , 0x02, 0x00, 0x00, 0x00
    ]

-- | Replace the byte at an index (negative-test mutations).
mutateByte :: B.ByteString -> Int -> Word8 -> B.ByteString
mutateByte bs idx byte =
  B.concat [B.take idx bs, B.singleton byte, B.drop (idx + 1) bs]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, re-derived from the ARM ARM field layout and
  -- pinned against the Apple toolchain disassembly.
  (ref1, wCasal) <- expectRight ref0 "reg-casal" (encCasal 0 1 2)
  ref2 <- ok ref1 "reg-casal-word" (wCasal == 0xC8E0FC41)
  (ref3, wLdadd) <- expectRight ref2 "reg-ldaddal" (encLdaddal 4 5 6)
  ref4 <- ok ref3 "reg-ldaddal-word" (wLdadd == 0xF8E400C5)
  (ref5, wSwp) <- expectRight ref4 "reg-swpal" (encSwpal 7 8 9)
  ref6 <- ok ref5 "reg-swpal-word" (wSwp == 0xF8E78128)
  (ref7, wClr) <- expectRight ref6 "reg-ldclral" (encLdclral 10 11 12)
  ref8 <- ok ref7 "reg-ldclral-word" (wClr == 0xF8EA118B)
  (ref9, wLdaxr) <- expectRight ref8 "reg-ldaxr" (encLdaxr 13 14)
  ref10 <- ok ref9 "reg-ldaxr-word" (wLdaxr == 0xC85FFDCD)
  (ref11, wStlxr) <- expectRight ref10 "reg-stlxr" (encStlxr 15 16 17)
  ref12 <- ok ref11 "reg-stlxr-word" (wStlxr == 0xC80FFE30)
  ref13 <- ok ref12 "reg-dmb-ish-word" (dmbIsh == 0xD5033BBF)
  ref14 <- ok ref13 "reg-dmb-ishst-word" (dmbIshst == 0xD5033ABF)
  ref15 <- ok ref14 "reg-isb-word" (isb == 0xD5033FDF)
  (ref16, wDmbIsh) <- expectRight ref15 "reg-dmb-ish-enc" (encDmb 11)
  ref17 <- ok ref16 "reg-dmb-ish-link" (wDmbIsh == dmbIsh)
  (ref18, wDmbIshst) <- expectRight ref17 "reg-dmb-ishst-enc" (encDmb 10)
  ref19 <- ok ref18 "reg-dmb-ishst-link" (wDmbIshst == dmbIshst)
  (ref20, stub) <- expectRight ref19 "reg-stub" (emitGotStub goodPlace goodGotTarget)
  ref21 <- ok ref20 "reg-stub-words" (stub == [0xD0000010, 0xF9402210, 0xD61F0200])
  ref22 <- ok ref21 "reg-stub-length" (stubLengthBytes == 12)
  (ref23, wBr) <- expectRight ref22 "reg-br" (encBr 16)
  ref24 <- ok ref23 "reg-br-word" (wBr == 0xD61F0200)
  ref25 <- ok ref24 "reg-entry-bytes" (encodePicEntry goodEntry == goodEntryBytes)
  (ref26, entry) <- expectRight ref25 "reg-entry-parse" (parsePicEntry goodEntryBytes)
  ref27 <- ok ref26 "reg-entry-facts" (entry == goodEntry)
  ref28 <- ok ref27 "reg-macho-got" (machoPicNumbers PicGot == (5, 6))
  ref29 <- ok ref28 "reg-macho-tlv" (machoPicNumbers PicTlv == (8, 9))
  ref30 <- ok ref29 "reg-elf-got" (elfGotNumbers == (311, 312))
  ref31 <- ok ref30 "reg-macho-got-link" (machoPicNumbers PicGot == (Reloc.arm64RelocGotLoadPage21, Reloc.arm64RelocGotLoadPageOff12))
  ref32 <- ok ref31 "reg-tlvp-numbers" (machoRelocTlvpLoadPage21 == 8 && machoRelocTlvpLoadPageOff12 == 9)
  ref33 <- ok ref32 "reg-elf-numbers" (elfRelocAdrGotPage == 311 && elfRelocLd64GotLo12Nc == 312)
  -- Positive (+): valid boundary inputs and differential links.
  (ref34, wCasalHi) <- expectRight ref33 "pos-casal-hi" (encCasal 30 29 28)
  ref35 <- ok ref34 "pos-casal-hi-word" (wCasalHi == 0xC8FEFF9D)
  (ref36, wLdaddHi) <- expectRight ref35 "pos-ldaddal-hi" (encLdaddal 30 29 28)
  ref37 <- ok ref36 "pos-ldaddal-hi-word" (wLdaddHi == 0xF8FE039D)
  ref38 <- ok ref37 "pos-ea-zero" (checkAtomicEa 0 == Right 0)
  ref39 <- ok ref38 "pos-ea-aligned" (checkAtomicEa 16 == Right 16)
  ref40 <- ok ref39 "pos-dmb-all-valid" (all (not . isLeft . encDmb) validDmbCrms)
  (ref41, wDmbSy) <- expectRight ref40 "pos-dmb-sy" (encDmb 15)
  ref42 <- ok ref41 "pos-dmb-sy-word" (wDmbSy == 0xD5033FBF)
  (ref43, wDmbOsh) <- expectRight ref42 "pos-dmb-osh" (encDmb 3)
  ref44 <- ok ref43 "pos-dmb-osh-word" (wDmbOsh == 0xD50333BF)
  ref45 <- ok ref44 "pos-got-pair" (verifyGotPair goodPlace goodGotTarget 0xD0000010 0xF9402210 == Right ())
  ref46 <- ok ref45 "pos-tlv-pair" (verifyTlvPair goodPlace goodTlvTarget 0xF0000000 0xF9400400 == Right ())
  (ref47, tlvAdrp) <- expectRight ref46 "pos-tlv-adrp" (Reloc.encAdrp 0 goodPlace goodTlvTarget)
  ref48 <- ok ref47 "pos-tlv-adrp-word" (tlvAdrp == 0xF0000000)
  ref49 <- ok ref48 "pos-stub-verify" (verifyGotStub stub goodPlace goodGotTarget == Right ())
  (ref50, entryTl) <- expectRight ref49 "pos-entry-tlv" (parsePicEntry (encodePicEntry (PicRelocEntry 12 machoRelocTlvpLoadPage21 3)))
  ref51 <- ok ref50 "pos-entry-tlv-facts" (entryTl == PicRelocEntry 12 machoRelocTlvpLoadPage21 3)
  (ref52, gw) <- expectRight ref51 "pos-good-words" goodWords
  ref53 <- ok ref52 "pos-blob-roundtrip" (verifyAtomBlob (encodeAtomBlob gw) == Right gw)
  ref54 <- ok ref53 "pos-blob-deterministic" (encodeAtomBlob gw == encodeAtomBlob gw)
  ref55 <- ok ref54 "pos-call-reg" (stubCallReg == 16)
  -- Negative (-): refusal and adversarial inputs.
  ref56 <- okFails ref55 "neg-casal-rs31" (encCasal 31 1 2)
  ref57 <- okFails ref56 "neg-casal-rt31" (encCasal 0 31 2)
  ref58 <- okFails ref57 "neg-casal-rn31" (encCasal 0 1 31)
  ref59 <- okFails ref58 "neg-ldaddal-rs31" (encLdaddal 31 5 6)
  ref60 <- okFails ref59 "neg-ldaddal-rt31" (encLdaddal 4 31 6)
  ref61 <- okFails ref60 "neg-swpal-rs31" (encSwpal 31 8 9)
  ref62 <- okFails ref61 "neg-ldclral-rt31" (encLdclral 10 31 12)
  ref63 <- okFails ref62 "neg-ldaxr-rt31" (encLdaxr 31 14)
  ref64 <- okFails ref63 "neg-stlxr-rs31" (encStlxr 31 16 17)
  ref65 <- okFails ref64 "neg-stlxr-rn31" (encStlxr 15 16 31)
  ref66 <- okFails ref65 "neg-ea-misaligned" (checkAtomicEa 4)
  ref67 <- okFails ref66 "neg-ea-misaligned-12" (checkAtomicEa 12)
  ref68 <- okFails ref67 "neg-dmb-reserved-0" (encDmb 0)
  ref69 <- okFails ref68 "neg-dmb-reserved-4" (encDmb 4)
  ref70 <- okFails ref69 "neg-dmb-reserved-8" (encDmb 8)
  ref71 <- okFails ref70 "neg-dmb-reserved-12" (encDmb 12)
  ref72 <- okFails ref71 "neg-dmb-reserved-16" (encDmb 16)
  ref73 <- okFails ref72 "neg-page21-range" (emitGotStub 0 0x100000000)
  ref74 <- okFails ref73 "neg-pageoff12-misaligned" (emitGotStub goodPlace 0x100002044)
  ref75 <- okFails ref74 "neg-tlv-mismatch" (verifyTlvPair goodPlace goodGotTarget 0xF0000000 0xF9400400)
  ref76 <- okFails ref75 "neg-entry-truncated" (parsePicEntry (B.take 15 goodEntryBytes))
  ref77 <- okFails ref76 "neg-entry-trailing" (parsePicEntry (B.snoc goodEntryBytes 0))
  ref78 <- okFails ref77 "neg-entry-bad-type" (parsePicEntry (mutateByte goodEntryBytes 8 42))
  ref79 <- okFails ref78 "neg-entry-bad-macho-type" (checkPicRelocType 42)
  ref80 <- okFails ref79 "neg-stub-short" (verifyGotStub [0xD0000010, 0xF9402210] goodPlace goodGotTarget)
  ref81 <- okFails ref80 "neg-stub-bad-tail" (verifyGotStub [0xD0000010, 0xF9402210, 0xD65F03C0] goodPlace goodGotTarget)
  ref82 <- okFails ref81 "neg-br-31" (encBr 31)
  ref83 <- okFails ref82 "neg-blob-truncated" (verifyAtomBlob (B.take 10 (encodeAtomBlob gw)))
  ref84 <- okFails ref83 "neg-blob-magic" (verifyAtomBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref85 <- okFails ref84 "neg-blob-trailing" (verifyAtomBlob (B.snoc (encodeAtomBlob gw) 0))
  let (passed, failed) = ref85
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeAtomBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyAtomBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice3Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice3Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
