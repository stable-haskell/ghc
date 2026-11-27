-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgEhFrameSimd': exact crypto\/SVE
-- instruction goldens, CIE v1\/v3 bytes, CFA program round-trips, Darwin
-- compact-unwind mapping, SVE window planning, and fail-closed refusal
-- vectors, plus a canonical word blob container with @VERIFY-OK@\/
-- @VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- See Note [AArch64 NCG Slice 6 eh_frame and SIMD] in AArch64NcgEhFrameSimd.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgAbiOps (NeonWidth (..))
import AArch64NcgEhFrameSimd
import Data.Bits ((.&.))
import Data.Either (isLeft)
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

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

-- | Canonical instruction words: crypto, CRC32, multi-vectors, SVE, hi
-- registers, then the mixed P\/Z spill window for plan (80,[4,5],[8]).
goodWords :: Either String [Word32]
goodWords = do
  p1 <- encPmull 0 1 2
  ae <- encAese 0 1
  ad <- encAesd 3 4
  am <- encAesmc 5 6
  cx <- encCrc32x 0 1 2
  cc <- encCrc32cb 3 4 5
  l4 <- encLd1Multi W128 4 0 0
  s2 <- encSt1Multi W128 2 1 3
  av <- encAddvl 0 1 1
  sp <- encStrP 4 31 1
  sz <- encStrZ 8 31 2
  pHi <- encPmull 30 31 29
  aeHi <- encAese 30 31
  cxHi <- encCrc32x 30 29 28
  lHi <- encLd1Multi W128 2 30 29
  sHi <- encSt1Multi W128 4 28 27
  spHi <- encStrP 5 3 (-3)
  szHi <- encStrZ 31 0 (-1)
  plan <- sveFramePlan 80 [4, 5] [8]
  spill <- sveSpillWords plan
  Right ([p1, ae, ad, am, cx, cc, l4, s2, av, sp, sz, pHi, aeHi, cxHi, lHi, sHi, spHi, szHi] ++ spill)

-- | Canonical signed frame descriptor: 32-byte frame, FP\/LR plus one
-- FPR save, 16-byte prologue advance.
signedDesc :: FdeDesc6
signedDesc =
  FdeDesc6
    { fdePcBegin = 56
    , fdePcRange = 64
    , fdeCfaOff = 32
    , fdeGpSaves = [(29, -16), (30, -8)]
    , fdeFpSaves = [(8, -24)]
    , fdeAdvance = 16
    , fdeSigned = True
    }

-- | Canonical frameless descriptor: no saves, unsigned.
framelessDesc :: FdeDesc6
framelessDesc =
  FdeDesc6
    { fdePcBegin = 0
    , fdePcRange = 16
    , fdeCfaOff = 16
    , fdeGpSaves = []
    , fdeFpSaves = []
    , fdeAdvance = 0
    , fdeSigned = False
    }

-- | Pad an FDE body (without its length prefix) to 8-byte alignment.
padBody :: B.ByteString -> B.ByteString
padBody body =
  let total = 4 + B.length body
      pad = (8 - (total `mod` 8)) `mod` 8
   in B.append body (B.replicate pad 0)

-- | Wrap a CFI program in a canonical FDE record shell.
mkFde :: B.ByteString -> B.ByteString
mkFde prog =
  let body =
        B.concat
          [ B.pack [24, 0, 0, 0]
          , B.pack [56, 0, 0, 0, 0, 0, 0, 0]
          , B.pack [64, 0, 0, 0]
          , B.singleton 0
          , prog
          ]
      padded = padBody body
   in B.concat [B.pack [fromIntegral (B.length padded), 0, 0, 0], padded]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, re-derived from the ARM ARM field layout
  -- and pinned against the Apple toolchain disassembly.
  (ref1, wPmull) <- expectRight ref0 "reg-pmull" (encPmull 0 1 2)
  ref2 <- ok ref1 "reg-pmull-word" (wPmull == 0x0E22E020)
  (ref3, wAese) <- expectRight ref2 "reg-aese" (encAese 0 1)
  ref4 <- ok ref3 "reg-aese-word" (wAese == 0x4E284820)
  (ref5, wAesd) <- expectRight ref4 "reg-aesd" (encAesd 3 4)
  ref6 <- ok ref5 "reg-aesd-word" (wAesd == 0x4E285883)
  (ref7, wAesmc) <- expectRight ref6 "reg-aesmc" (encAesmc 5 6)
  ref8 <- ok ref7 "reg-aesmc-word" (wAesmc == 0x4E2868C5)
  (ref9, wCx) <- expectRight ref8 "reg-crc32x" (encCrc32x 0 1 2)
  ref10 <- ok ref9 "reg-crc32x-word" (wCx == 0x9AC24C20)
  (ref11, wCc) <- expectRight ref10 "reg-crc32cb" (encCrc32cb 3 4 5)
  ref12 <- ok ref11 "reg-crc32cb-word" (wCc == 0x1AC55083)
  (ref13, wL4) <- expectRight ref12 "reg-ld1m-4" (encLd1Multi W128 4 0 0)
  ref14 <- ok ref13 "reg-ld1m-4-word" (wL4 == 0x4C402000)
  (ref15, wS2) <- expectRight ref14 "reg-st1m-2" (encSt1Multi W128 2 1 3)
  ref16 <- ok ref15 "reg-st1m-2-word" (wS2 == 0x4C00A061)
  (ref17, wAv) <- expectRight ref16 "reg-addvl" (encAddvl 0 1 1)
  ref18 <- ok ref17 "reg-addvl-word" (wAv == 0x04215020)
  (ref19, wSp) <- expectRight ref18 "reg-strp" (encStrP 4 31 1)
  ref20 <- ok ref19 "reg-strp-word" (wSp == 0xE58007E4)
  (ref21, wSz) <- expectRight ref20 "reg-strz" (encStrZ 8 31 2)
  ref22 <- ok ref21 "reg-strz-word" (wSz == 0xE5804BE8)
  (ref23, wPHi) <- expectRight ref22 "reg-pmull-hi" (encPmull 30 31 29)
  ref24 <- ok ref23 "reg-pmull-hi-word" (wPHi == 0x0E3DE3FE)
  (ref25, wAeHi) <- expectRight ref24 "reg-aese-hi" (encAese 30 31)
  ref26 <- ok ref25 "reg-aese-hi-word" (wAeHi == 0x4E284BFE)
  (ref27, wCxHi) <- expectRight ref26 "reg-crc32x-hi" (encCrc32x 30 29 28)
  ref28 <- ok ref27 "reg-crc32x-hi-word" (wCxHi == 0x9ADC4FBE)
  (ref29, wLHi) <- expectRight ref28 "reg-ld1m-hi" (encLd1Multi W128 2 30 29)
  ref30 <- ok ref29 "reg-ld1m-hi-word" (wLHi == 0x4C40A3BE)
  (ref31, wSHi) <- expectRight ref30 "reg-st1m-hi" (encSt1Multi W128 4 28 27)
  ref32 <- ok ref31 "reg-st1m-hi-word" (wSHi == 0x4C00237C)
  (ref33, wSpHi) <- expectRight ref32 "reg-strp-neg" (encStrP 5 3 (-3))
  ref34 <- ok ref33 "reg-strp-neg-word" (wSpHi == 0xE5BF1465)
  (ref35, wSzHi) <- expectRight ref34 "reg-strz-neg" (encStrZ 31 0 (-1))
  ref36 <- ok ref35 "reg-strz-neg-word" (wSzHi == 0xE5BF5C1F)
  ref37 <- ok ref36 "reg-negate-opcode" (dwCfaNegateRaState == 0x2D)
  ref38 <- ok ref37 "reg-frame-mode" (arm64ModeFrame == 0x04000000)
  ref39 <- ok ref38 "reg-cie-bytes" (cieRecordBytes6 CieV1 == 24 && cieRecordBytes6 CieV3 == 24)
  ref40 <- ok ref39 "reg-cie-ptr" (fdeCiePtr6 CieV1 == 24 && fdeCiePtr6 CieV3 == 24)
  ref41 <- ok ref40 "reg-cie-facts" (cieCodeAlign == 4 && cieDataAlign == -8 && cieRaReg == 30)
  ref42 <- ok ref41 "reg-magic" (ehSimdMagic == B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x36])
  (ref43, cieV1) <- expectRight ref42 "reg-cie-v1" (Right (encodeCie6 CieV1))
  ref44 <- ok ref43 "reg-cie-v1-bytes" (cieV1 == B.pack [0x14, 0, 0, 0, 0, 0, 0, 0, 1, 0x7A, 0x52, 0, 4, 0x78, 0x1E, 1, 0x10, 0x0C, 0x1F, 0, 0, 0, 0, 0])
  (ref45, infoV1) <- expectRight ref44 "reg-cie-v1-verify" (verifyCie6 cieV1)
  ref46 <- ok ref45 "reg-cie-v1-facts" (cie6CodeAlign infoV1 == 4 && cie6DataAlign infoV1 == -8 && cie6RaReg infoV1 == 30 && cie6Version infoV1 == CieV1)
  (ref47, cieV3) <- expectRight ref46 "reg-cie-v3" (Right (encodeCie6 CieV3))
  ref48 <- ok ref47 "reg-cie-v3-bytes" (cieV3 == B.pack [0x14, 0, 0, 0, 0, 0, 0, 0, 3, 0x7A, 0x52, 0, 8, 0, 4, 0x78, 0x1E, 1, 0x10, 0x0C, 0x1F, 0, 0, 0])
  (ref49, infoV3) <- expectRight ref48 "reg-cie-v3-verify" (verifyCie6 cieV3)
  ref50 <- ok ref49 "reg-cie-v3-facts" (cie6Version infoV3 == CieV3 && cie6CodeAlign infoV3 == 4)
  (ref51, progSigned) <- expectRight ref50 "reg-cfa-prog" (encodeCfaProgram6 signedDesc)
  ref52 <- ok ref51 "reg-cfa-prog-bytes" (progSigned == B.pack [0x44, 0x0C, 0x1D, 0x20, 0x9D, 0x02, 0x9E, 0x01, 0x05, 0x48, 0x03, 0x2D])
  ref53 <- ok ref52 "reg-cfa-helpers" (encDefCfa6 29 32 == B.pack [0x0C, 0x1D, 0x20] && dwCfaRememberState == 0x0A && dwCfaRestoreState == 0x0B && dwCfaDefCfa == 0x0C)
  (ref54, fdeSigned) <- expectRight ref53 "reg-fde-enc" (encodeFde6 signedDesc 24)
  (ref55, fiSigned) <- expectRight ref54 "reg-fde-verify" (verifyFde6 24 True fdeSigned)
  ref56 <- ok ref55 "reg-fde-facts" (fi6Range fiSigned == 64 && fi6Advance fiSigned == 16 && fi6CfaReg fiSigned == 29 && fi6CfaOff fiSigned == 32 && fi6Saves fiSigned == [(29, -16), (30, -8), (72, -24)] && fi6Negate fiSigned)
  (ref57, cuFrame) <- expectRight ref56 "reg-cu-frame" (encCUFrame6 [(19, 20), (27, 28)] [(8, 9)])
  ref58 <- ok ref57 "reg-cu-frame-word" (cuFrame == 0x04000031)
  -- Positive (+): valid boundary inputs and differential links.
  (ref59, wAvLo) <- expectRight ref58 "pos-addvl-lo" (encAddvl 30 31 (-32))
  ref60 <- ok ref59 "pos-addvl-lo-word" (wAvLo == 0x043F541E)
  (ref61, wAvHi) <- expectRight ref60 "pos-addvl-hi" (encAddvl 31 5 31)
  ref62 <- ok ref61 "pos-addvl-hi-word" (wAvHi == 0x042553FF)
  (ref63, wSpLo) <- expectRight ref62 "pos-strp-lo" (encStrP 4 31 (-8))
  ref64 <- ok ref63 "pos-strp-lo-word" (wSpLo == 0xE5BF03E4)
  (ref65, wSzTop) <- expectRight ref64 "pos-strz-hi" (encStrZ 8 31 7)
  ref66 <- ok ref65 "pos-strz-hi-word" (wSzTop == 0xE5805FE8)
  (ref67, wL1) <- expectRight ref66 "pos-ld1m-1" (encLd1Multi W128 1 0 0)
  ref68 <- ok ref67 "pos-ld1m-1-word" (wL1 == 0x4C407000)
  (ref69, wS3) <- expectRight ref68 "pos-st1m-3" (encSt1Multi W128 3 7 1)
  ref70 <- ok ref69 "pos-st1m-3-word" (wS3 == 0x4C006027)
  (ref71, wAdHi) <- expectRight ref70 "pos-aesd-hi" (encAesd 0 15)
  ref72 <- ok ref71 "pos-aesd-hi-word" (wAdHi == 0x4E2859E0)
  (ref73, wAmHi) <- expectRight ref72 "pos-aesmc-hi" (encAesmc 16 17)
  ref74 <- ok ref73 "pos-aesmc-hi-word" (wAmHi == 0x4E286A30)
  (ref75, wCcHi) <- expectRight ref74 "pos-crc32cb-hi" (encCrc32cb 0 31 1)
  ref76 <- ok ref75 "pos-crc32cb-hi-word" (wCcHi == 0x1AC153E0)
  (ref77, adv0) <- expectRight ref76 "pos-adv-0" (encAdvance6 0)
  ref78 <- ok ref77 "pos-adv-0-word" (adv0 == B.singleton 0x40)
  (ref79, adv1) <- expectRight ref78 "pos-adv-252" (encAdvance6 252)
  ref80 <- ok ref79 "pos-adv-252-word" (adv1 == B.singleton 0x7F)
  (ref81, adv2) <- expectRight ref80 "pos-adv-loc1" (encAdvance6 256)
  ref82 <- ok ref81 "pos-adv-loc1-word" (adv2 == B.pack [0x02, 0x40])
  (ref83, adv3) <- expectRight ref82 "pos-adv-loc2" (encAdvance6 1024)
  ref84 <- ok ref83 "pos-adv-loc2-word" (adv3 == B.pack [0x03, 0x00, 0x01])
  (ref85, adv4) <- expectRight ref84 "pos-adv-loc4" (encAdvance6 280000)
  ref86 <- ok ref85 "pos-adv-loc4-len" (B.length adv4 == 5 && B.index adv4 0 == 0x04)
  ref87 <- ok ref86 "pos-crypto-q-bit" ((wPmull .&. 0x40000000) == 0 && (wAese .&. 0x40000000) /= 0)
  (ref88, planExact) <- expectRight ref87 "pos-plan-exact" (sveFramePlan 80 [4, 5] [8])
  ref89 <- ok ref88 "pos-plan-need" (sveNeedSlots planExact == 10)
  (ref90, spillExact) <- expectRight ref89 "pos-spill-words" (sveSpillWords planExact)
  ref91 <- ok ref90 "pos-spill-exact" (spillExact == [0x043F57FF, 0xE5BF03E4, 0xE5BF07E5, 0x043F57FF, 0xE5BF5FE8])
  (ref92, planP) <- expectRight ref91 "pos-plan-pred-only" (sveFramePlan 64 [4, 12, 15] [])
  (ref93, spillP) <- expectRight ref92 "pos-spill-pred-only" (sveSpillWords planP)
  ref94 <- ok ref93 "pos-spill-pred-words" (spillP == [0x043F57FF, 0xE5BF03E4, 0xE5BF07EC, 0xE5BF0BEF])
  (ref95, planZ) <- expectRight ref94 "pos-plan-z-only" (sveFramePlan 128 [] [8, 23])
  (ref96, spillZ) <- expectRight ref95 "pos-spill-z-only" (sveSpillWords planZ)
  ref97 <- ok ref96 "pos-spill-z-exact" (spillZ == [0x043F57DF, 0xE5BF5BE8, 0xE5BF5FF7])
  (ref98, fdePlain) <- expectRight ref97 "reg-fde-plain" (encodeFde6 framelessDesc 24)
  (ref99, fiPlain) <- expectRight ref98 "pos-fde-plain" (verifyFde6 24 False fdePlain)
  ref100 <- ok ref99 "pos-fde-plain-facts" (fi6Negate fiPlain == False && fi6CfaOff fiPlain == 16 && fi6Advance fiPlain == 0)
  (ref101, cuLess) <- expectRight ref100 "pos-cu-frameless" (compactForFde6 framelessDesc 0)
  ref102 <- ok ref101 "pos-cu-frameless-word" (cuLess == 0x02000010)
  (ref103, cuDwarf) <- expectRight ref102 "pos-cu-dwarf" (compactForFde6 signedDesc 20)
  ref104 <- ok ref103 "pos-cu-dwarf-word" (cuDwarf == 0x03000014)
  ref105 <- ok ref104 "pos-cu-xcheck" (crossCheckCompact6 signedDesc 0x03000014 20 == Right ())
  (ref106, decLess) <- expectRight ref105 "pos-decode-frameless" (decodeCU6 0x02000010)
  ref107 <- ok ref106 "pos-decode-frameless-facts" (decLess == (CuFrameless6, 16))
  (ref108, decDwarf) <- expectRight ref107 "pos-decode-dwarf" (decodeCU6 0x03000014)
  ref109 <- ok ref108 "pos-decode-dwarf-facts" (decDwarf == (CuDwarf6, 20))
  (ref110, decFrame) <- expectRight ref109 "pos-decode-frame" (decodeCU6 0x04000031)
  ref111 <- ok ref110 "pos-decode-frame-facts" (decFrame == (CuFrame6, 49))
  (ref112, progPlain) <- expectRight ref111 "pos-cfa-plain-prog" (encodeCfaProgram6 framelessDesc)
  ref113 <- ok ref112 "pos-cfa-plain-bytes" (progPlain == B.pack [0x40, 0x0C, 0x1D, 0x10])
  (ref114, gw) <- expectRight ref113 "pos-good-words" goodWords
  ref115 <- ok ref114 "pos-blob-roundtrip" (verifyEhSimdBlob (encodeEhSimdBlob gw) == Right gw)
  ref116 <- ok ref115 "pos-blob-deterministic" (encodeEhSimdBlob gw == encodeEhSimdBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref117 <- okFails ref116 "neg-cie-ptr" (verifyFde6 16 True fdeSigned)
  ref118 <- okFails ref117 "neg-cfa-nonneg" (checkCfaSave6 32 (30, 0))
  ref119 <- okFails ref118 "neg-cfa-positive" (checkCfaSave6 32 (30, 8))
  ref120 <- okFails ref119 "neg-cfa-unaligned" (checkCfaSave6 32 (30, -4))
  ref121 <- okFails ref120 "neg-cfa-outside" (checkCfaSave6 32 (30, -40))
  ref122 <- okFails ref121 "neg-gp-low" (dwarfRegOfGp 18)
  ref123 <- okFails ref122 "neg-gp-high" (dwarfRegOfGp 31)
  ref124 <- okFails ref123 "neg-fp-low" (dwarfRegOfFp 7)
  ref125 <- okFails ref124 "neg-fp-high" (dwarfRegOfFp 16)
  ref126 <- okFails ref125 "neg-cfa-vreg" (checkCfaSave6 32 (80, -8))
  ref127 <- okFails ref126 "neg-negate-unsigned" (verifyFde6 24 False fdeSigned)
  ref128 <- okFails ref127 "neg-negate-first" (verifyFde6 24 True (mkFde (B.singleton 0x2D)))
  ref129 <- okFails ref128 "neg-offset-no-defcfa" (verifyFde6 24 False (mkFde (B.pack [0x9E, 0x01])))
  ref130 <- okFails ref129 "neg-unbalanced-remember" (verifyFde6 24 False (mkFde (B.concat [B.take 1 progSigned, B.take 3 (B.drop 1 progSigned), B.take 7 (B.drop 4 progSigned), B.singleton 0x0A])))
  ref131 <- okFails ref130 "neg-sve-budget" (sveFramePlan 16 [4, 5] [8])
  ref132 <- okFails ref131 "neg-sve-unaligned-budget" (sveFramePlan 24 [4] [])
  ref133 <- okFails ref132 "neg-sve-pred-lo" (sveFramePlan 64 [3] [])
  ref134 <- okFails ref133 "neg-sve-pred-hi" (sveFramePlan 64 [16] [])
  ref135 <- okFails ref134 "neg-sve-z-lo" (sveFramePlan 128 [] [7])
  ref136 <- okFails ref135 "neg-sve-z-hi" (sveFramePlan 128 [] [24])
  ref137 <- okFails ref136 "neg-sve-empty" (sveFramePlan 64 [] [])
  ref138 <- okFails ref137 "neg-sve-wide-pred" (sveFramePlan 512 [4, 5, 6, 7, 8, 9, 10, 11, 12] [])
  ref139 <- okFails ref138 "neg-sve-wide-z" (sveFramePlan 4096 [] [8, 9, 10, 11, 12, 13, 14, 15, 16])
  ref140 <- okFails ref139 "neg-sve-descending" (sveFramePlan 64 [5, 4] [])
  ref141 <- okFails ref140 "neg-trunc-cie-prefix" (verifyCie6 (B.take 3 (encodeCie6 CieV1)))
  ref142 <- okFails ref141 "neg-trunc-fde-prefix" (verifyFde6 24 True (B.take 2 fdeSigned))
  ref143 <- okFails ref142 "neg-neon-w64-ld" (encLd1Multi W64 2 0 0)
  ref144 <- okFails ref143 "neg-neon-w64-st" (encSt1Multi W64 2 0 0)
  ref145 <- okFails ref144 "neg-neon-count-0" (encLd1Multi W128 0 0 0)
  ref146 <- okFails ref145 "neg-neon-count-5" (encSt1Multi W128 5 0 0)
  ref147 <- okFails ref146 "neg-neon-run-wrap" (encLd1Multi W128 2 31 0)
  ref148 <- okFails ref147 "neg-reg-pmull" (encPmull 32 0 0)
  ref149 <- okFails ref148 "neg-reg-strp" (encStrP 16 31 0)
  ref150 <- okFails ref149 "neg-reg-strz" (encStrZ 32 31 0)
  ref151 <- okFails ref150 "neg-addvl-hi" (encAddvl 0 0 32)
  ref152 <- okFails ref151 "neg-addvl-lo" (encAddvl 0 0 (-33))
  ref153 <- okFails ref152 "neg-strp-hi" (encStrP 4 31 8)
  ref154 <- okFails ref153 "neg-strp-lo" (encStrP 4 31 (-9))
  ref155 <- okFails ref154 "neg-strz-hi" (encStrZ 8 31 8)
  ref156 <- okFails ref155 "neg-cie-version" (verifyCie6 (B.concat [B.take 8 (encodeCie6 CieV1), B.singleton 2, B.drop 9 (encodeCie6 CieV1)]))
  ref157 <- okFails ref156 "neg-cie-codealign" (verifyCie6 (B.concat [B.take 12 (encodeCie6 CieV1), B.singleton 1, B.drop 13 (encodeCie6 CieV1)]))
  ref158 <- okFails ref157 "neg-cie-aug" (verifyCie6 (B.concat [B.take 9 (encodeCie6 CieV1), B.singleton 0x50, B.drop 10 (encodeCie6 CieV1)]))
  ref159 <- okFails ref158 "neg-fde-range" (encodeFde6 (FdeDesc6 56 0 32 [(29, -16), (30, -8)] [(8, -24)] 16 True) 24)
  ref160 <- okFails ref159 "neg-advance-align" (encAdvance6 6)
  ref161 <- okFails ref160 "neg-cfa-advance-align" (encodeCfaProgram6 (FdeDesc6 56 64 32 [(29, -16), (30, -8)] [(8, -24)] 6 True))
  ref162 <- okFails ref161 "neg-cu-mode" (decodeCU6 0x05000000)
  ref163 <- okFails ref162 "neg-cu-legacy-mode" (decodeCU6 0x01000000)
  ref164 <- okFails ref163 "neg-cu-empty-frame" (encCUFrame6 [] [])
  ref165 <- okFails ref164 "neg-cu-bad-gpair" (encCUFrame6 [(19, 21)] [])
  ref166 <- okFails ref165 "neg-cu-bad-dpair" (frameDpBit 8 10)
  ref167 <- okFails ref166 "neg-cu-xcheck" (crossCheckCompact6 signedDesc 0x03000015 20)
  ref168 <- okFails ref167 "neg-blob-truncated" (verifyEhSimdBlob (B.take 10 (encodeEhSimdBlob gw)))
  ref169 <- okFails ref168 "neg-blob-magic" (verifyEhSimdBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref170 <- okFails ref169 "neg-blob-trailing" (verifyEhSimdBlob (B.snoc (encodeEhSimdBlob gw) 0))
  ref171 <- okFails ref170 "neg-fde-no-lr" (encodeFde6 (FdeDesc6 56 64 32 [(29, -16)] [] 16 True) 24)
  let (passed, failed) = ref171
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeEhSimdBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyEhSimdBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice6Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice6Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
