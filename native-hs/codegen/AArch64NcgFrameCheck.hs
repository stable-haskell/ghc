-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgFrame' and 'AArch64NcgUnwind': exact
-- encoder goldens, valid boundary inputs, and fail-closed refusal vectors,
-- plus a canonical word blob container with @VERIFY-OK@\/@VERIFY-REJECT@
-- file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way, mirroring the unwinding checks).
--
-- The frame\/unwind contract composes both libraries: 'frameCfaSaves' and
-- 'prologueLength' of a 'FrameDesc' feed the 'FdeDesc' under test, so the
-- unwinder verifies the same layout the emitter produces. A differential
-- link back to Slice 1 pins @frameRet@ against @encRet 30@,
-- @encMovFpSp@ against @encAddImm 29 31 0@, and @frameAlignBytes@ against
-- @spAlignmentBytes@.
--
-- See Note [AArch64 NCG frame layout] in AArch64NcgFrame.
-- See Note [AArch64 NCG unwind info] in AArch64NcgUnwind.
-- See Note [AArch64 NCG reloc parity] in AArch64NcgReloc.
module Main (main) where

import qualified AArch64NcgReloc as Reloc
import qualified Data.ByteString as B
import AArch64NcgFrame
import AArch64NcgUnwind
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

-- | Canonical signed compact frame: 48 bytes, one X pair, one D pair.
goodFrame :: FrameDesc
goodFrame =
  FrameDesc
    { fdFrameBytes = 48
    , fdGpPairs = [(19, 20)]
    , fdDpPairs = [(8, 9)]
    , fdSign = True
    }

-- | Canonical large frame: 1024 bytes, two X pairs, one D pair, unsigned.
largeFrame :: FrameDesc
largeFrame =
  FrameDesc
    { fdFrameBytes = 1024
    , fdGpPairs = [(19, 20), (21, 22)]
    , fdDpPairs = [(8, 9)]
    , fdSign = False
    }

-- | FDE for 'goodFrame': 64-byte function, 20-byte prologue advance.
goodFdeDesc :: Either String FdeDesc
goodFdeDesc = do
  adv <- prologueLength goodFrame
  Right
    (FdeDesc
      { fdePcBegin = 0
      , fdePcRange = 64
      , fdeCfaOff = 48
      , fdeSaves = frameCfaSaves goodFrame
      , fdeAdvance = adv
      })

-- | Hand-derived FDE bytes for 'goodFdeDesc' (advance 20, def_cfa x29+48,
-- six saves with factors 6\/5\/4\/3\/2\/1): the regression golden.
goodFdeBytes :: B.ByteString
goodFdeBytes =
  B.pack
    [ 0x21, 0x00, 0x00, 0x00
    , 0x18, 0x00, 0x00, 0x00
    , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    , 0x40, 0x00, 0x00, 0x00
    , 0x00
    , 0x54
    , 0x0C, 0x1D, 0x30
    , 0x9D, 0x06
    , 0x9E, 0x05
    , 0x93, 0x04
    , 0x94, 0x03
    , 0x88, 0x02
    , 0x89, 0x01
    ]

-- | @clang -arch arm64@ FDE for a 28-byte function: 4 nops, advance 4,
-- @def_cfa x29+32@, FP\/LR saves, advance 8, x19\/x20 saves, advance 12,
-- epilogue @def_cfa sp+0@, 2 nops. The verifier keeps the x29 rule for
-- the saves across the trailing epilogue switch.
clangFdeBytes :: B.ByteString
clangFdeBytes =
  B.pack
    [ 0x28, 0x00, 0x00, 0x00
    , 0x18, 0x00, 0x00, 0x00
    , 0xE4, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF
    , 0x1C, 0x00, 0x00, 0x00
    , 0x00
    , 0x00, 0x00, 0x00, 0x00
    , 0x44
    , 0x0C, 0x1D, 0x20
    , 0x9D, 0x02
    , 0x9E, 0x01
    , 0x48
    , 0x93, 0x04
    , 0x94, 0x03
    , 0x4C
    , 0x0C, 0x1F, 0x00
    , 0x00, 0x00
    ]

-- | Pinned CIE bytes (byte-identical to the @clang -arch arm64@ CIE).
goodCieBytes :: B.ByteString
goodCieBytes =
  B.pack
    [ 0x10, 0x00, 0x00, 0x00
    , 0x00, 0x00, 0x00, 0x00
    , 0x01
    , 0x7A, 0x52, 0x00
    , 0x01
    , 0x78
    , 0x1E
    , 0x01
    , 0x10
    , 0x0C, 0x1F, 0x00
    ]

-- | Canonical words: prologue then epilogue of 'goodFrame'.
goodWords :: Either String [Word32]
goodWords = do
  prog <- emitPrologue goodFrame
  epi <- emitEpilogue goodFrame
  Right (prog ++ epi)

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
  (ref1, wStpPre) <- expectRight ref0 "reg-stp-pre" (encStpXPre 29 30 31 (-32))
  ref2 <- ok ref1 "reg-stp-pre-word" (wStpPre == 0xA9BE7BFD)
  (ref3, wStp16) <- expectRight ref2 "reg-stp-16" (encStpX 19 20 31 16)
  ref4 <- ok ref3 "reg-stp-16-word" (wStp16 == 0xA90153F3)
  (ref5, wStpD32) <- expectRight ref4 "reg-stp-d32" (encStpD 8 9 31 32)
  ref6 <- ok ref5 "reg-stp-d32-word" (wStpD32 == 0x6D0227E8)
  (ref7, wSub64) <- expectRight ref6 "reg-sub-64" (encSubSp 64)
  ref8 <- ok ref7 "reg-sub-64-word" (wSub64 == 0xD10103FF)
  (ref9, wAdd64) <- expectRight ref8 "reg-add-64" (encAddSp 64)
  ref10 <- ok ref9 "reg-add-64-word" (wAdd64 == 0x910103FF)
  (ref11, wSubLsl) <- expectRight ref10 "reg-sub-lsl" (encSubSp 65536)
  ref12 <- ok ref11 "reg-sub-lsl-word" (wSubLsl == 0xD14043FF)
  ref13 <- ok ref12 "reg-mov-fp-word" (encMovFpSp == 0x910003FD)
  ref14 <- ok ref13 "reg-paciasp-word" (pacIasp == 0xD503233F)
  ref15 <- ok ref14 "reg-pacibsp-word" (pacIbsp == 0xD503237F)
  ref16 <- ok ref15 "reg-autiasp-word" (autIasp == 0xD50323BF)
  ref17 <- ok ref16 "reg-autibsp-word" (autIbsp == 0xD50323FF)
  (ref18, wFadd2d) <- expectRight ref17 "reg-fadd-2d" (encFaddVec Arr2D 0 1 2)
  ref19 <- ok ref18 "reg-fadd-2d-word" (wFadd2d == 0x4E62D420)
  (ref20, wFadd2s) <- expectRight ref19 "reg-fadd-2s" (encFaddVec Arr2S 3 4 5)
  ref21 <- ok ref20 "reg-fadd-2s-word" (wFadd2s == 0x0E25D483)
  (ref22, wFadd4s) <- expectRight ref21 "reg-fadd-4s" (encFaddVec Arr4S 6 7 8)
  ref23 <- ok ref22 "reg-fadd-4s-word" (wFadd4s == 0x4E28D4E6)
  (ref24, wAdd4s) <- expectRight ref23 "reg-add-4s" (encAddVec Arr4S 0 1 2)
  ref25 <- ok ref24 "reg-add-4s-word" (wAdd4s == 0x4EA28420)
  (ref26, wAdd8b) <- expectRight ref25 "reg-add-8b" (encAddVec Arr8B 0 1 2)
  ref27 <- ok ref26 "reg-add-8b-word" (wAdd8b == 0x0E228420)
  (ref28, wAdd2d) <- expectRight ref27 "reg-add-2d" (encAddVec Arr2D 0 1 2)
  ref29 <- ok ref28 "reg-add-2d-word" (wAdd2d == 0x4EE28420)
  (ref30, wDup2d) <- expectRight ref29 "reg-dup-2d" (encDupGpr Arr2D 0 1 True)
  ref31 <- ok ref30 "reg-dup-2d-word" (wDup2d == 0x4E080C20)
  (ref32, wDup4s) <- expectRight ref31 "reg-dup-4s" (encDupGpr Arr4S 3 4 False)
  ref33 <- ok ref32 "reg-dup-4s-word" (wDup4s == 0x4E040C83)
  (ref34, wDup8b) <- expectRight ref33 "reg-dup-8b" (encDupGpr Arr8B 5 6 False)
  ref35 <- ok ref34 "reg-dup-8b-word" (wDup8b == 0x0E010CC5)
  (ref36, wLd1) <- expectRight ref35 "reg-ld1-2d" (encLd1 Arr2D 14 15)
  ref37 <- ok ref36 "reg-ld1-2d-word" (wLd1 == 0x4C407DEE)
  (ref38, wLd1b) <- expectRight ref37 "reg-ld1-8b" (encLd1 Arr8B 0 1)
  ref39 <- ok ref38 "reg-ld1-8b-word" (wLd1b == 0x0C407020)
  (ref40, wSt1) <- expectRight ref39 "reg-st1-2d" (encSt1 Arr2D 14 15)
  ref41 <- ok ref40 "reg-st1-2d-word" (wSt1 == 0x4C007DEE)
  (ref42, wSt1b) <- expectRight ref41 "reg-st1-8b" (encSt1 Arr8B 0 1)
  ref43 <- ok ref42 "reg-st1-8b-word" (wSt1b == 0x0C007020)
  (ref44, wLdpPost) <- expectRight ref43 "reg-ldp-post" (encLdpXPost 29 30 31 48)
  ref45 <- ok ref44 "reg-ldp-post-word" (wLdpPost == 0xA8C37BFD)
  (ref46, wLdpD) <- expectRight ref45 "reg-ldp-d" (encLdpD 8 9 31 32)
  ref47 <- ok ref46 "reg-ldp-d-word" (wLdpD == 0x6D4227E8)
  (ref48, prog) <- expectRight ref47 "reg-prologue" (emitPrologue goodFrame)
  ref49 <- ok ref48 "reg-prologue-words" (prog == [0xD503233F, 0xA9BD7BFD, 0x910003FD, 0xA90153F3, 0x6D0227E8])
  (ref50, epi) <- expectRight ref49 "reg-epilogue" (emitEpilogue goodFrame)
  ref51 <- ok ref50 "reg-epilogue-words" (epi == [0x6D4227E8, 0xA94153F3, 0xA8C37BFD, 0xD50323BF, 0xD65F03C0])
  (ref52, lprog) <- expectRight ref51 "reg-large-prologue" (emitPrologue largeFrame)
  ref53 <- ok ref52 "reg-large-prologue-words" (lprog == [0xA9BC7BFD, 0x910003FD, 0xA90153F3, 0xA9025BF5, 0x6D0327E8, 0xD10F03FF])
  (ref54, lepi) <- expectRight ref53 "reg-large-epilogue" (emitEpilogue largeFrame)
  ref55 <- ok ref54 "reg-large-epilogue-words" (lepi == [0x6D4327E8, 0xA9425BF5, 0xA94153F3, 0x910F03FF, 0xA8C47BFD, 0xD65F03C0])
  ref56 <- ok ref55 "reg-cie-bytes" (encodeCie == goodCieBytes)
  (ref57, fdeDesc) <- expectRight ref56 "reg-fde-desc" goodFdeDesc
  (ref58, fdeBytes) <- expectRight ref57 "reg-fde-encode" (encodeFde fdeDesc)
  ref59 <- ok ref58 "reg-fde-bytes" (fdeBytes == goodFdeBytes)
  (ref60, fi) <- expectRight ref59 "reg-fde-parse" (verifyFde fdeBytes)
  ref61 <- ok ref60 "reg-fde-facts" (fi == FdeInfo 64 20 29 48 [(29, -48), (30, -40), (19, -32), (20, -24), (8, -16), (9, -8)])
  (refClang1, clangFi) <- expectRight ref61 "reg-clang-fde-parse" (verifyFde clangFdeBytes)
  refClang2 <- ok refClang1 "reg-clang-fde-facts" (clangFi == FdeInfo 28 24 29 32 [(29, -16), (30, -8), (19, -32), (20, -24)])
  (ref62, wCuFree) <- expectRight refClang2 "reg-cu-frameless" (encCUFrameless 8)
  ref63 <- ok ref62 "reg-cu-frameless-word" (wCuFree == 0x02000008)
  (ref64, wCuDw) <- expectRight ref63 "reg-cu-dwarf" (encCUDwarf 28)
  ref65 <- ok ref64 "reg-cu-dwarf-word" (wCuDw == 0x0300001C)
  -- Positive (+): valid boundary inputs and differential links.
  ref66 <- ok ref65 "pos-frame-min" (checkFrameBytes 16 == Right 16)
  ref67 <- ok ref66 "pos-frame-compact-max" (checkFrameBytes 496 == Right 496)
  (ref68, planN) <- expectRight ref67 "pos-plan" (planFrameBytes 2 1 0)
  ref69 <- ok ref68 "pos-plan-words" (planN == 64)
  ref70 <- ok ref69 "pos-sp-align" (checkSpOffset16 32 == Right 32)
  ref71 <- ok ref70 "pos-align-equality" (frameAlignBytes == Reloc.spAlignmentBytes)
  (ref72, movLink) <- expectRight ref71 "pos-mov-link" (Reloc.encAddImm 29 31 0)
  ref73 <- ok ref72 "pos-mov-link-word" (movLink == encMovFpSp)
  (ref74, retLink) <- expectRight ref73 "pos-ret-link" (Reloc.encRet 30)
  ref75 <- ok ref74 "pos-ret-link-word" (retLink == 0xD65F03C0)
  (ref76, preMax) <- expectRight ref75 "pos-pre-max" (encStpXPre 29 30 31 (-504))
  ref77 <- ok ref76 "pos-pre-max-word" (preMax == 0xA9A0FBFD)
  ref78 <- ok ref77 "pos-sub-max" (encSubSp 4080 == Right 0xD13FC3FF)
  ref79 <- ok ref78 "pos-sub-lsl-max" (encSubSp (4095 * 4096) == Right 0xD17FFFFF)
  (ref80, ldpPre) <- expectRight ref79 "pos-ldp-pre" (encLdpXPre 19 20 31 (-512))
  ref81 <- ok ref80 "pos-ldp-pre-word" (ldpPre == 0xA9E053F3)
  (ref82, stpPost) <- expectRight ref81 "pos-stp-post" (encStpXPost 29 30 31 504)
  ref83 <- ok ref82 "pos-stp-post-word" (stpPost == 0xA89FFBFD)
  (ref84, stpDPre) <- expectRight ref83 "pos-stp-dpre" (encStpDPre 8 9 31 (-16))
  ref85 <- ok ref84 "pos-stp-dpre-word" (stpDPre == 0x6DBF27E8)
  (ref86, ldpDPost) <- expectRight ref85 "pos-ldp-dpost" (encLdpDPost 8 9 31 16)
  ref87 <- ok ref86 "pos-ldp-dpost-word" (ldpDPost == 0x6CC127E8)
  (ref88, dupWzr) <- expectRight ref87 "pos-dup-wzr" (encDupGpr Arr4S 0 31 False)
  ref89 <- ok ref88 "pos-dup-wzr-word" (dupWzr == 0x4E040FE0)
  (ref90, dupXzr) <- expectRight ref89 "pos-dup-xzr" (encDupGpr Arr2D 1 31 True)
  ref91 <- ok ref90 "pos-dup-xzr-word" (dupXzr == 0x4E080FE1)
  (ref92, ld1h) <- expectRight ref91 "pos-ld1-4h" (encLd1 Arr4H 4 5)
  ref93 <- ok ref92 "pos-ld1-4h-word" (ld1h == 0x0C4074A4)
  (ref94, st1s) <- expectRight ref93 "pos-st1-4s" (encSt1 Arr4S 10 11)
  ref95 <- ok ref94 "pos-st1-4s-word" (st1s == 0x4C00796A)
  (ref96, adv63) <- expectRight ref95 "pos-advance-63" (fdeDescAdvance 63 >>= encodeFde)
  ref97 <- ok ref96 "pos-advance-63-byte" (B.index adv63 21 == 0x7F)
  (ref98, adv64) <- expectRight ref97 "pos-advance-64" (fdeDescAdvance 64 >>= encodeFde)
  ref99 <- ok ref98 "pos-advance-64-byte" (B.take 2 (B.drop 21 adv64) == B.pack [0x02, 0x40])
  ref100 <- ok ref99 "pos-cie-facts" (verifyCie encodeCie == Right (CieInfo 1 (-8) 30))
  (ref101, cuMax) <- expectRight ref100 "pos-cu-max" (encCUFrameless 0xFFFFFF)
  ref102 <- ok ref101 "pos-cu-max-word" (cuMax == 0x02FFFFFF)
  (ref103, cuDwMax) <- expectRight ref102 "pos-cu-dwarf-max" (encCUDwarf 0xFFFFFF)
  ref104 <- ok ref103 "pos-cu-dwarf-max-word" (cuDwMax == 0x03FFFFFF)
  (ref105, cuModeFree) <- expectRight ref104 "pos-cu-decode-free" (decodeCU 0x02000008)
  ref106 <- ok ref105 "pos-cu-decode-free-facts" (cuModeFree == (CuFrameless, 8))
  (ref107, cuModeDw) <- expectRight ref106 "pos-cu-decode-dwarf" (decodeCU 0x0300001C)
  ref108 <- ok ref107 "pos-cu-decode-dwarf-facts" (cuModeDw == (CuDwarf, 28))
  ref109 <- ok ref108 "pos-sections-macho" (ehFrameSec ObjMachO == "__eh_frame" && ehFrameSeg ObjMachO == Just "__TEXT")
  ref110 <- ok ref109 "pos-sections-elf" (ehFrameSec ObjElf64 == ".eh_frame" && ehFrameSeg ObjElf64 == Nothing)
  ref111 <- ok ref110 "pos-compact-sections" (hasCompactUnwind ObjMachO && not (hasCompactUnwind ObjElf64) && compactSegSec == ("__LD", "__compact_unwind") && cuEntryBytes == 32)
  (ref112, gw) <- expectRight ref111 "pos-good-words" goodWords
  ref113 <- ok ref112 "pos-blob-roundtrip" (verifyUwBlob (encodeUwBlob gw) == Right gw)
  ref114 <- ok ref113 "pos-blob-deterministic" (encodeUwBlob gw == encodeUwBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref115 <- okFails ref114 "neg-sp-offset" (checkSpOffset16 24)
  ref116 <- okFails ref115 "neg-sp-offset-8" (checkSpOffset16 8)
  ref117 <- okFails ref116 "neg-frame-zero" (checkFrameBytes 0)
  ref118 <- okFails ref117 "neg-frame-small" (checkFrameBytes 8)
  ref119 <- okFails ref118 "neg-frame-unaligned" (checkFrameBytes 24)
  ref120 <- okFails ref119 "neg-frame-huge" (checkFrameBytes (maxFrameBytes + 16))
  ref121 <- okFails ref120 "neg-frame-tight" (checkFrameDesc (FrameDesc 32 [(19, 20)] [(8, 9)] True))
  ref122 <- okFails ref121 "neg-pair-order" (checkFrameDesc (FrameDesc 48 [(20, 19)] [] False))
  ref123 <- okFails ref122 "neg-pair-range" (checkFrameDesc (FrameDesc 48 [(18, 19)] [] False))
  ref124 <- okFails ref123 "neg-pair-overlap" (checkFrameDesc (FrameDesc 64 [(19, 20), (20, 21)] [] False))
  ref125 <- okFails ref124 "neg-dpair-range" (checkFrameDesc (FrameDesc 48 [] [(7, 8)] False))
  ref126 <- okFails ref125 "neg-stp-misaligned" (encStpX 29 30 31 4)
  ref127 <- okFails ref126 "neg-stp-range" (encStpX 29 30 31 512)
  ref128 <- okFails ref127 "neg-stp-pre-range" (encStpXPre 29 30 31 (-520))
  ref129 <- okFails ref128 "neg-ldp-post-range" (encLdpXPost 29 30 31 512)
  ref130 <- okFails ref129 "neg-stp-reg" (encStpX 32 30 31 16)
  ref131 <- okFails ref130 "neg-sub-zero" (encSubSp 0)
  ref132 <- okFails ref131 "neg-sub-unaligned" (encSubSp 24)
  ref133 <- okFails ref132 "neg-sub-huge" (encSubSp (maxFrameBytes + 16))
  ref134 <- okFails ref133 "neg-fadd-8b" (encFaddVec Arr8B 0 1 2)
  ref135 <- okFails ref134 "neg-fadd-1d" (encFaddVec Arr1D 0 1 2)
  ref136 <- okFails ref135 "neg-fadd-4h" (encFaddVec Arr4H 0 1 2)
  ref137 <- okFails ref136 "neg-add-1d" (encAddVec Arr1D 0 1 2)
  ref138 <- okFails ref137 "neg-dup-1d" (encDupGpr Arr1D 0 1 True)
  ref139 <- okFails ref138 "neg-dup-class-x" (encDupGpr Arr4S 0 1 True)
  ref140 <- okFails ref139 "neg-dup-class-w" (encDupGpr Arr2D 0 1 False)
  ref141 <- okFails ref140 "neg-cie-truncated" (verifyCie (B.take 10 encodeCie))
  ref142 <- okFails ref141 "neg-cie-id" (verifyCie (mutateByte encodeCie 4 0x01))
  ref143 <- okFails ref142 "neg-cie-version" (verifyCie (mutateByte encodeCie 8 0x02))
  ref144 <- okFails ref143 "neg-fde-truncated" (verifyFde (B.take 10 fdeBytes))
  ref145 <- okFails ref144 "neg-fde-cieoff" (verifyFde (mutateByte fdeBytes 4 0x00))
  ref146 <- okFails ref145 "neg-fde-opcode" (verifyFde (mutateByte fdeBytes 21 0x12))
  ref147 <- okFails ref146 "neg-fde-overshoot" (verifyFdeBytes (fdeDescAdvanceRange 20 4))
  ref148 <- okFails ref147 "neg-fde-outside" (fdeDescSave (19, -64) >>= encodeFde)
  ref149 <- okFails ref148 "neg-fde-sp-save" (fdeDescSave (31, -8) >>= encodeFde)
  ref150 <- okFails ref149 "neg-fde-no-lr" (verifyFdeBytes (fdeDescSavesOnly [(29, -32)]))
  ref151 <- okFails ref150 "neg-fde-empty-range" (fdeDescAdvanceRange 20 0 >>= encodeFde)
  ref152 <- okFails ref151 "neg-cu-huge" (encCUFrameless 0x1000000)
  ref153 <- okFails ref152 "neg-cu-dwarf-huge" (encCUDwarf 0x1000000)
  ref154 <- okFails ref153 "neg-cu-frame-mode" (decodeCU 0x04000000)
  ref155 <- okFails ref154 "neg-blob-truncated" (verifyUwBlob (B.take 10 (encodeUwBlob gw)))
  ref156 <- okFails ref155 "neg-blob-magic" (verifyUwBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref157 <- okFails ref156 "neg-blob-trailing" (verifyUwBlob (B.snoc (encodeUwBlob gw) 0))
  let (passed, failed) = ref157
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ FDE variants

-- | 'goodFdeDesc' with a replaced advance (boundary probes).
fdeDescAdvance :: Word32 -> Either String FdeDesc
fdeDescAdvance adv = do
  base <- goodFdeDesc
  Right (base {fdeAdvance = adv})

-- | 'goodFdeDesc' with a replaced advance and range (overshoot probe).
fdeDescAdvanceRange :: Word32 -> Word32 -> Either String FdeDesc
fdeDescAdvanceRange adv range = do
  base <- goodFdeDesc
  Right (base {fdeAdvance = adv, fdePcRange = range})

-- | 'goodFdeDesc' with one extra save (out-of-frame probe).
fdeDescSave :: (Word8, Int) -> Either String FdeDesc
fdeDescSave save = do
  base <- goodFdeDesc
  Right (base {fdeSaves = fdeSaves base ++ [save]})

-- | 'goodFdeDesc' with replaced saves (missing-register probes).
fdeDescSavesOnly :: [(Word8, Int)] -> Either String FdeDesc
fdeDescSavesOnly saves = do
  base <- goodFdeDesc
  Right (base {fdeSaves = saves, fdeCfaOff = 32, fdeAdvance = 4})

-- | Encode a variant and verify the bytes in one step.
verifyFdeBytes :: Either String FdeDesc -> Either String FdeInfo
verifyFdeBytes r = do
  desc <- r
  verifyFde =<< encodeFde desc

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeUwBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyUwBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgFrameCheck [--dump-good PATH | PATH]"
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
        then putStrLn "usage: AArch64NcgFrameCheck [--dump-good PATH | PATH]"
        else
          if isDumpGood args
            then doDump (dumpPath args)
            else
              if isSingle args
                then doVerify (singlePath args)
                else usageFail
