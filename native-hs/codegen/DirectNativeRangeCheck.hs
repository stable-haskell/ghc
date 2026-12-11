-- SPDX-License-Identifier: Apache-2.0
-- | INV-QUAL-007 triad for GOAL 0037 direct-native range hardening:
-- x86-64 disp32\/rel32\/rel8 and SIB refusals, ARM64 imm\/branch refusals,
-- x86 image section-alignment and truncated-ELF refusals.
-- Regression: truncated ELF crashed in 'expectMagic'; disp @2^31@ wrapped.
module Main (main) where

import qualified Data.ByteString as B
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure)
import qualified X86_64BinaryEncode as X
import qualified Arm64MstgCodegen as A
import qualified X86_64ImageEmit as I

isL :: Either String a -> Bool
isL (Left _) = True
isL (Right _) = False

isR :: Either String a -> Bool
isR = not . isL

eqR :: Eq a => Either String a -> a -> Bool
eqR (Right x) y = x == y
eqR (Left _) _ = False

x86 :: [(String, Bool)]
x86 =
  [ -- (+)
    ("x86.disp8-ok", eqR (X.encMovLoadChecked X.RAX X.RBX 127) (X.encMovLoad X.RAX X.RBX 127))
  , ("x86.disp32-max-ok", isR (X.encMovLoadChecked X.RAX X.RBX 2147483647))
  , ("x86.disp32-min-ok", isR (X.encMovStoreChecked X.RAX X.RBX (-2147483648)))
  , ("x86.rel32-max-ok", eqR (X.encJmpRel32Checked 2147483647) (X.encJmpRel32 (2147483647 :: Int32)))
  , ("x86.rel8-min-ok", eqR (X.encJmpRel8Checked (-128)) (X.encJmpRel8 (128 :: Word8)))
  , ("x86.sib-ok", eqR (X.encMovSIBLoadChecked X.RAX X.RBX X.RCX 3) (X.encMovSIBLoad X.RAX X.RBX X.RCX 3))
  , ("x86.lea-ok", eqR (X.encLeaRipChecked X.RAX (-4)) (X.encLeaRip X.RAX (-4 :: Int32)))
    -- (-)
  , ("x86.disp32-over", isL (X.encMovLoadChecked X.RAX X.RBX 2147483648))
  , ("x86.disp32-under", isL (X.encMovStoreChecked X.RAX X.RBX (-2147483649)))
  , ("x86.storeM8-over", isL (X.encStoreM8Checked X.RAX X.RBX 2147483648))
  , ("x86.movzx-over", isL (X.encMovzx8MemChecked X.RAX X.RBX 2147483648))
  , ("x86.rel32-over", isL (X.encJmpRel32Checked 2147483648))
  , ("x86.jcc-rel32-under", isL (X.encJccRel32Checked X.CE (-2147483649)))
  , ("x86.call-rel32-over", isL (X.encCallRel32Checked (9223372036854775807 :: Int64)))
  , ("x86.callmem-over", isL (X.encCallMemRipChecked 2147483648))
  , ("x86.lea-over", isL (X.encLeaRipChecked X.RAX 2147483648))
  , ("x86.rel8-over", isL (X.encJmpRel8Checked 128))
  , ("x86.jcc8-under", isL (X.encJccRel8Checked X.CE (-129)))
  , ("x86.sib-scale4", isL (X.encMovSIBLoadChecked X.RAX X.RBX X.RCX 4))
  , ("x86.sib-base-rbp", isL (X.encMovSIBLoadChecked X.RAX X.RBP X.RCX 0))
  , ("x86.sib-index-rsp", isL (X.encMovSIBLoadChecked X.RAX X.RBX X.RSP 0))
  , ("x86.checkdisp32", X.checkDisp32 0 == Right 0 && isL (X.checkDisp32 2147483648))
  ]

arm :: [(String, Bool)]
arm =
  [ -- (+)
    ("arm.str-ok", eqR (A.encStr64Checked 1 2 32760) (A.encStr64 1 2 32760))
  , ("arm.addimm-ok", eqR (A.encAddImm64Checked 3 4 4095) (A.encAddImm64 3 4 4095))
  , ("arm.subimm-ok", isR (A.encSubImm64Checked 3 4 0))
  , ("arm.cmpimm-ok", isR (A.encCmpImm64Checked 4 4095))
  , ("arm.movz-ok", eqR (A.encMovzChecked 5 65535 3) (A.encMovz 5 65535 3))
  , ("arm.ubfx-ok", eqR (A.encUbfx64Checked 5 6 8 16) (A.encUbfx64 5 6 8 16))
  , ("arm.b-ok", eqR (A.encBChecked 8) (0x14000002 :: Word32))
  , ("arm.bl-ok", isR (A.encBlChecked (-8)))
  , ("arm.bcond-ok", isR (A.encBCondChecked A.CondEQ 1048572))
  , ("arm.cbz-ok", isR (A.encCbz64Checked 7 16))
  , ("arm.adr-ok", isR (A.encAdrChecked 7 1048575))
  , ("arm.adrp-ok", isR (A.encAdrpChecked 7 4096))
    -- (-)
  , ("arm.str-unaligned", isL (A.encStr64Checked 1 2 7))
  , ("arm.str-over", isL (A.encStr64Checked 1 2 32768))
  , ("arm.addimm-over", isL (A.encAddImm64Checked 3 4 4096))
  , ("arm.subimm-over", isL (A.encSubImm64Checked 3 4 8192))
  , ("arm.cmpimm-over", isL (A.encCmpImm64Checked 4 4096))
  , ("arm.movz-imm-over", isL (A.encMovzChecked 5 65536 0))
  , ("arm.movk-hw-over", isL (A.encMovkChecked 5 1 4))
  , ("arm.ubfx-width0", isL (A.encUbfx64Checked 5 6 8 0))
  , ("arm.ubfx-over64", isL (A.encUbfx64Checked 5 6 56 16))
  , ("arm.lsr-64", isL (A.encLsr64Checked 5 6 64))
  , ("arm.lsl-64", isL (A.encLsl64Checked 5 6 64))
  , ("arm.b-unaligned", isL (A.encBChecked 2))
  , ("arm.b-over", isL (A.encBChecked 134217728))
  , ("arm.bl-under", isL (A.encBlChecked (-134217732)))
  , ("arm.bcond-over", isL (A.encBCondChecked A.CondNE 1048576))
  , ("arm.cbnz-unaligned", isL (A.encCbnz64Checked 7 6))
  , ("arm.adr-over", isL (A.encAdrChecked 7 1048576))
  , ("arm.adrp-unaligned", isL (A.encAdrpChecked 7 4095))
  , ("arm.adrp-over", isL (A.encAdrpChecked 7 4294967296))
  ]

img :: [(String, Bool)]
img =
  [ -- (+)
    ("img.align-ok", I.checkVmaAlign ".text" 16 0x401000 == Right ())
  , ("img.gotbound-ok", I.gotSlotInBounds 0 8 && I.gotSlotInBounds 1 16)
    -- (-)
  , ("img.align-bad", isL (I.checkVmaAlign ".text" 16 0x401008))
  , ("img.align-zero", isL (I.checkVmaAlign ".text" 0 0x401000))
  , ("img.gotbound-neg", not (I.gotSlotInBounds (-1) 8))
  , ("img.gotbound-over", not (I.gotSlotInBounds 1 8))
  , ("img.gotbound-huge", not (I.gotSlotInBounds maxBound 8))
    -- Regression: 4-byte magic crashed at B.index in expectMagic (pre-fix).
  , ("img.trunc4", isL (I.elfEntryVma (B.pack [0x7F, 0x45, 0x4C, 0x46])))
  , ("img.trunc5", isL (I.elfEntryVma (B.pack [0x7F, 0x45, 0x4C, 0x46, 2])))
  , ("img.badmagic", isL (I.elfEntryVma (B.pack [0, 0, 0, 0, 2, 1, 0, 0])))
  , ("img.got-trunc", isL (I.elfGotSlot (B.pack [0x7F, 0x45]) 0))
  , ("img.patch-trunc", isL (I.patchElfGotSlot B.empty 0 0))
  ]

main :: IO ()
main = do
  let allCases = x86 ++ arm ++ img
      failed = [n | (n, False) <- allCases]
  mapM_ (\(n, c) -> putStrLn ((if c then "ok   " else "FAIL ") ++ n)) allCases
  putStrLn (show (length allCases - length failed) ++ "/" ++ show (length allCases) ++ " pass")
  if null failed then return () else exitFailure
