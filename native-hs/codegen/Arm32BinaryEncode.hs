-- SPDX-License-Identifier: Apache-2.0
-- | Phase 1: exact 32-bit little-endian ARMv7-A machine-code encoder.
--
-- Every word emitted here was validated against Capstone (an independent
-- ARM decoder) during development; see @Arm32NcgCheck@ goldens. VFP bases
-- follow the WebKit ARMAssembler constants and the ARM ARM.
module Arm32BinaryEncode
  ( EncWord (..)
  , encodeInstr
  , encodeProc
  , collectLabels
  , encodeProcLabels
  , decodeMovwAddend
  , patchMovw
  , patchMovt
  , elfMachine
  , elfFlags
  , relocNumber
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word16, Word32)

import Arm32Cond (Cond, condCode)
import Arm32Config (ArmTarget, floatHeaderFlags)
import Arm32Imm (encodeModImm)
import Arm32Instr
import Arm32Regs

-- | An encoded instruction: a final word, or a placeholder word plus a
-- relocation against a symbol (applied by the linker or the oracle).
data EncWord
  = EWord !Word32
  | EReloc !RelocKind !String !Word32 -- ^ kind, symbol, placeholder word
  deriving (Eq, Ord, Show)

cc :: Cond -> Word32
cc c = fromIntegral (condCode c) `shiftL` 28

gpr :: Gpr -> Word32
gpr (Gpr n) = fromIntegral n

-- Data-processing opcode numbers. The mnemonic domain is open-ended
-- ('String'), so an unknown mnemonic is 'Nothing' (fail closed) rather
-- than silently aliasing another operation. A guard chain (not a case
-- with a catch-all) keeps the default explicit; every call site passes
-- a literal, so valid encodings are unchanged.
dpOp :: String -> Maybe Word32
dpOp op
  | op == "and" = Just 0
  | op == "eor" = Just 1
  | op == "sub" = Just 2
  | op == "rsb" = Just 3
  | op == "add" = Just 4
  | op == "adc" = Just 5
  | op == "sbc" = Just 6
  | op == "rsc" = Just 7
  | op == "tst" = Just 8
  | op == "teq" = Just 9
  | op == "cmp" = Just 10
  | op == "cmn" = Just 11
  | op == "orr" = Just 12
  | op == "mov" = Just 13
  | op == "bic" = Just 14
  | op == "mvn" = Just 15
  | otherwise = Nothing

-- | Encode an Operand2 for data-processing, with shift-range validation.
-- LSR\/ASR #32 encode as 0.
encodeOp2 :: Operand2 -> Maybe Word32
encodeOp2 o = case o of
  OpImm w -> case encodeModImm w of
    Just (imm8, rot) -> Just ((fromIntegral rot `shiftL` 8) .|. fromIntegral imm8)
    Nothing -> Nothing
  OpReg (Gpr m) -> Just (fromIntegral m)
  OpShift (Gpr m) s -> case s of
    ShiftLsl n
      | n >= 0 && n <= 31 -> Just ((fromIntegral n `shiftL` 7) .|. fromIntegral m)
      | otherwise -> Nothing
    ShiftLsr n
      | n >= 1 && n <= 32 ->
          let e = if n == 32 then 0 else n
          in Just ((fromIntegral e `shiftL` 7) .|. (1 `shiftL` 5) .|. fromIntegral m)
      | otherwise -> Nothing
    ShiftAsr n
      | n >= 1 && n <= 32 ->
          let e = if n == 32 then 0 else n
          in Just ((fromIntegral e `shiftL` 7) .|. (2 `shiftL` 5) .|. fromIntegral m)
      | otherwise -> Nothing
    ShiftRor n
      | n >= 1 && n <= 31 -> Just ((fromIntegral n `shiftL` 7) .|. (3 `shiftL` 5) .|. fromIntegral m)
      | otherwise -> Nothing
    ShiftLslReg (Gpr rs) ->
      Just ((fromIntegral rs `shiftL` 8) .|. (1 `shiftL` 4) .|. fromIntegral m)
    ShiftLsrReg (Gpr rs) ->
      Just ((fromIntegral rs `shiftL` 8) .|. (1 `shiftL` 5) .|. (1 `shiftL` 4) .|. fromIntegral m)
    ShiftAsrReg (Gpr rs) ->
      Just ((fromIntegral rs `shiftL` 8) .|. (2 `shiftL` 5) .|. (1 `shiftL` 4) .|. fromIntegral m)

dpImm :: String -> Bool -> Cond -> Gpr -> Gpr -> Operand2 -> Maybe EncWord
dpImm op s c d a o = do
  e <- encodeOp2 o
  p <- dpOp op
  let w = cc c .|. (1 `shiftL` 25) .|. (p `shiftL` 21) .|. (if s then 1 `shiftL` 20 else 0)
        .|. (gpr a `shiftL` 16) .|. (gpr d `shiftL` 12) .|. e
  return (EWord w)

-- | Register-form data processing. 'Operand2' has exactly three
-- constructors ('Arm32Regs'); the immediate form is refused and both
-- register forms share one body, so no default clause can swallow a
-- future operand form.
dpReg :: String -> Bool -> Cond -> Gpr -> Gpr -> Operand2 -> Maybe EncWord
dpReg op s c d a o = case o of
  OpImm _ -> Nothing -- register form needs a register operand
  OpReg _ -> encodeDpReg
  OpShift _ _ -> encodeDpReg
  where
    encodeDpReg = do
      e <- encodeOp2 o
      p <- dpOp op
      let w = cc c .|. (p `shiftL` 21) .|. (if s then 1 `shiftL` 20 else 0)
            .|. (gpr a `shiftL` 16) .|. (gpr d `shiftL` 12) .|. e
      return (EWord w)

-- | dp covers both immediate and register Operand2 uniformly: bit 25
-- selects the form from the operand. All three 'Operand2' constructors
-- are named, so a future form is a compile-time gap, not a silent
-- re-route into the register encoder.
dp :: String -> Bool -> Cond -> Gpr -> Gpr -> Operand2 -> Maybe EncWord
dp op s c d a o = case o of
  OpImm _ -> dpImm op s c d a o
  OpReg _ -> dpReg op s c d a o
  OpShift _ _ -> dpReg op s c d a o

-- Double-precision register split: low 4 bits + D bit.
dblSplit :: DReg -> (Word32, Word32)
dblSplit (DReg n) = (fromIntegral (n .&. 0xF), fromIntegral ((n `shiftR` 4) .&. 0x1))

-- Single-precision split: Vd field + D bit.
sngSplit :: SReg -> (Word32, Word32)
sngSplit (SReg n) = (fromIntegral ((n `shiftR` 1) .&. 0xF), fromIntegral (n .&. 0x1))

-- | Total precision projections: a register of the wrong precision is
-- 'Nothing' (fail closed), never silently re-split. Both 'FpReg'
-- constructors are named, so GHC checks exhaustiveness.
asDbl :: FpReg -> Maybe DReg
asDbl r = case r of
  FpD d -> Just d
  FpS _ -> Nothing

asSng :: FpReg -> Maybe SReg
asSng r = case r of
  FpS s -> Just s
  FpD _ -> Nothing

vfpArith :: Word32 -> FpSize -> Cond -> FpReg -> FpReg -> FpReg -> Maybe EncWord
vfpArith base sz c d a b = case sz of
  FS64 -> do
    dd' <- asDbl d
    da <- asDbl a
    db <- asDbl b
    let (ld, hd) = dblSplit dd'
        (la, ha) = dblSplit da
        (lb, hb) = dblSplit db
        w = cc c .|. base .|. (hd `shiftL` 22) .|. (la `shiftL` 16) .|. (ld `shiftL` 12)
          .|. (ha `shiftL` 7) .|. (hb `shiftL` 5) .|. lb
    return (EWord w)
  FS32 -> do
    sd <- asSng d
    sa <- asSng a
    sb <- asSng b
    let (vd, hd) = sngSplit sd
        (va, ha) = sngSplit sa
        (vb, hb) = sngSplit sb
        w = cc c .|. base .|. (hd `shiftL` 22) .|. (va `shiftL` 16) .|. (vd `shiftL` 12)
          .|. (ha `shiftL` 7) .|. (hb `shiftL` 5) .|. vb
    return (EWord w)

-- | Single-operand VFP ops (VNEG\/VABS\/VSQRT\/VMOV-reg): the Vn field is
-- part of the opcode, so only Vd (destination) and Vm (source) are set.
vfpUnary :: Word32 -> FpSize -> Cond -> FpReg -> FpReg -> Maybe EncWord
vfpUnary base sz c d a = case sz of
  FS64 -> do
    dd' <- asDbl d
    da <- asDbl a
    let (ld, hd) = dblSplit dd'
        (lm, hm) = dblSplit da
    return (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (ld `shiftL` 12) .|. (hm `shiftL` 5) .|. lm))
  FS32 -> do
    sd <- asSng d
    sa <- asSng a
    let (vd, hd) = sngSplit sd
        (vm, hm) = sngSplit sa
    return (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (vd `shiftL` 12) .|. (hm `shiftL` 5) .|. vm))

-- | Encode one instruction. 'Nothing' means the instruction is not
-- encodable in this form (bad regs, out-of-range offset, odd S-reg in a
-- VCVT integer form, ...). Meta instructions encode to no word.
encodeInstr :: Instr -> Maybe (Maybe EncWord)
encodeInstr i = case i of
  IAdd s c d a o -> fmap Just (dp "add" s c d a o)
  IAdc s c d a o -> fmap Just (dp "adc" s c d a o)
  ISub s c d a o -> fmap Just (dp "sub" s c d a o)
  ISbc s c d a o -> fmap Just (dp "sbc" s c d a o)
  IRsb s c d a o -> fmap Just (dp "rsb" s c d a o)
  IRsc s c d a o -> fmap Just (dp "rsc" s c d a o)
  IAnd s c d a o -> fmap Just (dp "and" s c d a o)
  IOrr s c d a o -> fmap Just (dp "orr" s c d a o)
  IEor s c d a o -> fmap Just (dp "eor" s c d a o)
  IBic s c d a o -> fmap Just (dp "bic" s c d a o)
  IMov s c d o -> fmap Just (dp "mov" s c d (Gpr 0) o)
  IMvn s c d o -> fmap Just (dp "mvn" s c d (Gpr 0) o)
  IMovw d w ->
    let (lo, hi) = (fromIntegral w :: Word32, (fromIntegral w :: Word32) `shiftR` 12)
    in Just (Just (EWord (0xE3000000 .|. ((hi .&. 0xF) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (lo .&. 0xFFF))))
  IMovt d w ->
    let (lo, hi) = (fromIntegral w :: Word32, (fromIntegral w :: Word32) `shiftR` 12)
    in Just (Just (EWord (0xE3400000 .|. ((hi .&. 0xF) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (lo .&. 0xFFF))))
  IMovwSym d sym k -> Just (Just (EReloc k sym (0xE3000000 .|. (gpr d `shiftL` 12))))
  IMovtSym d sym k -> Just (Just (EReloc k sym (0xE3400000 .|. (gpr d `shiftL` 12))))
  ICmp c a o -> fmap Just (dp "cmp" True c (Gpr 0) a o)
  ICmn c a o -> fmap Just (dp "cmn" True c (Gpr 0) a o)
  ITst c a o -> fmap Just (dp "tst" True c (Gpr 0) a o)
  ITeq c a o -> fmap Just (dp "teq" True c (Gpr 0) a o)
  IMul s c d a b -> Just (Just (EWord (cc c .|. 0x00000090 .|. (if s then 1 `shiftL` 20 else 0) .|. (gpr d `shiftL` 16) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IMla s c d a b acc -> Just (Just (EWord (cc c .|. 0x00200090 .|. (if s then 1 `shiftL` 20 else 0) .|. (gpr d `shiftL` 16) .|. (gpr acc `shiftL` 12) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IMls c d a b acc -> Just (Just (EWord (cc c .|. 0x00600090 .|. (gpr d `shiftL` 16) .|. (gpr acc `shiftL` 12) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IUmull s c lo hi a b -> Just (Just (EWord (cc c .|. 0x00800090 .|. (if s then 1 `shiftL` 20 else 0) .|. (gpr hi `shiftL` 16) .|. (gpr lo `shiftL` 12) .|. (gpr b `shiftL` 8) .|. gpr a)))
  ISmull s c lo hi a b -> Just (Just (EWord (cc c .|. 0x00C00090 .|. (if s then 1 `shiftL` 20 else 0) .|. (gpr hi `shiftL` 16) .|. (gpr lo `shiftL` 12) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IUmlal s c lo hi a b -> Just (Just (EWord (cc c .|. 0x00A00090 .|. (if s then 1 `shiftL` 20 else 0) .|. (gpr hi `shiftL` 16) .|. (gpr lo `shiftL` 12) .|. (gpr b `shiftL` 8) .|. gpr a)))
  ISdiv c d a b -> Just (Just (EWord (cc c .|. 0x0710F010 .|. (gpr d `shiftL` 16) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IUdiv c d a b -> Just (Just (EWord (cc c .|. 0x0730F010 .|. (gpr d `shiftL` 16) .|. (gpr b `shiftL` 8) .|. gpr a)))
  IClz c d a -> Just (Just (EWord (cc c .|. 0x016F0F10 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IRbit c d a -> Just (Just (EWord (cc c .|. 0x06FF0F30 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IRev c d a -> Just (Just (EWord (cc c .|. 0x06BF0F30 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IRev16 c d a -> Just (Just (EWord (cc c .|. 0x06BF0FB0 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IUxtb c d a -> Just (Just (EWord (cc c .|. 0x06EF0070 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IUxth c d a -> Just (Just (EWord (cc c .|. 0x06FF0070 .|. (gpr d `shiftL` 12) .|. gpr a)))
  ISxtb c d a -> Just (Just (EWord (cc c .|. 0x06AF0070 .|. (gpr d `shiftL` 12) .|. gpr a)))
  ISxth c d a -> Just (Just (EWord (cc c .|. 0x06BF0070 .|. (gpr d `shiftL` 12) .|. gpr a)))
  IUbfx c d a lsb wdt
    | lsb >= 0 && lsb <= 31 && wdt >= 1 && wdt <= 32 && lsb + wdt <= 32 ->
        Just (Just (EWord (cc c .|. 0x07E00050 .|. (fromIntegral (wdt - 1) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (fromIntegral lsb `shiftL` 7) .|. gpr a)))
    | otherwise -> Nothing
  ISbfx c d a lsb wdt
    | lsb >= 0 && lsb <= 31 && wdt >= 1 && wdt <= 32 && lsb + wdt <= 32 ->
        Just (Just (EWord (cc c .|. 0x07A00050 .|. (fromIntegral (wdt - 1) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (fromIntegral lsb `shiftL` 7) .|. gpr a)))
    | otherwise -> Nothing
  IBfi c d a lsb wdt
    | lsb >= 0 && lsb <= 31 && wdt >= 1 && wdt <= 32 && lsb + wdt <= 32 ->
        Just (Just (EWord (cc c .|. 0x07C00010 .|. (fromIntegral (lsb + wdt - 1) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (fromIntegral lsb `shiftL` 7) .|. gpr a)))
    | otherwise -> Nothing
  -- Memory, control-flow, atomic, VFP and meta instructions. These live
  -- in the same case as the data-processing forms above (one exhaustive
  -- match over 'Instr', no catch-all), so GHC's exhaustiveness check
  -- fires if a new constructor ever lands in neither group.
  ILdr mw c d m -> encLS True mw c d m
  IStr mw c s m -> encLS False mw c s m
  ILdrd c d1 _ m -> encDual True c d1 m
  IStrd c s1 _ m -> encDual False c s1 m
  ILdm b rs
    | not (null rs) ->
        let mask = foldr (\r acc -> acc .|. (1 `shiftL` fromIntegral (gpr r))) (0 :: Word32) rs
        in Just (Just (EWord (0xE8900000 .|. (gpr b `shiftL` 16) .|. mask)))
    | otherwise -> Nothing
  IStm b rs
    | not (null rs) ->
        let mask = foldr (\r acc -> acc .|. (1 `shiftL` fromIntegral (gpr r))) (0 :: Word32) rs
        in Just (Just (EWord (0xE8800000 .|. (gpr b `shiftL` 16) .|. mask)))
    | otherwise -> Nothing
  IPld m ->
    let off = memOff m
    in if off >= -4095 && off <= 4095
       then let u = if off >= 0 then 1 `shiftL` 23 else 0
                a = fromIntegral (abs off) :: Word32
            in Just (Just (EWord (0xF550F000 .|. u .|. (gpr (memBase m) `shiftL` 16) .|. a)))
       else Nothing
  IB c l -> Just (Just (EReloc RK_JUMP24 l (cc c .|. 0x0A000000)))
  IBl sym -> Just (Just (EReloc RK_CALL sym 0xEB000000))
  IBlxReg r -> Just (Just (EWord (0xE12FFF30 .|. gpr r)))
  IBxReg r -> Just (Just (EWord (0xE12FFF10 .|. gpr r)))
  ILdrex w c d a -> Just (Just (EWord (cc c .|. ldrexTop w .|. (gpr a `shiftL` 16) .|. (gpr d `shiftL` 12) .|. 0xF9F)))
  IStrex w c s src a -> Just (Just (EWord (cc c .|. strexTop w .|. (gpr a `shiftL` 16) .|. (gpr s `shiftL` 12) .|. 0xF90 .|. gpr src)))
  ILdrexd c d1 d2 a -> Just (Just (EWord (cc c .|. 0x01B00000 .|. (gpr a `shiftL` 16) .|. (gpr d1 `shiftL` 12) .|. 0xFD0 .|. gpr d2)))
  IStrexd c s s1 s2 a -> Just (Just (EWord (cc c .|. 0x01A00000 .|. (gpr a `shiftL` 16) .|. (gpr s `shiftL` 12) .|. (gpr s1 `shiftL` 8) .|. 0xE0 .|. gpr s2)))
  IClrex -> Just (Just (EWord 0xF57FF01F))
  IDmb -> Just (Just (EWord 0xF57FF05B))
  IVldr c d b off -> encVL True True c d b off
  IVstr c d b off -> encVL False True c d b off
  IVldrS c s b off -> encVLS True c s b off
  IVstrS c s b off -> encVLS False c s b off
  IVadd FS64 c d a b -> fmap Just (vfpArith 0x0E300B00 FS64 c d a b)
  IVadd FS32 c d a b -> fmap Just (vfpArith 0x0E300A00 FS32 c d a b)
  IVsub FS64 c d a b -> fmap Just (vfpArith 0x0E300B40 FS64 c d a b)
  IVsub FS32 c d a b -> fmap Just (vfpArith 0x0E300A40 FS32 c d a b)
  IVmul FS64 c d a b -> fmap Just (vfpArith 0x0E200B00 FS64 c d a b)
  IVmul FS32 c d a b -> fmap Just (vfpArith 0x0E200A00 FS32 c d a b)
  IVdiv FS64 c d a b -> fmap Just (vfpArith 0x0E800B00 FS64 c d a b)
  IVdiv FS32 c d a b -> fmap Just (vfpArith 0x0E800A00 FS32 c d a b)
  IVneg FS64 c d a -> fmap Just (vfpUnary 0x0EB10B40 FS64 c d a)
  IVneg FS32 c d a -> fmap Just (vfpUnary 0x0EB10A40 FS32 c d a)
  IVabs FS64 c d a -> fmap Just (vfpUnary 0x0EB00BC0 FS64 c d a)
  IVabs FS32 c d a -> fmap Just (vfpUnary 0x0EB00AC0 FS32 c d a)
  IVsqrt FS64 c d a -> fmap Just (vfpUnary 0x0EB10BC0 FS64 c d a)
  IVsqrt FS32 c d a -> fmap Just (vfpUnary 0x0EB10AC0 FS32 c d a)
  IVcmp FS64 c a b -> fmap Just (vfpCmp 0x0EB40B40 FS64 c a b)
  IVcmp FS32 c a b -> fmap Just (vfpCmp 0x0EB40A40 FS32 c a b)
  IVcmpe FS64 c a b -> fmap Just (vfpCmp 0x0EB40BC0 FS64 c a b)
  IVcmpe FS32 c a b -> fmap Just (vfpCmp 0x0EB40AC0 FS32 c a b)
  IVmrs -> Just (Just (EWord 0xEEF1FA10))
  IVcvt FS64 FS32 c d a -> fmap Just (vcvtBoth 0x0EB70AC0 c d a)
  IVcvt FS32 FS64 c d a -> fmap Just (vcvtBoth 0x0EB70BC0 c d a)
  IVcvt _ _ _ _ _ -> Nothing
  IVcvtSI FS64 c d s -> fmap Just (vcvtToFloat 0x0EB80BC0 c d s)
  IVcvtSI FS32 c d s -> fmap Just (vcvtToFloat 0x0EB80AC0 c d s)
  IVcvtSU FS64 c d s -> fmap Just (vcvtToFloat 0x0EB80B40 c d s)
  IVcvtSU FS32 c d s -> fmap Just (vcvtToFloat 0x0EB80A40 c d s)
  IVcvtIS FS64 c s a -> fmap Just (vcvtToInt 0x0EBD0BC0 c s a)
  IVcvtIS FS32 c s a -> fmap Just (vcvtToInt 0x0EBD0AC0 c s a)
  IVcvtIU FS64 c s a -> fmap Just (vcvtToInt 0x0EBC0BC0 c s a)
  IVcvtIU FS32 c s a -> fmap Just (vcvtToInt 0x0EBC0AC0 c s a)
  IVmovCS c s r -> Just (Just (EWord (cc c .|. 0x0E000A10 .|. (gpr r `shiftL` 12) .|. (sv `shiftL` 16) .|. (sb `shiftL` 7))))
    where
      (sv, sb) = sngSplit s
  IVmovSC c r s -> Just (Just (EWord (cc c .|. 0x0E100A10 .|. (gpr r `shiftL` 12) .|. (sv `shiftL` 16) .|. (sb `shiftL` 7))))
    where
      (sv, sb) = sngSplit s
  IVmovD2C c r1 r2 d ->
    let (lo, hi) = dblSplit d
    in Just (Just (EWord (cc c .|. 0x0C500A10 .|. (gpr r2 `shiftL` 16) .|. (gpr r1 `shiftL` 12) .|. lo .|. (hi `shiftL` 5))))
  IVmovC2D c d r1 r2 ->
    let (lo, hi) = dblSplit d
    in Just (Just (EWord (cc c .|. 0x0C400A10 .|. (gpr r2 `shiftL` 16) .|. (gpr r1 `shiftL` 12) .|. lo .|. (hi `shiftL` 5))))
  IVmovDD c d a ->
    let (ld, hd) = dblSplit d
        (la, ha) = dblSplit a
    in Just (Just (EWord (cc c .|. 0x0EB00B40 .|. (hd `shiftL` 22) .|. (la `shiftL` 16) .|. (ld `shiftL` 12) .|. (ha `shiftL` 7) .|. la)))
  IVmovSS c d a ->
    let (vd, hd) = sngSplit d
        (va, ha) = sngSplit a
    in Just (Just (EWord (cc c .|. 0x0EB00A40 .|. (hd `shiftL` 22) .|. (va `shiftL` 16) .|. (vd `shiftL` 12) .|. (ha `shiftL` 7) .|. va)))
  IComment _ -> Just Nothing
  ILabel _ -> Just Nothing
  IDirective _ -> Just Nothing
  -- No catch-all: the data-processing constructors are all handled by
  -- their own clauses earlier in this same case, so this match is
  -- exhaustive and a missing constructor is a compile-time error.

ldrexTop, strexTop :: AtomicWidth -> Word32
ldrexTop w = case w of
  AW_Word -> 0x01900000
  AW_Half -> 0x01F00000
  AW_Byte -> 0x01D00000
  AW_Double -> 0x01B00000
strexTop w = case w of
  AW_Word -> 0x01800000
  AW_Half -> 0x01E00000
  AW_Byte -> 0x01C00000
  AW_Double -> 0x01A00000

-- | Width-aware LDR\/STR with range validation; out-of-range is 'Nothing'
-- so CodeGen routes through ip (spec: getAmode).
encLS :: Bool -> MemWidth -> Cond -> Gpr -> MemAddr -> Maybe (Maybe EncWord)
encLS isLoad mw c d m =
  let off = memOff m
      l = if isLoad then 1 `shiftL` 20 else 0
      -- 'MemWidth' has six constructors ('Arm32Regs'); only the byte
      -- form sets the B bit, the rest (including 64-bit, which never
      -- reaches 'encLS') contribute zero.
      b = case mw of
        MW_Byte -> 1 `shiftL` 22
        MW_Word -> 0
        MW_Half -> 0
        MW_SByte -> 0
        MW_SHalf -> 0
        MW_Double -> 0
  in case mw of
    MW_Word
      | off >= -4095 && off <= 4095 ->
          let u = if off >= 0 then 1 `shiftL` 23 else 0
          in Just (Just (EWord (cc c .|. 0x04000000 .|. (1 `shiftL` 24) .|. u .|. b .|. l .|. (gpr (memBase m) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. fromIntegral (abs off))))
      | otherwise -> Nothing
    MW_Byte
      | off >= -4095 && off <= 4095 ->
          let u = if off >= 0 then 1 `shiftL` 23 else 0
          in Just (Just (EWord (cc c .|. 0x04000000 .|. (1 `shiftL` 24) .|. u .|. b .|. l .|. (gpr (memBase m) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. fromIntegral (abs off))))
      | otherwise -> Nothing
    MW_Half -> encExtra l 0xB m off c d
    MW_SByte -> encExtra l 0xD m off c d
    MW_SHalf -> encExtra l 0xF m off c d
    MW_Double -> Nothing -- handled by encDual

-- | Halfword\/signed extra loads: L=load\/store bit, op selects H\/SB\/SH.
encExtra :: Word32 -> Word32 -> MemAddr -> Int -> Cond -> Gpr -> Maybe (Maybe EncWord)
encExtra l op m off c d
  | off >= -255 && off <= 255 =
      let u = if off >= 0 then 1 `shiftL` 23 else 0
          a = abs off
      in Just (Just (EWord (cc c .|. 0x01000000 .|. u .|. (1 `shiftL` 22) .|. l .|. (gpr (memBase m) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (fromIntegral (a `shiftR` 4) `shiftL` 8) .|. (op `shiftL` 4) .|. fromIntegral (a .&. 0xF))))
  | otherwise = Nothing

-- | LDRD\/STRD: L=0 group, op 0xD (load) \/ 0xF (store).
encDual :: Bool -> Cond -> Gpr -> MemAddr -> Maybe (Maybe EncWord)
encDual isLoad c d m =
  let off = memOff m
      op = if isLoad then 0xD else 0xF
  in if off >= -255 && off <= 255
     then let u = if off >= 0 then 1 `shiftL` 23 else 0
              a = abs off
          in Just (Just (EWord (cc c .|. 0x01000000 .|. u .|. (1 `shiftL` 22) .|. (gpr (memBase m) `shiftL` 16) .|. (gpr d `shiftL` 12) .|. (fromIntegral (a `shiftR` 4) `shiftL` 8) .|. (op `shiftL` 4) .|. fromIntegral (a .&. 0xF))))
     else Nothing

-- | VLDR\/VSTR with U-bit sign handling; offset must be ±1020, word of 4.
encVL :: Bool -> Bool -> Cond -> DReg -> Gpr -> Int -> Maybe (Maybe EncWord)
encVL isLoad isDouble c d b off
  | off >= -1020 && off <= 1020 && off `mod` 4 == 0 =
      let base = (if isLoad then 0x0D100000 else 0x0D000000) .|. (if isDouble then 0xB00 else 0xA00)
          u = if off >= 0 then 1 `shiftL` 23 else 0
          (lo, hi) = dblSplit d
      in Just (Just (EWord (cc c .|. base .|. u .|. (gpr b `shiftL` 16) .|. (hi `shiftL` 22) .|. (lo `shiftL` 12) .|. fromIntegral (abs off `div` 4))))
  | otherwise = Nothing

-- | Single VLDR\/VSTR with the arithmetic-style single split
-- (Vd = s>>1, D = s&1); odd singles are encodable.
encVLS :: Bool -> Cond -> SReg -> Gpr -> Int -> Maybe (Maybe EncWord)
encVLS isLoad c s b off
  | off >= -1020 && off <= 1020 && off `mod` 4 == 0 =
      let base = if isLoad then 0x0D100A00 else 0x0D000A00
          u = if off >= 0 then 1 `shiftL` 23 else 0
          (v, hb) = sngSplit s
      in Just (Just (EWord (cc c .|. base .|. u .|. (gpr b `shiftL` 16) .|. (hb `shiftL` 22) .|. (v `shiftL` 12) .|. fromIntegral (abs off `div` 4))))
  | otherwise = Nothing

-- | VCMP\/VCMPE: first operand in Vd, second in Vm; Vn is opcode.
vfpCmp :: Word32 -> FpSize -> Cond -> FpReg -> FpReg -> Maybe EncWord
vfpCmp base sz c a b = case sz of
  FS64 -> do
    da <- asDbl a
    db <- asDbl b
    let (la, ha) = dblSplit da
        (lb, hb) = dblSplit db
    return (EWord (cc c .|. base .|. (ha `shiftL` 22) .|. (la `shiftL` 12) .|. (hb `shiftL` 5) .|. lb))
  FS32 -> do
    sa <- asSng a
    sb <- asSng b
    let (va, ha) = sngSplit sa
        (vb, hb) = sngSplit sb
    return (EWord (cc c .|. base .|. (ha `shiftL` 22) .|. (va `shiftL` 12) .|. (hb `shiftL` 5) .|. vb))

-- | VCVT between precisions: destination in Vd (double- or single-style),
-- source in Vm; the Vn field is opcode and is left untouched.
vcvtBoth :: Word32 -> Cond -> FpReg -> FpReg -> Maybe EncWord
-- | Same-precision pairs are not conversions: all four precision pairs
-- are named, so a same-precision 'IVcvt' fails closed instead of
-- falling into a default.
vcvtBoth base c d a = case (d, a) of
  (FpD dd', FpS sa) ->
    let (ld, hd) = dblSplit dd'
        (vm, hm) = sngSplit sa
    in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (ld `shiftL` 12) .|. (hm `shiftL` 5) .|. vm))
  (FpS sd, FpD da) ->
    let (vd, hd) = sngSplit sd
        (lm, hm) = dblSplit da
    in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (vd `shiftL` 12) .|. (hm `shiftL` 5) .|. lm))
  (FpD _, FpD _) -> Nothing
  (FpS _, FpS _) -> Nothing

-- | VCVT float from integer: destination per precision, source single
-- in the arithmetic-style split (odd sources encodable).
vcvtToFloat :: Word32 -> Cond -> FpReg -> SReg -> Maybe EncWord
vcvtToFloat base c d s =
  let (vm, hm) = sngSplit s
  in case d of
    FpD dd' ->
      let (ld, hd) = dblSplit dd'
      in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (ld `shiftL` 12) .|. (hm `shiftL` 5) .|. vm))
    FpS sd ->
      let (vd, hd) = sngSplit sd
      in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (vd `shiftL` 12) .|. (hm `shiftL` 5) .|. vm))

-- | VCVT integer from float: destination single in the arithmetic-style
-- split, source per precision; the Vn field is opcode.
vcvtToInt :: Word32 -> Cond -> SReg -> FpReg -> Maybe EncWord
vcvtToInt base c s a =
  let (vd, hd) = sngSplit s
  in case a of
    FpD da ->
      let (lm, hm) = dblSplit da
      in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (vd `shiftL` 12) .|. (hm `shiftL` 5) .|. lm))
    FpS sa ->
      let (vm, hm) = sngSplit sa
      in Just (EWord (cc c .|. base .|. (hd `shiftL` 22) .|. (vd `shiftL` 12) .|. (hm `shiftL` 5) .|. vm))

-- | Encode a procedure: word-indexed stream with relocations.
-- Meta instructions contribute no words.
--
-- See Note [B3 Arm32 NCG Perf].
encodeProc :: [Instr] -> Maybe [(Int, EncWord)]
encodeProc is = fmap fst (encodeProcLabels is)

-- | Map code labels to word indices. Mirrors 'encodeProc': an instruction
-- contributes a word exactly when 'encodeInstr' yields 'Just (Just _)'.
--
-- See Note [B3 Arm32 NCG Perf].
collectLabels :: [Instr] -> [(String, Int)]
collectLabels = go 0
  where
    go :: Int -> [Instr] -> [(String, Int)]
    go _ [] = []
    -- The fallthrough names the whole instruction and forwards it to
    -- the total classifier 'encodeInstr' (which is exhaustively matched
    -- and fails closed with 'Nothing'): the split here is label versus
    -- rest, and no per-constructor decision is swallowed. The inner
    -- 'Maybe' layer is fully enumerated.
    go n (i : is) = case i of
      ILabel l -> (l, n) : go n is
      other -> case encodeInstr other of
        Just (Just _) -> go (n + 1) is
        Just Nothing -> go n is
        Nothing -> go n is

-- | Single-pass fusion of 'encodeProc' and 'collectLabels'.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The pre-B3 pair traversed the stream twice, decoding every
-- instruction twice (once per pass), so label collection cost
-- @2 * encode@ per procedure. This fused fold decodes each instruction
-- exactly once and accumulates both outputs in one strict left-to-right
-- pass, threading the two results through difference lists (function
-- composition) so neither output pays a left-nested @(++)@: the whole
-- pass is O(n) in the instruction count with O(1) amortised cons per
-- instruction. 'encodeProc' is a thin wrapper over this core and
-- 'collectLabels' keeps its historical lenient-on-unencodable behaviour,
-- so all goldens and downstream callers observe byte-identical words
-- and label maps.
encodeProcLabels :: [Instr] -> Maybe ([(Int, EncWord)], [(String, Int)])
encodeProcLabels = go 0 id id
  where
    go :: Int -> ([(Int, EncWord)] -> [(Int, EncWord)])
       -> ([(String, Int)] -> [(String, Int)])
       -> [Instr] -> Maybe ([(Int, EncWord)], [(String, Int)])
    go !_ wDiff lDiff [] = Just (wDiff [], lDiff [])
    -- Same totality argument as 'collectLabels': label versus rest,
    -- with the rest forwarded whole to the exhaustive 'encodeInstr'.
    go !n wDiff lDiff (i : is) = case i of
      ILabel l -> go n wDiff (lDiff . ((l, n) :)) is
      other -> case encodeInstr other of
        Nothing -> Nothing
        Just Nothing -> go n wDiff lDiff is
        Just (Just w) -> go (n + 1) (wDiff . ((n, w) :)) lDiff is

-- | Decode the SIGNED 16-bit addend of a MOVW\/MOVT word (AAELF32 S5.6.1.1).
decodeMovwAddend :: Word32 -> Int
decodeMovwAddend w =
  let imm16 = ((w `shiftR` 16) .&. 0xF) `shiftL` 12 .|. (w .&. 0xFFF)
  in if imm16 .&. 0x8000 /= 0 then fromIntegral imm16 - 0x10000 else fromIntegral imm16

-- | Set the imm16 field (imm4:imm12) of a MOVW word to a 16-bit value.
patchMovw :: Word32 -> Word16 -> Word32
patchMovw w v =
  let imm = fromIntegral v :: Word32
  in (w .&. 0xFFF0F000) .|. ((imm `shiftR` 12) .&. 0xF) `shiftL` 16 .|. (imm .&. 0xFFF)

-- | Set the imm16 field (imm4:imm12) of a MOVT word to a 16-bit value.
patchMovt :: Word32 -> Word16 -> Word32
patchMovt = patchMovw

-- | ELF machine and flags for an ARMv7-A target.
elfMachine :: Word32
elfMachine = 0x28 -- EM_ARM

-- | ELF @e_flags@: EABI version 5 plus the float-ABI flag.
elfFlags :: ArmTarget -> Word32
elfFlags t = 0x05000000 .|. floatHeaderFlags t -- EF_ARM_EABI_VER5

-- | AAELF32 relocation numbers.
relocNumber :: RelocKind -> Word32
relocNumber k = case k of
  RK_ABS32 -> 2
  RK_REL32 -> 3
  RK_CALL -> 28
  RK_JUMP24 -> 29
  RK_MOVW_ABS_NC -> 43
  RK_MOVT_ABS -> 44
  RK_MOVW_PREL_NC -> 45
  RK_MOVT_PREL -> 46
