-- SPDX-License-Identifier: Apache-2.0
-- | Phase 4: pure-Haskell ARMv7-A A32 + Thumb-2 C-stub execution oracle.
--
-- The oracle decodes the exact 32-bit machine words emitted by
-- 'Arm32BinaryEncode' (an independent decode path over the same ARM ARM
-- fields, cross-checked against Capstone during development) and executes
-- them with an explicit register file, CPSR flags, IEEE-754 VFP state, RAM
-- and an exclusive monitor. Thumb-2 C callees and @__aeabi_*@ helpers are
-- modelled as host hooks; ARM->Thumb crossings are recorded as events.
module Arm32SimOracle
  ( Mem
  , Cpu (..)
  , HostFn
  , Prog (..)
  , StopReason (..)
  , MicroOp (..)
  , DpOp2 (..)
  , initCpu
  , decode
  , loadProc
  , entryAddr
  , runProc
  , hostReturn
  , readReg
  , writeReg
  , readS
  , writeS
  , readD
  , writeD
  , readMem32
  , writeMem32
  , readMem64
  , writeMem64
  -- * B3 O(N log N) decode helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , showHexWB3
  , isVfpDataNiblB3
  , isMiscNiblB3
  , isMiscTB3
  , isUbfxTB3
  , isExtraLsNiblB3
  , ldmAddrsB3
  ) where

import Data.Bits ((.&.), (.|.), complement, countLeadingZeros, shiftL, shiftR, xor)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word32, Word64, Word8, byteSwap32)
import GHC.Float (castFloatToWord32, castWord32ToFloat, castWord64ToDouble, castDoubleToWord64)

import Arm32BinaryEncode (EncWord (..), collectLabels, encodeProc)
import Arm32ElfInterwork (LinkResult (..), SymInfo (..), applyReloc, relocTarget)
import Arm32Instr

-- | Byte-addressed RAM.
type Mem = Map Word32 Word8

-- | Host hook: simulated Thumb-2 C callee or @__aeabi_*@ helper. Invoked
-- with @lr@ set to the return address; must finish with 'hostReturn'.
type HostFn = Cpu -> Cpu

-- | CPU state. r15 reads as @instrAddr + 8@ (ARM pipeline offset).
data Cpu = Cpu
  { cpuR :: !(Map Int Word32)
  , cpuN :: !Bool
  , cpuZ :: !Bool
  , cpuC :: !Bool
  , cpuV :: !Bool
  , cpuFN :: !Bool -- ^ VFP flags latched by VCMP (moved by VMRS)
  , cpuFZ :: !Bool
  , cpuFC :: !Bool
  , cpuFV :: !Bool
  , cpuS :: !(Map Int Word32) -- ^ s0..s31 bit patterns
  , cpuMem :: !Mem
  , cpuExcl :: !(Maybe Word32) -- ^ exclusive monitor reservation
  , cpuEvents :: ![String] -- ^ interworking \/ host-call trace
  , cpuPc :: !Word32
  , cpuErr :: !(Maybe String)
  , cpuLrStack :: ![Word32] -- ^ saved lr across host-hook calls
  } deriving (Eq, Show)

data Prog = Prog
  { progCode :: !(Map Word32 Word32)
  , progSyms :: !(Map String SymInfo)
  , progHooks :: !(Map String HostFn)
  , progVeneers :: !(Map Word32 String) -- ^ code addr -> hook (ARM->Thumb)
  }

data StopReason
  = SR_Finished -- ^ returned through the sentinel link register
  | SR_Fuel -- ^ fuel exhausted
  | SR_Error !String
  deriving (Eq, Show)


-- | Sentinel return address: BX to it finishes the run.
sentinelLr :: Word32
sentinelLr = 0xFFFFFFFE

initCpu :: Cpu
initCpu =
  Cpu Map.empty False False False False False False False False
    Map.empty Map.empty Nothing [] 0 Nothing []

readReg :: Cpu -> Int -> Word32
readReg cpu r
  | r == 15 = cpuPc cpu + 8 -- ARM pipeline offset
  | otherwise = Map.findWithDefault 0 r (cpuR cpu)

writeReg :: Cpu -> Int -> Word32 -> Cpu
writeReg cpu r v
  | r == 15 = cpu{cpuPc = v}
  | otherwise = cpu{cpuR = Map.insert r v (cpuR cpu)}

-- | Finish a host hook: return through lr.
hostReturn :: Cpu -> Cpu
hostReturn cpu =
  let ret = Map.findWithDefault 0 14 (cpuR cpu)
  in case cpuLrStack cpu of
    saved : rest ->
      cpu{cpuPc = ret, cpuR = Map.insert 14 saved (cpuR cpu), cpuLrStack = rest}
    [] -> cpu{cpuPc = ret}

readMem8 :: Cpu -> Word32 -> Word8
readMem8 cpu a = Map.findWithDefault 0 a (cpuMem cpu)

writeMem8 :: Cpu -> Word32 -> Word8 -> Cpu
writeMem8 cpu a v = cpu{cpuMem = Map.insert a v (cpuMem cpu)}

readMem32 :: Cpu -> Word32 -> Word32
readMem32 cpu a =
  fromIntegral (readMem8 cpu a)
    .|. (fromIntegral (readMem8 cpu (a + 1)) `shiftL` 8)
    .|. (fromIntegral (readMem8 cpu (a + 2)) `shiftL` 16)
    .|. (fromIntegral (readMem8 cpu (a + 3)) `shiftL` 24)

writeMem32 :: Cpu -> Word32 -> Word32 -> Cpu
writeMem32 cpu a v =
  writeMem8
    ( writeMem8
        (writeMem8 (writeMem8 cpu a (fromIntegral v)) (a + 1) (fromIntegral (v `shiftR` 8)))
        (a + 2)
        (fromIntegral (v `shiftR` 16))
    )
    (a + 3)
    (fromIntegral (v `shiftR` 24))

readMem64 :: Cpu -> Word32 -> Word64
readMem64 cpu a =
  fromIntegral (readMem32 cpu a)
    .|. (fromIntegral (readMem32 cpu (a + 4)) `shiftL` 32)

writeMem64 :: Cpu -> Word32 -> Word64 -> Cpu
writeMem64 cpu a v =
  writeMem32 (writeMem32 cpu a (fromIntegral v)) (a + 4) (fromIntegral (v `shiftR` 32))

-- VFP register file: s0..s31 with d[k] = s[2k] ++ s[2k+1].

readS :: Cpu -> Int -> Word32
readS cpu s = Map.findWithDefault 0 (s `mod` 32) (cpuS cpu)

writeS :: Cpu -> Int -> Word32 -> Cpu
writeS cpu s v = cpu{cpuS = Map.insert (s `mod` 32) v (cpuS cpu)}

readD :: Cpu -> Int -> Word64
readD cpu d =
  let k = (d `mod` 32) * 2
  in fromIntegral (readS cpu k) .|. (fromIntegral (readS cpu (k + 1)) `shiftL` 32)

writeD :: Cpu -> Int -> Word64 -> Cpu
writeD cpu d v =
  writeS (writeS cpu (k) (fromIntegral v)) (k + 1) (fromIntegral (v `shiftR` 32))
  where
    k = (d `mod` 32) * 2

-- | Assemble @is@ at @base@, resolving labels and applying relocations
-- against local labels plus @externs@. ARM->Thumb calls record a veneer
-- site; at execution the veneer event fires and control routes to the hook
-- (which models the Thumb-2 callee).
loadProc :: Word32 -> [Instr] -> [(String, SymInfo)] -> Map String HostFn -> Either String Prog
loadProc base is externs hooks = do
  enc <- maybe (Left "unencodable instruction") Right (encodeProc is)
  let labels = collectLabels is
      labelSyms = [(l, SymInfo (base + fromIntegral idx * 4) False) | (l, idx) <- labels]
      syms = Map.fromList (labelSyms ++ externs)
      step (code, veneers) (idx, ew) =
        let waddr = base + fromIntegral idx * 4
        in case ew of
          EWord w -> Right (Map.insert waddr w code, veneers)
          EReloc kind sym ph -> case Map.lookup sym syms of
            Nothing -> Left ("unresolved symbol " ++ sym)
            Just si -> case applyReloc kind si waddr (siteAddend kind ph) ph of
              Patched w -> Right (Map.insert waddr w code, veneers)
              NeedsVeneer -> case Map.lookup sym hooks of
                Just _ ->
                  -- Keep a nop-ish placeholder (mov r0, r0); execution
                  -- dispatches through progVeneers to the hook.
                  Right (Map.insert waddr 0xE1A00000 code, Map.insert waddr sym veneers)
                Nothing -> Left ("Thumb target without hook: " ++ sym)
              RelocError e -> Left e
  (code, veneers) <- linkAll step (Right (Map.empty, Map.empty)) enc
  Right (Prog code syms hooks veneers)
  where
    -- Strict left-to-right link over the encoded words: the accumulator
    -- is forced at every step and the whole word list is traversed even
    -- after the first error, exactly the evaluation order and result of
    -- a strict left fold, spelled as total explicit recursion so the
    -- module stays warning-clean back to GHC 9.8.
    linkAll :: ((Map Word32 Word32, Map Word32 String) -> (Int, EncWord) -> Either String (Map Word32 Word32, Map Word32 String))
            -> Either String (Map Word32 Word32, Map Word32 String)
            -> [(Int, EncWord)]
            -> Either String (Map Word32 Word32, Map Word32 String)
    linkAll _ acc [] = acc
    linkAll f acc ((idx, ew) : rest) =
      let acc' = case acc of
            Left err -> Left err
            Right st -> f st (idx, ew)
      in acc' `seq` linkAll f acc' rest
    -- Assembler-equivalent addend carried by our placeholders. MOVW\/MOVT
    -- placeholders hold imm16 = 0; the canonical (movw, movt, .L, add)
    -- PIC sequence needs A = -16 at the movw site so that
    -- (S+A)-P+(add+8) = S. The movt sits one word later (P is 4 higher),
    -- so its addend is -12 for the same logical value. Branch placeholders
    -- likewise hold imm24 = 0, but a real producer (clang, GAS) emits the
    -- AAELF32 4.6.1.1 PC-bias compensation in the addend (A = -8, i.e. a
    -- 0x..FFFFFE site word), and applyReloc follows rts/linker/Elf.c with
    -- result = (S+A)-P and no extra -8. Inject that producer bias here so
    -- oracle-assembled branches execute exactly onto S, as before.
    siteAddend RK_MOVW_PREL_NC _ = -16
    siteAddend RK_MOVT_PREL _ = -12
    siteAddend k ph = siteAddendWord k ph
    siteAddendWord RK_CALL w = decodeBranch w - 8
    siteAddendWord RK_JUMP24 w = decodeBranch w - 8
    siteAddendWord _ _ = 0
    decodeBranch w =
      let imm24 = fromIntegral (w .&. 0xFFFFFF) :: Int
      in (if imm24 .&. 0x800000 /= 0 then imm24 - 0x1000000 else imm24) * 4

entryAddr :: Prog -> String -> Maybe Word32
entryAddr prog l = fmap symAddr (Map.lookup l (progSyms prog))

-- Decoding: an independent path over the ARM ARM fields. Covers exactly
-- the subset 'Arm32BinaryEncode' emits; anything else is a loud failure.

data MicroOp
  = MDp !Bool !Int !Int !Int !DpOp2 -- ^ S, opcode, dst, rn, operand2
  | MMovw !Int !Word16
  | MMovt !Int !Word16
  | MMul !Bool !Int !Int !Int -- ^ S, dst, m, s
  | MMla !Int !Int !Int !Int -- ^ dst, n, m, acc
  | MMls !Int !Int !Int !Int
  | MLong !Bool !Bool !Bool !Int !Int !Int !Int -- ^ U, A, S, hi, lo, n, m
  | MDiv !Bool !Int !Int !Int -- ^ signed, dst, n, m
  | MMisc !Int !Int !Int -- ^ kind, dst, m
  | MUbfx !Bool !Int !Int !Int !Int -- ^ signed, dst, m, lsb, width
  | MBfi !Int !Int !Int !Int -- ^ dst, m, lsb, width
  | MMem !Bool !Int !Int !Int !Int -- ^ isLoad, kind, dst, base, off
  | MLdm !Bool !Int ![Int] -- ^ isLoad, base, regs
  | MBranch !Int !Bool -- ^ signed word offset, link
  | MBlx !Int
  | MBx !Int
  | MLdrex !Int !Int !Int -- ^ size, dst, addr
  | MStrex !Int !Int !Int !Int -- ^ size, status, src, addr
  | MLdrexd !Int !Int !Int -- ^ dstLo, dstHi, addr
  | MStrexd !Int !Int !Int !Int -- ^ status, srcLo, srcHi, addr
  | MClrex
  | MDmb
  | MPld
  | MVArith !Int !Int !Int !Int !Int -- ^ op, sz01, dst, a, b (semantic regs)
  | MVUnary !Int !Int !Int !Int -- ^ op, sz01, dst, src
  | MVCmp !Bool !Int !Int !Int -- ^ E, sz01, a, b
  | MVMrs
  | MVcvt !Int !Int !Int -- ^ kind, fieldA(dst-side), fieldB(src-side)
  | MVmovCS !Int !Int -- ^ single, core (core -> VFP)
  | MVmovSC !Int !Int -- ^ core, single (VFP -> core)
  | MVmovD2C !Int !Int !Int -- ^ core1, core2, double (VFP -> core)
  | MVmovC2D !Int !Int !Int -- ^ double, core1, core2 (core -> VFP)
  | MVmem !Bool !Bool !Int !Int !Int -- ^ isLoad, isDouble, reg, base, off
  deriving (Eq, Show)

data DpOp2
  = DImm !Word32
  | DRegS !Int !Int !Int -- ^ rm, shift type 0-3, amount-or-rs
  | DRegRS !Int !Int !Int -- ^ rm, shift type, rs (register shift)
  deriving (Eq, Show)

-- VFP arithmetic ops.
vAdd, vSub, vMul, vDiv :: Int
vAdd = 0
vSub = 1
vMul = 2
vDiv = 3

-- VFP unary ops.
vNeg, vAbs, vSqrt, vMov :: Int
vNeg = 0
vAbs = 1
vSqrt = 2
vMov = 3

-- Misc unary kinds.
mClz, mRbit, mRev, mRev16, mUxtb, mUxth, mSxtb, mSxth :: Int
mClz = 0
mRbit = 1
mRev = 2
mRev16 = 3
mUxtb = 4
mUxth = 5
mSxtb = 6
mSxth = 7

-- Memory kinds.
kWord, kByte, kHalf, kSByte, kSHalf, kDouble :: Int
kWord = 0
kByte = 1
kHalf = 2
kSByte = 3
kSHalf = 4
kDouble = 5

-- Exclusive sizes (doubleword exclusives carry no size field).
xWord, xHalf, xByte :: Int
xWord = 0
xHalf = 1
xByte = 2

-- VCVT kinds.
cF64F32, cF32F64, cF64S32, cF64U32, cS32F64, cU32F64, cF32S32, cF32U32, cS32F32, cU32F32 :: Int
cF64F32 = 0
cF32F64 = 1
cF64S32 = 2
cF64U32 = 3
cS32F64 = 4
cU32F64 = 5
cF32S32 = 6
cF32U32 = 7
cS32F32 = 8
cU32F32 = 9

-- | Decode one machine word. 'Nothing' = outside the emitted subset.
decode :: Word32 -> Maybe MicroOp
decode w
  | top3 == 0x5 = decodeBranch
  | (w .&. 0x0FFFFFF0) == 0x012FFF30 = Just (MBlx (fromIntegral w .&. 0xF))
  | (w .&. 0x0FFFFFF0) == 0x012FFF10 = Just (MBx (fromIntegral w .&. 0xF))
  | (w .&. 0x0FF00000) == 0x03000000 =
      Just (MMovw (fromIntegral ((w `shiftR` 12) .&. 0xF)) (imm16 w))
  | (w .&. 0x0FF00000) == 0x03400000 =
      Just (MMovt (fromIntegral ((w `shiftR` 12) .&. 0xF)) (imm16 w))
  | (w .&. 0x0FFFFFFF) == 0x057FF05B = Just MDmb -- before isPld: same top byte
  | (w .&. 0x0FFFFFFF) == 0x057FF01F = Just MClrex -- before isPld: same top byte
  | isPld = Just MPld
  | isVfpMem = decodeVfpMem w
  | isVfpMov2 = decodeVfpMov2 w
  | Just op <- tryVfpData = Just op
  | isVfpMov1 = decodeVfpMov1 w
  | (w .&. 0x0FFFFFFF) == 0x0EF1FA10 = Just MVMrs
  | Just op <- tryExcl = Just op
  | isDiv = decodeDiv w
  | Just op <- tryMisc = Just op
  | isUbfx = decodeUbfx w
  | isLdm = decodeLdm w
  | Just op <- tryMul = Just op
  | Just op <- tryExtraLS = Just op
  | top2 == 0x0 = decodeDp w
  | top2 == 0x1 = decodeLS w
  | otherwise = Nothing
  where
    top2 = (w `shiftR` 26) .&. 0x3
    top3 = (w `shiftR` 25) .&. 0x7
    imm16 v = fromIntegral (((v `shiftR` 16) .&. 0xF) `shiftL` 12 .|. (v .&. 0xFFF)) :: Word16
    isPld = (w .&. 0xFF500000) == 0xF5500000 && ((w `shiftR` 12) .&. 0xF) == 0xF
    isVfpMem = top3 == 0x6 && ((w `shiftR` 24) .&. 1) == 1
    isVfpMov2 = ((w `shiftR` 20) .&. 0xFF) == 0xC4 || ((w `shiftR` 20) .&. 0xFF) == 0xC5
    isVfpData =
      ((w `shiftR` 24) .&. 0xF) == 0xE
        && isVfpDataNiblB3 ((w `shiftR` 20) .&. 0xF)
        && not isVfpMov1
        && (w .&. 0x0FFFFFFF) /= 0x0EF1FA10
    isVfpMov1 =
      ((w `shiftR` 20) .&. 0xFF) == 0xE0
        || ((w `shiftR` 20) .&. 0xFF) == 0xE1
    isExcl =
      let t = (w `shiftR` 20) .&. 0xFF
      in t >= 0x18 && t <= 0x1F
    isDiv =
      let t = (w `shiftR` 20) .&. 0xFF
      in (t == 0x71 || t == 0x73)
        && ((w `shiftR` 12) .&. 0xF) == 0xF
        && ((w `shiftR` 4) .&. 0xF) == 0x1
    isMisc =
      let t = (w `shiftR` 20) .&. 0xFF
      in (t == 0x16 && ((w `shiftR` 12) .&. 0xF) == 0xF)
        || (t == 0x6F && ((w `shiftR` 4) .&. 0xF) == 0x3)
        || (t == 0x6B && isMiscNiblB3 ((w `shiftR` 4) .&. 0xF))
        || (isMiscTB3 t && ((w `shiftR` 4) .&. 0xF) == 0x7)
    isUbfx =
      let t = (w `shiftR` 20) .&. 0xFF
      in isUbfxTB3 t
    isLdm = top3 == 0x4
    isExtraLS =
      ((w `shiftR` 25) .&. 0x7) == 0
        && ((w `shiftR` 22) .&. 1) == 1
        && isExtraLsNiblB3 ((w `shiftR` 4) .&. 0xF)
    -- Fallthrough guards: a predicate may match spuriously (e.g. a MOV
    -- whose top byte falls in the exclusive range), so a 'Nothing' from
    -- the class decoder falls through to the next guard instead of
    -- failing the whole decode.
    tryVfpData = if isVfpData then decodeVfpData w else Nothing
    tryExcl = if isExcl then decodeExcl w else Nothing
    tryMisc = if isMisc then decodeMisc w else Nothing
    tryMul = if isMul then decodeMul w else Nothing
    tryExtraLS = if isExtraLS then decodeExtraLS w else Nothing
    isMul =
      ((w `shiftR` 24) .&. 0xF) == 0
        && ((w `shiftR` 4) .&. 0xF) == 0x9
    decodeBranch =
      let l = ((w `shiftR` 24) .&. 1) == 1
          imm24 = fromIntegral (w .&. 0xFFFFFF) :: Int
          off = (if imm24 .&. 0x800000 /= 0 then imm24 - 0x1000000 else imm24) * 4
      in Just (MBranch off l)

-- Field helpers.
f1512, f1116, f34, f1916, f118, f74, f76 :: Word32 -> Int
f1512 w = fromIntegral ((w `shiftR` 12) .&. 0xF)
f1116 w = fromIntegral ((w `shiftR` 16) .&. 0xF)
f34 w = fromIntegral (w .&. 0xF)
f1916 w = fromIntegral ((w `shiftR` 16) .&. 0xF)
f118 w = fromIntegral ((w `shiftR` 8) .&. 0xF)
f74 w = fromIntegral ((w `shiftR` 4) .&. 0xF)
f76 w = fromIntegral ((w `shiftR` 5) .&. 0x3)

-- | Decode VLDR\/VSTR (arithmetic-style single split).
decodeVfpMem :: Word32 -> Maybe MicroOp
decodeVfpMem w = Just (MVmem isLoad isDouble reg base off)
  where
    isLoad = ((w `shiftR` 20) .&. 1) == 1
    isDouble = ((w `shiftR` 8) .&. 1) == 1
    lo = f1512 w
    reg
      | isDouble = fromIntegral ((w `shiftR` 22) .&. 1) * 16 + lo
      | otherwise = lo * 2 + fromIntegral ((w `shiftR` 22) .&. 1)
    base = f1916 w
    imm8 = fromIntegral (w .&. 0xFF) :: Int
    off = (if ((w `shiftR` 23) .&. 1) == 1 then 1 else -1) * imm8 * 4

-- | Single from a 5-bit field (inverse of the arithmetic-style split).
sem5 :: Int -> Int
sem5 v = ((v .&. 0xF) * 2) + ((v `shiftR` 4) .&. 1)

-- | Decode VMOV between two core registers and a double.
decodeVfpMov2 :: Word32 -> Maybe MicroOp
decodeVfpMov2 w
  | top == 0xC4 = Just (MVmovC2D d r1 r2) -- core -> VFP
  | top == 0xC5 = Just (MVmovD2C r1 r2 d) -- VFP -> core
  | otherwise = Nothing
  where
    top = (w `shiftR` 20) .&. 0xFF
    r2 = f1916 w
    r1 = f1512 w
    d = f34 w + fromIntegral (((w `shiftR` 5) .&. 1) * 16)

-- | Decode VMOV between a core register and a single.
decodeVfpMov1 :: Word32 -> Maybe MicroOp
decodeVfpMov1 w
  | top == 0xE0 = Just (MVmovCS s r) -- core -> VFP single
  | top == 0xE1 = Just (MVmovSC r s) -- VFP single -> core
  | otherwise = Nothing
  where
    top = (w `shiftR` 20) .&. 0xFF
    r = f1512 w
    s = f1916 w * 2 + fromIntegral ((w `shiftR` 7) .&. 1)

-- | Decode VFP data-processing, compare and convert.
decodeVfpData :: Word32 -> Maybe MicroOp
decodeVfpData w = case op of
  0x2 -> arith vMul
  0x3
    | ((w `shiftR` 6) .&. 1) == 0 -> arith vAdd
    | otherwise -> arith vSub
  0x8 -> arith vDiv
  0xB -> ebClass
  _ -> Nothing
  where
    op = (w `shiftR` 20) .&. 0xF
    sz = fromIntegral ((w `shiftR` 8) .&. 1) :: Int
    d5 = fromIntegral (((w `shiftR` 22) .&. 1) * 16 + ((w `shiftR` 12) .&. 0xF)) :: Int
    n5 = fromIntegral (((w `shiftR` 7) .&. 1) * 16 + ((w `shiftR` 16) .&. 0xF)) :: Int
    m5 = fromIntegral (((w `shiftR` 5) .&. 1) * 16 + (w .&. 0xF)) :: Int
    sem v
      | sz == 1 = v
      | otherwise = sem5 v
    arith o = Just (MVArith o sz (sem d5) (sem n5) (sem m5))
    ebClass = case ((w `shiftR` 16) .&. 0xF, (w `shiftR` 8) .&. 0xF, (w .&. 0xC0)) of
      (0x0, 0xB, 0x40) -> Just (MVUnary vMov sz (sem d5) (sem m5))
      (0x0, 0xB, 0xC0) -> Just (MVUnary vAbs sz (sem d5) (sem m5))
      (0x1, 0xB, 0x40) -> Just (MVUnary vNeg sz (sem d5) (sem m5))
      (0x1, 0xB, 0xC0) -> Just (MVUnary vSqrt sz (sem d5) (sem m5))
      (0x4, 0xB, 0x40) -> Just (MVCmp False sz (sem d5) (sem m5))
      (0x4, 0xB, 0xC0) -> Just (MVCmp True sz (sem d5) (sem m5))
      (0x7, 0xA, 0xC0) -> Just (MVcvt cF64F32 d5 m5)
      (0x7, 0xB, 0xC0) -> Just (MVcvt cF32F64 (sem5 d5) m5)
      (0x8, 0xB, 0xC0) -> Just (MVcvt cF64S32 d5 (sem5 m5))
      (0x8, 0xB, 0x40) -> Just (MVcvt cF64U32 d5 (sem5 m5))
      (0xD, 0xB, 0xC0) -> Just (MVcvt cS32F64 (sem5 d5) m5)
      (0xC, 0xB, 0xC0) -> Just (MVcvt cU32F64 (sem5 d5) m5)
      (0x8, 0xA, 0xC0) -> Just (MVcvt cF32S32 (sem5 d5) (sem5 m5))
      (0x8, 0xA, 0x40) -> Just (MVcvt cF32U32 (sem5 d5) (sem5 m5))
      (0xD, 0xA, 0xC0) -> Just (MVcvt cS32F32 (sem5 d5) (sem5 m5))
      (0xC, 0xA, 0xC0) -> Just (MVcvt cU32F32 (sem5 d5) (sem5 m5))
      _ -> Nothing

-- | Decode LDREX\/STREX family.
decodeExcl :: Word32 -> Maybe MicroOp
decodeExcl w = case (top, f74 w, f118 w) of
  (0x19, 0x9, 0xF) -> Just (MLdrex xWord (f1512 w) (f1916 w))
  (0x1D, 0x9, 0xF) -> Just (MLdrex xByte (f1512 w) (f1916 w))
  (0x1F, 0x9, 0xF) -> Just (MLdrex xHalf (f1512 w) (f1916 w))
  (0x1B, 0xD, 0xF) -> Just (MLdrexd (f1512 w) (f34 w) (f1916 w))
  (0x18, 0x9, 0xF) -> Just (MStrex xWord (f1512 w) (f34 w) (f1916 w))
  (0x1C, 0x9, 0xF) -> Just (MStrex xByte (f1512 w) (f34 w) (f1916 w))
  (0x1E, 0x9, 0xF) -> Just (MStrex xHalf (f1512 w) (f34 w) (f1916 w))
  (0x1A, 0xE, _) -> Just (MStrexd (f1512 w) (f118 w) (f34 w) (f1916 w))
  _ -> Nothing
  where
    top = (w `shiftR` 20) .&. 0xFF

-- | Decode SDIV\/UDIV.
decodeDiv :: Word32 -> Maybe MicroOp
decodeDiv w = Just (MDiv isSigned (f1116 w) (f34 w) (fromIntegral ((w `shiftR` 8) .&. 0xF)))
  where
    isSigned = ((w `shiftR` 20) .&. 0xFF) == 0x71

-- | Decode CLZ\/RBIT\/REV\/extends (Rd in bits 15-12).
decodeMisc :: Word32 -> Maybe MicroOp
decodeMisc w
  | top == 0x16 = Just (MMisc mClz (f1512 w) (f34 w))
  | top == 0x6F && f74n == 0x3 = Just (MMisc mRbit (f1512 w) (f34 w))
  | top == 0x6B && f74n == 0x3 = Just (MMisc mRev (f1512 w) (f34 w))
  | top == 0x6B && f74n == 0xB = Just (MMisc mRev16 (f1512 w) (f34 w))
  | top == 0x6A = Just (MMisc mSxtb (f1512 w) (f34 w))
  | top == 0x6B = Just (MMisc mSxth (f1512 w) (f34 w))
  | top == 0x6E = Just (MMisc mUxtb (f1512 w) (f34 w))
  | top == 0x6F = Just (MMisc mUxth (f1512 w) (f34 w))
  | otherwise = Nothing
  where
    top = (w `shiftR` 20) .&. 0xFF
    f74n = f74 w

-- | Decode UBFX\/SBFX\/BFI.
decodeUbfx :: Word32 -> Maybe MicroOp
decodeUbfx w
  | top == 0x7E = Just (MUbfx False (f1512 w) (f34 w) lsb width)
  | top == 0x7A = Just (MUbfx True (f1512 w) (f34 w) lsb width)
  | top == 0x7C = Just (MBfi (f1512 w) (f34 w) lsb width)
  | otherwise = Nothing
  where
    top = (w `shiftR` 20) .&. 0xFF
    lsb = fromIntegral ((w `shiftR` 7) .&. 0x1F)
    width = fromIntegral (((w `shiftR` 16) .&. 0x1F) + 1)

-- | Decode LDM\/STM (no writeback emitted, but handled).
decodeLdm :: Word32 -> Maybe MicroOp
decodeLdm w = Just (MLdm isLoad base regs)
  where
    isLoad = ((w `shiftR` 20) .&. 1) == 1
    base = f1916 w
    regs = [r | r <- [0 .. 15], (w `shiftR` r) .&. 1 == 1]

-- | Decode data-processing (immediate or shifted register).
decodeDp :: Word32 -> Maybe MicroOp
decodeDp w
  | imm = Just (MDp s op d n (DImm (ror (w .&. 0xFF) (2 * rot))))
  | bit4 == 0 =
      Just (MDp s op d n (DRegS m st (fromIntegral ((w `shiftR` 7) .&. 0x1F))))
  | otherwise =
      Just (MDp s op d n (DRegRS m st (fromIntegral ((w `shiftR` 8) .&. 0xF))))
  where
    imm = ((w `shiftR` 25) .&. 1) == 1
    s = ((w `shiftR` 20) .&. 1) == 1
    op = fromIntegral ((w `shiftR` 21) .&. 0xF)
    d = f1512 w
    n = f1916 w
    bit4 = (w `shiftR` 4) .&. 1
    m = f34 w
    st = f76 w
    rot = fromIntegral ((w `shiftR` 8) .&. 0xF) :: Int
    ror v k =
      let k' = k `mod` 32
      in if k' == 0 then v else (v `shiftR` k') .|. (v `shiftL` (32 - k'))

-- | Decode LDR\/STR immediate (word\/byte).
decodeLS :: Word32 -> Maybe MicroOp
decodeLS w = Just (MMem isLoad kind d base off)
  where
    isLoad = ((w `shiftR` 20) .&. 1) == 1
    kind
      | ((w `shiftR` 22) .&. 1) == 1 = kByte
      | otherwise = kWord
    d = f1512 w
    base = f1916 w
    imm12 = fromIntegral (w .&. 0xFFF) :: Int
    off = if ((w `shiftR` 23) .&. 1) == 1 then imm12 else -imm12

-- | Decode halfword\/signed\/dual immediate loads.
decodeExtraLS :: Word32 -> Maybe MicroOp
decodeExtraLS w = case (op, l) of
  -- The L bit selects the group, not the direction: L=1 loads
  -- halfword\/signed, L=0 stores halfword or transfers a doubleword.
  (0xB, True) -> mem True kHalf
  (0xB, False) -> mem False kHalf
  (0xD, True) -> mem True kSByte
  (0xD, False) -> mem True kDouble
  (0xF, True) -> mem True kSHalf
  (0xF, False) -> mem False kDouble
  _ -> Nothing
  where
    op = f74 w
    l = ((w `shiftR` 20) .&. 1) == 1
    imm8 = fromIntegral ((((w `shiftR` 8) .&. 0xF) `shiftL` 4) .|. (w .&. 0xF)) :: Int
    off = if ((w `shiftR` 23) .&. 1) == 1 then imm8 else -imm8
    mem ld k = Just (MMem ld k (f1512 w) (f1916 w) off)

-- | Decode MUL\/MLA\/MLS\/long multiplies.
decodeMul :: Word32 -> Maybe MicroOp
decodeMul w = case ((w `shiftR` 21) .&. 0x7, s) of
  (0x0, _) -> Just (MMul s d m n)
  (0x1, _) -> Just (MMla d n m a)
  (0x3, _) -> Just (MMls d n m a)
  (0x4, _) -> Just (MLong False False s d a n m)
  (0x6, _) -> Just (MLong True False s d a n m)
  (0x5, _) -> Just (MLong False True s d a n m)
  _ -> Nothing
  where
    s = ((w `shiftR` 20) .&. 1) == 1
    d = f1116 w
    a = f1512 w
    n = fromIntegral ((w `shiftR` 8) .&. 0xF)
    m = f34 w

-- | Run from a label with the given registers\/memory and fuel.
runProc :: Prog -> String -> Int -> [(Int, Word32)] -> Mem -> (Cpu, StopReason)
runProc prog entry fuel regs mem = case entryAddr prog entry of
  Nothing -> (initCpu{cpuErr = Just ("no entry " ++ entry)}, SR_Error ("no entry " ++ entry))
  Just addr ->
    let cpu0 =
          initCpu
            { cpuPc = addr
            , cpuR = Map.fromList regs
            , cpuMem = mem
            }
        cpu1 = writeReg cpu0 14 sentinelLr
    in loop fuel cpu1
  where
    loop 0 cpu = (cpu, SR_Fuel)
    loop n cpu
      | Just e <- cpuErr cpu = (cpu, SR_Error e)
      | cpuPc cpu == sentinelLr = (cpu, SR_Finished)
      | otherwise = case Map.lookup (cpuPc cpu) (progCode prog) of
          Nothing -> (cpu{cpuErr = Just "pc fell off code"}, SR_Error "pc fell off code")
          Just w -> loop (n - 1) (stepProg prog (cpuPc cpu) w cpu)

-- Execution.

-- | Condition check from the top 4 bits.
condHolds :: Cpu -> Word32 -> Bool
condHolds cpu cond = case cond of
  0x0 -> cpuZ cpu
  0x1 -> not (cpuZ cpu)
  0x2 -> cpuC cpu
  0x3 -> not (cpuC cpu)
  0x4 -> cpuN cpu
  0x5 -> not (cpuN cpu)
  0x6 -> cpuV cpu
  0x7 -> not (cpuV cpu)
  0x8 -> cpuC cpu && not (cpuZ cpu)
  0x9 -> not (cpuC cpu) || cpuZ cpu
  0xA -> cpuN cpu == cpuV cpu
  0xB -> cpuN cpu /= cpuV cpu
  0xC -> not (cpuZ cpu) && cpuN cpu == cpuV cpu
  0xD -> cpuZ cpu || cpuN cpu /= cpuV cpu
  0xE -> True
  _ -> False -- 0xF NV: never

-- | Hook lookup by execution address (Thumb bit stripped at call sites).
hookAt :: Prog -> Word32 -> Maybe (String, HostFn)
hookAt prog target =
  case [ (name, hook)
       | (name, si) <- Map.toList (progSyms prog)
       , Just hook <- [Map.lookup name (progHooks prog)]
       , relocTarget si == target
       ] of
    (h : _) -> Just h
    [] -> Nothing

callSetup :: Word32 -> String -> Cpu -> Cpu
callSetup ret ev cpu =
  cpu
    { cpuR = Map.insert 14 ret (cpuR cpu)
    , cpuEvents = ev : cpuEvents cpu
    , cpuLrStack = Map.findWithDefault 0 14 (cpuR cpu) : cpuLrStack cpu
    }

-- | Execute one instruction. Returns the cpu and whether pc was set.
stepProg :: Prog -> Word32 -> Word32 -> Cpu -> Cpu
stepProg prog addr w cpu
  | Just _ <- cpuErr cpu = cpu
  | Just sym <- Map.lookup addr (progVeneers prog) =
      case Map.lookup sym (progHooks prog) of
        Just hook -> hook (callSetup (addr + 4) ("veneer:" ++ sym) cpu)
        Nothing -> cpu{cpuErr = Just ("veneer without hook: " ++ sym)}
  | not (condHolds cpu ((w `shiftR` 28) .&. 0xF)) = cpu{cpuPc = addr + 4}
  | otherwise = case decode w of
      Nothing -> cpu{cpuErr = Just ("bad instruction 0x" ++ showHexW w)}
      Just op ->
        let (cpu', jumped) = execOp prog addr op cpu
        in if jumped then cpu' else cpu'{cpuPc = addr + 4}

-- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: total nibble rendering;
-- 'hexNibble' agrees with the old 16-entry table on @0 .. 15@ and maps
-- anything else to @'?'@ instead of the partial '(!!)'.
showHexW :: Word32 -> String
showHexW v = reverse (take 8 (digits v ++ repeat '0'))
  where
    digits 0 = "0"
    digits x =
      let (q, r) = x `divMod` 16
      in hexNibble (fromIntegral r) : if q == 0 then [] else digits q
    hexNibble :: Int -> Char
    hexNibble r
      | r >= 0 && r <= 9 = toEnum (fromEnum '0' + r)
      | r >= 10 && r <= 15 = toEnum (fromEnum 'A' + r - 10)
      | otherwise = '?'

-- 32-bit add\/subtract with carry and overflow.
addCarry :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
addCarry a b cin =
  let s = toInteger a + toInteger b + (if cin then 1 else 0) :: Integer
      r = fromIntegral s :: Word32
      sa = (a `shiftR` 31) .&. 1
      sb = (b `shiftR` 31) .&. 1
      sr = (r `shiftR` 31) .&. 1
  in (r, s > 0xFFFFFFFF, sa == sb && sr /= sa)

subCarry :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
subCarry a b cin =
  let d = toInteger a - toInteger b - (if cin then 0 else 1) :: Integer
      r = fromIntegral (d `mod` 0x100000000) :: Word32
      sa = (a `shiftR` 31) .&. 1
      sb = (b `shiftR` 31) .&. 1
      sr = (r `shiftR` 31) .&. 1
  in (r, d >= 0, sa /= sb && sr /= sa)

setNZ :: Cpu -> Word32 -> Cpu
setNZ cpu r = cpu{cpuN = (r `shiftR` 31) .&. 1 == 1, cpuZ = r == 0}

setNZFrom :: Cpu -> Word64 -> Cpu
setNZFrom cpu r = cpu{cpuN = (r `shiftR` 63) .&. 1 == 1, cpuZ = r == 0}

-- | Shifted operand value plus shifter carry (Nothing = C unchanged).
shiftOp :: Cpu -> DpOp2 -> (Word32, Maybe Bool)
shiftOp cpu o = case o of
  DImm v -> (v, Nothing)
  DRegS m t amt -> shiftImm (readReg cpu m) t amt
  DRegRS m t rs -> shiftReg (readReg cpu m) t (readReg cpu rs .&. 0xFF)
  where
    bit k v = ((v `shiftR` k) .&. 1) == 1
    shiftImm rm t n = case t of
      0 -> if n == 0 then (rm, Nothing) else (rm `shiftL` n, Just (bit (32 - n) rm))
      1
        | n == 0 -> (0, Just (bit 31 rm))
        | otherwise -> (rm `shiftR` n, Just (bit (n - 1) rm))
      2
        | n == 0 ->
            ( if bit 31 rm then 0xFFFFFFFF else 0
            , Just (bit 31 rm)
            )
        | otherwise ->
            ( fromIntegral (((fromIntegral rm :: Int32) `shiftR` n) :: Int32)
            , Just (bit (n - 1) rm)
            )
      _ ->
        if n == 0
          then
            ( (if cpuC cpu then 0x80000000 else 0) .|. (rm `shiftR` 1)
            , Just (bit 0 rm)
            )
          else
            let k = n `mod` 32
            in if k == 0
               then (rm, Just (bit 31 rm))
               else ((rm `shiftR` k) .|. (rm `shiftL` (32 - k)), Just (bit (k - 1) rm))
    shiftReg rm t nRaw =
      let n = fromIntegral nRaw :: Int
      in case t of
        0
          | n == 0 -> (rm, Nothing)
          | n < 32 -> (rm `shiftL` n, Just (bit (32 - n) rm))
          | n == 32 -> (0, Just (bit 0 rm))
          | otherwise -> (0, Just False)
        1
          | n == 0 -> (rm, Nothing)
          | n < 32 -> (rm `shiftR` n, Just (bit (n - 1) rm))
          | n == 32 -> (0, Just (bit 31 rm))
          | otherwise -> (0, Just False)
        2
          | n == 0 -> (rm, Nothing)
          | n < 32 ->
              ( fromIntegral (((fromIntegral rm :: Int32) `shiftR` n) :: Int32)
              , Just (bit (n - 1) rm)
              )
          | otherwise ->
              ( if bit 31 rm then 0xFFFFFFFF else 0
              , Just (bit 31 rm)
              )
        _
          | n == 0 -> (rm, Nothing)
          | otherwise ->
              let k = n `mod` 32
              in if k == 0
                 then (rm, Just (bit 31 rm))
                 else ((rm `shiftR` k) .|. (rm `shiftL` (32 - k)), Just (bit (k - 1) rm))

-- | Data-processing ALU. Logical ops write Rd and, with S, update N\/Z
-- plus the shifter carry; arithmetic ops always write Rd and update
-- N\/Z\/C\/V iff S; test ops never write.
execDp :: Cpu -> Bool -> Int -> Int -> Int -> DpOp2 -> Word32 -> (Cpu, Bool)
execDp cpu s op d n op2 _addr =
  let rn = readReg cpu n
      (opv, shc) = shiftOp cpu op2
      setC c = case shc of
        Just b -> c{cpuC = b}
        Nothing -> c
      wLog r
        | s = (writeReg (setC (setNZ cpu r)) d r, d == 15)
        | otherwise = (writeReg cpu d r, d == 15)
      wArith r c v
        | s = (writeReg (setNZ (cpu{cpuC = c, cpuV = v}) r) d r, d == 15)
        | otherwise = (writeReg cpu d r, d == 15)
      wTest r c v
        | s = (setNZ (cpu{cpuC = c, cpuV = v}) r, False)
        | otherwise = (cpu, False)
  in case op of
    0 -> wLog (rn .&. opv)
    1 -> wLog (rn `xor` opv)
    2 -> let (r, c, v) = subCarry rn opv True in wArith r c v
    3 -> let (r, c, v) = subCarry opv rn True in wArith r c v
    4 -> let (r, c, v) = addCarry rn opv False in wArith r c v
    5 -> let (r, c, v) = addCarry rn opv (cpuC cpu) in wArith r c v
    6 -> let (r, c, v) = subCarry rn opv (cpuC cpu) in wArith r c v
    7 -> let (r, c, v) = subCarry opv rn (cpuC cpu) in wArith r c v
    8 -> let r = rn .&. opv in (setC (setNZ cpu r), False)
    9 -> let r = rn `xor` opv in (setC (setNZ cpu r), False)
    10 -> let (r, c, v) = subCarry rn opv True in wTest r c v
    11 -> let (r, c, v) = addCarry rn opv False in wTest r c v
    12 -> wLog (rn .|. opv)
    13 -> wLog opv
    14 -> wLog (rn .&. complement opv)
    _ -> wLog (complement opv)

-- | Memory transfer execution.
execMem :: Cpu -> Bool -> Int -> Int -> Int -> Int -> (Cpu, Bool)
execMem cpu isLoad kind d base off =
  let addr = readReg cpu base + fromIntegral off
  in case (isLoad, kind) of
    (True, 0) -> (writeReg cpu d (readMem32 cpu addr), False)
    (False, 0) -> (writeMem32 cpu addr (readReg cpu d), False)
    (True, 1) -> (writeReg cpu d (fromIntegral (readMem8 cpu addr)), False)
    (False, 1) ->
      (writeMem8 cpu addr (fromIntegral (readReg cpu d)), False)
    (True, 2) ->
      ( writeReg cpu d (fromIntegral (readMem16 cpu addr))
      , False
      )
    (False, 2) ->
      ( writeMem16 cpu addr (fromIntegral (readReg cpu d) :: Word16)
      , False
      )
    (True, 3) ->
      ( writeReg cpu d (fromIntegral (fromIntegral (readMem8 cpu addr) :: Int8))
      , False
      )
    (True, 4) ->
      ( writeReg cpu d (fromIntegral (fromIntegral (readMem16 cpu addr) :: Int16))
      , False
      )
    (True, 5) ->
      ( writeReg (writeReg cpu d (readMem32 cpu addr)) (d + 1) (readMem32 cpu (addr + 4))
      , False
      )
    (False, 5) ->
      ( writeMem32 (writeMem32 cpu addr (readReg cpu d)) (addr + 4) (readReg cpu (d + 1))
      , False
      )
    _ -> (cpu{cpuErr = Just "bad memory op"}, False)
  where
    readMem16 c a =
      fromIntegral (readMem8 c a)
        .|. (fromIntegral (readMem8 c (a + 1)) `shiftL` 8) ::
        Word16
    writeMem16 c a v =
      writeMem8 (writeMem8 c a (fromIntegral v)) (a + 1) (fromIntegral (v `shiftR` 8))

-- | LDM\/STM (writeback honored, though never emitted). Loading pc
-- counts as a jump.
execLdm :: Cpu -> Bool -> Int -> [Int] -> Word32 -> (Cpu, Bool)
execLdm cpu isLoad base regs _addr =
  let b = readReg cpu base
      addrs = ldmAddrsB3 b (length regs)
      cpu' = loadAll cpu (zip regs addrs)
      cpu'' = storeAll cpu (zip regs addrs)
  in ((if isLoad then cpu' else cpu''), isLoad && 15 `elem` regs)
  where
    -- Strict left-to-right register restore: the CPU state is forced at
    -- every step, exactly the evaluation order and result of a strict
    -- left fold, spelled as total explicit recursion for GHC 9.8 compat.
    loadAll :: Cpu -> [(Int, Word32)] -> Cpu
    loadAll c [] = c
    loadAll c ((r, a) : rest) =
      let c' = writeReg c r (readMem32 c a)
      in c' `seq` loadAll c' rest
    -- Strict left-to-right register spill: forcing discipline mirrors
    -- 'loadAll' above.
    storeAll :: Cpu -> [(Int, Word32)] -> Cpu
    storeAll c [] = c
    storeAll c ((r, a) : rest) =
      let c' = writeMem32 c a (readReg c r)
      in c' `seq` storeAll c' rest

-- | Branch\/call\/return execution with hook dispatch.
execBranch :: Prog -> Word32 -> Int -> Bool -> Cpu -> (Cpu, Bool)
execBranch prog addr off link cpu =
  let target = addr + 8 + fromIntegral off
  in case hookAt prog target of
    Just (name, hook) ->
      (hook (callSetup (addr + 4) ("call:" ++ name) cpu), True)
    Nothing ->
      let cpu' = if link then writeReg cpu 14 (addr + 4) else cpu
      in (cpu'{cpuPc = target}, True)

execBx :: Prog -> Word32 -> Int -> Bool -> Cpu -> (Cpu, Bool)
execBx prog addr r isBlx cpu =
  let t = readReg cpu r
      target = t .&. 0xFFFFFFFE
      cpu' = if isBlx then writeReg cpu 14 (addr + 4) else cpu
  in if (t .&. 1) == 1
     then case hookAt prog target of
       Just (name, hook) ->
         (hook (callSetup (addr + 4) ("bx-to-thumb:" ++ name) cpu'), True)
       Nothing -> (cpu{cpuErr = Just "bx to Thumb without hook"}, True)
     else (cpu'{cpuPc = target}, True)

-- | Exclusive access execution (single-threaded: STREX succeeds unless
-- the reservation was cleared or taken by another address).
execExcl :: Word32 -> MicroOp -> Cpu -> (Cpu, Bool)
execExcl _addr op cpu = case op of
  MLdrex sz d a ->
    let p = readReg cpu a
        v = case sz of
          1 -> fromIntegral (readMem16x cpu p)
          2 -> fromIntegral (readMem8 cpu p)
          _ -> readMem32 cpu p
    in (writeReg cpu{cpuExcl = Just p} d v, False)
  MStrex sz st s a ->
    let p = readReg cpu a
    in if cpuExcl cpu == Just p
       then
         let cpu' = case sz of
               1 -> writeMem16x cpu p (fromIntegral (readReg cpu s) :: Word16)
               2 -> writeMem8 cpu p (fromIntegral (readReg cpu s))
               _ -> writeMem32 cpu p (readReg cpu s)
         in (writeReg cpu'{cpuExcl = Nothing} st 0, False)
       else (writeReg cpu st 1, False)
  MLdrexd dlo dhi a
    | dhi /= dlo + 1 -> (cpu{cpuErr = Just "ldrexd needs consecutive pair"}, False)
    | otherwise ->
        let p = readReg cpu a
        in ( writeReg (writeReg cpu{cpuExcl = Just p} dlo (readMem32 cpu p)) (dlo + 1) (readMem32 cpu (p + 4))
           , False
           )
  MStrexd st slo shi a ->
    let p = readReg cpu a
    in if cpuExcl cpu == Just p
       then
         let cpu' = writeMem32 (writeMem32 cpu p (readReg cpu slo)) (p + 4) (readReg cpu shi)
         in (writeReg cpu'{cpuExcl = Nothing} st 0, False)
       else (writeReg cpu st 1, False)
  _ -> (cpu{cpuErr = Just "bad exclusive op"}, False)
  where
    readMem16x c x =
      fromIntegral (readMem8 c x)
        .|. (fromIntegral (readMem8 c (x + 1)) `shiftL` 8) ::
        Word16
    writeMem16x c x v =
      writeMem8 (writeMem8 c x (fromIntegral v)) (x + 1) (fromIntegral (v `shiftR` 8))

-- | Multiply, divide and misc unary ops.
execMulMisc :: Cpu -> MicroOp -> (Cpu, Bool)
execMulMisc cpu op = case op of
  MMul s d m n ->
    let r = readReg cpu m * readReg cpu n
        cpu' = writeReg cpu d r
    in (flagS s cpu' r, False)
  MMla d n m a ->
    let r = readReg cpu n * readReg cpu m + readReg cpu a
    in (writeReg cpu d r, False)
  MMls d n m a ->
    let r = readReg cpu a - readReg cpu n * readReg cpu m
    in (writeReg cpu d r, False)
  MLong isSigned acc s hi lo n m ->
    let ext v
          | isSigned = fromIntegral (fromIntegral v :: Int32) :: Int64
          | otherwise = fromIntegral v :: Int64
        prod = ext (readReg cpu n) * ext (readReg cpu m)
        base
          | acc =
              (fromIntegral (readReg cpu hi) `shiftL` 32)
                .|. fromIntegral (readReg cpu lo) ::
                Int64
          | otherwise = 0
        r = fromIntegral (prod + base) :: Word64
        cpu' = writeReg (writeReg cpu lo (fromIntegral r)) hi (fromIntegral (r `shiftR` 32))
    in (if s then setNZFrom cpu' r else cpu', False)
  MDiv isSigned d n m ->
    let a = readReg cpu n
        b = readReg cpu m
        r
          | b == 0 = 0
          | isSigned && a == 0x80000000 && b == 0xFFFFFFFF = 0x80000000
          | isSigned =
              fromIntegral ((fromIntegral a :: Int32) `quot` (fromIntegral b :: Int32)) :: Word32
          | otherwise = a `div` b
    in (writeReg cpu d r, False)
  MMisc k d m ->
    let v = readReg cpu m
        r = case k of
          0 -> fromIntegral (countLeadingZeros v) :: Word32
          1 -> bitRev v
          2 -> byteSwap32 v
          3 -> ((v .&. 0xFF00FF00) `shiftR` 8) .|. ((v .&. 0x00FF00FF) `shiftL` 8)
          4 -> v .&. 0xFF
          5 -> v .&. 0xFFFF
          6 -> signExt 0xFF v
          _ -> signExt 0xFFFF v
    in (writeReg cpu d r, False)
  MUbfx isSigned d m lsb width ->
    let mask
          | width == 32 = 0xFFFFFFFF
          | otherwise = (1 `shiftL` width) - 1
        f = (readReg cpu m `shiftR` lsb) .&. mask
        r
          | isSigned && width < 32 && ((f `shiftR` (width - 1)) .&. 1) == 1 =
              f .|. complement mask
          | otherwise = f
    in (writeReg cpu d r, False)
  MBfi d m lsb width ->
    let mask
          | width == 32 = 0xFFFFFFFF
          | otherwise = (1 `shiftL` width) - 1
        cur = readReg cpu d
        r = (cur .&. complement (mask `shiftL` lsb))
          .|. ((readReg cpu m .&. mask) `shiftL` lsb)
    in (writeReg cpu d r, False)
  _ -> (cpu{cpuErr = Just "bad mul/misc op"}, False)
  where
    flagS s c r
      | s = setNZ c r
      | otherwise = c
    signExt b v
      | (v .&. signBit b) /= 0 = v .|. complement b
      | otherwise = v .&. b
    signBit b = (b + 1) `shiftR` 1
    bitRev v = revBits v 0 0
    -- Total strict bit reversal over the 32 bit positions: the running
    -- reversal is forced at every step, identical to a strict left fold
    -- over @[0 .. 31]@, spelled as explicit recursion for GHC 9.8 compat.
    revBits :: Word32 -> Word32 -> Int -> Word32
    revBits w acc k
      | k >= 32 = acc
      | otherwise =
          let acc' = (acc `shiftL` 1) .|. ((w `shiftR` k) .&. 1)
          in acc' `seq` revBits w acc' (k + 1)

-- VFP execution (IEEE-754 via Haskell Double\/Float).

toDouble :: Word64 -> Double
toDouble = castWord64ToDouble

fromDouble :: Double -> Word64
fromDouble = castDoubleToWord64

toFloat :: Word32 -> Float
toFloat = castWord32ToFloat

fromFloat :: Float -> Word32
fromFloat = castFloatToWord32

-- | Truncate toward zero with saturation (oracle choice for out-of-range
-- and NaN inputs; tests use in-range values).
safeTruncD :: Double -> Int32
safeTruncD x
  | isNaN x = 0
  | x >= 2147483647 = 2147483647
  | x <= -2147483648 = -2147483648
  | otherwise = truncate x

safeTruncDU :: Double -> Word32
safeTruncDU x
  | isNaN x = 0
  | x >= 4294967295 = 4294967295
  | x <= 0 = 0
  | otherwise = truncate x

safeTruncF :: Float -> Int32
safeTruncF x
  | isNaN x = 0
  | x >= 2147483647 = 2147483647
  | x <= -2147483648 = -2147483648
  | otherwise = truncate x

safeTruncFU :: Float -> Word32
safeTruncFU x
  | isNaN x = 0
  | x >= 4294967295 = 4294967295
  | x <= 0 = 0
  | otherwise = truncate x

execVfpArith :: Cpu -> Int -> Int -> Int -> Int -> Int -> (Cpu, Bool)
execVfpArith cpu op sz d a b
  | sz == 1 =
      let x = toDouble (readD cpu a)
          y = toDouble (readD cpu b)
          r = case op of
            0 -> x + y
            1 -> x - y
            2 -> x * y
            _ -> x / y
      in (writeD cpu d (fromDouble r), False)
  | otherwise =
      let x = toFloat (readS cpu a)
          y = toFloat (readS cpu b)
          r = case op of
            0 -> x + y
            1 -> x - y
            2 -> x * y
            _ -> x / y
      in (writeS cpu d (fromFloat r), False)

execVfpUnary :: Cpu -> Int -> Int -> Int -> Int -> (Cpu, Bool)
execVfpUnary cpu op sz d m
  | sz == 1 =
      let x = toDouble (readD cpu m)
          r = case op of
            0 -> negate x
            1 -> abs x
            2 -> sqrt x
            _ -> x
      in (writeD cpu d (fromDouble r), False)
  | otherwise =
      let x = toFloat (readS cpu m)
          r = case op of
            0 -> negate x
            1 -> abs x
            2 -> sqrt x
            _ -> x
      in (writeS cpu d (fromFloat r), False)

-- | VCMP: unordered (any NaN) reads as N=0,Z=0,C=1,V=0.
execVfpCmp :: Cpu -> Bool -> Int -> Int -> Int -> (Cpu, Bool)
execVfpCmp cpu _e sz a b
  | sz == 1 =
      let x = toDouble (readD cpu a)
          y = toDouble (readD cpu b)
      in (setVFlags cpu (fcmp x y), False)
  | otherwise =
      let x = toFloat (readS cpu a)
          y = toFloat (readS cpu b)
      in (setVFlags cpu (fcmp x y), False)
  where
    fcmp x y
      -- Unordered (NaN): NZCV = 0011, so GT/LT/EQ are false while HI,
      -- NE, CS, VS and PL observe the C/V bits. This matches silicon.
      | isNaN x || isNaN y = (False, False, True, True)
      | x == y = (False, True, True, False)
      | x < y = (True, False, False, False)
      | otherwise = (False, False, True, False)
    setVFlags c (fn, fz, fc, fv) = c{cpuFN = fn, cpuFZ = fz, cpuFC = fc, cpuFV = fv}

execVfpCvt :: Cpu -> Int -> Int -> Int -> (Cpu, Bool)
execVfpCvt cpu kind a b = case kind of
  0 -> (writeD cpu a (fromDouble (realToFrac (toFloat (readS cpu b)) :: Double)), False)
  1 -> (writeS cpu a (fromFloat (realToFrac (toDouble (readD cpu b)) :: Float)), False)
  2 -> (writeD cpu a (fromDouble (fromIntegral (fromIntegral (readS cpu b) :: Int32) :: Double)), False)
  3 -> (writeD cpu a (fromDouble (fromIntegral (readS cpu b) :: Double)), False)
  4 -> (writeS cpu a (fromIntegral (safeTruncD (toDouble (readD cpu b))) :: Word32), False)
  5 -> (writeS cpu a (safeTruncDU (toDouble (readD cpu b))), False)
  6 -> (writeS cpu a (fromFloat (fromIntegral (fromIntegral (readS cpu b) :: Int32) :: Float)), False)
  7 -> (writeS cpu a (fromFloat (fromIntegral (readS cpu b) :: Float)), False)
  8 -> (writeS cpu a (fromIntegral (safeTruncF (toFloat (readS cpu b))) :: Word32), False)
  _ -> (writeS cpu a (safeTruncFU (toFloat (readS cpu b))), False)

-- | Top-level MicroOp dispatch.
execOp :: Prog -> Word32 -> MicroOp -> Cpu -> (Cpu, Bool)
execOp prog addr op cpu = case op of
  MDp s o d n op2 -> execDp cpu s o d n op2 addr
  MMovw d v -> (writeReg cpu d (fromIntegral v), d == 15)
  MMovt d v ->
    let lo = readReg cpu d .&. 0xFFFF
    in (writeReg cpu d (lo .|. (fromIntegral v `shiftL` 16)), d == 15)
  MBranch off link -> execBranch prog addr off link cpu
  MBlx r -> execBx prog addr r True cpu
  MBx r -> execBx prog addr r False cpu
  MLdm ld base regs -> execLdm cpu ld base regs addr
  MMem ld k d base off -> execMem cpu ld k d base off
  MLdrex {} -> execExcl addr op cpu
  MStrex {} -> execExcl addr op cpu
  MLdrexd {} -> execExcl addr op cpu
  MStrexd {} -> execExcl addr op cpu
  MClrex -> (cpu{cpuExcl = Nothing}, False)
  MDmb -> (cpu, False)
  MPld -> (cpu, False)
  MMul {} -> execMulMisc cpu op
  MMla {} -> execMulMisc cpu op
  MMls {} -> execMulMisc cpu op
  MLong {} -> execMulMisc cpu op
  MDiv {} -> execMulMisc cpu op
  MMisc {} -> execMulMisc cpu op
  MUbfx {} -> execMulMisc cpu op
  MBfi {} -> execMulMisc cpu op
  MVArith o sz d a b -> execVfpArith cpu o sz d a b
  MVUnary o sz d m -> execVfpUnary cpu o sz d m
  MVCmp e sz a b -> execVfpCmp cpu e sz a b
  MVMrs -> (cpu{cpuN = cpuFN cpu, cpuZ = cpuFZ cpu, cpuC = cpuFC cpu, cpuV = cpuFV cpu}, False)
  MVcvt k a b -> execVfpCvt cpu k a b
  MVmovCS s r -> (writeS cpu s (readReg cpu r), False)
  MVmovSC r s -> (writeReg cpu r (readS cpu s), False)
  MVmovD2C r1 r2 d ->
    ( writeReg (writeReg cpu r1 (fromIntegral (readD cpu d))) r2 (fromIntegral (readD cpu d `shiftR` 32))
    , False
    )
  MVmovC2D d r1 r2 ->
    ( writeD cpu d (fromIntegral (readReg cpu r1) .|. (fromIntegral (readReg cpu r2) `shiftL` 32))
    , False
    )
  MVmem ld isDouble reg base off ->
    let p = readReg cpu base + fromIntegral off
    in if ld
       then
         ( (if isDouble then writeD cpu reg (readMem64 cpu p) else writeS cpu reg (readMem32 cpu p))
         , False
         )
       else
         ( (if isDouble then writeMem64 cpu p (readD cpu reg) else writeMem32 cpu p (readS cpu reg))
         , False
         )

-- ---------------------------------------------------------------------------
-- B3 O(N log N) decode helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above rescan per instruction and per word:
-- 'decode' allocates a fresh tiny candidate list for every nibble
-- @elem@ test on every decoded word, 'execLdm' recomputes the
-- register count per address, and 'showHexW' renders nibbles with a
-- @divMod@ chain plus @reverse . take 8 . (++ repeat '0')@.
--
-- The @B3@ entry points below return exactly identical results while
-- replacing the rescans with constant-time single passes:
-- 'isVfpDataNiblB3'\/'isMiscNiblB3'\/'isMiscTB3'\/'isUbfxTB3'\/
-- 'isExtraLsNiblB3' are direct comparisons instead of per-word list
-- allocations, 'ldmAddrsB3' computes the count once, and
-- 'showHexWB3' renders exactly eight nibbles with shifts and masks.
-- The decode path is rewired to the B3 predicates; nibble rendering
-- and address generation are shared. No new flags, no
-- benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Eight uppercase hex nibbles of a word, most significant first.
-- Identical output to 'showHexW'.
showHexWB3 :: Word32 -> String
showHexWB3 v = map nibB3 [7, 6 .. 0]
  where
    nibB3 :: Int -> Char
    nibB3 i = hexDigitB3 (fromIntegral ((v `shiftR` (4 * i)) .&. 0xF))
    hexDigitB3 :: Int -> Char
    hexDigitB3 r
      | r >= 0 && r <= 9 = toEnum (fromEnum '0' + r)
      | otherwise = toEnum (fromEnum 'A' + r - 10)

-- | VFP data-processing class nibble. Agrees with the legacy
-- @`elem` [0x2, 0x3, 0x8, 0xB]@ test.
isVfpDataNiblB3 :: Word32 -> Bool
isVfpDataNiblB3 n = n == 0x2 || n == 0x3 || n == 0x8 || n == 0xB

-- | Miscellaneous-class low nibble. Agrees with @`elem` [0x3, 0xB]@.
isMiscNiblB3 :: Word32 -> Bool
isMiscNiblB3 n = n == 0x3 || n == 0xB

-- | Miscellaneous-class top byte. Agrees with
-- @`elem` [0x6A, 0x6B, 0x6E, 0x6F]@.
isMiscTB3 :: Word32 -> Bool
isMiscTB3 t = t == 0x6A || t == 0x6B || t == 0x6E || t == 0x6F

-- | UBFX top byte. Agrees with @`elem` [0x7E, 0x7A, 0x7C]@.
isUbfxTB3 :: Word32 -> Bool
isUbfxTB3 t = t == 0x7E || t == 0x7A || t == 0x7C

-- | Extra load\/store low nibble. Agrees with
-- @`elem` [0xB, 0xD, 0xF]@.
isExtraLsNiblB3 :: Word32 -> Bool
isExtraLsNiblB3 n = n == 0xB || n == 0xD || n == 0xF

-- | LDM\/STM word addresses from a base and register count in one
-- pass. Identical output to the legacy @addrs@ binding of 'execLdm'.
ldmAddrsB3 :: Word32 -> Int -> [Word32]
ldmAddrsB3 b n = [b + fromIntegral (k * 4) | k <- [0 .. n - 1]]
