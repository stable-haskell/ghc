-- SPDX-License-Identifier: Apache-2.0
-- | Phase 1\/4: 32-bit Cmm lowering, branches, jump tables, PIC and
-- division; dispatches the 64-bit, float, call and atomic lanes.
--
-- Expressions are shallow (post-ANF): operands are registers or literals.
-- The s30 single is reserved as the int\/float convert scratch.
module Arm32CodeGen
  ( Loc (..)
  , Env
  , lookupLoc
  , codegenAllocConfig
  , genStmt
  , genStmts
  , genProc
  , genExpr32
  , genExpr64
  , genAddrOff
  , genFConvOp
  , genFExpr
  , genSoftFExpr
  , genArith32
  , genCondBranch
  , genJumpTable
  , picGotBase
  , picLocal
  , genDivMod
  ) where

import Data.Bits ((.&.))
import Data.Word (Word32, Word64)

import Arm32CmmAst
import Arm32CodeGen64
import Arm32CodeGenAtomic (genCas, genCas64, genRmw)
import Arm32CodeGenCall
import Arm32CodeGenFloat
import Arm32Cond (Cond (..))
import Arm32Config (ArmTarget (..), FloatMode (..))
import Arm32Imm (encodeModImm)
import Arm32Instr
import Arm32LinearRegAlloc (AllocConfig (..), defaultAllocConfig)
import Arm32Regs

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: pre-lowering fragments that used
-- to be concatenated with left-nested @(++)@ chains
-- (@preA ++ preB ++ gen@ re-walks @preA@ per level) are fused with
-- 'append3' (right-associated in one pass, see below); statement and
-- procedure lowering ('genStmts', 'genProc') accumulate through a
-- difference list instead of @concat . mapM@ (which built one list per
-- statement and re-traversed them all in 'concat'). Emitted instruction
-- order and error behaviour are unchanged.
--
-- | Fuse three instruction fragments in a single traversal.
-- @append3 xs ys zs@ emits exactly @xs ++ ys ++ zs@ but walks @xs@
-- and @ys@ once each, where @(xs ++ ys) ++ zs@ would re-walk @xs@.
append3 :: [Instr] -> [Instr] -> [Instr] -> [Instr]
append3 xs ys zs = xs ++ (ys ++ zs)

-- | Where a Cmm vreg lives.
data Loc
  = LocR !Gpr -- ^ 32-bit integer in a GPR
  | LocP !Reg64 -- ^ 64-bit integer (or SOFT float) in a pair
  | LocD !DReg -- ^ Double in a D-register (HARD\/SOFTFP)
  | LocS !SReg -- ^ Float in a single (HARD\/SOFTFP)
  | LocSlot !Int -- ^ Spill slot index (8-byte slots from sp)
  deriving (Eq, Ord, Show)

-- | Virtual-register environment.
type Env = [(String, Loc)]

lookupLoc :: Env -> String -> Either String Loc
lookupLoc env n = case lookup n env of
  Just l -> Right l
  Nothing -> Left ("unbound vreg " ++ n)

-- | Allocator config for lowering: r0-r3 + lr, D-pool by FPU width,
-- minus D15 (its even half s30 is the convert scratch).
codegenAllocConfig :: Bool -> Bool -> AllocConfig
codegenAllocConfig withLr isD32 =
  let base = defaultAllocConfig withLr isD32
  in base {acDRegs = filter (/= DReg 15) (acDRegs base)}

-- | The int\/float convert scratch (even single, always encodable).
scratchS :: SReg
scratchS = SReg 30

-- Shallow 32-bit operand: register or literal.
data Op32 = OpR Gpr | OpLit Word deriving (Eq, Show)

resolveOp32 :: Env -> CmmExpr -> Either String Op32
resolveOp32 env e = case e of
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right (OpR r)
      _ -> Left ("bad 32-bit operand " ++ n)
  CmmLit w -> Right (OpLit w)
  _ -> Left "non-shallow 32-bit operand"

-- | Second-operand resolution: encodable literals stay immediate, anything
-- else is materialised into @tmp@ (literal-pool-free via matConst).
op2of :: Gpr -> Op32 -> ([Instr], Operand2)
op2of tmp o = case o of
  OpR r -> ([], OpReg r)
  OpLit w ->
    let v = fromIntegral w :: Word32
    in case encodeModImm v of
      Just _ -> ([], OpImm v)
      Nothing -> (matConst tmp v, OpReg tmp)

-- | First-operand materialisation is inlined in 'genArith32' via 'op2of'
-- and explicit destination moves; there is no separate helper.

-- | 32-bit ALU\/shift\/bitop lowering into @dst@ (@tmp@ = scratch, use ip).
genArith32 :: MachOp -> Gpr -> Gpr -> Env -> CmmExpr -> CmmExpr -> Either String [Instr]
genArith32 op dst tmp env a b = do
  oa <- resolveOp32 env a
  ob <- resolveOp32 env b
  case op of
    MO_Mul W32 -> case (oa, ob) of
      (OpR ra, OpR rb) -> Right [IMul False C_AL dst ra rb]
      (OpR ra, OpLit w) -> Right (matConst tmp (fromIntegral w) ++ [IMul False C_AL dst ra tmp])
      (OpLit w, OpR rb) -> Right (matConst tmp (fromIntegral w) ++ [IMul False C_AL dst tmp rb])
      _ -> Right (append3 (matConst dst (fromIntegral (litOf oa))) (matConst tmp (fromIntegral (litOf ob))) [IMul False C_AL dst dst tmp])
    MO_Shl W32 -> genShift32 dst tmp env oa ob ShiftLsl ShiftLslReg
    MO_Shr W32 -> genShift32 dst tmp env oa ob ShiftAsr ShiftAsrReg
    MO_UShr W32 -> genShift32 dst tmp env oa ob ShiftLsr ShiftLsrReg
    MO_Neg W32 -> unary (\d r -> [IRsb False C_AL d r (OpImm 0)]) oa
    MO_Not W32 -> unary (\d r -> [IMvn False C_AL d (OpReg r)]) oa
    MO_Clz W32 -> unary (\d r -> [IClz C_AL d r]) oa
    MO_Rbit W32 -> unary (\d r -> [IRbit C_AL d r]) oa
    MO_BSwap W32 -> unary (\d r -> [IRev C_AL d r]) oa
    MO_BSwap W16 -> unary (\d r -> [IRev16 C_AL d r]) oa
    MO_Add W32 -> binary dst tmp oa ob IAdd
    MO_Sub W32 -> binary dst tmp oa ob ISub
    MO_And W32 -> binary dst tmp oa ob IAnd
    MO_Or W32 -> binary dst tmp oa ob IOrr
    MO_Xor W32 -> binary dst tmp oa ob IEor
    MO_Conv W32 W32 -> unary (\d r -> [IMov False C_AL d (OpReg r) | d /= r]) oa
    MO_Conv W32 W8 -> unary (\d r -> [ISxtb C_AL d r]) oa
    MO_Conv W32 W16 -> unary (\d r -> [ISxth C_AL d r]) oa
    _ -> Left ("unsupported 32-bit op " ++ show op)
  where
    litOf (OpLit w) = w
    litOf _ = 0
    binary d t x y con = case x of
      OpR ra ->
        let (pre, op2) = op2of t y
        in Right (pre ++ [con False C_AL d ra op2])
      OpLit w
        | commutative op ->
            let (pre, op2) = op2of t y
            in Right (append3 (matConst d (fromIntegral w)) pre [con False C_AL d d op2])
        | otherwise ->
            let (pre, op2) = op2of t y
            in Right (append3 (matConst d (fromIntegral w)) pre [con False C_AL d d op2])
    unary f x = case x of
      OpR r -> Right (f dst r)
      OpLit w -> Right (matConst dst (fromIntegral w) ++ f dst dst)
    commutative o = case o of
      MO_Add _ -> True
      MO_And _ -> True
      MO_Or _ -> True
      MO_Xor _ -> True
      MO_Mul _ -> True
      _ -> False

-- | Shift lowering: immediate counts validate the range, register counts
-- use the low byte. The @shImm@\/@shReg@ pick LSL\/ASR\/LSR.
genShift32 :: Gpr -> Gpr -> Env -> Op32 -> Op32 -> (Int -> Shift) -> (Gpr -> Shift) -> Either String [Instr]
genShift32 dst _tmp _env oa ob shImm shReg = do
  (pre, ra) <- case oa of
    OpR r -> Right ([], r)
    OpLit w -> Right (matConst dst (fromIntegral w), dst)
  case ob of
    OpLit w ->
      let n = fromIntegral w :: Int
      in if n >= 0 && n <= 32
         then Right (pre ++ [IMov False C_AL dst (OpShift ra (shImm n))])
         else Left "shift count out of range"
    OpR rb -> Right (pre ++ [IMov False C_AL dst (OpShift ra (shReg rb))])

-- | 32-bit expression lowering (shallow): literals, registers, loads and
-- pure-32-bit ALU\/shift\/bitop\/conversion operators.
genExpr32 :: Env -> Gpr -> CmmExpr -> Either String [Instr]
genExpr32 env dst e = case e of
  CmmLit w -> Right (matConst dst (fromIntegral w))
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocR r
        | r == dst -> Right []
        | otherwise -> Right [IMov False C_AL dst (OpReg r)]
      LocSlot s ->
        let (pre, m) = amodeMem MW_Word regSpC (s * 8)
        in Right (pre ++ [ILdr MW_Word C_AL dst m])
      _ -> Left ("bad 32-bit source " ++ n)
  CmmLoad w addrE -> do
    (pre, m) <- genAddr env addrE (memWidthOf w)
    Right (pre ++ [ILdr (memWidthOf w) C_AL dst m])
  CmmOp op [x, y]
    | isPure32 op -> genArith32 op dst regIp env x y
    | otherwise -> Left ("not a 32-bit value op " ++ show op)
  CmmOp op [x]
    | isPure32 op -> genArith32 op dst regIp env x (CmmLit 0)
    | otherwise -> Left ("not a 32-bit value op " ++ show op)
  _ -> Left "non-shallow 32-bit expression"

isPure32 :: MachOp -> Bool
isPure32 op = case op of
  MO_Add W32 -> True
  MO_Sub W32 -> True
  MO_Mul W32 -> True
  MO_And W32 -> True
  MO_Or W32 -> True
  MO_Xor W32 -> True
  MO_Shl W32 -> True
  MO_Shr W32 -> True
  MO_UShr W32 -> True
  MO_Neg W32 -> True
  MO_Not W32 -> True
  MO_Clz W32 -> True
  MO_Rbit W32 -> True
  MO_BSwap W32 -> True
  MO_BSwap W16 -> True
  MO_Conv W32 W32 -> True
  MO_Conv W32 W8 -> True
  MO_Conv W32 W16 -> True
  _ -> False

memWidthOf :: Width -> MemWidth
memWidthOf w = case w of
  W8 -> MW_Byte
  W16 -> MW_Half
  W32 -> MW_Word
  W64 -> MW_Double
  F32 -> MW_Word
  F64 -> MW_Double

-- | Shallow address: register, or register plus literal offset.
genAddr :: Env -> CmmExpr -> MemWidth -> Either String ([Instr], MemAddr)
genAddr env e mw = case e of
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right ([], MemAddr r 0 mw)
      _ -> Left ("bad address base " ++ n)
  CmmOp (MO_Add W32) [CmmReg n _, CmmLit off] -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right (amodeMem mw r (fromIntegral off))
      _ -> Left ("bad address base " ++ n)
  _ -> Left "non-shallow address"

-- | Shallow base + byte offset without mode selection. The lane builders
-- ('load64', 'store64', 'amodeMem') apply their own width-aware fallback.
genAddrOff :: Env -> CmmExpr -> Either String (Gpr, Int)
genAddrOff env e = case e of
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right (r, 0)
      _ -> Left ("bad address base " ++ n)
  CmmOp (MO_Add W32) [CmmReg n _, CmmLit off] -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right (r, fromIntegral off)
      _ -> Left ("bad address base " ++ n)
  _ -> Left "non-shallow address"

-- | 64-bit expression lowering into an explicit pair (@u@ numbers the
-- labels of variable-shift sequences).
genExpr64 :: Env -> Int -> Reg64 -> CmmExpr -> Either String [Instr]
genExpr64 env u dst@(Reg64 dlo dhi) e = case e of
  CmmLit w ->
    let v = fromIntegral w :: Word64
        lo = fromIntegral (v .&. 0xFFFFFFFF) :: Word32
        hi = fromIntegral (v `div` 0x100000000) :: Word32
    in Right (matConst dlo lo ++ matConst dhi hi)
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocP p
        | p == dst -> Right []
        | otherwise ->
            Right ([IMov False C_AL dlo (OpReg (r64Lo p)) | dlo /= r64Lo p]
              ++ [IMov False C_AL dhi (OpReg (r64Hi p)) | dhi /= r64Hi p])
      _ -> Left ("bad 64-bit source " ++ n)
  CmmLoad W64 addrE -> do
    (b, off) <- genAddrOff env addrE
    let aligned = (b == regSpC || b == regHp) && off `mod` 8 == 0
    Right (load64 dst b off aligned)
  CmmOp op [x, y] -> genBin64 env u dst op x y
  CmmOp op [x] -> genUn64 env dst op x
  _ -> Left "non-shallow 64-bit expression"

-- | Resolve a 64-bit operand: pair, or materialised literal.
resolveOp64 :: Env -> Reg64 -> CmmExpr -> Either String ([Instr], Reg64)
resolveOp64 env tmp e = case e of
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocP p -> Right ([], p)
      _ -> Left ("bad 64-bit operand " ++ n)
  CmmLit w ->
    let v = fromIntegral w :: Word64
    in Right
      ( matConst (r64Lo tmp) (fromIntegral (v .&. 0xFFFFFFFF))
          ++ matConst (r64Hi tmp) (fromIntegral (v `div` 0x100000000))
      , tmp
      )
  _ -> Left "non-shallow 64-bit operand"

genBin64 :: Env -> Int -> Reg64 -> MachOp -> CmmExpr -> CmmExpr -> Either String [Instr]
genBin64 env u dst op x y = case op of
  MO_Add W64 -> bin genAdd64
  MO_Sub W64 -> bin genSub64
  MO_Mul W64 -> bin genMul64
  MO_And W64 -> bin genAnd64
  MO_Or W64 -> bin genOr64
  MO_Xor W64 -> bin genXor64
  MO_Shl W64 -> shift genShl64Imm genShl64Reg
  MO_Shr W64 -> shift genAShr64Imm genAShr64Reg
  MO_UShr W64 -> shift genLShr64Imm genLShr64Reg
  MO_Conv W64 W32 -> do
    r <- regOf32 env x
    Right (genZeroExtend64 dst r)
  _ -> Left ("unsupported 64-bit op " ++ show op)
  where
    -- Literal operands materialise into fixed scratch pairs; register
    -- operands pass through untouched. Tests keep operands in registers.
    bin f = do
      (preA, a) <- resolveOp64 env (Reg64 regIp (Gpr 1)) x
      (preB, b) <- resolveOp64 env (Reg64 (Gpr 2) (Gpr 3)) y
      Right (append3 preA preB (f dst a b))
    shift fi fv = case y of
      CmmLit n -> do
        (_, a) <- resolveOp64 env dst x
        Right (fi dst a (fromIntegral n))
      CmmReg n _ -> do
        l <- lookupLoc env n
        case l of
          LocR r -> do
            (_, a) <- resolveOp64 env dst x
            Right (fv dst a r u)
          _ -> Left ("bad shift count " ++ n)
      _ -> Left "non-shallow shift count"
    regOf32 e v = case v of
      CmmReg n _ -> do
        l <- lookupLoc e n
        case l of
          LocR r -> Right r
          _ -> Left ("bad 32-bit source " ++ n)
      _ -> Left "non-shallow 32-bit operand"

genUn64 :: Env -> Reg64 -> MachOp -> CmmExpr -> Either String [Instr]
genUn64 env dst op x = case op of
  MO_Neg W64 -> do
    (_, a) <- resolveOp64 env dst x
    Right (genNeg64 dst a)
  MO_Not W64 -> do
    (_, a) <- resolveOp64 env dst x
    Right (genNot64 dst a)
  MO_Conv W64 W8 -> do
    r <- regOf32u x
    Right ([ISxtb C_AL (r64Lo dst) r, IMov False C_AL (r64Hi dst) (OpShift (r64Lo dst) (ShiftAsr 31))])
  _ -> Left ("unsupported 64-bit unary op " ++ show op)
  where
    regOf32u v = case v of
      CmmReg n _ -> do
        l <- lookupLoc env n
        case l of
          LocR r -> Right r
          _ -> Left ("bad 32-bit source " ++ n)
      _ -> Left "non-shallow 32-bit operand"

-- Float helpers.

-- | Resolve a HARD\/SOFTFP float operand to a single or double register.
resolveFOp :: Env -> FpSize -> CmmExpr -> Either String ([Instr], FpReg)
resolveFOp env sz e = case e of
  CmmReg n _ -> do
    l <- lookupLoc env n
    case (l, sz) of
      (LocS s, FS32) -> Right ([], FpS s)
      (LocD d, FS64) -> Right ([], FpD d)
      _ -> Left ("bad float operand " ++ n)
  _ -> Left "non-shallow float operand"

-- | Load a float literal bit pattern into a register via integer
-- materialisation plus VMOV (floats have no immediates).
loadFloatLit :: FpSize -> FpReg -> Word64 -> (Gpr, Gpr) -> [Instr]
loadFloatLit sz dst v (t0, t1) =
  let lo = fromIntegral (v .&. 0xFFFFFFFF) :: Word32
      hi = fromIntegral (v `div` 0x100000000) :: Word32
  in case (sz, dst) of
    (FS32, FpS s) -> matConst t0 lo ++ [IVmovCS C_AL s t0]
    (FS64, FpD d) -> append3 (matConst t0 lo) (matConst t1 hi) [IVmovC2D C_AL d t0 t1]
    _ -> [IComment "bad float literal target"]

-- | HARD\/SOFTFP float expression lowering.
genFExpr :: Env -> FpSize -> FpReg -> CmmExpr -> Either String [Instr]
genFExpr env sz dst e = case e of
  CmmLit w -> Right (loadFloatLit sz dst (fromIntegral w) (regIp, Gpr 1))
  CmmReg n _ -> do
    l <- lookupLoc env n
    case (l, sz, dst) of
      (LocS s, FS32, FpS d)
        | s == d -> Right []
        | otherwise -> Right [IVmovSS C_AL d s]
      (LocD d, FS64, FpD e')
        | d == e' -> Right []
        | otherwise -> Right [IVmovDD C_AL e' d]
      _ -> Left ("bad float source " ++ n)
  CmmOp op [x, y] -> do
    (preA, a) <- resolveFOp env sz x
    (preB, b) <- resolveFOp env sz y
    case op of
      MO_Add _ -> Right (append3 preA preB (genFAdd sz dst a b))
      MO_Sub _ -> Right (append3 preA preB (genFSub sz dst a b))
      MO_Mul _ -> Right (append3 preA preB (genFMul sz dst a b))
      MO_Quot _ _ -> Right (append3 preA preB (genFDiv sz dst a b))
      _ -> Left ("unsupported float op " ++ show op)
  CmmOp op [x] -> do
    (_, a) <- resolveFOp env sz x
    case op of
      MO_Sqrt _ -> Right (genFSqrt sz dst a)
      MO_Fabs _ -> Right (genFAbs sz dst a)
      MO_Neg _ -> Right (genFNeg sz dst a)
      MO_Conv F32 F64 -> Right [IVcvt FS32 FS64 C_AL (mustS dst) (mustD a)]
      MO_Conv F64 F32 -> Right [IVcvt FS64 FS32 C_AL (mustD dst) (mustS a)]
      _ -> Left ("unsupported float unary op " ++ show op)
  _ -> Left "non-shallow float expression"
  where
    mustS (FpS s) = FpS s
    mustS _ = FpS scratchS
    mustD (FpD d) = FpD d
    mustD _ = FpD (DReg 0)

-- | Precision conversion between F32 and F64 (VCVT lane). Integer sides
-- are lowered by 'genStmt', which owns both the GPR and the VFP register.
genFConvOp :: FpSize -> FpSize -> FpReg -> FpReg -> [Instr]
genFConvOp to from dst src = case (to, from, dst, src) of
  (FS32, FS64, FpS d, FpD s) -> [IVcvt FS32 FS64 C_AL (FpS d) (FpD s)]
  (FS64, FS32, FpD d, FpS s) -> [IVcvt FS64 FS32 C_AL (FpD d) (FpS s)]
  _ -> [IComment "genFConvOp: kind mismatch (want F32<->F64)"]

-- Branches, jumps, PIC and division.

-- | Map a comparison MachOp to its A32 condition (signed, unsigned and
-- floating-point share the encoding; NaN is unordered, see 'genCondBranch').
cmpCond :: MachOp -> Either String Cond
cmpCond op = case op of
  MO_Eq _ -> Right C_EQ
  MO_Ne _ -> Right C_NE
  MO_Lt _ -> Right C_LT
  MO_Ge _ -> Right C_GE
  MO_Lo _ -> Right C_CC
  MO_Hs _ -> Right C_CS
  _ -> Left ("not a comparison " ++ show op)

-- | Set flags from a comparison, leaving them for a branch or a
-- predicated move. Integer W32 via cmp, W64 via cmp\/cmpeq or subs\/sbcs,
-- floats via vcmp + vmrs (NaN reads as unordered).
genCmpFlags :: Env -> Int -> MachOp -> CmmExpr -> CmmExpr -> Either String [Instr]
genCmpFlags env _u op x y = case op of
  MO_Eq W32 -> cmp32
  MO_Ne W32 -> cmp32
  MO_Lt W32 -> cmp32
  MO_Ge W32 -> cmp32
  MO_Lo W32 -> cmp32
  MO_Hs W32 -> cmp32
  MO_Eq W64 -> do
    (_, a) <- resolveOp64 env (Reg64 regIp (Gpr 1)) x
    (_, b) <- resolveOp64 env (Reg64 (Gpr 2) (Gpr 3)) y
    Right (genEq64 a b)
  MO_Ne W64 -> do
    (_, a) <- resolveOp64 env (Reg64 regIp (Gpr 1)) x
    (_, b) <- resolveOp64 env (Reg64 (Gpr 2) (Gpr 3)) y
    Right (genEq64 a b)
  MO_Lt W64 -> subS64
  MO_Ge W64 -> subS64
  MO_Lo W64 -> subS64
  MO_Hs W64 -> subS64
  MO_Eq F32 -> cmpF F32
  MO_Ne F32 -> cmpF F32
  MO_Lt F32 -> cmpF F32
  MO_Ge F32 -> cmpF F32
  MO_Lo F32 -> cmpF F32
  MO_Hs F32 -> cmpF F32
  MO_Eq F64 -> cmpF F64
  MO_Ne F64 -> cmpF F64
  MO_Lt F64 -> cmpF F64
  MO_Ge F64 -> cmpF F64
  MO_Lo F64 -> cmpF F64
  MO_Hs F64 -> cmpF F64
  _ -> Left ("not a comparison " ++ show op)
  where
    cmp32 = do
      oa <- resolveOp32 env x
      ob <- resolveOp32 env y
      case oa of
        OpR ra ->
          let (pre, op2) = op2of regIp ob
          in Right (pre ++ [ICmp C_AL ra op2])
        OpLit w -> Right (matConst regIp (fromIntegral w) ++ [ICmp C_AL regIp (snd (op2of regIp ob))])
    subS64 = do
      (_, a) <- resolveOp64 env (Reg64 regIp (Gpr 1)) x
      (_, b) <- resolveOp64 env (Reg64 (Gpr 2) (Gpr 3)) y
      Right (genSubS64 a b)
    cmpF sz = do
      (preA, a) <- resolveFOp env (fpSizeOf sz) x
      (preB, b) <- resolveFOp env (fpSizeOf sz) y
      Right (append3 preA preB (genFCmp (fpSizeOf sz) a b))
    fpSizeOf F32 = FS32
    fpSizeOf _ = FS64

-- | Conditional branch on a comparison (or a bare word/register).
genCondBranch :: Env -> Int -> CmmExpr -> String -> String -> Either String [Instr]
genCondBranch env u e lt lf = case e of
  CmmOp op [x, y] -> do
    c <- cmpCond op
    pre <- genCmpFlags env u op x y
    Right (pre ++ [IB c lt, IB C_AL lf])
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocR r -> Right [ICmp C_AL r (OpImm 0), IB C_NE lt, IB C_AL lf]
      _ -> Left ("bad branch condition " ++ n)
  CmmLit w
    | w /= 0 -> Right [IB C_AL lt]
    | otherwise -> Right [IB C_AL lf]
  _ -> Left "non-shallow branch condition"

-- | PIC-safe jump table: cmp + @addls pc, pc, idx, lsl #2@ + default,
-- then one @b@ per case. No relocations, identical with and without PIC.
genJumpTable :: Gpr -> [String] -> String -> [Instr]
genJumpTable scrut cases deflt =
  [ ICmp C_AL scrut (OpImm (fromIntegral (length cases)))
  , IAdd False C_CC regPc regPc (OpShift scrut (ShiftLsl 2))
  , IB C_AL deflt
  ]
    ++ concatMap (\c -> [IB C_AL c]) cases

-- | PIC GOT base: @movw\/movt ip, GOT - (.Lpic+8)@ then @add dst, pc, ip@.
picGotBase :: Gpr -> String -> [Instr]
picGotBase dst got =
  [ IMovwSym regIp got RK_MOVW_PREL_NC
  , IMovtSym regIp got RK_MOVT_PREL
  , ILabel ".Lpic"
  , IAdd False C_AL dst regPc (OpReg regIp)
  ]

-- | PIC access to a module-local label (no GOT entry).
picLocal :: Gpr -> String -> [Instr]
picLocal dst sym =
  [ IMovwSym regIp sym RK_MOVW_PREL_NC
  , IMovtSym regIp sym RK_MOVT_PREL
  , ILabel ".Lpic"
  , IAdd False C_AL dst regPc (OpReg regIp)
  ]

-- | Integer division: SDIV\/UDIV behind @atIdiv@, else @__aeabi_*@ libcalls
-- (rem arrives in r1 from @__aeabi_idivmod@).
genDivMod :: ArmTarget -> Width -> Bool -> Gpr -> Maybe Gpr -> Gpr -> Gpr -> Either String [Instr]
genDivMod tgt w isSigned q mr a b = case w of
  W32
    | atIdiv tgt && isSigned -> Right ([ISdiv C_AL q a b] ++ remMls True)
    | atIdiv tgt -> Right ([IUdiv C_AL q a b] ++ remMls False)
    | isSigned -> Right (libcall "__aeabi_idiv" "__aeabi_idivmod")
    | otherwise -> Right (libcall "__aeabi_uidiv" "__aeabi_uidivmod")
  _ -> Left "division is W32 only (W64 quot/rem are callish MOs)"
  where
    -- MLS computes Rd = Ra - Rn*Rm; the remainder r = a - b*q needs
    -- Ra = a (dividend), Rn = b (divisor), Rm = q (quotient).
    remMls _signed = case mr of
      Nothing -> []
      Just r -> [IMls C_AL r b q a]
    -- Quotient-only helpers return just the quotient in r0; the @*mod@
    -- helpers return @(quot, rem)@ in @(r0, r1)@ (ARM RTABI 64-bit
    -- result). Using @__aeabi_idiv@ and then reading r1 for the
    -- remainder would be a miscompile: it leaves no remainder behind.
    libcall qOnly qRem =
      let helper = case mr of
            Nothing -> qOnly
            Just _ -> qRem
      in [ IMov False C_AL (Gpr 0) (OpReg a)
         , IMov False C_AL (Gpr 1) (OpReg b)
         , IBl helper
         , IMov False C_AL q (OpReg (Gpr 0))
         ]
         ++ case mr of
           Nothing -> []
           Just r -> [IMov False C_AL r (OpReg (Gpr 1))]

-- Statement lowering.

-- | Lower one statement (@u@ numbers variable-shift labels, @isHs@
-- classifies Haskell labels for tail jumps).
genStmt :: ArmTarget -> (String -> Bool) -> Env -> Int -> CmmStmt -> Either String [Instr]
genStmt tgt isHs env u st = case st of
  CmmAssign n W32 e -> do
    d <- needR n
    genExpr32 env d e
  CmmAssign n W64 e -> do
    p <- needP n
    genExpr64 env u p e
  CmmAssign n F32 e -> floatAssign n e F32
  CmmAssign n F64 e -> floatAssign n e F64
  -- Narrow definitions zero-extend into the destination register.
  CmmAssign n W8 e -> do
    d <- needR n
    genExpr32 env d (CmmOp (MO_And W32) [e, CmmLit 0xFF])
  CmmAssign n W16 e -> do
    d <- needR n
    genExpr32 env d (CmmOp (MO_And W32) [e, CmmLit 0xFFFF])
  CmmStore w addrE valE -> genStore env u tgt w addrE valE
  CmmBranch l -> Right [IB C_AL l]
  CmmCondBranch e lt lf -> genCondBranch env u e lt lf
  CmmCall l args
    | isHs l -> Right [IB C_AL l]
    | otherwise -> genForeignCallStmt tgt args l
  CmmReturn _ -> Right [IBxReg regLr]
  CmmJumpTable scrutE cases deflt -> do
    r <- regOfE scrutE
    Right (genJumpTable r cases deflt)
  -- Statement-level atomics borrow the destination as the working
  -- register and ip as the strex status (written by strex, read by the
  -- next cmp: lint-clean). W64 non-XCHG RMW needs an extra work pair,
  -- so it is only available through 'genRmw64'.
  CmmAtomicRMW AtomicXchg W64 dst addrE argE -> do
    d <- needP dst
    r <- regOfE addrE
    a <- pairOf argE
    -- 64-bit exchange needs no work pair: ldrexd preserves the old
    -- value in @d@ while strexd stores the new pair.
    Right
      [ IDmb
      , ILabel ("xchg" ++ show u)
      , ILdrexd C_AL (r64Lo d) (r64Hi d) r
      , IStrexd C_AL regIp (r64Lo a) (r64Hi a) r
      , ICmp C_AL regIp (OpImm 0)
      , IB C_NE ("xchg" ++ show u)
      , IDmb
      ]
  CmmAtomicRMW _ W64 _ _ _ ->
    Left "W64 RMW needs an explicit work pair (use genRmw64)"
  CmmAtomicRMW op w dst addrE argE -> do
    d <- needP dst
    r <- regOfE addrE
    (_, a) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) argE
    Right (genRmw op w r d a (r64Lo d) regIp u)
  CmmCas W64 dst addrE expE newE -> do
    d <- needP dst
    r <- regOfE addrE
    (_, e) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) expE
    (_, n) <- resolveOp64 env (Reg64 (Gpr 3) regIp) newE
    Right (genCas64 r d e n regIp u)
  CmmCas w dst addrE expE newE -> do
    d <- needP dst
    r <- regOfE addrE
    (_, e) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) expE
    (_, n) <- resolveOp64 env (Reg64 (Gpr 3) regIp) newE
    Right (genCas w r d e n regIp u)
  where
    needR n = do
      l <- lookupLoc env n
      case l of
        LocR r -> Right r
        _ -> Left ("bad 32-bit dst " ++ n)
    needP n = do
      l <- lookupLoc env n
      case l of
        LocP p -> Right p
        _ -> Left ("bad 64-bit dst " ++ n)
    regOfE e = case e of
      CmmReg n _ -> needR n
      _ -> Left "non-shallow scrutinee"
    pairOf e = case e of
      CmmReg n _ -> needP n
      _ -> Left "non-shallow pair"
    floatAssign n e sz = do
      l <- lookupLoc env n
      case (atFloat tgt, l, sz) of
        (FPSoft, LocP p, F64) -> genSoftFExpr env F64 p e
        (FPSoft, LocP p, F32) -> genSoftFExpr env F32 p e
        (m, LocS s, F32) | m /= FPSoft -> genFExpr env FS32 (FpS s) e
        (m, LocD d, F64) | m /= FPSoft -> genFExpr env FS64 (FpD d) e
        _ -> Left ("bad float dst " ++ n)
    genForeignCallStmt t args l = do
      cas <- mapM toCallArg args
      Right (genForeignCall (atFloat t) l cas ResVoid)
    toCallArg (w, x) = do
      l <- lookupLoc env (nameOf x)
      case (w, l) of
        (W32, LocR r) -> Right (CallArg AInt (SrcGpr r))
        (W64, LocP p) -> Right (CallArg ALong (SrcPair (r64Lo p) (r64Hi p)))
        (F32, LocS s) -> Right (CallArg AFloat (SrcS s))
        (F64, LocD d) -> Right (CallArg ADouble (SrcD d))
        (F32, LocP p) -> Right (CallArg AFloat (SrcPair (r64Lo p) (r64Hi p)))
        (F64, LocP p) -> Right (CallArg ADouble (SrcPair (r64Lo p) (r64Hi p)))
        _ -> Left "bad foreign arg"
    nameOf x = case x of
      CmmReg n _ -> n
      _ -> ""

-- | Store lowering with width-aware modes and alignment-aware 64-bit path.
genStore :: Env -> Int -> ArmTarget -> Width -> CmmExpr -> CmmExpr -> Either String [Instr]
genStore env u tgt w addrE valE = case w of
  W64 -> do
    (b, off) <- genAddrOff env addrE
    let aligned = (b == regSpC || b == regHp) && off `mod` 8 == 0
    (preV, p) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) valE
    Right (preV ++ store64 p b off aligned)
  F64
    | atFloat tgt == FPSoft -> do
        (b, off) <- genAddrOff env addrE
        let aligned = (b == regSpC || b == regHp) && off `mod` 8 == 0
        (preV, p) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) valE
        Right (preV ++ store64 p b off aligned)
    | otherwise -> do
        (b, off) <- genAddrOff env addrE
        d <- resolveDOp valE
        Right (storeD b off d)
  F32
    | atFloat tgt == FPSoft -> do
        (b, off) <- genAddrOff env addrE
        (preV, p) <- resolveOp64 env (Reg64 (Gpr 1) (Gpr 2)) valE
        let (pre, m) = amodeMem MW_Word b off
        Right (append3 preV pre [IStr MW_Word C_AL (r64Lo p) m])
    | otherwise -> do
        (b, off) <- genAddrOff env addrE
        s <- resolveSOp valE
        Right (storeS b off s)
  _ -> do
    (pre, m) <- genAddr env addrE (memWidthOf w)
    (preV, r) <- regOfE valE
    Right (append3 pre preV [IStr (memWidthOf w) C_AL r m])
  where
    regOfE e = case e of
      CmmReg n _ -> do
        l <- lookupLoc env n
        case l of
          LocR r -> Right ([], r)
          _ -> Left ("bad store value " ++ n)
      CmmLit v -> Right (matConst regIp (fromIntegral v), regIp)
      _ -> Left "non-shallow store value"
    resolveDOp v = case v of
      CmmReg n _ -> do
        l <- lookupLoc env n
        case l of
          LocD d -> Right d
          _ -> Left ("bad double value " ++ n)
      _ -> Left "non-shallow double value"
    resolveSOp v = case v of
      CmmReg n _ -> do
        l <- lookupLoc env n
        case l of
          LocS s -> Right s
          _ -> Left ("bad float value " ++ n)
      _ -> Left "non-shallow float value"
    storeD b off d
      | off >= 0 && off <= 1020 && off `mod` 4 == 0 = [IVstr C_AL d b off]
      | otherwise =
          matConst regIp (fromIntegral off) ++ [IAdd False C_AL regIp b (OpReg regIp), IVstr C_AL d regIp 0]
    storeS b off s
      | even (sregNum s) && off >= 0 && off <= 1020 && off `mod` 4 == 0 = [IVstrS C_AL s b off]
      | otherwise =
          matConst regIp (fromIntegral off) ++ [IAdd False C_AL regIp b (OpReg regIp), IVstrS C_AL s regIp 0]
    _ = u

-- | Lower a block's statements with per-statement label indices.
--
-- See Note [B3 Arm32 NCG Perf]: the pre-B3 @fmap concat (mapM ...)@
-- built one list per statement and re-traversed them all in 'concat'
-- (O(statements * prefix)). This version threads a difference list in
-- a single strict pass: each statement's fragment is composed once.
genStmts :: ArmTarget -> (String -> Bool) -> Env -> [CmmStmt] -> Either String [Instr]
genStmts tgt isHs env sts = go (zip [0 ..] sts) id
  where
    go [] out = Right (out [])
    go ((u, st) : rest) out = do
      is <- genStmt tgt isHs env u st
      go rest (out . (is ++))

-- | Lower a whole procedure: each block with its label.
--
-- See Note [B3 Arm32 NCG Perf]: fused like 'genStmts' above; block
-- labels are consed onto the same difference list, preserving order.
genProc :: ArmTarget -> (String -> Bool) -> Env -> CmmProc -> Either String [Instr]
genProc tgt isHs env proc = go (zip [0 ..] (procBlocks proc)) id
  where
    go [] out = Right (out [])
    go ((bi, (lbl, sts)) : rest) out = do
      is <- genBlock bi lbl sts
      go rest (out . (is ++))
    genBlock bi lbl sts = goStmts bi (zip [0 ..] sts) (ILabel lbl :)
    goStmts _ [] out = Right (out [])
    goStmts b ((u, st) : rest) out = do
      is <- genStmt tgt isHs env (b * 100 + u) st
      goStmts b rest (out . (is ++))

-- | SOFT float expression lowering on GPR pairs via @__aeabi_*@.
genSoftFExpr :: Env -> Width -> Reg64 -> CmmExpr -> Either String [Instr]
genSoftFExpr env w dst e = case e of
  CmmLit v ->
    let b = fromIntegral v :: Word64
    in Right
      ( matConst (r64Lo dst) (fromIntegral (b .&. 0xFFFFFFFF))
          ++ matConst (r64Hi dst) (fromIntegral (b `div` 0x100000000))
      )
  CmmReg n _ -> do
    l <- lookupLoc env n
    case l of
      LocP p
        | p == dst -> Right []
        | otherwise ->
            Right ([IMov False C_AL (r64Lo dst) (OpReg (r64Lo p)) | r64Lo dst /= r64Lo p]
              ++ [IMov False C_AL (r64Hi dst) (OpReg (r64Hi p)) | r64Hi dst /= r64Hi p])
      _ -> Left ("bad soft-float source " ++ n)
  CmmOp op [x, y] -> do
    (preA, a) <- resolveOp64 env (Reg64 regIp (Gpr 1)) x
    (preB, b) <- resolveOp64 env (Reg64 (Gpr 2) (Gpr 3)) y
    case (op, w) of
      (MO_Add _, F64) -> Right (append3 preA preB (genSoftBin "__aeabi_dadd" dst a b))
      (MO_Sub _, F64) -> Right (append3 preA preB (genSoftBin "__aeabi_dsub" dst a b))
      (MO_Mul _, F64) -> Right (append3 preA preB (genSoftBin "__aeabi_dmul" dst a b))
      (MO_Quot _ _, F64) -> Right (append3 preA preB (genSoftBin "__aeabi_ddiv" dst a b))
      (MO_Add _, F32) -> Right (append3 preA preB (genSoftBin32 "__aeabi_fadd" (r64Lo dst) (r64Lo a) (r64Lo b)))
      (MO_Sub _, F32) -> Right (append3 preA preB (genSoftBin32 "__aeabi_fsub" (r64Lo dst) (r64Lo a) (r64Lo b)))
      (MO_Mul _, F32) -> Right (append3 preA preB (genSoftBin32 "__aeabi_fmul" (r64Lo dst) (r64Lo a) (r64Lo b)))
      (MO_Quot _ _, F32) -> Right (append3 preA preB (genSoftBin32 "__aeabi_fdiv" (r64Lo dst) (r64Lo a) (r64Lo b)))
      _ -> Left ("unsupported soft-float op " ++ show op)
  _ -> Left "non-shallow soft-float expression"
