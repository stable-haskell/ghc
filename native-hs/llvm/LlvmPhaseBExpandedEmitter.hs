-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared Post-@TNTC@ zero-cast LLVM 21 bitcode emitter for the
-- @LLVM Phase B@ expanded suite (@WO60@).
--
-- Provides a tiny instruction-builder monad ('B') that assigns 'ValTmp'
-- indices automatically (so hand-written modules cannot misnumber SSA
-- temporaries), typed @i64@ arithmetic smart constructors, decimal
-- printing via @putchar@ recursion, GOT-indirect dispatch helpers, and
-- the 'mkGhcModule' assembler emitting split read-only
-- @__ghc_info_table@ metadata plus @__ghc_entry_got@ indirect dispatch
-- (never inline @TNTC@ prefix data, never @ptrtoint@\/@inttoptr@\/
-- pointer @bitcast@).
--
-- Remote build (GHC 9.14; execute on the remote host, never locally):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -inative-hs/llvm \
--   -inative-hs/llvm -c native-hs/llvm/LlvmPhaseBExpandedEmitter.hs \
--   -outputdir /tmp/wo60-build
-- @
module LlvmPhaseBExpandedEmitter
  ( i64
  , i32
  , i1
  , i8
  , ptr
  , voidTy
  , c64
  , c32
  , c1
  , B
  , runB
  , emit
  , emitT
  , val
  , arg
  , glb
  , constV
  , startBlock
  , FuncSpec (..)
  , defSpec
  , extDecl
  , buildFunc
  , add64
  , sub64
  , mul64
  , udiv64
  , sdiv64
  , urem64
  , srem64
  , shl64
  , lshr64
  , ashr64
  , and64
  , or64
  , xor64
  , and1
  , or1
  , icmp64
  , select64
  , truncTo32
  , zextTo64
  , bin32
  , urem32
  , icmp32
  , doubleConst
  , fadd
  , fmul
  , fpToSI
  , siToFP
  , callGlobal
  , callTail
  , callMustTail
  , callVal
  , retV
  , retVoid
  , unreachable
  , brTo
  , condBrTo
  , switchTo
  , allocaArray
  , gepArray
  , gepGlobalArray
  , gepGlobalBytes
  , load64
  , store64
  , loadAtomic64
  , storeAtomic64
  , atomicAdd64
  , atomicXchg64
  , cmpxchg64
  , load8
  , loadPtr
  , callGot
  , putcharDecl
  , memcpyDecl
  , memcmpDecl
  , ctpopDecl
  , ctlzDecl
  , cttzDecl
  , saddOvDecl
  , uaddOvDecl
  , ffiAddDecl
  , ffiMulAddDecl
  , ffiCallCbDecl
  , ffiFinAllocDecl
  , ffiFinTouchDecl
  , ffiFinFinalizeDecl
  , pthreadCreateDecl
  , pthreadJoinDecl
  , clockGettimeDecl
  , schedYieldDecl
  , opaqueI64Decl
  , opaqueI64
  , yieldNow
  , monoNS
  , timedItersPerRun
  , timedWarmups
  , extFuncSpec
  , mutableI64Global
  , mutableI64ArrayGlobal
  , cstringGlobal
  , printI64
  , printI64Ln
  , printNewline
  , printStr
  , GotEntry (..)
  , mkGhcModule
  , mkMain
  , mkTimedMain
  , seedSlotName
  , putcharCall
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (producesResult)

import qualified Data.ByteString as BS
import Data.Word (Word64)

-- ---------------------------------------------------------------------------
-- * Types and constants
-- ---------------------------------------------------------------------------

-- | 64-bit integer type.
i64 :: LlvmType
i64 = TyInt 64

-- | 32-bit integer type.
i32 :: LlvmType
i32 = TyInt 32

-- | 1-bit integer (boolean) type.
i1 :: LlvmType
i1 = TyInt 1

-- | 8-bit integer type.
i8 :: LlvmType
i8 = TyInt 8

-- | Opaque pointer type.
ptr :: LlvmType
ptr = TyPtr

-- | Void type (call results only).
voidTy :: LlvmType
voidTy = TyVoid

-- | @i64@ constant value.
c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

-- | @i32@ constant value.
c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

-- | @i1@ boolean constant.
c1 :: Bool -> LlvmValue
c1 True = ValConst (ConstInt i1 1)
c1 False = ValConst (ConstInt i1 0)

-- ---------------------------------------------------------------------------
-- * Builder monad
-- ---------------------------------------------------------------------------

-- | Builder state: next free 'ValTmp' index, current block name plus its
-- instructions (reversed), and finished blocks (reversed).
data BS = BS
  { bsNext :: !Int
  , bsCur :: !String
  , bsCurInsts :: ![LlvmInst]
  , bsDone :: ![LlvmBlock]
  }

-- | Instruction builder. 'emit' assigns result indices automatically
-- following 'producesResult' numbering.
newtype B a = B (BS -> (a, BS))

-- | Run a builder against an explicit state (used by 'buildFunc').
runB :: B a -> BS -> (a, BS)
runB (B g) = g

instance Functor B where
  fmap f (B g) = B (\s -> let (a, sNext) = g s in (f a, sNext))

instance Applicative B where
  pure a = B (\s -> (a, s))
  (B f) <*> (B g) = B (\s ->
    let (h, s1) = f s
        (a, s2) = g s1
    in (h a, s2))

instance Monad B where
  (B g) >>= k = B (\s ->
    let (a, s1) = g s
        B h = k a
    in h s1)

-- | Emit one instruction. Returns its 'ValTmp' index when it produces a
-- result, 'Nothing' otherwise (terminators included).
emit :: LlvmInst -> B (Maybe Int)
emit inst = B (\s ->
  if producesResult inst
    then (Just (bsNext s), s { bsNext = bsNext s + 1
                            , bsCurInsts = inst : bsCurInsts s })
    else (Nothing, s { bsCurInsts = inst : bsCurInsts s }))

-- | Emit one result-producing instruction, returning its index. Fails
-- loudly on terminators so misuse is caught at generation time.
emitT :: LlvmInst -> B Int
emitT inst = do
  m <- emit inst
  case m of
    Just k -> return k
    Nothing -> error "LlvmPhaseBExpandedEmitter.emitT: no result"

-- | Reference an emitted temporary.
val :: Int -> LlvmValue
val = ValTmp

-- | Reference a function argument.
arg :: Int -> LlvmValue
arg = ValArg

-- | Reference a module global \/ function.
glb :: String -> LlvmValue
glb = ValGlobal

-- | Embed a constant.
constV :: LlvmConst -> LlvmValue
constV = ValConst

-- | Close the current block and start a new one.
startBlock :: String -> B ()
startBlock name = B (\s ->
  let blk = LlvmBlock (bsCur s) (reverse (bsCurInsts s))
  in ((), s { bsCur = name, bsCurInsts = [], bsDone = blk : bsDone s }))

-- | Function specification.
data FuncSpec = FuncSpec
  { fsName :: !String
  , fsLinkage :: !Linkage
  , fsCallConv :: !CallConv
  , fsRet :: !LlvmType
  , fsParams :: ![(LlvmType, [LlvmAttr])]
  , fsAttrs :: ![LlvmAttr]
  , fsSection :: !(Maybe String)
  }

-- | Default internal @fastcc@ definition spec.
defSpec :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> FuncSpec
defSpec name ret params = FuncSpec
  { fsName = name
  , fsLinkage = LInternal
  , fsCallConv = CCFast
  , fsRet = ret
  , fsParams = params
  , fsAttrs = [ANounwind, AWillReturn]
  , fsSection = Nothing
  }

-- | External declaration (no body).
extDecl :: String -> CallConv -> LlvmType -> [LlvmType] -> LlvmFunc
extDecl name cc ret params = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = [(t, []) | t <- params]
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

-- | Run a builder into a function definition (entry block is @entry@).
buildFunc :: FuncSpec -> B () -> LlvmFunc
buildFunc spec b =
  let (B g) = b
      s0 = BS 0 "entry" [] []
      (_, s1) = g s0
      lastBlk = LlvmBlock (bsCur s1) (reverse (bsCurInsts s1))
      blocks = reverse (lastBlk : bsDone s1)
  in LlvmFunc
    { funName = fsName spec
    , funLinkage = fsLinkage spec
    , funVisibility = VDefault
    , funCallConv = fsCallConv spec
    , funRetType = fsRet spec
    , funParams = fsParams spec
    , funRetAttrs = []
    , funAttrs = fsAttrs spec
    , funSection = fsSection spec
    , funAlign = Nothing
    , funUnnamedAddr = UANone
    , funPrefixData = Nothing
    , funBody = Just blocks
    }

-- ---------------------------------------------------------------------------
-- * Arithmetic smart constructors (@i64@)
-- ---------------------------------------------------------------------------

-- | @i64@ binary operation.
bin64 :: Binop -> LlvmValue -> LlvmValue -> B LlvmValue
bin64 op a b = do
  k <- emitT (IBinop op [] i64 a b)
  return (val k)

-- | @i64@ addition.
add64 :: LlvmValue -> LlvmValue -> B LlvmValue
add64 = bin64 BAdd

-- | @i64@ subtraction.
sub64 :: LlvmValue -> LlvmValue -> B LlvmValue
sub64 = bin64 BSub

-- | @i64@ multiplication.
mul64 :: LlvmValue -> LlvmValue -> B LlvmValue
mul64 = bin64 BMul

-- | @i64@ unsigned division.
udiv64 :: LlvmValue -> LlvmValue -> B LlvmValue
udiv64 = bin64 BUDiv

-- | @i64@ signed division.
sdiv64 :: LlvmValue -> LlvmValue -> B LlvmValue
sdiv64 = bin64 BSDiv

-- | @i64@ unsigned remainder.
urem64 :: LlvmValue -> LlvmValue -> B LlvmValue
urem64 = bin64 BURem

-- | @i64@ signed remainder.
srem64 :: LlvmValue -> LlvmValue -> B LlvmValue
srem64 = bin64 BSRem

-- | @i64@ shift left.
shl64 :: LlvmValue -> LlvmValue -> B LlvmValue
shl64 = bin64 BShl

-- | @i64@ logical shift right.
lshr64 :: LlvmValue -> LlvmValue -> B LlvmValue
lshr64 = bin64 BLShr

-- | @i64@ arithmetic shift right.
ashr64 :: LlvmValue -> LlvmValue -> B LlvmValue
ashr64 = bin64 BAShr

-- | @i64@ bitwise and.
and64 :: LlvmValue -> LlvmValue -> B LlvmValue
and64 = bin64 BAnd

-- | @i64@ bitwise or.
or64 :: LlvmValue -> LlvmValue -> B LlvmValue
or64 = bin64 BOr

-- | @i64@ bitwise xor.
xor64 :: LlvmValue -> LlvmValue -> B LlvmValue
xor64 = bin64 BXor

-- | @i1@ boolean and for combining comparison results (the @i64@
-- 'and64' rejects @i1@ operands; bridge to @i64@ with 'select64'
-- when the result feeds arithmetic).
and1 :: LlvmValue -> LlvmValue -> B LlvmValue
and1 a b = do
  k <- emitT (IBinop BAnd [] i1 a b)
  return (val k)

-- | @i1@ boolean or for combining comparison results (see 'and1').
or1 :: LlvmValue -> LlvmValue -> B LlvmValue
or1 a b = do
  k <- emitT (IBinop BOr [] i1 a b)
  return (val k)

-- | @i64@ integer comparison.
icmp64 :: ICmpPred -> LlvmValue -> LlvmValue -> B LlvmValue
icmp64 pr a b = do
  k <- emitT (ICmp pr i64 a b)
  return (val k)

-- | @i64@ select.
select64 :: LlvmValue -> LlvmValue -> LlvmValue -> B LlvmValue
select64 c t e = do
  k <- emitT (ISelect i64 c t e)
  return (val k)

-- | Truncate @i64@ to @i32@.
truncTo32 :: LlvmValue -> B LlvmValue
truncTo32 a = do
  k <- emitT (ICast CTrunc a i32)
  return (val k)

-- | Zero-extend @i32@ to @i64@.
zextTo64 :: LlvmValue -> B LlvmValue
zextTo64 a = do
  k <- emitT (ICast CZExt a i64)
  return (val k)

-- | @i32@ binary operation (used for @argc@-derived GOT slots).
bin32 :: Binop -> LlvmValue -> LlvmValue -> B LlvmValue
bin32 op a b = do
  k <- emitT (IBinop op [] i32 a b)
  return (val k)

-- | @i32@ unsigned remainder.
urem32 :: LlvmValue -> LlvmValue -> B LlvmValue
urem32 = bin32 BURem

-- | @i32@ comparison.
icmp32 :: ICmpPred -> LlvmValue -> LlvmValue -> B LlvmValue
icmp32 pr a b = do
  k <- emitT (ICmp pr i32 a b)
  return (val k)

-- | Double constant.
doubleConst :: Double -> LlvmValue
doubleConst d = ValConst (ConstDouble d)

-- | Double addition.
fadd :: LlvmValue -> LlvmValue -> B LlvmValue
fadd a b = do
  k <- emitT (IBinop BFAdd [] TyDouble a b)
  return (val k)

-- | Double multiplication.
fmul :: LlvmValue -> LlvmValue -> B LlvmValue
fmul a b = do
  k <- emitT (IBinop BFMul [] TyDouble a b)
  return (val k)

-- | Double to @i64@ (truncate toward zero).
fpToSI :: LlvmValue -> B LlvmValue
fpToSI a = do
  k <- emitT (ICast CFPToSI a i64)
  return (val k)

-- | @i64@ to double.
siToFP :: LlvmValue -> B LlvmValue
siToFP a = do
  k <- emitT (ICast CSIToFP a TyDouble)
  return (val k)

-- ---------------------------------------------------------------------------
-- * Calls and terminators
-- ---------------------------------------------------------------------------

-- | Direct call to a named global with an explicit function type.
callGlobal :: String -> CallConv -> LlvmType -> [LlvmValue] -> B (Maybe Int)
callGlobal name cc ty args =
  emit (ICall TailNone cc ty (glb name) args [])

-- | Tail-marked direct call (used for tail-recursive loops).
callTail :: String -> CallConv -> LlvmType -> [LlvmValue] -> B (Maybe Int)
callTail name cc ty args =
  emit (ICall TailCall cc ty (glb name) args [])

-- | @musttail@ direct call (zero-cast guaranteed tail recursion: caller
-- and callee share one exact prototype).
callMustTail :: String -> CallConv -> LlvmType -> [LlvmValue] -> B (Maybe Int)
callMustTail name cc ty args =
  emit (ICall TailMustTail cc ty (glb name) args [])

-- | Call through an arbitrary callee value (used for GOT-indirect calls).
callVal :: LlvmValue -> CallConv -> LlvmType -> [LlvmValue] -> B (Maybe Int)
callVal callee cc ty args =
  emit (ICall TailNone cc ty callee args [])

-- | Return a typed value.
retV :: LlvmType -> LlvmValue -> B ()
retV ty v = do
  _ <- emit (IRet (Just (ty, v)))
  return ()

-- | Return void.
retVoid :: B ()
retVoid = do
  _ <- emit (IRet Nothing)
  return ()

-- | Unreachable terminator (closes blocks that never fall through).
unreachable :: B ()
unreachable = do
  _ <- emit IUnreachable
  return ()

-- | Unconditional branch.
brTo :: String -> B ()
brTo dest = do
  _ <- emit (IBr dest)
  return ()

-- | Conditional branch on an @i1@ value.
condBrTo :: LlvmValue -> String -> String -> B ()
condBrTo c x y = do
  _ <- emit (ICondBr c x y)
  return ()

-- | Switch on an @i64@ scrutinee.
switchTo :: LlvmValue -> String -> [(Integer, String)] -> B ()
switchTo v dflt cases = do
  _ <- emit (ISwitch i64 v dflt [(ConstInt i64 k, lab) | (k, lab) <- cases])
  return ()

-- ---------------------------------------------------------------------------
-- * Memory (zero-cast typed GEP \/ load \/ store)
-- ---------------------------------------------------------------------------

-- | Allocate @[n x i64]@ on the stack (8-byte aligned).
allocaArray :: Integer -> B LlvmValue
allocaArray n = do
  k <- emitT (IAlloca (TyArray (fromIntegral n) i64)
                (ValConst (ConstInt i32 1)) (Just 8))
  return (val k)

-- | Typed @getelementptr@ into @[n x i64]@: @&base[idx]@.
gepArray :: Integer -> LlvmValue -> LlvmValue -> B LlvmValue
gepArray n base idx = do
  k <- emitT (IGetElementPtr True (TyArray (fromIntegral n) i64)
                base [c64 0, idx])
  return (val k)

-- | Typed @getelementptr@ into a @[n x i64]@ global: @&@g@[idx]@. The
-- base is a 'ValGlobal' (hence 'TyPtr'); no cast is involved.
gepGlobalArray :: Integer -> LlvmValue -> LlvmValue -> B LlvmValue
gepGlobalArray n base idx = do
  k <- emitT (IGetElementPtr True (TyArray (fromIntegral n) i64)
                base [c64 0, idx])
  return (val k)

-- | Typed @getelementptr@ into a @[n x i8]@ byte-fixture global (see
-- 'cstringGlobal'): @&@g@[idx]@ with single-byte stride. Byte readers
-- must use this (not 'gepGlobalArray', whose @i64@ stride would sample
-- every eighth byte and run out of bounds).
gepGlobalBytes :: Integer -> LlvmValue -> LlvmValue -> B LlvmValue
gepGlobalBytes n base idx = do
  k <- emitT (IGetElementPtr True (TyArray (fromIntegral n) i8)
                base [c64 0, idx])
  return (val k)

-- | 8-byte aligned @i64@ load.
load64 :: LlvmValue -> B LlvmValue
load64 p = do
  k <- emitT (ILoad i64 p (Just 8) False)
  return (val k)

-- | 8-byte aligned @i64@ store.
store64 :: LlvmValue -> LlvmValue -> B ()
store64 v p = do
  _ <- emit (IStore v p (Just 8) False)
  return ()

-- | @seq_cst@ atomic @i64@ load (8-byte aligned, system scope).
loadAtomic64 :: LlvmValue -> B LlvmValue
loadAtomic64 p = do
  k <- emitT (ILoadAtomic i64 p 8 AOSeqCst SyncSystem)
  return (val k)

-- | @seq_cst@ atomic @i64@ store (8-byte aligned, system scope).
storeAtomic64 :: LlvmValue -> LlvmValue -> B ()
storeAtomic64 v p = do
  _ <- emit (IStoreAtomic v p 8 AOSeqCst SyncSystem)
  return ()

-- | @seq_cst@ atomic fetch-add on an @i64@ cell; returns the old value.
atomicAdd64 :: LlvmValue -> LlvmValue -> B LlvmValue
atomicAdd64 p v = do
  k <- emitT (IAtomicRMW RMWAdd p v AOSeqCst SyncSystem False (Just 8))
  return (val k)

-- | @seq_cst@ atomic exchange on an @i64@ cell; returns the old value.
atomicXchg64 :: LlvmValue -> LlvmValue -> B LlvmValue
atomicXchg64 p v = do
  k <- emitT (IAtomicRMW RMWXchg p v AOSeqCst SyncSystem False (Just 8))
  return (val k)

-- | @seq_cst@ strong compare-exchange on an @i64@ cell. Returns
-- @(old, success)@ where @success@ is an @i1@ value.
cmpxchg64 :: LlvmValue -> LlvmValue -> LlvmValue -> B (LlvmValue, LlvmValue)
cmpxchg64 p cmp new = do
  k <- emitT (ICmpXchg False p cmp new AOSeqCst AOSeqCst SyncSystem (Just 8))
  oldV <- emitT (IExtractValue (val k) [0])
  okV <- emitT (IExtractValue (val k) [1])
  return (val oldV, val okV)

-- | @i8@ load (for scanning embedded byte fixtures).
load8 :: LlvmValue -> B LlvmValue
load8 p = do
  k <- emitT (ILoad i8 p (Just 1) False)
  return (val k)

-- | Opaque-@ptr@ load (8-byte aligned).
loadPtr :: LlvmValue -> B LlvmValue
loadPtr p = do
  k <- emitT (ILoad ptr p (Just 8) False)
  return (val k)

-- ---------------------------------------------------------------------------
-- * GOT-indirect dispatch
-- ---------------------------------------------------------------------------

-- | Indirect call through @__ghc_entry_got[slot]@: emits a typed
-- @getelementptr@ into the constant opaque-@ptr@ array, a non-volatile
-- load, and an indirect call at the given prototype. The slot is a
-- VALUE: pass a loop-varying or @argc@-derived index when the indirect
-- call must survive @opt -O2@ and Haskell-level devirtualization.
callGot :: Integer -> LlvmValue -> CallConv -> LlvmType -> [LlvmValue]
        -> B (Maybe Int)
callGot gotSize slot cc ty args = do
  gep <- emitT (IGetElementPtr True (TyArray (fromIntegral gotSize) ptr)
                  (glb "__ghc_entry_got") [c64 0, slot])
  ld <- emitT (ILoad ptr (val gep) (Just 8) False)
  emit (ICall TailNone cc ty (val ld) args [])

-- ---------------------------------------------------------------------------
-- * External declarations
-- ---------------------------------------------------------------------------

-- | @declare i32 @putchar(i32)@.
putcharDecl :: LlvmFunc
putcharDecl = extDecl "putchar" CCC i32 [i32]

-- | @declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)@.
memcpyDecl :: LlvmFunc
memcpyDecl =
  extDecl "llvm.memcpy.p0.p0.i64" CCC TyVoid [ptr, ptr, i64, i1]

-- | @declare i32 @memcmp(ptr, ptr, i64)@ (libc libcall, zero-cast).
memcmpDecl :: LlvmFunc
memcmpDecl = extDecl "memcmp" CCC i32 [ptr, ptr, i64]

-- | @declare i64 @llvm.ctpop.i64(i64)@.
ctpopDecl :: LlvmFunc
ctpopDecl = extDecl "llvm.ctpop.i64" CCC i64 [i64]

-- | @declare i64 @llvm.ctlz.i64(i64, i1)@.
ctlzDecl :: LlvmFunc
ctlzDecl = extDecl "llvm.ctlz.i64" CCC i64 [i64, i1]

-- | @declare i64 @llvm.cttz.i64(i64, i1)@.
cttzDecl :: LlvmFunc
cttzDecl = extDecl "llvm.cttz.i64" CCC i64 [i64, i1]

-- | @declare {i64, i1} @llvm.sadd.with.overflow.i64(i64, i64)@.
saddOvDecl :: LlvmFunc
saddOvDecl = extDecl "llvm.sadd.with.overflow.i64" CCC
  (TyStruct False [i64, i1]) [i64, i64]

-- | @declare {i64, i1} @llvm.uadd.with.overflow.i64(i64, i64)@.
uaddOvDecl :: LlvmFunc
uaddOvDecl = extDecl "llvm.uadd.with.overflow.i64" CCC
  (TyStruct False [i64, i1]) [i64, i64]

-- | @declare i64 @wo60_ffi_add(i64, i64)@ (test @.dylib@ helper).
ffiAddDecl :: LlvmFunc
ffiAddDecl = extDecl "wo60_ffi_add" CCC i64 [i64, i64]

-- | @declare i64 @wo60_ffi_muladd(i64, i64, i64)@ (test @.dylib@ helper).
ffiMulAddDecl :: LlvmFunc
ffiMulAddDecl = extDecl "wo60_ffi_muladd" CCC i64 [i64, i64, i64]

-- | @declare i64 @wo67_ffi_call_cb(ptr, i64)@: synchronous C trampoline
-- that invokes the callback. The callee travels as an opaque @ptr@
-- ('ValGlobal' of the callback function, never a cast).
ffiCallCbDecl :: LlvmFunc
ffiCallCbDecl = extDecl "wo67_ffi_call_cb" CCC i64 [ptr, i64]

-- | @declare i64 @wo67_fin_alloc()@: allocate a finalizable handle.
ffiFinAllocDecl :: LlvmFunc
ffiFinAllocDecl = extDecl "wo67_fin_alloc" CCC i64 []

-- | @declare i64 @wo67_fin_touch(i64)@: use a finalizable handle.
ffiFinTouchDecl :: LlvmFunc
ffiFinTouchDecl = extDecl "wo67_fin_touch" CCC i64 [i64]

-- | @declare i64 @wo67_fin_finalize(i64)@: run finalizers exactly once,
-- returning the exactly-once count.
ffiFinFinalizeDecl :: LlvmFunc
ffiFinFinalizeDecl = extDecl "wo67_fin_finalize" CCC i64 [i64]

-- | @declare i32 @pthread_create(ptr, ptr, ptr, ptr)@ (libc). The third
-- operand is the start routine as an opaque @ptr@; passing a 'ValGlobal'
-- function address needs no cast in opaque-pointer mode.
pthreadCreateDecl :: LlvmFunc
pthreadCreateDecl = extDecl "pthread_create" CCC i32 [ptr, ptr, ptr, ptr]

-- | @declare i32 @pthread_join(ptr, ptr)@ (libc, unused by the suite:
-- completion is observed through atomic done-counters, which keeps all
-- thread handles out of the IR and preserves the zero-cast audit).
pthreadJoinDecl :: LlvmFunc
pthreadJoinDecl = extDecl "pthread_join" CCC i32 [ptr, ptr]

-- | @declare i32 @clock_gettime(i32, ptr)@ (libc). The timespec travels
-- as an opaque @ptr@ to a @[2 x i64]@ scratch slot (tv_sec, tv_nsec
-- layout); no cast is involved in opaque-pointer mode.
clockGettimeDecl :: LlvmFunc
clockGettimeDecl = extDecl "clock_gettime" CCC i32 [i32, ptr]

-- | @declare i32 @sched_yield()@ (libc). Spin-waiting pthreads yield
-- the core instead of starving siblings (see 'yieldNow').
schedYieldDecl :: LlvmFunc
schedYieldDecl = extDecl "sched_yield" CCC i32 []

-- | @declare i64 @wo60_opaque_i64(i64)@ (linked C barrier, see
-- @cbits\/wo60_clock.c@). The identity function with a body that is
-- invisible at @opt -O2@ time, so the declaration alone keeps the
-- optimizer from reasoning about the result: unknown @i64@, @x@ at
-- runtime, stdout unchanged.
opaqueI64Decl :: LlvmFunc
opaqueI64Decl = extDecl "wo60_opaque_i64" CCC i64 [i64]

-- | Identity through the opaque barrier: @x@ at runtime, an unknown
-- @i64@ to the optimizer. Thread kernel trip counts and seeds through
-- this (e.g. @n + opaque(0)@) so timed kernels and constant oracle
-- wraps execute for real instead of folding.
opaqueI64 :: LlvmValue -> B LlvmValue
opaqueI64 v = do
  m <- callGlobal "wo60_opaque_i64" CCC (TyFun i64 [i64] False) [v]
  case m of
    Just k -> return (val k)
    Nothing -> error "LlvmPhaseBExpandedEmitter.opaqueI64: no result"

-- | Yield the CPU once via @sched_yield@ (result discarded). Emitted in
-- every pthread spin-wait so an 8-way ring cannot starve siblings on
-- shared performance cores.
yieldNow :: B ()
yieldNow = do
  _ <- callGlobal "sched_yield" CCC (TyFun i32 [] False) []
  return ()

-- | @CLOCK_MONOTONIC@ clock id: 6 on Darwin (the suite's pinned
-- @aarch64-apple-darwin@ target; Linux uses 1). Using Linux's 1 on
-- Darwin makes @clock_gettime@ fail with @EINVAL@ and leaves the
-- timespec untouched (zero deltas).
clockMonotonic :: LlvmValue
clockMonotonic = c32 6

-- | Nanoseconds since boot via @clock_gettime(CLOCK_MONOTONIC)@ into a
-- @[2 x i64]@ scratch slot (tv_sec, tv_nsec layout).
monoNS :: LlvmValue -> B LlvmValue
monoNS tsSlot = do
  _ <- callGlobal "clock_gettime" CCC
    (TyFun i32 [i32, ptr] False) [clockMonotonic, tsSlot]
  secPtr <- gepArray 2 tsSlot (c64 0)
  sec <- load64 secPtr
  nsPtr <- gepArray 2 tsSlot (c64 1)
  ns <- load64 nsPtr
  secNS <- mul64 sec (c64 1000000000)
  add64 secNS ns

-- | External-linkage @CCC@ definition spec (for C-visible callbacks:
-- the C trampoline calls them by symbol name, so no function pointer
-- ever crosses the IR).
extFuncSpec :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> FuncSpec
extFuncSpec name ret params = FuncSpec
  { fsName = name
  , fsLinkage = LExternal
  , fsCallConv = CCC
  , fsRet = ret
  , fsParams = params
  , fsAttrs = [ANounwind, AWillReturn]
  , fsSection = Nothing
  }

-- | Mutable @i64@ global initialized to @n@ (shared atomic cell).
mutableI64Global :: String -> Integer -> LlvmGlobal
mutableI64Global name n = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 n)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Mutable @[n x i64]@ global initialized to zero (shared array cell).
mutableI64ArrayGlobal :: String -> Integer -> LlvmGlobal
mutableI64ArrayGlobal name n = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyArray (fromIntegral n) i64
  , globInit = Just ConstZeroInit
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Read-only @[n+1 x i8]@ global holding a byte fixture (@c"..."@).
-- @n@ is the 'String' length; the trailing NUL is implicit.
cstringGlobal :: String -> String -> LlvmGlobal
cstringGlobal name text = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = TyArray (fromIntegral (length text + 1)) i8
  , globInit = Just (ConstCString (BS.pack (map (fromIntegral . fromEnum) text)))
  , globSection = Nothing
  , globAlign = Just 1
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- ---------------------------------------------------------------------------
-- * Decimal printing
-- ---------------------------------------------------------------------------

-- | Emit @putchar(c)@ for an @i32@ character code.
putcharCall :: LlvmValue -> B ()
putcharCall ch = do
  _ <- emit (ICall TailNone CCC (TyFun i32 [i32] False)
              (glb "putchar") [ch] [])
  return ()

-- | Recursive unsigned @i64@ decimal printer (no loops, no casts beyond
-- @i64@-to-@i32@ truncation of a single digit). Called by 'printI64'.
printU64Name :: String
printU64Name = "wo60_print_u64"

printU64Func :: LlvmFunc
printU64Func = buildFunc
  (defSpec printU64Name i64 [(i64, [])])
  { fsCallConv = CCC } $ do
    q <- udiv64 (arg 0) (c64 10)
    r <- urem64 (arg 0) (c64 10)
    needRecurse <- icmp64 ICmpUge (arg 0) (c64 10)
    condBrTo needRecurse "recurse" "digit"
    startBlock "recurse"
    _ <- callGlobal printU64Name CCC (TyFun i64 [i64] False) [q]
    d1 <- add64 r (c64 48)
    c1v <- truncTo32 d1
    putcharCall c1v
    retV i64 (c64 0)
    startBlock "digit"
    d2 <- add64 r (c64 48)
    c2v <- truncTo32 d2
    putcharCall c2v
    retV i64 (c64 0)

-- | Recursive signed @i64@ decimal printer (handles negatives).
printI64Name :: String
printI64Name = "wo60_print_i64"

printI64Func :: LlvmFunc
printI64Func = buildFunc
  (defSpec printI64Name i64 [(i64, [])])
  { fsCallConv = CCC } $ do
    neg <- icmp64 ICmpSlt (arg 0) (c64 0)
    condBrTo neg "neg" "pos"
    startBlock "neg"
    putcharCall (c32 45)
    mag <- sub64 (c64 0) (arg 0)
    _ <- callGlobal printU64Name CCC (TyFun i64 [i64] False) [mag]
    retV i64 (c64 0)
    startBlock "pos"
    _ <- callGlobal printU64Name CCC (TyFun i64 [i64] False) [arg 0]
    retV i64 (c64 0)

-- | Print one @i64@ in decimal (no newline).
printI64 :: LlvmValue -> B ()
printI64 v = do
  _ <- callGlobal printI64Name CCC (TyFun i64 [i64] False) [v]
  return ()

-- | Print one @i64@ in decimal followed by @\\n@.
printI64Ln :: LlvmValue -> B ()
printI64Ln v = do
  printI64 v
  printNewline

-- | Print @\\n@.
printNewline :: B ()
printNewline = putcharCall (c32 10)

-- | Print a short ASCII string (each byte one @putchar@ call).
printStr :: String -> B ()
printStr s = mapM_ (\ch -> putcharCall (c32 (toInteger (fromEnum ch)))) s

-- ---------------------------------------------------------------------------
-- * Module assembly (Post-TNTC split info tables)
-- ---------------------------------------------------------------------------

-- | One GOT-indexed entry: the code function plus its info-table row
-- @(ptrBitmap, shapeBits, srtOrCost, kindArity)@.
data GotEntry = GotEntry
  { geName :: !String
  , geFunc :: !LlvmFunc
  , geInfo :: !(Word64, Word64, Word64, Word64)
  } deriving (Eq, Show)

infoRowType :: LlvmType
infoRowType = TyStruct False [i64, i64, i64, i64]

infoRow :: (Word64, Word64, Word64, Word64) -> LlvmConst
infoRow (a, b, c, d) = ConstStruct
  [ ConstInt i64 (fromIntegral a)
  , ConstInt i64 (fromIntegral b)
  , ConstInt i64 (fromIntegral c)
  , ConstInt i64 (fromIntegral d)
  ]

-- | Assemble a complete Post-@TNTC@ module: @__ghc_entry_got@ (internal
-- constant opaque-@ptr@ array of direct 'ConstGlobalAddr' elements) plus
-- @__ghc_info_table@ (internal constant struct array, cold metadata kept
-- out of the instruction stream), the entry functions, extra functions
-- (typically @main@), extra globals (e.g. thunk state), and external
-- declarations. Standard helpers (@putchar@, decimal printers) and the
-- requested intrinsic\/libcall declarations are appended automatically.
mkGhcModule :: String -> [GotEntry] -> [LlvmFunc] -> [LlvmGlobal]
            -> [LlvmFunc] -> LlvmModule
mkGhcModule source entries extraFuncs extraGlobals decls =
  let -- Note [B7 single-pass assembly]: the entry functions, GOT
      -- constants and info rows file in one left-to-right pass over
      -- the entries (each reversed back once) instead of three
      -- separate traversals spelling the same three lists. Total
      -- explicit recursion (no 'Data.List.foldl'').
      (revFuncs, revGot, revInfo) = fileEntries ([], [], []) entries
      fileEntries :: ([LlvmFunc], [LlvmConst], [LlvmConst]) -> [GotEntry]
                  -> ([LlvmFunc], [LlvmConst], [LlvmConst])
      fileEntries acc [] = acc
      fileEntries acc (e : es) =
        let !accNext = fileEntry acc e in fileEntries accNext es
      fileEntry (fs, gs, is) e =
        (geFunc e : fs, ConstGlobalAddr (geName e) : gs, infoRow (geInfo e) : is)
      funcs = reverse revFuncs
      n = length funcs
      gotTy = TyArray (fromIntegral n) ptr
      gotGlobal = LlvmGlobal
        { globName = "__ghc_entry_got"
        , globLinkage = LInternal
        , globVisibility = VDefault
        , globIsConst = True
        , globType = gotTy
        , globInit = Just (ConstArray (reverse revGot))
        , globSection = Just "__DATA,__got"
        , globAlign = Just 8
        , globUnnamedAddr = UANone
        , globAttrs = []
        }
      infoTy = TyArray (fromIntegral n) infoRowType
      infoGlobal = LlvmGlobal
        { globName = "__ghc_info_table"
        , globLinkage = LInternal
        , globVisibility = VDefault
        , globIsConst = True
        , globType = infoTy
        , globInit = Just (ConstArray (reverse revInfo))
        , globSection = Nothing
        , globAlign = Just 8
        , globUnnamedAddr = UANone
        , globAttrs = []
        }
  in LlvmModule
    { modTriple = "aarch64-apple-darwin"
    , modDataLayout = ""
    , modSourceFile = source
    , modGlobals = [gotGlobal, infoGlobal, seedSlotGlobal] ++ extraGlobals
    , modAliases = []
    , modFuncs = funcs
        ++ extraFuncs
        ++ [printU64Func, printI64Func]
        ++ [putcharDecl, clockGettimeDecl, schedYieldDecl]
        ++ decls
    , modThinLtoSummary = False
    }

-- | Standard @main(i32 argc, ptr argv) -> i32@ wrapper spec.
mainSpec :: String -> FuncSpec
mainSpec name = FuncSpec
  { fsName = name
  , fsLinkage = LExternal
  , fsCallConv = CCC
  , fsRet = i32
  , fsParams = [(i32, []), (ptr, [])]
  , fsAttrs = [ANounwind]
  , fsSection = Nothing
  }

-- | Build the external @main@: runs the body then returns @0@.
mkMain :: B () -> LlvmFunc
mkMain body = buildFunc (mainSpec "main") (body >> retV i32 (c32 0))

-- | Timed iterations per run (matches the live CLR\/WasmGC @5@).
timedItersPerRun :: Integer
timedItersPerRun = 5

-- | Untimed warmup iterations per run (matches the live suites).
timedWarmups :: Integer
timedWarmups = 5

-- | Live-kernel seed\/result slot: every timed module carries a mutable
-- @i64@ global under this name (appended by 'mkGhcModule'). Timed
-- iterations thread the kernel input and result through it with
-- @seq_cst@ atomics so @opt -O2@ can neither constant-fold the kernel
-- (the loaded input is clobbered by the opaque @clock_gettime@ call)
-- nor reschedule the inlined pure arithmetic outside the clock bracket
-- (data dependence on the unforwardable atomic load, with the result
-- stored before the closing timestamp).
seedSlotName :: String
seedSlotName = "wo60_seed_slot"

-- | Mutable @i64@ seed\/result slot global (zero-initialized).
seedSlotGlobal :: LlvmGlobal
seedSlotGlobal = mutableI64Global seedSlotName 0

-- | Timed entry point over a canonical oracle-print action and a
-- seed-dependent, print-free kernel action.
--
-- With no arguments the binary prints exactly the oracle lines (byte
-- parity with the native oracle). With any argument it additionally
-- runs @timedWarmups@ untimed warmup iterations and
-- @timedItersPerRun@ timed in-process iterations, each timing ONLY the
-- kernel action via @clock_gettime(CLOCK_MONOTONIC)@, then prints
-- @---@TIMING---@, the accumulated result, and one nanosecond line per
-- timed iteration (the live CLR\/WasmGC protocol).
--
-- The seed is @argc - 1@ (1 in timed mode): runtime-unknown, so @opt
-- -O2@ cannot constant-fold the kernel, and identical across sides so
-- both measure the same work. Every iteration chains through the
-- atomic 'seedSlotName' slot (@input = seed + previous result@), which
-- pins the inlined kernel inside the clock bracket: the atomic load
-- cannot forward across the opaque clock call and the atomic result
-- store cannot sink below the closing timestamp. One timed iteration
-- runs the kernel action @inner@ times (accumulated) so sub-0.2ms
-- kernels still produce measurable samples.
mkTimedMain :: B () -> (LlvmValue -> B LlvmValue) -> Integer -> LlvmFunc
mkTimedMain oracle kernelOfSeed inner =
  buildFunc (mainSpec "main") $ do
    accSlot <- allocaArray 1
    tsSlot <- allocaArray 2
    dtSlot <- allocaArray timedItersPerRun
    jSlot <- allocaArray 1
    rSlot <- allocaArray 1
    oracle
    argc64 <- zextTo64 (arg 0)
    seed <- sub64 argc64 (c64 1)
    wantTimed <- icmp64 ICmpSgt argc64 (c64 1)
    condBrTo wantTimed "timed" "single"
    startBlock "single"
    retV i32 (c32 0)
    startBlock "timed"
    printStr "---TIMING---"
    printNewline
    mapM_ (warmupIter jSlot rSlot seed) [1 .. timedWarmups]
    storeAt 1 accSlot 0 (c64 0)
    mapM_ (timedIter jSlot rSlot seed accSlot tsSlot dtSlot) [0 .. timedItersPerRun - 1]
    accFinal <- loadAt 1 accSlot 0
    printI64Ln accFinal
    mapM_ (\j -> loadAt timedItersPerRun dtSlot j >>= printI64Ln)
      [0 .. timedItersPerRun - 1]
    retV i32 (c32 0)
  where
    -- | One untimed\/timed work unit: @inner@ kernel calls, accumulated
    -- via a real IR loop (never unrolled in Haskell, so large @inner@
    -- counts like @4000@ stay O(1) IR size and match native ghc -O2's loop).
    runInner :: String -> LlvmValue -> LlvmValue -> LlvmValue -> B LlvmValue
    runInner pfx jSlot rSlot s
      | inner <= 1 = do
          sj <- add64 s (c64 1)
          kernelOfSeed sj
      | otherwise = do
          storeAt 1 jSlot 0 (c64 1)
          storeAt 1 rSlot 0 (c64 0)
          brTo (pfx ++ "_hdr")
          startBlock (pfx ++ "_hdr")
          j <- loadAt 1 jSlot 0
          done <- icmp64 ICmpSgt j (c64 inner)
          condBrTo done (pfx ++ "_done") (pfx ++ "_body")
          startBlock (pfx ++ "_body")
          sj <- add64 s j
          r <- kernelOfSeed sj
          cur <- loadAt 1 rSlot 0
          nxt <- add64 cur r
          storeAt 1 rSlot 0 nxt
          j1 <- add64 j (c64 1)
          storeAt 1 jSlot 0 j1
          brTo (pfx ++ "_hdr")
          startBlock (pfx ++ "_done")
          loadAt 1 rSlot 0
    -- | One chained work unit: fold the previous result into the input
    -- through the atomic seed slot (see 'seedSlotName').
    liveUnit :: String -> LlvmValue -> LlvmValue -> LlvmValue -> B LlvmValue
    liveUnit pfx jSlot rSlot s = do
      prev <- loadAtomic64 (glb seedSlotName)
      input <- add64 s prev
      r <- runInner pfx jSlot rSlot input
      storeAtomic64 r (glb seedSlotName)
      return r
    -- | One untimed warmup iteration.
    warmupIter :: LlvmValue -> LlvmValue -> LlvmValue -> Integer -> B ()
    warmupIter jSlot rSlot seed j = do
      s <- add64 seed (c64 j)
      _ <- liveUnit ("wu" ++ show j) jSlot rSlot s
      return ()
    -- | One timed iteration: clock the chained work unit, stash dt,
    -- fold acc.
    timedIter :: LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue
              -> Integer -> B ()
    timedIter jSlot rSlot seed accSlot tsSlot dtSlot j = do
      s <- add64 seed (c64 (j + 1))
      t0 <- monoNS tsSlot
      r <- liveUnit ("ti" ++ show j) jSlot rSlot s
      t1 <- monoNS tsSlot
      dt <- sub64 t1 t0
      storeAt timedItersPerRun dtSlot j dt
      acc <- loadAt 1 accSlot 0
      acc1 <- add64 acc r
      storeAt 1 accSlot 0 acc1
    -- | Slot helpers over @[n x i64]@ scratch arrays.
    storeAt :: Integer -> LlvmValue -> Integer -> LlvmValue -> B ()
    storeAt n slot j v = do
      p <- gepArray n slot (c64 j)
      store64 v p
    loadAt :: Integer -> LlvmValue -> Integer -> B LlvmValue
    loadAt n slot j = do
      p <- gepArray n slot (c64 j)
      load64 p
