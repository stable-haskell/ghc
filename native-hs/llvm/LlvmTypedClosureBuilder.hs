-- SPDX-License-Identifier: Apache-2.0
-- | Clean opaque-@ptr@ closure\/constructor\/thunk\/PAP builder
-- combinators for Phase B (@MstgToLlvmBitcode).
--
-- Every combinator builds typed heterogenous layouts where code
-- pointers and heap references stay first-class opaque 'TyPtr'
-- end-to-end: no 'ICast', no 'ConstPtrToInt', no 'ConstIntToPtr' is
-- ever emitted, so output passes 'auditModuleQuality' trivially.
--
-- 'Cb' is a tiny indexing monad: it mints fresh positional 'ValTmp'
-- indices as result-producing instructions are emitted, so callers
-- never hand-track SSA numbers.
module LlvmTypedClosureBuilder
  ( Cb
  , runCb
  , runCbFrom
  , emitR
  , emit_
  , conType
  , thunkType
  , papApplyType
  , mkConGlobal
  , mkThunkGlobal
  , mkCodeDecl
  , mkPapDecl
  , callDirect
  , papCall
  , gepField
  , loadField
  , storeField
  ) where

import LlvmBitcodeAst

-- ---------------------------------------------------------------------------
-- * Indexing monad
-- ---------------------------------------------------------------------------

-- | Builder carrying the next free 'ValTmp' index plus emitted
-- instructions (in emission order). The stream is a Hughes
-- difference list, so splicing two builders is function composition
-- (@O(1)@) and a whole @n@-instruction program materializes in one
-- linear pass: emission is @O(n)@ total instead of the quadratic
-- left-nested @++@ the naive list version pays.
newtype Cb a = Cb (Int -> (a, Int, [LlvmInst] -> [LlvmInst]))

instance Functor Cb where
  fmap f (Cb g) = Cb (\n -> let (a, n', d) = g n in (f a, n', d))

instance Applicative Cb where
  pure a = Cb (\n -> (a, n, id))
  (Cb gf) <*> (Cb ga) = Cb (\n ->
    let (f, n', d1) = gf n
        (a, n'', d2) = ga n'
    in (f a, n'', d1 . d2))

instance Monad Cb where
  (Cb g) >>= f = Cb (\n ->
    let (a, n', d1) = g n
        Cb h = f a
        (b, n'', d2) = h n'
    in (b, n'', d1 . d2))

-- | Run a builder from index 0.
runCb :: Cb a -> (a, [LlvmInst])
runCb (Cb g) = let (a, _, d) = g 0 in (a, d [])

-- | Run a builder from an explicit starting index (for appending to
-- existing code with @n@ result-producing instructions).
runCbFrom :: Int -> Cb a -> (a, [LlvmInst])
runCbFrom n (Cb g) = let (a, _, d) = g n in (a, d [])

-- | Emit a result-producing instruction, minting its 'ValTmp'.
emitR :: LlvmInst -> Cb LlvmValue
emitR i = Cb (\n -> (ValTmp n, n + 1, (i :)))

-- | Emit a non-result instruction (calls returning @void@, stores,
-- terminators); the index is untouched.
emit_ :: LlvmInst -> Cb ()
emit_ i = Cb (\n -> ((), n, (i :)))

-- ---------------------------------------------------------------------------
-- * Layout types
-- ---------------------------------------------------------------------------

-- | Constructor layout: @\\{ i64 tag, ptr x nPtr, i64 x nInt \\}@.
-- Unboxed payload words stay @i64@; every heap\/code reference is
-- 'TyPtr'.
conType :: Int -> Int -> LlvmType
conType nPtr nInt =
  TyStruct False (TyInt 64 : replicate nPtr TyPtr ++ replicate nInt (TyInt 64))

-- | Thunk layout: @\\{ ptr code, ptr x nPayload \\}@. The code slot
-- holds a @fastcc@ entry of type @ptr (ptr)@ as an opaque pointer.
thunkType :: Int -> LlvmType
thunkType nPayload = TyStruct False (replicate (nPayload + 1) TyPtr)

-- | Arity-indexed PAP apply-function type: @ptr (ptr, ..., ptr)@
-- with @n@ payload parameters.
papApplyType :: Int -> LlvmType
papApplyType n = TyFun TyPtr (replicate n TyPtr) False

-- ---------------------------------------------------------------------------
-- * Globals and declarations
-- ---------------------------------------------------------------------------

-- | Static constructor: tag plus code\/heap references (global
-- addresses, direct 'TyPtr' entries) plus unboxed words.
mkConGlobal :: String -> Integer -> [String] -> [Integer]
            -> LlvmGlobal
mkConGlobal name tag ptrs ints =
  let nPtr = length ptrs
      nInt = length ints
  in LlvmGlobal
    { globName = name
    , globLinkage = LInternal
    , globVisibility = VDefault
    , globIsConst = True
    , globType = conType nPtr nInt
    , globInit = Just (ConstStruct
        (ConstInt (TyInt 64) tag
          : map ConstGlobalAddr ptrs ++ map (ConstInt (TyInt 64)) ints))
    , globSection = Nothing
    , globAlign = Just 8
    , globUnnamedAddr = UANone
    , globAttrs = []
    }

-- | Static thunk: code pointer plus payload pointers, all direct.
mkThunkGlobal :: String -> String -> [String] -> LlvmGlobal
mkThunkGlobal name code payload =
  LlvmGlobal
    { globName = name
    , globLinkage = LInternal
    , globVisibility = VDefault
    , globIsConst = False
    , globType = thunkType (length payload)
    , globInit = Just (ConstStruct
        (ConstGlobalAddr code : map ConstGlobalAddr payload))
    , globSection = Nothing
    , globAlign = Just 8
    , globUnnamedAddr = UANone
    , globAttrs = []
    }

-- | Declaration of a @fastcc@ code entry taking @n@ opaque pointers
-- and returning an opaque pointer.
mkCodeDecl :: String -> Int -> LlvmFunc
mkCodeDecl name n = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = TyPtr
  , funParams = replicate n (TyPtr, [])
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

-- | Declaration of an arity-indexed PAP apply helper
-- (@pap_apply_N@, @fastcc@).
mkPapDecl :: String -> Int -> LlvmFunc
mkPapDecl name n = (mkCodeDecl name n)
  { funCallConv = CCFast
  , funRetType = TyPtr
  , funParams = replicate n (TyPtr, [])
  }

-- ---------------------------------------------------------------------------
-- * Calls and field loads
-- ---------------------------------------------------------------------------

-- | Direct call with the exact callee 'TyFun': no prototype mismatch
-- by construction. The caller supplies the callee symbol, convention,
-- return\/parameter types and arguments.
callDirect :: String -> CallConv -> LlvmType -> [LlvmType] -> [LlvmValue]
           -> Cb LlvmValue
callDirect callee cc ret params args =
  emitR (ICall TailNone cc (TyFun ret params False)
    (ValGlobal callee) args [])

-- | Call an arity-indexed PAP apply helper with the exact
-- 'papApplyType' prototype.
papCall :: String -> Int -> [LlvmValue] -> Cb LlvmValue
papCall helper n args =
  emitR (ICall TailNone CCFast (papApplyType n)
    (ValGlobal helper) args [])

-- | Address of struct field @k@: exact @getelementptr@ with the
-- @i64 0@ pointer step and the @i32@ struct step LLVM requires for
-- struct source element types. Zero casts. Single source of truth
-- for typed field addresses: 'loadField', 'storeField' and the
-- @MstgToLlvmBitcode@ field accessors all share this shape.
gepField :: LlvmValue -> LlvmType -> Int -> Cb LlvmValue
gepField base sty k =
  emitR (IGetElementPtr True sty base
    [ ValConst (ConstInt (TyInt 64) 0)
    , ValConst (ConstInt (TyInt 32) (fromIntegral k))
    ])

-- | Load struct field @k@ of type @ft@ from a struct pointer: exact
-- @getelementptr@ plus typed @load@, zero casts.
loadField :: LlvmValue -> LlvmType -> Int -> LlvmType -> Cb LlvmValue
loadField base sty k ft = do
  addr <- gepField base sty k
  emitR (ILoad ft addr (Just 8) False)

-- | Store @val@ into struct field @k@: exact @getelementptr@ plus
-- @store@, zero casts. The mirror of 'loadField' for freshly
-- allocated cells the traversal itself owns (a store carries no
-- result type, so unlike 'loadField' this takes no field type).
storeField :: LlvmValue -> LlvmType -> Int -> LlvmValue -> Cb ()
storeField base sty k val = do
  addr <- gepField base sty k
  emit_ (IStore val addr (Just 8) False)
