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
  , maxClosurePayloadWords
  , checkConPayload
  , checkThunkPayload
  , checkPapArity
  , checkFieldIndex
  , checkFieldType
  , fieldType
  , checkAlignBytes
  , mkConGlobalChecked
  , mkThunkGlobalChecked
  , gepFieldChecked
  , loadFieldChecked
  , storeFieldChecked
  , storeFieldTypedChecked
  ) where

import LlvmBitcodeAst

import Data.Bits ((.&.))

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

-- ---------------------------------------------------------------------------
-- * Layout validation (fail-closed boundary)
-- ---------------------------------------------------------------------------

-- Note [W185-09 Closure Layout Checks]:
-- constructor tags, payload counts, field indices and alignments
-- are untrusted at this boundary: a negative tag, an out-of-range
-- field step or a non-power-of-two alignment would lower to IR that
-- @opt -passes=verify@ rejects (or, worse, miscompiles). The
-- validators below refuse such shapes as @Left@ and the checked
-- smart constructors thread them instead of the raw builders
-- (See Note [W185-09 Checked Constructors]).
--
-- Note [W185-09 Checked Constructors]:
-- 'mkConGlobalChecked', 'mkThunkGlobalChecked', 'gepFieldChecked',
-- 'loadFieldChecked' and 'storeFieldChecked' run the
-- (See Note [W185-09 Closure Layout Checks]) validators before
-- building anything, so callers that need refusal use them; the raw
-- builders stay total for existing callers with already-validated
-- inputs.

-- | Maximum closure payload words accepted in one static closure.
-- Bounds one static initializer, keeping global emission linear.
maxClosurePayloadWords :: Int
maxClosurePayloadWords = 1024

-- | Refuse tags outside the unsigned 64-bit info-table tag range and
-- payload counts that are negative or unbounded.
checkConPayload :: Integer -> Int -> Int -> Either String ()
checkConPayload tag nPtr nInt
  | tag < 0 =
      Left ("constructor tag out of range: " ++ show tag)
  | tag >= 2 ^ (64 :: Int) =
      Left ("constructor tag out of range: " ++ show tag)
  | nPtr < 0 || nInt < 0 =
      Left ("negative closure payload count: "
        ++ show nPtr ++ " ptr, " ++ show nInt ++ " int")
  | nPtr + nInt > maxClosurePayloadWords =
      Left ("closure payload too large: "
        ++ show (nPtr + nInt) ++ " words")
  | otherwise = Right ()

-- | Refuse negative or unbounded thunk payload counts.
checkThunkPayload :: Int -> Either String ()
checkThunkPayload n
  | n < 0 =
      Left ("negative thunk payload count: " ++ show n)
  | n > maxClosurePayloadWords =
      Left ("thunk payload too large: " ++ show n ++ " words")
  | otherwise = Right ()

-- | Refuse negative or unbounded PAP arities.
checkPapArity :: Int -> Either String ()
checkPapArity n
  | n < 0 =
      Left ("negative PAP arity: " ++ show n)
  | n > maxClosurePayloadWords =
      Left ("PAP arity too large: " ++ show n)
  | otherwise = Right ()

-- | Refuse field steps that address no struct field: negative steps,
-- steps past the last field, and steps on non-struct element types.
-- Only struct element types have numbered fields here; array steps
-- stay with the untyped lowering path.
checkFieldIndex :: LlvmType -> Int -> Either String ()
checkFieldIndex (TyStruct _ fields) k
  | k < 0 =
      Left ("field index out of range: " ++ show k)
  | k < length fields = Right ()
  | otherwise =
      Left ("field index out of range: " ++ show k
        ++ " of " ++ show (length fields))
checkFieldIndex sty _ =
  Left ("field access on non-struct type: " ++ show sty)

-- | The declared type of struct field @k@, when @sty@ is a struct and
-- @k@ is in range (W282).
fieldType :: LlvmType -> Int -> Maybe LlvmType
fieldType (TyStruct _ fields) k
  | k >= 0 = indexList fields k
  | otherwise = Nothing
fieldType _ _ = Nothing

-- | Refuse a field access whose stated type disagrees with the
-- struct's declared field type (W282): under opaque pointers a
-- mismatched load\/store type is exactly what @opt -passes=verify@
-- rejects, so the checked constructors refuse it up front. Index
-- refusal is inherited from 'checkFieldIndex'.
checkFieldType :: LlvmType -> Int -> LlvmType -> Either String ()
checkFieldType sty k ft = case checkFieldIndex sty k of
  Left e -> Left e
  Right () -> case fieldType sty k of
    Just declared
      | declared == ft -> Right ()
      | otherwise ->
          Left ("field type mismatch at " ++ show k ++ ": declared "
            ++ show declared ++ ", stated " ++ show ft)
    Nothing ->
      Left ("field index out of range: " ++ show k)

-- | Refuse alignments LLVM rejects: @Nothing@ (unspecified) is fine,
-- otherwise the byte count must be a power of two within the
-- writer's range.
checkAlignBytes :: Maybe Int -> Either String ()
checkAlignBytes Nothing = Right ()
checkAlignBytes (Just a)
  | a >= 1 && a <= 4096 && (a .&. (a - 1)) == 0 = Right ()
  | otherwise = Left ("alignment out of range: " ++ show a)

-- | 'mkConGlobal' guarded by the layout checks.
mkConGlobalChecked :: String -> Integer -> [String] -> [Integer]
                   -> Either String LlvmGlobal
mkConGlobalChecked name tag ptrs ints
  | null name = Left "constructor global with empty name"
  | otherwise =
      case checkConPayload tag (length ptrs) (length ints) of
        Left e -> Left e
        Right () -> Right (mkConGlobal name tag ptrs ints)

-- | 'mkThunkGlobal' guarded by the layout checks.
mkThunkGlobalChecked :: String -> String -> [String]
                     -> Either String LlvmGlobal
mkThunkGlobalChecked name code payload
  | null name = Left "thunk global with empty name"
  | null code = Left "thunk code symbol with empty name"
  | otherwise =
      case checkThunkPayload (length payload) of
        Left e -> Left e
        Right () -> Right (mkThunkGlobal name code payload)

-- | 'gepField' guarded by the field-index check.
gepFieldChecked :: LlvmValue -> LlvmType -> Int
                -> Either String (Cb LlvmValue)
gepFieldChecked base sty k = case checkFieldIndex sty k of
  Left e -> Left e
  Right () -> Right (gepField base sty k)

-- | 'loadField' guarded by the field-index and field-type checks
-- (W282: the stated load type must be the declared field type).
loadFieldChecked :: LlvmValue -> LlvmType -> Int -> LlvmType
                 -> Either String (Cb LlvmValue)
loadFieldChecked base sty k ft = case checkFieldType sty k ft of
  Left e -> Left e
  Right () -> Right (loadField base sty k ft)

-- | 'storeField' guarded by the field-index check.
storeFieldChecked :: LlvmValue -> LlvmType -> Int -> LlvmValue
                  -> Either String (Cb ())
storeFieldChecked base sty k val = case checkFieldIndex sty k of
  Left e -> Left e
  Right () -> Right (storeField base sty k val)

-- | 'storeField' additionally guarded by the declared field type
-- (W282): callers stating the field type get the same fail-closed
-- check 'loadFieldChecked' applies, instead of a raw store whose
-- value type only the verifier would catch.
storeFieldTypedChecked :: LlvmValue -> LlvmType -> Int -> LlvmType
                       -> LlvmValue -> Either String (Cb ())
storeFieldTypedChecked base sty k ft val =
  case checkFieldType sty k ft of
    Left e -> Left e
    Right () -> Right (storeField base sty k val)
