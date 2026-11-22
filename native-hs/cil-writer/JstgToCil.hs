-- SPDX-License-Identifier: Apache-2.0
-- | Dual-tier JSTG 2.2 document to CIL assembly lowering.
--
-- Each top-level 'Ast.AstBind' becomes a static method on the module
-- class @\<unit\>.\<Module\>$Code@ (namespace = JSTG unit, type name =
-- JSTG module suffixed with @$Code@). The emitted assembly also
-- carries the 'GhcClrRtsGen.rtsTypeDefs' runtime model, so every
-- 'ConW1'/'ConR2'/'Thunk'/'Pap' reference below resolves locally.
--
-- Tier design (plan section 4.2):
--
-- * @$clrDirect@: a binding whose tail-position self-calls are all
--   scalar ('TInt64'\/'TFloat64') compiles to @\<name\>$clrDirect@
--   with a trailing @(int depth)@ parameter. The prologue throws the
--   dedicated 'GhcClrRtsGen' @BounceException@ once
--   @depth >= 'maxClrDirectDepth'@, and tail-position self-calls emit
--   the @tail.@ prefix with @depth+1@.
-- * @$fiber@: any other self-recursive binding compiles to
--   @\<name\>$fiber@ with the same depth parameter and guard, but
--   recursive calls stay plain calls (no @tail.@ prefix): the general
--   Fiber-stack path. A same-named wrapper forwards with @depth 0@.
-- * Non-recursive bindings compile to one plain static method.
--
-- Bounce decision: the bounce is a @newobj BounceException@
-- followed by @throw@ (NOT a @tail. call@ to a @Dispatcher.Bounce@
-- stub). Rationale: a single verifiable sequence that is return-type
-- agnostic (a @tail. call@ to a @void@ stub would not verify in
-- non-@void@ methods), needs no cross-type call-site plumbing, and
-- keeps CIL frame depth bounded by construction: 'maxClrDirectDepth'
-- frames can never accumulate, so 'StackOverflowException' cannot
-- surface from lowered recursion. A future dispatcher loop catches
-- @BounceException@ and resumes on the explicit 'Fiber' stack.
--
-- Day-1 deviations (documented, not hidden): 0-argument
-- @updatable@\/@single-entry@ closures lower strictly (one 'Thunk'
-- allocation shared across uses, settled value published via
-- @Thunk.Publish@ which carries the @Volatile.Write@ release-store);
-- full lazy forcing via @Thunk.Evaluate@ arrives with the dispatcher.
-- Tail-position 2-arity constructors in a @$clrDirect@ loop allocate
-- the mutable @ConTmcR2@ tail cell; all other constructors use the
-- immutable @ConR2@. Partial application builds a @Pap@ value;
-- executing it awaits @Pap.Apply@.
module JstgToCil
  ( maxClrDirectDepth
  , lowerDoc
  , lowerDocWithName
  ) where

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ConvKind (..)
  , Label (..)
  , sysConsole
  , sysObject
  , version0000
  )
import Control.Monad (when)
import Data.Int (Int32, Int64)
import Data.List (sortOn)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import qualified Data.Map.Strict as Map
import qualified GhcClrRtsGen as Rts
import qualified Jstg.Ast as Ast

-- | CIL frame-depth budget between Fiber bounces. Guarded methods
-- throw @BounceException@ instead of recursing once @depth@ reaches
-- this value (plan Tier A\/C guard).
maxClrDirectDepth :: Int
maxClrDirectDepth = 64

-- | Lower a JSTG 2.2 document, naming the assembly after its unit.
lowerDoc :: Ast.AstDoc -> Either String CilAssembly
lowerDoc doc = lowerDocWithName (Ast.astUnit doc) doc

-- | Lower a JSTG 2.2 document into an explicitly named assembly.
lowerDocWithName :: String -> Ast.AstDoc -> Either String CilAssembly
lowerDocWithName asmName doc = do
  when (null asmName) (Left "lowerDoc: empty assembly name")
  binds <- collectBinds doc
  ordered <- planBindings binds
  let codeRef = codeTypeRef doc
  table <- buildCallees ordered
  methodGroups <- mapM (lowerBinding codeRef table) ordered
  let methods = sortOn metName (concat methodGroups)
  when (null methods) (Left "lowerDoc: no methods generated")
  let codeDef = CilTypeDef
        { tdNamespace = Ast.astUnit doc
        , tdName = codeTypeName doc
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = methods
        }
  Right (CilAssembly asmName version0000 (Rts.rtsTypeDefs ++ [codeDef]) Nothing)

-- ------------------------------------------------------------ shapes

-- | @<Module>$Code@: the single code type of a lowered document.
codeTypeName :: Ast.AstDoc -> String
codeTypeName doc = Ast.astModule doc ++ "$Code"

-- | Local reference to the document's code type.
codeTypeRef :: Ast.AstDoc -> CilTypeRef
codeTypeRef doc = CilTypeRef Nothing (Ast.astUnit doc) (codeTypeName doc)

-- ------------------------------------------------------ runtime refs
-- NOTE: these names are coupled to 'GhcClrRtsGen' by construction;
-- that module exposes exactly (rtsAssemblyName, rtsTypeDefs), so the
-- coupling is re-checked by the writer (unknown local call targets
-- and field parents are refused there).

-- | Local reference to a @GhcClr.Rts@ runtime type.
rtsRef :: String -> CilTypeRef
rtsRef name = CilTypeRef Nothing Rts.rtsAssemblyName name

conW1Ref :: CilTypeRef
conW1Ref = rtsRef "ConW1"

conR2Ref :: CilTypeRef
conR2Ref = rtsRef "ConR2"

conTmcR2Ref :: CilTypeRef
conTmcR2Ref = rtsRef "ConTmcR2"

thunkRef :: CilTypeRef
thunkRef = rtsRef "Thunk"

papRef :: CilTypeRef
papRef = rtsRef "Pap"

conW1Ctor :: CallSite
conW1Ctor = CallSite conW1Ref ".ctor" True [] TVoid [TInt64]

conR2Ctor :: CallSite
conR2Ctor = CallSite conR2Ref ".ctor" True [] TVoid [TObject, TObject]

conTmcR2Ctor :: CallSite
conTmcR2Ctor = CallSite conTmcR2Ref ".ctor" True [] TVoid [TObject, TObject]

thunkCtor :: CallSite
thunkCtor = CallSite thunkRef ".ctor" True [] TVoid []

thunkPublish :: CallSite
thunkPublish = CallSite thunkRef "Publish" True [] TVoid [TObject]

papCtor :: CallSite
papCtor = CallSite papRef ".ctor" True [] TVoid [TInt32, TObject, TObject]

bounceCtor :: CallSite
bounceCtor = CallSite (rtsRef "BounceException") ".ctor" True [] TVoid []

-- ------------------------------------------------------------ idents

-- | Binding key: JSTG name plus ordinal when present, so locals and
-- globals never collide.
identKey :: Ast.AstIdent -> String
identKey ident = Ast.identName ident ++ case Ast.identOrdinal ident of
  Nothing -> ""
  Just n -> "#" ++ show n

-- -------------------------------------------------------------- reps

-- | Map a JSTG representation spelling to its Day-1 CIL type.
-- @Int64@\/@Word64@ (and the 64-bit @int@\/@word@) ride 'TInt64';
-- both float spellings widen to 'TFloat64'; lifted\/boxed\/unlifted
-- and addresses ride 'TObject'; @Char@\/@Bool@-shaped narrow values
-- ride 'TInt32'.
repType :: Ast.AstRep -> Either String CilType
repType rep = case Ast.repSpelling rep of
  "int64" -> Right TInt64
  "word64" -> Right TInt64
  "int" -> Right TInt64
  "word" -> Right TInt64
  "int32" -> Right TInt32
  "word32" -> Right TInt32
  "int16" -> Right TInt32
  "word16" -> Right TInt32
  "int8" -> Right TInt32
  "word8" -> Right TInt32
  "char" -> Right TInt32
  "bool" -> Right TInt32
  "float" -> Right TFloat64
  "double" -> Right TFloat64
  "lifted" -> Right TObject
  "boxed" -> Right TObject
  "unlifted" -> Right TObject
  "addr" -> Right TObject
  other -> Left ("unsupported rep: " ++ other)

-- | True for the scalar direct-tier payback types.
isScalarType :: CilType -> Bool
isScalarType TInt64 = True
isScalarType TFloat64 = True
isScalarType _ = False

-- | True for CIL value types that need 'IBox' to ride 'TObject'.
isValueType :: CilType -> Bool
isValueType TInt32 = True
isValueType TInt64 = True
isValueType TFloat32 = True
isValueType TFloat64 = True
isValueType TBool = True
isValueType TChar = True
isValueType _ = False

-- | Type of a binder: its (single) representation, defaulting to
-- 'TObject' when the binder carries no reps.
binderType :: Ast.AstBinder -> Either String CilType
binderType binder = case Ast.binderReps binder of
  [] -> Right TObject
  [rep] -> repType rep
  _ -> Left ("unsupported parameter reps for: " ++ bindName binder)

-- | Top-level binder display name.
bindName :: Ast.AstBinder -> String
bindName = Ast.identName . Ast.binderIdent

-- ------------------------------------------------------------ literals

-- | Parse a canonical decimal integer spelling (optional leading
-- @-@, no @+@, no leading zeros per the reader's admission rule).
parseDec :: String -> Maybe Integer
parseDec ('-' : rest) = negate <$> parseDigits rest
parseDec text = parseDigits text

-- | Parse a nonempty all-digit string.
parseDigits :: String -> Maybe Integer
parseDigits text
  | null text = Nothing
  | all isDigit text = Just (foldl step 0 text)
  | otherwise = Nothing
  where
    step :: Integer -> Char -> Integer
    step acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'

-- | Decode an even-length lowercase hex string to byte values.
hexBytes :: String -> Maybe [Int]
hexBytes [] = Just []
hexBytes [_] = Nothing
hexBytes (hi : lo : rest) = do
  b <- hexPair hi lo
  more <- hexBytes rest
  Just (b : more)

-- | Value of one lowercase hex pair.
hexPair :: Char -> Char -> Maybe Int
hexPair hi lo = do
  h <- hexNibble hi
  l <- hexNibble lo
  Just (h * 16 + l)

-- | Value of one lowercase hex nibble.
hexNibble :: Char -> Maybe Int
hexNibble c
  | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
  | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
  | otherwise = Nothing

-- | Lower a JSTG literal to its CIL type and loading code.
lowerLiteral :: Ast.AstLiteral -> Either String (CilType, [CilInstr])
lowerLiteral lit = case lit of
  Ast.NumberLiteral typ val -> numberLit typ val
  Ast.CharLiteral val -> do
    n <- maybe (Left ("bad char literal: " ++ val)) Right (parseDec val)
    when (n < 0 || n > 1114111) (Left ("char literal out of range: " ++ val))
    Right (TInt32, [ILdcI4 (fromInteger n)])
  Ast.StringLiteral hexText -> do
    bytes <- maybe (Left "bad string literal hex") Right (hexBytes hexText)
    Right (TString, [ILdStr (map toEnum bytes)])
  Ast.FloatBits bits -> do
    bytes <- maybe (Left "bad float literal bits") Right (hexBytes bits)
    when (length bytes /= 4) (Left "bad float literal width")
    let w = foldl (\acc b -> acc * 256 + toInteger b) 0 bytes
    Right (TFloat64, [ILdcR8 (realToFrac (castWord32ToFloat (fromInteger w)))])
  Ast.DoubleBits bits -> do
    bytes <- maybe (Left "bad double literal bits") Right (hexBytes bits)
    when (length bytes /= 8) (Left "bad double literal width")
    let w = foldl (\acc b -> acc * 256 + toInteger b) 0 bytes
    Right (TFloat64, [ILdcR8 (castWord64ToDouble (fromInteger w))])
  Ast.NullAddrLiteral -> Right (TObject, [ILdNull])
  Ast.RubbishLiteral _ -> Left "unsupported literal: rubbish"
  Ast.LabelLiteral name _ -> Left ("unsupported literal: label " ++ name)

-- | Lower a number literal according to its JSTG type tag.
numberLit :: String -> String -> Either String (CilType, [CilInstr])
numberLit typ val = do
  n <- maybe (Left ("bad number literal: " ++ val)) Right (parseDec val)
  case typ of
    _ | typ `elem` ["int", "word", "int64", "word64"] -> do
          when (n < toInteger (minBound :: Int64) || n > toInteger (maxBound :: Int64))
            (Left ("int64 literal out of range: " ++ val))
          Right (TInt64, [ILdcI8 (fromInteger n)])
      | typ `elem` ["int32", "word32", "int16", "word16", "int8", "word8"] -> do
          when (n < toInteger (minBound :: Int32) || n > toInteger (maxBound :: Int32))
            (Left ("int32 literal out of range: " ++ val))
          Right (TInt32, [ILdcI4 (fromInteger n)])
      | otherwise -> Left ("unsupported literal type: " ++ typ)

-- ------------------------------------------------------------ primops

-- | Primop shape: binary arithmetic, negation, or a comparison
-- (comparisons normalize to 'TInt64' @0@\/@1@ in both domains).
data PrimShape
  = PArith CilInstr
  | PNeg
  | PCmpEq
  | PCmpNe
  | PCmpLt
  | PCmpLe
  | PCmpGt
  | PCmpGe

-- | Supported primops: GHC @...#@ spellings plus the camel-case
-- aliases a JSTG producer may emit. Unknown names are refused with
-- the primop name (the sibling check depends on that message
-- carrying the name).
primTable :: Map.Map String (CilType, PrimShape)
primTable = Map.fromList $
  [ (name, (TInt64, shape))
  | (names, shape) <-
      [ (["addInt64#", "plusInt64", "addInt64", "+#", "plusInt#", "addInt#"], PArith IAdd)
      , (["subInt64#", "minusInt64", "subInt64", "-#", "minusInt#", "subInt#"], PArith ISub)
      , (["mulInt64#", "timesInt64", "mulInt64", "*#", "timesInt#", "mulInt#"], PArith IMul)
      , (["quotInt64#", "divInt64", "quotInt64", "quotInt#", "divInt#", "quot#"], PArith IDiv)
      , (["remInt64#", "remInt64", "remInt#", "rem#"], PArith IRem)
      , (["negateInt64#", "negateInt64", "negateInt#"], PNeg)
      , (["eqInt64#", "eqInt64", "eqInt#", "==#"], PCmpEq)
      , (["neInt64#", "neInt64", "neInt#"], PCmpNe)
      , (["ltInt64#", "ltInt64", "ltInt#", "<#"], PCmpLt)
      , (["leInt64#", "leInt64", "leInt#", "<=#"], PCmpLe)
      , (["gtInt64#", "gtInt64", "gtInt#", ">#"], PCmpGt)
      , (["geInt64#", "geInt64", "geInt#"], PCmpGe)
      ]
  , name <- names
  ] ++
  [ (name, (TFloat64, shape))
  | (names, shape) <-
      [ (["plusDouble#", "addDouble"], PArith IAdd)
      , (["minusDouble#", "subDouble"], PArith ISub)
      , (["timesDouble#", "mulDouble"], PArith IMul)
      , (["divideDouble#", "divDouble"], PArith IDiv)
      , (["negateDouble#"], PNeg)
      , (["eqDouble#"], PCmpEq)
      , (["neDouble#"], PCmpNe)
      , (["ltDouble#"], PCmpLt)
      , (["leDouble#"], PCmpLe)
      , (["gtDouble#"], PCmpGt)
      , (["geDouble#"], PCmpGe)
      ]
  , name <- names
  ]

-- | Lower a primop application; the result rides the domain type for
-- arithmetic\/negation and 'TInt64' for comparisons.
lowerPrimOp :: String -> [(CilType, [CilInstr])] -> Either String (CilType, [CilInstr])
lowerPrimOp name args = case Map.lookup name primTable of
  Nothing -> Left ("unknown primop: " ++ name)
  Just (dom, shape) -> case shape of
    PNeg -> case args of
      [(ty, code)] -> do
        c <- coerceTo dom (ty, code)
        Right (dom, c ++ [INeg])
      _ -> Left ("primop arity mismatch: " ++ name)
    _ -> case args of
      [(ty1, code1), (ty2, code2)] -> do
        c1 <- coerceTo dom (ty1, code1)
        c2 <- coerceTo dom (ty2, code2)
        case shape of
          PArith instr -> Right (dom, c1 ++ c2 ++ [instr])
          PCmpEq -> Right (TInt64, c1 ++ c2 ++ [ICeq, IConv ConvI8])
          PCmpNe -> Right (TInt64, c1 ++ c2 ++ [ICeq, ILdcI4 0, ICeq, IConv ConvI8])
          PCmpLt -> Right (TInt64, c1 ++ c2 ++ [IClt, IConv ConvI8])
          PCmpLe -> Right (TInt64, c1 ++ c2 ++ [ICgt, ILdcI4 0, ICeq, IConv ConvI8])
          PCmpGt -> Right (TInt64, c1 ++ c2 ++ [ICgt, IConv ConvI8])
          PCmpGe -> Right (TInt64, c1 ++ c2 ++ [IClt, ILdcI4 0, ICeq, IConv ConvI8])
      _ -> Left ("primop arity mismatch: " ++ name)

-- | Coerce lowered value code to a wanted CIL type: identity,
-- @int32@ widening, and boxing to 'TObject'. Reference payloads
-- already ride compatibly. Anything else is refused.
coerceTo :: CilType -> (CilType, [CilInstr]) -> Either String [CilInstr]
coerceTo want (have, code)
  | want == have = Right code
  | otherwise = case (have, want) of
      (TInt32, TInt64) -> Right (code ++ [IConv ConvI8])
      (TInt32, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TInt64, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TClass _, TObject) -> Right code
      (haveTy, TObject) | isValueType haveTy -> Right (code ++ [IBox haveTy])
      _ -> Left ("representation mismatch in coercion: have "
        ++ show have ++ ", want " ++ show want)

-- ------------------------------------------------------------ planning

-- | Lowering plan for one top-level binding.
data BindingPlan = BindingPlan
  { bpBind :: Ast.AstBind
  , bpName :: String
  , bpParams :: [(String, CilType)]
  , bpRet :: CilType
  , bpWorker :: String
  , bpDepth :: Bool
  , bpDirect :: Bool
  }

-- | Callee entry: wrapper name (always callable), worker name (the
-- method holding the body), signature, and depth discipline.
data Callee = Callee
  { calWorker :: String
  , calParams :: [CilType]
  , calRet :: CilType
  , calDepth :: Bool
  }

-- | Collect every top-level binding; refuse an empty document.
collectBinds :: Ast.AstDoc -> Either String [Ast.AstBind]
collectBinds doc =
  let binds = concatMap fromItem (Ast.astItems doc)
  in if null binds then Left "empty bindings: no top-level bindings" else Right binds
  where
    fromItem :: Ast.AstItem -> [Ast.AstBind]
    fromItem (Ast.AstBindGroup _ groupBinds) = groupBinds
    fromItem (Ast.AstString _ _) = []

-- | Plan every binding (signature, recursion tier, worker name),
-- sorted by name for deterministic emission.
planBindings :: [Ast.AstBind] -> Either String [BindingPlan]
planBindings binds = do
  let ordered = sortOn planName binds
  plans <- mapM planBinding ordered
  checkDistinct "name collision: " (map bpName plans)
  checkDistinct "name collision: " (concatMap workerNames plans)
  mapM_ checkParams plans
  return plans
  where
    planName :: Ast.AstBind -> String
    planName (Ast.AstBind binder _) = bindName binder
    workerNames :: BindingPlan -> [String]
    workerNames plan
      | bpDepth plan = [bpWorker plan, bpName plan]
      | otherwise = [bpName plan]
    checkParams :: BindingPlan -> Either String ()
    checkParams plan = checkDistinct
      ("duplicate parameter in " ++ bpName plan ++ ": ") (map fst (bpParams plan))

-- | Refuse duplicated names with a message carrying the offender.
checkDistinct :: String -> [String] -> Either String ()
checkDistinct prefix names = go (sortOn id names)
  where
    go :: [String] -> Either String ()
    go [] = Right ()
    go [_] = Right ()
    go (a : rest@(b : _))
      | a == b = Left (prefix ++ a)
      | otherwise = go rest

-- | Plan one binding: signature from binder\/closure reps, recursion
-- tier from the body scan.
planBinding :: Ast.AstBind -> Either String BindingPlan
planBinding bind@(Ast.AstBind binder rhs) = do
  let name = bindName binder
  when (null name) (Left "empty binding name")
  case rhs of
    Ast.AstClosure _ _ _ args body typeReps _ -> do
      params <- mapM paramType args
      ret <- case typeReps of
        Just (rep : _) -> repType rep
        _ -> binderType binder
      let key = identKey (Ast.binderIdent binder)
          ptypes = Map.fromList (zip (map identKey (map Ast.binderIdent args)) (map snd params))
          tails = tailSelfCalls ptypes key body
          hasSelf = hasSelfApp key body
          depth = hasSelf
          direct = depth && not (null tails) && and tails
          worker
            | not depth = name
            | direct = name ++ "$clrDirect"
            | otherwise = name ++ "$fiber"
      Right (BindingPlan bind name params ret worker depth direct)
    Ast.AstConRhs _ _ _ _ ->
      Right (BindingPlan bind name [] TObject name False False)

-- | Parameter name and type from a closure argument binder (a
-- binder with zero or many reps is refused\/defaulted, see
-- 'binderType'). The key is 'identKey' (name plus ordinal), matching
-- 'varRef', 'scalarArg', and the 'ptypes' map in 'planBinding':
-- a bare 'bindName' would never resolve a parameter use.
paramType :: Ast.AstBinder -> Either String (String, CilType)
paramType binder = do
  ty <- binderType binder
  return (identKey (Ast.binderIdent binder), ty)

-- | Build the callee table every call site resolves against.
buildCallees :: [BindingPlan] -> Either String (Map.Map String Callee)
buildCallees plans = do
  pairs <- mapM entry plans
  let table = Map.fromList pairs
  when (Map.size table /= length pairs) (Left "name collision: duplicate binding")
  return table
  where
    entry :: BindingPlan -> Either String (String, Callee)
    entry plan = case bpBind plan of
      Ast.AstBind binder _ -> Right
        ( identKey (Ast.binderIdent binder)
        , Callee (bpWorker plan) (map snd (bpParams plan)) (bpRet plan) (bpDepth plan)
        )

-- --------------------------------------------- recursion scanning

-- | Tail-position self-calls: one flag per call site, True when every
-- argument is scalar ('TInt64'\/'TFloat64' or a scalar literal).
tailSelfCalls :: Map.Map String CilType -> String -> Ast.AstExpr -> [Bool]
tailSelfCalls ptypes self = go True
  where
    go :: Bool -> Ast.AstExpr -> [Bool]
    go _ (Ast.AstLit _) = []
    go _ (Ast.AstCon _ _ _) = []
    go _ (Ast.AstOp _ _ _ _) = []
    go isTail (Ast.AstApp fun args)
      | isTail && identKey fun == self = [all (scalarArg ptypes) args]
      | otherwise = []
    go isTail (Ast.AstCase scrut _ _ alts) =
      go False scrut ++ concatMap (\(Ast.AstAlt _ _ e) -> go isTail e) alts
    go isTail (Ast.AstLet _ binds body) =
      concatMap fromBind binds ++ go isTail body
    go isTail (Ast.AstLetNoEscape _ binds body) =
      concatMap fromBind binds ++ go isTail body
    go isTail (Ast.AstTick _ e) = go isTail e
    fromBind :: Ast.AstBind -> [Bool]
    fromBind (Ast.AstBind _ rhs) = case rhs of
      Ast.AstClosure _ _ _ _ cbody _ _ -> go False cbody
      Ast.AstConRhs _ _ _ _ -> []

-- | True when the expression applies the named binding anywhere.
hasSelfApp :: String -> Ast.AstExpr -> Bool
hasSelfApp self = go
  where
    go :: Ast.AstExpr -> Bool
    go (Ast.AstLit _) = False
    go (Ast.AstCon _ _ _) = False
    go (Ast.AstOp _ _ _ _) = False
    go (Ast.AstApp fun _) = identKey fun == self
    go (Ast.AstCase scrut _ _ alts) =
      go scrut || any (\(Ast.AstAlt _ _ e) -> go e) alts
    go (Ast.AstLet _ binds body) = any (goBind . unBind) binds || go body
    go (Ast.AstLetNoEscape _ binds body) = any (goBind . unBind) binds || go body
    go (Ast.AstTick _ e) = go e
    unBind :: Ast.AstBind -> Ast.AstRhs
    unBind (Ast.AstBind _ rhs) = rhs
    goBind :: Ast.AstRhs -> Bool
    goBind (Ast.AstClosure _ _ _ _ cbody _ _) = go cbody
    goBind (Ast.AstConRhs _ _ _ _) = False

-- | True for scalar call arguments: scalar literals, or variables
-- whose parameter type is 'TInt64'\/'TFloat64'.
scalarArg :: Map.Map String CilType -> Ast.AstArg -> Bool
scalarArg ptypes arg = case arg of
  Ast.AstLitArg lit -> case lit of
    Ast.NumberLiteral _ _ -> True
    Ast.CharLiteral _ -> True
    Ast.FloatBits _ -> True
    Ast.DoubleBits _ -> True
    _ -> False
  Ast.AstVar v -> case Map.lookup (identKey v) ptypes of
    Just ty -> isScalarType ty
    Nothing -> False

-- ---------------------------------------------------------- lowering

-- | Lowering environment: code target, callees, enclosing worker and
-- its depth discipline, in-scope parameters, and position flags.
data LEnv = LEnv
  { leCode :: CilTypeRef
  , leCallees :: Map.Map String Callee
  , leSelfKey :: String
  , leHasDepth :: Bool
  , leDepthIdx :: Word32
  , leParams :: Map.Map String (Word32, CilType)
  , leTail :: Bool
  , leTmc :: Bool
  }

-- | Lowering state: allocated locals, local variable slots, and a
-- deterministic label supply.
data LSt = LSt
  { lsLocals :: [CilLocal]
  , lsVars :: Map.Map String (Word32, CilType)
  , lsLabels :: Int
  }

-- | Lowering monad: read-only environment, stateful locals, fatal
-- 'Either String' errors.
newtype Lower a = Lower { runLower :: LEnv -> LSt -> Either String (a, LSt) }

instance Functor Lower where
  fmap f (Lower g) = Lower (\env st -> case g env st of
    Left err -> Left err
    Right (a, st1) -> Right (f a, st1))

instance Applicative Lower where
  pure a = Lower (\_ st -> Right (a, st))
  Lower ff <*> Lower fa = Lower (\env st -> case ff env st of
    Left err -> Left err
    Right (f, st1) -> case fa env st1 of
      Left err -> Left err
      Right (a, st2) -> Right (f a, st2))

instance Monad Lower where
  Lower fa >>= k = Lower (\env st -> case fa env st of
    Left err -> Left err
    Right (a, st1) -> runLower (k a) env st1)

-- | Fail lowering with a message.
throwL :: String -> Lower a
throwL err = Lower (\_ _ -> Left err)

-- | Read the lowering environment.
askEnv :: Lower LEnv
askEnv = Lower (\env st -> Right (env, st))

-- | Run a lowering step under a modified environment.
localEnv :: (LEnv -> LEnv) -> Lower a -> Lower a
localEnv f (Lower g) = Lower (\env st -> g (f env) st)

-- | Allocate a local slot of the given type.
freshSlot :: CilType -> Lower Word32
freshSlot ty = Lower (\_ st ->
  let idx = fromIntegral (length (lsLocals st)) :: Word32
  in Right (idx, st { lsLocals = lsLocals st ++ [CilLocal ty False] }))

-- | Mint a deterministic branch label.
freshLabel :: String -> Lower Label
freshLabel prefix = Lower (\_ st ->
  let n = lsLabels st
  in Right (Label (prefix ++ "$" ++ show n), st { lsLabels = n + 1 }))

-- | Bind a variable key to a local slot.
bindVar :: String -> (Word32, CilType) -> Lower ()
bindVar key slot = Lower (\_ st ->
  Right ((), st { lsVars = Map.insert key slot (lsVars st) }))

-- | Run a top-level lowering step with fresh state.
execLower :: LEnv -> Lower a -> Either String (a, [CilLocal])
execLower env (Lower g) = case g env (LSt [] Map.empty 0) of
  Left err -> Left err
  Right (a, st) -> Right (a, lsLocals st)

-- | Resolve a variable: parameters (argument slots) first, then
-- let-bound locals, else refuse (higher-order globals and unbound
-- names are Day-1 refusals, not silent nulls).
varRef :: Ast.AstIdent -> Lower (CilType, [CilInstr])
varRef ident = do
  env <- askEnv
  let key = identKey ident
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (ty, [ILdArg idx])
    Nothing -> Lower (\_ st -> case Map.lookup key (lsVars st) of
      Just (idx, ty) -> Right ((ty, [ILdLoc idx]), st)
      Nothing -> case Map.lookup key (leCallees env) of
        Just _ -> Left ("unsupported higher-order global: " ++ key)
        Nothing -> Left ("unbound variable: " ++ key))

-- | Lower a call argument.
lowerArg :: Ast.AstArg -> Lower (CilType, [CilInstr])
lowerArg (Ast.AstVar v) = varRef v
lowerArg (Ast.AstLitArg lit) = case lowerLiteral lit of
  Left err -> throwL err
  Right val -> return val

-- | Lower an expression to its CIL type and value code (exactly one
-- value is left on the evaluation stack, none for 'TVoid').
lowerExpr :: Ast.AstExpr -> Lower (CilType, [CilInstr])
lowerExpr expr = case expr of
  Ast.AstLit lit -> case lowerLiteral lit of
    Left err -> throwL err
    Right val -> return val
  Ast.AstApp fun args -> do
    env <- askEnv
    case Map.lookup (identKey fun) (leCallees env) of
      Just cal -> lowerLocalCall env fun args cal
      Nothing -> lowerExternalCall fun args
  Ast.AstCon _ args _ -> do
    env <- askEnv
    lowered <- mapM lowerArg args
    case conObj (leTmc env && leTail env) lowered of
      Left err -> throwL err
      Right val -> return val
  Ast.AstOp op args _ _ -> case op of
    Ast.PrimOp name -> do
      lowered <- mapM lowerArg args
      case lowerPrimOp name lowered of
        Left err -> throwL err
        Right val -> return val
    Ast.PrimCall label unit -> throwL ("unsupported primcall: " ++ label ++ "@" ++ unit)
    Ast.ForeignDynamic _ _ -> throwL "unsupported foreign operation"
    Ast.ForeignStatic _ _ _ _ -> throwL "unsupported foreign operation"
  Ast.AstCase scrut binder _ alts -> lowerCase scrut binder alts
  Ast.AstLet _ binds body -> lowerLets binds body
  Ast.AstLetNoEscape _ binds body -> lowerLets binds body
  Ast.AstTick _ body -> lowerExpr body

-- | Construct a 'ConW1'\/'ConR2' (or the mutable 'ConTmcR2' tail
-- cell when the TMC heuristic applies) from lowered arguments.
conObj :: Bool -> [(CilType, [CilInstr])] -> Either String (CilType, [CilInstr])
conObj useTmc lowered = case lowered of
  [] -> Right (TClass conW1Ref, [ILdcI8 0, INewObj conW1Ctor])
  [(ty, code)] -> do
    c <- coerceTo TInt64 (ty, code)
    Right (TClass conW1Ref, c ++ [INewObj conW1Ctor])
  [(ty1, code1), (ty2, code2)] -> do
    c1 <- coerceTo TObject (ty1, code1)
    c2 <- coerceTo TObject (ty2, code2)
    let ctor = if useTmc then conTmcR2Ctor else conR2Ctor
        ref = if useTmc then conTmcR2Ref else conR2Ref
    Right (TClass ref, c1 ++ c2 ++ [INewObj ctor])
  _ -> Left ("unsupported constructor arity: " ++ show (length lowered))

-- | Lower a same-module call: coerce arguments, pass the depth
-- token for depth callees, and emit @tail.@ for tail-position
-- scalar self-calls ('$clrDirect'); everything else is a plain
-- call (the general Fiber-stack path).
lowerLocalCall :: LEnv -> Ast.AstIdent -> [Ast.AstArg] -> Callee -> Lower (CilType, [CilInstr])
lowerLocalCall env fun args cal = do
  lowered <- mapM lowerArg args
  let wanteds = calParams cal
  if length lowered < length wanteds
    then lowerPap lowered
    else if length lowered > length wanteds
      then throwL ("arity mismatch calling: " ++ Ast.identName fun)
      else do
        coerced <- case zipWith coerceTo wanteds lowered of
          codes -> case sequence codes of
            Left err -> throwL err
            Right parts -> return (concat parts)
        depthCode <- if calDepth cal
          then if leHasDepth env
            then return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
            else return [ILdcI4 0]
          else return []
        let site = CallSite (leCode env) (calWorker cal) False []
              (calRet cal) (wanteds ++ [TInt32 | calDepth cal])
            isSelfTail = leTail env
              && identKey fun == leSelfKey env
              && calDepth cal
              && all (isScalarType . fst) lowered
            call = if isSelfTail then ITail (ICall site) else ICall site
        return (calRet cal, coerced ++ depthCode ++ [call])

-- | Build a 'Pap' value for an under-applied call (at most two
-- payload slots on Day 1; executing it awaits @Pap.Apply@).
lowerPap :: [(CilType, [CilInstr])] -> Lower (CilType, [CilInstr])
lowerPap lowered = do
  when (length lowered > 2) (throwL "partial application of more than 2 arguments unsupported")
  payloads <- mapM boxPayload lowered
  let missing = replicate (2 - length lowered) [ILdNull]
      tag = ILdcI4 (fromIntegral (length lowered) :: Int32)
  return (TClass papRef, [tag] ++ concat (payloads ++ missing) ++ [INewObj papCtor])
  where
    boxPayload :: (CilType, [CilInstr]) -> Lower [CilInstr]
    boxPayload arg = case coerceTo TObject arg of
      Left err -> throwL err
      Right code -> return code

-- | Lower an external call. Day 1 knows exactly one external path:
-- console output (@writeLine@\/@putStrLn@ etc. applied to a string
-- literal), covering the hello kernel. Anything else is refused
-- with the callee name.
lowerExternalCall :: Ast.AstIdent -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerExternalCall fun args =
  case Ast.identName fun of
    name | name `elem` ["writeLine", "WriteLine", "putStrLn", "putStr", "print"] ->
      case args of
        [single] -> do
          (ty, code) <- lowerArg single
          case ty of
            TString -> return (TVoid, code ++ [ICall consoleSite])
            _ -> throwL "console output needs a string argument"
        _ -> throwL "console output needs exactly one argument"
    other -> throwL ("unknown call target: " ++ other)
  where
    consoleSite :: CallSite
    consoleSite = CallSite sysConsole "WriteLine" False [] TVoid [TString]

-- | Lower a tag-switch case: the scrutinee is evaluated once to an
-- integer tag, compared down a 'Dup'\/'Beq' chain, and every arm
-- (including the mandatory default) balances the stack before
-- rejoining. A missing 'DefaultAlt' is refused. The case binder
-- names the scrutinee value (STG semantics), so it is stored to a
-- fresh local that arm bodies resolve through 'varRef'.
lowerCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt] -> Lower (CilType, [CilInstr])
lowerCase scrut binder alts = do
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  slot <- freshSlot sty
  bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
  let bound = scode ++ [IStLoc slot, ILdLoc slot]
  tagLoad <- case sty of
    TInt32 -> return bound
    TInt64 -> return (bound ++ [IConv ConvI4])
    _ -> throwL "case scrutinee must have an integer tag"
  let (litAlts, defAlts) = partitionAlts alts
  when (length defAlts > 1) (throwL "duplicate default alternative")
  litArms <- mapM litArm litAlts
  endL <- freshLabel "case$end"
  defL <- freshLabel "case$default"
  (defTy, defCode) <- case defAlts of
    (d : _) -> lowerAltBody d
    [] -> throwL "missing default alternative"
  armCodes <- mapM (lowerCheckedArm defTy endL) litArms
  let dispatch = tagLoad
        ++ concatMap (\(lbl, tag, _) -> [IDup, ILdcI4 tag, IBeq lbl]) litArms
        ++ [IBr defL]
  return (defTy, dispatch ++ concat armCodes
    ++ [ILabel defL, IPop] ++ defCode ++ [IBr endL]
    ++ [ILabel endL, INop])

-- | Split alternatives into @(literal arms, default arms)@.
partitionAlts :: [Ast.AstAlt] -> ([Ast.AstAlt], [Ast.AstAlt])
partitionAlts = foldr step ([], [])
  where
    step :: Ast.AstAlt -> ([Ast.AstAlt], [Ast.AstAlt]) -> ([Ast.AstAlt], [Ast.AstAlt])
    step alt@(Ast.AstAlt con _ _) (lits, defs) = case con of
      Ast.DefaultAlt -> (lits, alt : defs)
      _ -> (alt : lits, defs)

-- | Extract the integer tag of a literal arm; data arms are refused.
litArm :: Ast.AstAlt -> Lower (Label, Int32, Ast.AstAlt)
litArm alt@(Ast.AstAlt con _ _) = case con of
  Ast.LitAlt (Ast.NumberLiteral _ val) ->
    case parseDec val of
      Just n | n >= toInteger (minBound :: Int32) && n <= toInteger (maxBound :: Int32) -> do
        lbl <- freshLabel "case$arm"
        return (lbl, fromInteger n, alt)
      _ -> throwL ("case literal out of range: " ++ val)
  Ast.LitAlt _ -> throwL "unsupported case literal"
  Ast.DataAlt _ -> throwL "unsupported data alternative"
  Ast.DefaultAlt -> throwL "internal: default in literal arms"

-- | Lower one arm body.
lowerAltBody :: Ast.AstAlt -> Lower (CilType, [CilInstr])
lowerAltBody (Ast.AstAlt _ _ body) = lowerExpr body

-- | Lower one literal arm and check it against the case result type,
-- then emit @label, pop tag, body, br end@. The leading 'IPop'
-- discards the scrutinee copy, so every path joins balanced.
lowerCheckedArm :: CilType -> Label -> (Label, Int32, Ast.AstAlt) -> Lower [CilInstr]
lowerCheckedArm wantTy endL (lbl, _tag, alt) = do
  (ty, code) <- lowerAltBody alt
  when (ty /= wantTy) (throwL "case arm type mismatch")
  return ([ILabel lbl, IPop] ++ code ++ [IBr endL])

-- | Lower a (non-)escaping let group sequentially: each right-hand
-- side is evaluated (non-tail) into a fresh local, then the body.
lowerLets :: [Ast.AstBind] -> Ast.AstExpr -> Lower (CilType, [CilInstr])
lowerLets [] body = lowerExpr body
lowerLets (Ast.AstBind binder rhs : rest) body = do
  prefix <- lowerLetRhs binder rhs
  (bty, bcode) <- lowerLets rest body
  return (bty, prefix ++ bcode)

-- | Lower one let-bound right-hand side to code that binds the
-- variable and leaves the stack empty for the code that follows.
lowerLetRhs :: Ast.AstBinder -> Ast.AstRhs -> Lower [CilInstr]
lowerLetRhs binder rhs = do
  let key = identKey (Ast.binderIdent binder)
  case rhs of
    Ast.AstClosure update _ _ args cbody _ _
      | not (null args) -> throwL "unsupported local function"
      | update `elem` ["updatable", "single-entry"] -> do
          -- Single-entry lazy diamond: ONE shared 'Thunk' allocation
          -- (single-entry => evaluated at most once by the RTS CAS
          -- in 'Thunk.Evaluate'), settled value published with the
          -- 'Volatile.Write' release-store. Day 1 evaluates the body
          -- strictly here; full lazy forcing arrives with the
          -- dispatcher loop that serves 'Thunk.Evaluate'.
          slot <- freshSlot TObject
          bindVar key (slot, TObject)
          (vty, vcode) <- localEnv noTail (lowerExpr cbody)
          boxed <- case coerceTo TObject (vty, vcode) of
            Left err -> throwL err
            Right code -> return code
          return ([INewObj thunkCtor, IStLoc slot, ILdLoc slot]
            ++ boxed ++ [ICallVirt thunkPublish])
      | otherwise -> do
          (vty, vcode) <- localEnv noTail (lowerExpr cbody)
          slot <- freshSlot vty
          bindVar key (slot, vty)
          return (vcode ++ [IStLoc slot])
    Ast.AstConRhs _ _ cargs _ -> do
      lowered <- mapM lowerArg cargs
      (cty, ccode) <- case conObj False lowered of
        Left err -> throwL err
        Right val -> return val
      slot <- freshSlot cty
      bindVar key (slot, cty)
      return (ccode ++ [IStLoc slot])
  where
    noTail :: LEnv -> LEnv
    noTail e = e { leTail = False, leTmc = False }

-- ------------------------------------------------------- methods

-- | Top-level key of a planned binding.
planKey :: BindingPlan -> String
planKey plan = case bpBind plan of
  Ast.AstBind binder _ -> identKey (Ast.binderIdent binder)

-- | Parameter slots by variable key.
paramSlots :: [(String, CilType)] -> Map.Map String (Word32, CilType)
paramSlots params = Map.fromList
  (zipWith (\(name, ty) idx -> (name, (idx, ty))) params [0 ..])

-- | Lower one planned binding to its method(s): a single static
-- method, or a depth-guarded worker plus a depth-0 wrapper.
lowerBinding :: CilTypeRef -> Map.Map String Callee -> BindingPlan -> Either String [CilMethod]
lowerBinding codeRef table plan = case bpBind plan of
  Ast.AstBind _ (Ast.AstConRhs _ _ cargs _) -> do
    let env = LEnv codeRef table (planKey plan) False 0 Map.empty False False
    (lowered, _) <- execLower env (mapM lowerArg cargs)
    (cty, ccode) <- conObj False lowered
    finalCode <- finishBody TObject (cty, ccode)
    -- All lowered methods are static: call sites carry @hasThis =
    -- False@ and argument 0 is the first parameter (no @this@).
    Right [CilMethod (bpName plan) TObject [] True True False
      True [] Nothing (finalCode ++ [IRet])]
  Ast.AstBind _ (Ast.AstClosure _ _ _ _ cbody _ _) -> do
    let params = bpParams plan
        ptypes = paramSlots params
    if bpDepth plan
      then lowerWorker codeRef table plan params ptypes cbody
      else do
        let env = LEnv codeRef table (planKey plan) False 0 ptypes True False
        (body, locals) <- execLower env (lowerExpr cbody)
        finalCode <- finishBody (bpRet plan) body
        Right [CilMethod (bpName plan) (bpRet plan) params True True False
          True locals Nothing (finalCode ++ [IRet])]

-- | Lower a depth-guarded worker plus its depth-0 wrapper. The guard
-- throws 'BounceException' at the budget; tail self-calls in the
-- body carry @tail.@ (see 'lowerLocalCall').
lowerWorker :: CilTypeRef -> Map.Map String Callee -> BindingPlan
  -> [(String, CilType)] -> Map.Map String (Word32, CilType)
  -> Ast.AstExpr -> Either String [CilMethod]
lowerWorker codeRef table plan params ptypes body = do
  let depthIdx = fromIntegral (length params) :: Word32
      workerParams = params ++ [("depth", TInt32)]
      env = LEnv codeRef table (planKey plan) True depthIdx ptypes True (bpDirect plan)
  (lowered, locals) <- execLower env (lowerExpr body)
  finalCode <- finishBody (bpRet plan) lowered
  let guard =
        [ ILdArg depthIdx
        , ILdcI4 (fromIntegral maxClrDirectDepth :: Int32)
        , IBlt (Label "depth$ok")
        , INewObj bounceCtor
        , IThrow
        , ILabel (Label "depth$ok")
        ]
      worker = CilMethod (bpWorker plan) (bpRet plan) workerParams True True False
        True locals Nothing (guard ++ finalCode ++ [IRet])
      callSite = CallSite codeRef (bpWorker plan) False []
        (bpRet plan) (map snd workerParams)
      forward = concatMap (\(idx, _) -> [ILdArg idx])
        (zip [0 ..] params) ++ [ILdcI4 0, ICall callSite]
  wrapCode <- finishBody (bpRet plan) (bpRet plan, forward)
  let wrapper = CilMethod (bpName plan) (bpRet plan) params True True False
        True [] Nothing (wrapCode ++ [IRet])
  Right [worker, wrapper]

-- | Coerce a lowered body to the declared method return: identity,
-- 'IBox'\/widening, @void@-to-@object@ via 'ILdNull' (unit), and a
-- balancing 'IPop' when a @void@ method leaves a stray value.
finishBody :: CilType -> (CilType, [CilInstr]) -> Either String [CilInstr]
finishBody ret (have, code)
  | have == ret = Right code
  | ret == TVoid = Right (code ++ [IPop])
  | have == TVoid && ret == TObject = Right (code ++ [ILdNull])
  | have == TVoid = Left "void value in non-void method"
  | otherwise = case coerceTo ret (have, code) of
      Left _ -> Left "representation mismatch in method result"
      Right coerced -> Right coerced

