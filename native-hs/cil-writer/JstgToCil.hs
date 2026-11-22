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
-- the mutable @ConTmcR2@ tail cell; all other Day-1 constructors use
-- the immutable @ConR2@. Day-2 general constructors lower through the
-- JSTG constructor table ('ConData' tag plus mixed lanes) with
-- @DataAlt@ tag-switch dispatch, and @$unboxed@ pairs lower through
-- the two-object 'ValueTuple2' carrier with @MultiAlt@ lane
-- projection. Partial application builds a @Pap@ value; executing it
-- awaits @Pap.Apply@.
--
-- State tokens (@State#@) are leniently erased: state arguments are
-- dropped (they carry no runtime content) and stateful primops return
-- @ValueTuple2 (null, payload)@, so ordinary @MultiAlt@ casing
-- threads the nominal state. Only uncontended @MVar#@ sequences
-- verify: taking an empty @MVar#@ throws.
--
-- 'lowerDocLenient' lowers real GHC modules binding-by-binding,
-- replacing refused bindings (and every cross-module reference) with
-- typed link stubs: the emitted assembly proves structural
-- verifiability (mangling, TyCon tables, Pap, Thunk CAFs), not link
-- or runtime behavior.
module JstgToCil
  ( maxClrDirectDepth
  , lowerDoc
  , lowerDocWithName
  , lowerDocLenient
  , refusalClass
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
  , FieldRefSite (..)
  , Label (..)
  , mscorlibRef
  , sysConsole
  , sysObject
  , version0000
  )
import Control.Monad (when)
import Data.Char (ord)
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
      conMap = buildConMap (Ast.astConstructors doc)
      tyconMap = buildTyconMap (Ast.astTycons doc)
  table <- buildCallees ordered
  methodGroups <- mapM (lowerBinding codeRef table conMap tyconMap False) ordered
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

-- | Lower a document leniently for the boot-archive probe: every
-- binding is attempted; refused bindings (and every cross-module
-- external reference) become typed link stubs, so the emitted
-- assembly always covers the whole module. Returns the assembly plus
-- @(binding, reason)@ refusals in plan order.
lowerDocLenient :: Ast.AstDoc -> Either String (CilAssembly, [(String, String)])
lowerDocLenient doc = do
  when (null (Ast.astUnit doc)) (Left "lowerDoc: empty assembly name")
  binds <- collectBinds doc
  ordered <- planBindings binds
  let codeRef = codeTypeRef doc
      conMap = buildConMap (Ast.astConstructors doc)
      tyconMap = buildTyconMap (Ast.astTycons doc)
  siblings <- buildCallees ordered
  extTriples <- mapM externalCallee (Ast.astExternals doc)
  let exts = [(key, cal) | (key, cal, _) <- extTriples]
      extStubs = sortOn metName [method | (_, _, method) <- extTriples]
      table = Map.union siblings (Map.fromList exts)
  lowered <- mapM (tryBinding codeRef table conMap tyconMap) ordered
  let methods = sortOn metName (concatMap fst lowered)
      refusals = [(name, why) | (_, Just (name, why)) <- lowered]
      codeDef = CilTypeDef
        { tdNamespace = Ast.astUnit doc
        , tdName = codeTypeName doc
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = dedupeMethods (methods ++ extStubs)
        }
  when (null (methods ++ extStubs)) (Left "lowerDoc: no methods generated")
  Right (CilAssembly (Ast.astUnit doc) version0000
    (Rts.rtsTypeDefs ++ [codeDef]) Nothing, refusals)
  where
    -- | Attempt one binding; on refusal emit a stub and record why.
    tryBinding :: CilTypeRef -> Map.Map String Callee
      -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
      -> BindingPlan -> Either String ([CilMethod], Maybe (String, String))
    tryBinding codeRef table conMap tyconMap plan =
      case lowerBinding codeRef table conMap tyconMap True plan of
        Right ms -> Right (ms, Nothing)
        Left why -> Right ([stubMethod plan], Just (bpName plan, why))

-- | Drop duplicate method names (first wins): real methods precede
-- stubs, and external stubs are deduplicated by name.
dedupeMethods :: [CilMethod] -> [CilMethod]
dedupeMethods = go Map.empty
  where
    go :: Map.Map String () -> [CilMethod] -> [CilMethod]
    go _ [] = []
    go seen (m : rest)
      | Map.member (metName m) seen = go seen rest
      | otherwise = m : go (Map.insert (metName m) () seen) rest

-- | A link stub for a refused binding: same emitted wrapper name and
-- signature, body returns the type default.
stubMethod :: BindingPlan -> CilMethod
stubMethod plan = CilMethod (bpEmit plan) (bpRet plan) (bpParams plan)
  True True False True [] Nothing (stubBody (bpRet plan) ++ [IRet])

-- | Default value code per return type.
stubBody :: CilType -> [CilInstr]
stubBody TVoid = []
stubBody TInt32 = [ILdcI4 0]
stubBody TInt64 = [ILdcI8 0]
stubBody TFloat32 = [ILdcR4 0]
stubBody TFloat64 = [ILdcR8 0]
stubBody _ = [ILdNull]

-- | Callee entry plus stub method for one external table row: @arity@
-- object parameters, return from the row's reps (default 'TObject').
externalCallee :: Ast.AstExternal
  -> Either String (String, Callee, CilMethod)
externalCallee (Ast.AstExternal ident arity _ _ reps _) = do
  when (arity < 0 || arity > 64) (Left "external arity out of range")
  ret <- case reps of
    Just (rep : _) -> case repType rep of
      Left _ -> Right TObject
      Right ty -> Right ty
    _ -> Right TObject
  let key = identKey ident
      stub = "ext_" ++ sanitizeName key
      n = fromInteger arity :: Int
      params = [("arg" ++ show i, TObject) | i <- [1 .. n]]
      method = CilMethod stub ret params True True False
        True [] Nothing (stubBody ret ++ [IRet])
  Right (key, Callee stub stub (replicate n TObject) ret False, method)

-- | Classify a lowering refusal for the boot probe. Every
-- out-of-scope feature maps to a stable class; anything else is an
-- internal error the probe must fail on.
refusalClass :: String -> String
refusalClass why
  | has "unknown primop: " = "unknown-primop"
  | has "unknown call target: " = "unknown-call"
  | has "unknown constructor: " = "unknown-constructor"
  | has "unknown tycon: " = "unknown-tycon"
  | has "unsupported constructor payload shape" = "con-shape"
  | has "unsupported unboxed data alternative" = "con-shape"
  | has "unsupported multi arity" = "multi-arity"
  | has "unsupported multi case" = "multi-arity"
  | has "unsupported rep: " = "rep"
  | has "unsupported literal: " = "literal"
  | has "case literal out of range: " = "literal-range"
  | has "int32 literal out of range: " = "literal-range"
  | has "int64 literal out of range: " = "literal-range"
  | has "unsupported primcall: " = "primcall"
  | has "unsupported foreign operation" = "foreign"
  | has "unsupported local function" = "local-function"
  | has "unsupported higher-order global: " = "higher-order"
  | has "unsupported poly case" = "poly-case"
  | has "unsupported atomicModify function: " = "higher-order"
  | has "partial application of more than 2 arguments unsupported" = "pap-arity"
  | has "primop arity mismatch: " = "primop-arity"
  | has "representation mismatch" = "repr-mismatch"
  | has "constructor field count mismatch: " = "con-arity"
  | has "unsupported constructor arity: " = "con-arity"
  | has "case binder type mismatch: " = "binder-mismatch"
  | has "case scrutinee must have an integer tag" = "case-tag"
  | has "case scrutinee must be an object" = "case-tag"
  | has "unsupported case scrutinee" = "case-tag"
  | has "case arm type mismatch" = "case-type"
  | has "duplicate default alternative" = "dup-default"
  | has "duplicate parameter in " = "dup-param"
  | has "tagToEnum needs " = "tag-to-enum"
  | has "name collision: " = "name-collision"
  | has "unbound variable: " = "unbound"
  | has "empty binding" = "empty"
  | has "arity mismatch calling: " = "arity"
  | has "void value in non-void method" = "void-value"
  | has "console output needs " = "console-arity"
  | otherwise = "internal-error"
  where
    has :: String -> Bool
    has prefix = take (length prefix) why == prefix

-- ------------------------------------------------------------ shapes

-- | @<Module>$Code@: the single code type of a lowered document,
-- sanitized to a valid CIL identifier (call sites and the type
-- definition share this spelling).
codeTypeName :: Ast.AstDoc -> String
codeTypeName doc = sanitizeName (Ast.astModule doc ++ "$Code")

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

conDataRef :: CilTypeRef
conDataRef = rtsRef "ConData"

conDataTagSite :: FieldRefSite
conDataTagSite = FieldRefSite conDataRef "tag" TInt32

conDataXLanes :: [FieldRefSite]
conDataXLanes =
  [ FieldRefSite conDataRef "x0" TInt64
  , FieldRefSite conDataRef "x1" TInt64
  , FieldRefSite conDataRef "x2" TInt64
  ]

conDataDLane :: FieldRefSite
conDataDLane = FieldRefSite conDataRef "d0" TFloat64

conDataRLanes :: [FieldRefSite]
conDataRLanes =
  [ FieldRefSite conDataRef "r0" TObject
  , FieldRefSite conDataRef "r1" TObject
  , FieldRefSite conDataRef "r2" TObject
  , FieldRefSite conDataRef "r3" TObject
  , FieldRefSite conDataRef "r4" TObject
  , FieldRefSite conDataRef "r5" TObject
  , FieldRefSite conDataRef "r6" TObject
  , FieldRefSite conDataRef "r7" TObject
  ]

valueTuple2Ref :: CilTypeRef
valueTuple2Ref = rtsRef "ValueTuple2"

valueTuple2Item1 :: FieldRefSite
valueTuple2Item1 = FieldRefSite valueTuple2Ref "item1" TObject

valueTuple2Item2 :: FieldRefSite
valueTuple2Item2 = FieldRefSite valueTuple2Ref "item2" TObject

valueTuple2Ctor :: CallSite
valueTuple2Ctor =
  CallSite valueTuple2Ref ".ctor" True [] TVoid [TObject, TObject]

byteArrayRef :: CilTypeRef
byteArrayRef = rtsRef "GhcByteArray"

mutVarRef :: CilTypeRef
mutVarRef = rtsRef "GhcMutVar"

mvarRef :: CilTypeRef
mvarRef = rtsRef "GhcMVar"

conW1Ctor :: CallSite
conW1Ctor = CallSite conW1Ref ".ctor" True [] TVoid [TInt64]

conR2Ctor :: CallSite
conR2Ctor = CallSite conR2Ref ".ctor" True [] TVoid [TObject, TObject]

conTmcR2Ctor :: CallSite
conTmcR2Ctor = CallSite conTmcR2Ref ".ctor" True [] TVoid [TObject, TObject]

conDataCtor :: CallSite
conDataCtor = CallSite conDataRef ".ctor" True [] TVoid
  [TInt32, TInt64, TInt64, TInt64, TFloat64
  , TObject, TObject, TObject, TObject
  , TObject, TObject, TObject, TObject]

thunkCtor :: CallSite
thunkCtor = CallSite thunkRef ".ctor" True [] TVoid []

thunkPublish :: CallSite
thunkPublish = CallSite thunkRef "Publish" True [] TVoid [TObject]

thunkEvaluate :: CallSite
thunkEvaluate = CallSite thunkRef "Evaluate" True [] TObject []

papCtor :: CallSite
papCtor = CallSite papRef ".ctor" True [] TVoid [TInt32, TObject, TObject]

bounceCtor :: CallSite
bounceCtor = CallSite (rtsRef "BounceException") ".ctor" True [] TVoid []

-- | @[mscorlib]System.BitConverter@: exact IEEE-754 bit
-- reinterpretation for the float\/word cast primops. A 'conv' cannot
-- express a bit-cast, so these ride a BCL call instead. The Day-1
-- model widens @Float#@ to 'TFloat64', so the 32-bit cast narrows
-- through @conv.r4@ first, which is exact for values that widened
-- from @float32@.
bitConverterRef :: CilTypeRef
bitConverterRef = mscorlibRef "System" "BitConverter"

bitConverterD2L :: CallSite
bitConverterD2L =
  CallSite bitConverterRef "DoubleToInt64Bits" False [] TInt64 [TFloat64]

bitConverterF2I :: CallSite
bitConverterF2I =
  CallSite bitConverterRef "SingleToInt32Bits" False [] TInt32 [TFloat32]

byteArrayNew :: CallSite
byteArrayNew =
  CallSite byteArrayRef "New" False [] (TClass byteArrayRef) [TInt32]

byteArrayGetLen :: CallSite
byteArrayGetLen =
  CallSite byteArrayRef "GetLen" False [] TInt32 [TClass byteArrayRef]

byteArrayGetWord :: CallSite
byteArrayGetWord = CallSite byteArrayRef "GetWord" False []
  TInt64 [TClass byteArrayRef, TInt64]

byteArraySetWord :: CallSite
byteArraySetWord = CallSite byteArrayRef "SetWord" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

byteArrayGetByte :: CallSite
byteArrayGetByte = CallSite byteArrayRef "GetByte" False []
  TInt64 [TClass byteArrayRef, TInt64]

byteArraySetByte :: CallSite
byteArraySetByte = CallSite byteArrayRef "SetByte" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

byteArrayCopy :: CallSite
byteArrayCopy = CallSite byteArrayRef "Copy" False [] TVoid
  [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]

byteArrayFreeze :: CallSite
byteArrayFreeze = CallSite byteArrayRef "Freeze" False []
  (TClass byteArrayRef) [TClass byteArrayRef]

byteArrayShrink :: CallSite
byteArrayShrink = CallSite byteArrayRef "Shrink" False [] TVoid
  [TClass byteArrayRef, TInt32]

mutVarNew :: CallSite
mutVarNew =
  CallSite mutVarRef "New" False [] (TClass mutVarRef) [TObject]

mutVarRead :: CallSite
mutVarRead = CallSite mutVarRef "Read" False [] TObject [TClass mutVarRef]

mutVarWrite :: CallSite
mutVarWrite = CallSite mutVarRef "Write" False [] TVoid
  [TClass mutVarRef, TObject]

mvarNew :: CallSite
mvarNew = CallSite mvarRef "New" False [] (TClass mvarRef) [TObject]

mvarPut :: CallSite
mvarPut = CallSite mvarRef "Put" False [] TVoid
  [TClass mvarRef, TObject]

mvarTake :: CallSite
mvarTake = CallSite mvarRef "Take" False [] TObject [TClass mvarRef]

mvarTryTake :: CallSite
mvarTryTake = CallSite mvarRef "TryTake" False []
  (TClass valueTuple2Ref) [TClass mvarRef]

-- ------------------------------------------------------------ idents

-- | Binding key: unit, module, and name plus ordinal when present.
-- Real GHC documents scope same-named bindings by module (module
-- @Main@'s @main@ versus @:Main@'s @main@), and the reader admits
-- unit\/module exactly on top-level identities, so qualifying the key
-- the way 'conKey' qualifies constructors keeps distinct entities
-- distinct while every local (which never carries unit\/module) keeps
-- its bare key on both definition and use sites.
identKey :: Ast.AstIdent -> String
identKey ident =
  maybe "" (++ ".") (Ast.identUnit ident)
    ++ maybe "" (++ ".") (Ast.identModule ident)
    ++ Ast.identName ident ++ case Ast.identOrdinal ident of
      Nothing -> ""
      Just n -> "#" ++ show n

-- | Qualified constructor key: unit, module, and name. Constructor
-- identities always carry unit and module (enforced by the reader),
-- so same-named constructors from different units never collide.
conKey :: Ast.AstIdent -> String
conKey ident =
  maybe "" (++ ".") (Ast.identUnit ident)
    ++ maybe "" (++ ".") (Ast.identModule ident)
    ++ Ast.identName ident

-- | Qualified tycon key, same scheme as 'conKey'.
tyconKey :: Ast.AstIdent -> String
tyconKey = conKey

-- | Map an emitted CIL identifier from a GHC symbol: keep ASCII
-- alphanumerics plus @_.`$<>-@, escape anything else as @_xNN_@, and
-- prefix a leading digit. Real GHC external symbols (@$trModule3@,
-- @void#@-style worker names) pass through unchanged; @[]@, @:@,
-- @#@, and control characters become deterministic escapes.
sanitizeName :: String -> String
sanitizeName raw =
  let esc c
        | c >= 'a' && c <= 'z' = [c]
        | c >= 'A' && c <= 'Z' = [c]
        | c >= '0' && c <= '9' = [c]
        | c `elem` ("_.$`<>-" :: String) = [c]
        | otherwise = "_x" ++ show (ord c) ++ "_"
      body = if null raw then "_" else concatMap esc raw
  in case body of
    c : _ | c >= '0' && c <= '9' -> '_' : body
    _ -> body

-- | Constructor shape from the JSTG constructor table.
data ConShape
  = ConFields Integer [Ast.AstRep]
  | ConTuple Int
  deriving (Eq, Show)

-- | Build the constructor table: qualified key to shape. Entries
-- whose tag is out of @int32@ range or whose unboxed layout is not a
-- tuple are dropped here (their uses are refused with the constructor
-- name at lowering time). The nullary unboxed tuple @(##)@ is a
-- 'ConTuple' of arity 0: real GHC emits it, and the carrier holds two
-- null lanes for it.
buildConMap :: [Ast.AstConstructor] -> Map.Map String ConShape
buildConMap = foldr insert Map.empty
  where
    insert :: Ast.AstConstructor -> Map.Map String ConShape -> Map.Map String ConShape
    insert (Ast.AstConstructor con _ tag repArity layout) acc =
      case layout of
        Ast.FieldReps reps
          | tag >= toInteger (minBound :: Int32)
          , tag <= toInteger (maxBound :: Int32) ->
              Map.insert (conKey con) (ConFields tag reps) acc
          | otherwise -> acc
        Ast.UnboxedLayout "tuple"
          | repArity >= 0 && repArity <= 2 ->
              Map.insert (conKey con) (ConTuple (fromInteger repArity)) acc
          | otherwise -> acc
        _ -> acc

-- | Build the tycon table: qualified key to constructor tags in
-- declaration order (used by @tagToEnum#@).
buildTyconMap :: [Ast.AstTycon] -> Map.Map String [(Integer, String)]
buildTyconMap = foldr insert Map.empty
  where
    insert :: Ast.AstTycon -> Map.Map String [(Integer, String)] -> Map.Map String [(Integer, String)]
    insert (Ast.AstTycon tycon entries) acc =
      Map.insert (tyconKey tycon)
        [(tag, conKey con) | (con, tag) <- entries] acc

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
-- Unsigned values that overflow the signed lane wrap to two's
-- complement (bitwise identical, so word-typed uses stay exact).
numberLit :: String -> String -> Either String (CilType, [CilInstr])
numberLit typ val = do
  n <- maybe (Left ("bad number literal: " ++ val)) Right (parseDec val)
  case typ of
    _ | typ `elem` ["int", "word", "int64", "word64"] ->
          case wrapTo 64 n of
            Just w -> Right (TInt64, [ILdcI8 (fromInteger w)])
            Nothing -> Left ("int64 literal out of range: " ++ val)
      | typ `elem` ["int32", "word32", "int16", "word16", "int8", "word8"] ->
          case wrapTo 32 n of
            Just w -> Right (TInt32, [ILdcI4 (fromInteger w)])
            Nothing -> Left ("int32 literal out of range: " ++ val)
      | otherwise -> Left ("unsupported literal type: " ++ typ)
  where
    -- | Keep signed in-range values; wrap unsigned values that fit
    -- the lane width to two's complement; refuse the rest.
    wrapTo :: Int -> Integer -> Maybe Integer
    wrapTo bits v
      | v >= lo && v <= hi = Just v
      | v >= 0 && v < 2 ^ bits =
          Just (if v >= 2 ^ (bits - 1) then v - 2 ^ bits else v)
      | otherwise = Nothing
      where
        (lo, hi)
          | bits == 64 = (toInteger (minBound :: Int64), toInteger (maxBound :: Int64))
          | otherwise = (toInteger (minBound :: Int32), toInteger (maxBound :: Int32))

-- ------------------------------------------------------------ primops

-- | Primop shape: binary arithmetic, negation, bitwise complement,
-- fused multiply-add, or a comparison (comparisons normalize to
-- 'TInt64' @0@\/@1@ in every domain; unsigned comparisons use the
-- @.un@ CIL operators with 64-bit wraparound order).
data PrimShape
  = PArith CilInstr
  | PNeg
  | PNot
  | PMadd
  | PCmpEq
  | PCmpNe
  | PCmpLt
  | PCmpLe
  | PCmpGt
  | PCmpGe
  | PCmpLtU
  | PCmpLeU
  | PCmpGtU
  | PCmpGeU
  | PDivU
  | PRemU

-- | Supported primops: GHC @...#@ spellings plus the camel-case
-- aliases a JSTG producer may emit. Unknown names are refused with
-- the primop name (the sibling check and the boot probe's refusal
-- classifier both depend on that message carrying the name).
primTable :: Map.Map String (CilType, PrimShape)
primTable = Map.fromList $
  [ (name, (TInt64, shape))
  | (names, shape) <-
      [ (["addInt64#", "plusInt64", "addInt64", "+#", "plusInt#", "addInt#",
          "plusWord#", "plusWord64#"], PArith IAdd)
      , (["subInt64#", "minusInt64", "subInt64", "-#", "minusInt#", "subInt#",
          "minusWord#", "minusWord64#"], PArith ISub)
      , (["mulInt64#", "timesInt64", "mulInt64", "*#", "timesInt#", "mulInt#",
          "timesWord#", "timesWord64#"], PArith IMul)
      , (["quotInt64#", "divInt64", "quotInt64", "quotInt#", "divInt#", "quot#"], PArith IDiv)
      , (["remInt64#", "remInt64", "remInt#", "rem#"], PArith IRem)
      , (["quotWord#", "quotWord64#"], PDivU)
      , (["remWord#", "remWord64#"], PRemU)
      , (["negateInt64#", "negateInt64", "negateInt#"], PNeg)
      , (["not#", "notI#"], PNot)
      , (["and#", "andI#"], PArith IAnd)
      , (["or#", "orI#"], PArith IOr)
      , (["xor#", "xorI#"], PArith IXor)
      , (["uncheckedShiftL#", "uncheckedIShiftL#", "uncheckedShiftL64#"], PArith IShl)
      , (["uncheckedShiftRA#", "uncheckedIShiftRA#"], PArith IShr)
      , (["uncheckedShiftRL#", "uncheckedIShiftRL#"], PArith IShrUn)
      , (["eqInt64#", "eqInt64", "eqInt#", "==#",
          "eqWord#", "eqWord64#"], PCmpEq)
      , (["neInt64#", "neInt64", "neInt#", "/=#",
          "neWord#", "neWord64#"], PCmpNe)
      , (["ltInt64#", "ltInt64", "ltInt#", "<#"], PCmpLt)
      , (["leInt64#", "leInt64", "leInt#", "<=#"], PCmpLe)
      , (["gtInt64#", "gtInt64", "gtInt#", ">#"], PCmpGt)
      , (["geInt64#", "geInt64", "geInt#"], PCmpGe)
      , (["ltWord#", "ltWord64#"], PCmpLtU)
      , (["leWord#", "leWord64#"], PCmpLeU)
      , (["gtWord#", "gtWord64#"], PCmpGtU)
      , (["geWord#", "geWord64#"], PCmpGeU)
      ]
  , name <- names
  ] ++
  [ (name, (TInt32, shape))
  | (names, shape) <-
      [ (["eqChar#"], PCmpEq)
      , (["neChar#"], PCmpNe)
      , (["ltChar#"], PCmpLt)
      , (["leChar#"], PCmpLe)
      , (["gtChar#"], PCmpGt)
      , (["geChar#"], PCmpGe)
      ]
  , name <- names
  ] ++
  [ (name, (TFloat64, shape))
  | (names, shape) <-
      [ (["plusDouble#", "addDouble", "plusFloat#"], PArith IAdd)
      , (["minusDouble#", "subDouble", "minusFloat#"], PArith ISub)
      , (["timesDouble#", "mulDouble", "timesFloat#"], PArith IMul)
      , (["divideDouble#", "divDouble", "divideFloat#"], PArith IDiv)
      , (["negateDouble#", "negateFloat#"], PNeg)
      , (["fmaddDouble#", "fmaddFloat#", "fmaFloat#", "fmaDouble#"], PMadd)
      , (["eqDouble#", "eqFloat#"], PCmpEq)
      , (["neDouble#", "neFloat#"], PCmpNe)
      , (["ltDouble#", "ltFloat#"], PCmpLt)
      , (["leDouble#", "leFloat#"], PCmpLe)
      , (["gtDouble#", "gtFloat#"], PCmpGt)
      , (["geDouble#", "geFloat#"], PCmpGe)
      ]
  , name <- names
  ]

-- | Single-argument representation conversions with exact CIL
-- conversion sequences (truncating narrowings use the truncating
-- @conv@ operators; widenings sign- or zero-extend according to the
-- source representation).
convTable :: Map.Map String (CilType, [CilInstr])
convTable = Map.fromList
  [ ("intToInt32#", (TInt32, [IConv ConvI4]))
  , ("int32ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToInt16#", (TInt32, [IConv ConvI2]))
  , ("int16ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToInt8#", (TInt32, [IConv ConvI1]))
  , ("int8ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToWord8#", (TInt32, [IConv ConvU1]))
  , ("word8ToInt#", (TInt64, [IConv ConvU8]))
  , ("word8ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord8#", (TInt32, [IConv ConvU1]))
  , ("intToWord16#", (TInt32, [IConv ConvU2]))
  , ("word16ToInt#", (TInt64, [IConv ConvU8]))
  , ("word16ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord16#", (TInt32, [IConv ConvU2]))
  , ("intToWord32#", (TInt32, [IConv ConvU4]))
  , ("word32ToInt#", (TInt64, [IConv ConvU8]))
  , ("word32ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord32#", (TInt32, [IConv ConvU4]))
  , ("chr#", (TInt32, [IConv ConvI4]))
  , ("ord#", (TInt64, [IConv ConvI8]))
  -- | Same-width integer\/word reinterpretations are exact bit
  -- identities (narrowing conversions are the entries above).
  , ("int2Word#", (TInt64, []))
  , ("word2Int#", (TInt64, []))
  , ("int64ToInt#", (TInt64, []))
  , ("intToInt64#", (TInt64, []))
  , ("word64ToWord#", (TInt64, []))
  , ("wordToWord64#", (TInt64, []))
  , ("int64ToWord64#", (TInt64, []))
  , ("word64ToInt64#", (TInt64, []))
  , ("intToWord64#", (TInt64, []))
  , ("word64ToInt#", (TInt64, []))
  , ("int2Double#", (TFloat64, [IConv ConvR8]))
  , ("int64ToDouble#", (TFloat64, [IConv ConvR8]))
  , ("word2Double#", (TFloat64, [IConv ConvRUn]))
  , ("word64ToDouble#", (TFloat64, [IConv ConvRUn]))
  , ("double2Int#", (TInt64, [IConv ConvI8]))
  , ("double2Int64#", (TInt64, [IConv ConvI8]))
  , ("double2Word#", (TInt64, [IConv ConvU8]))
  , ("double2Word64#", (TInt64, [IConv ConvU8]))
  , ("int2Float#", (TFloat64, [IConv ConvR4]))
  , ("word2Float#", (TFloat64, [IConv ConvR4]))
  , ("float2Int#", (TInt64, [IConv ConvI8]))
  , ("float2Double#", (TFloat64, []))
  , ("double2Float#", (TFloat64, [IConv ConvR4]))
  , ("intToFloat#", (TFloat64, [IConv ConvR4]))
  , ("intToDouble#", (TFloat64, [IConv ConvR8]))
  -- | Float\/word bit-casts reinterpret the IEEE-754 bits (no numeric
  -- conversion): the 64-bit cast calls straight through, while the
  -- 32-bit cast narrows the widened 'TFloat64' back to @float32@
  -- before reinterpreting.
  , ("castDoubleToWord64#", (TInt64, [ICall bitConverterD2L]))
  , ("castFloatToWord32#", (TInt32, [IConv ConvR4, ICall bitConverterF2I]))
  ]

-- | Lower a primop application; the result rides the domain type for
-- arithmetic\/negation and 'TInt64' for comparisons. Single-argument
-- conversions consult 'convTable' first.
lowerPrimOp :: String -> [(CilType, [CilInstr])] -> Either String (CilType, [CilInstr])
lowerPrimOp name args = case args of
  [(ty, code)] | Just (res, seqn) <- Map.lookup name convTable ->
    case coerceTo (convDomain name ty) (ty, code) of
      Left err -> Left err
      Right c -> Right (res, c ++ seqn)
  _ -> case Map.lookup name primTable of
    Nothing -> Left ("unknown primop: " ++ name)
    Just (dom, shape) -> case shape of
      PNeg -> case args of
        [(ty, code)] -> do
          c <- coerceTo dom (ty, code)
          Right (dom, c ++ [INeg])
        _ -> Left ("primop arity mismatch: " ++ name)
      PNot -> case args of
        [(ty, code)] -> do
          c <- coerceTo dom (ty, code)
          Right (dom, c ++ [INot])
        _ -> Left ("primop arity mismatch: " ++ name)
      PMadd -> case args of
        [(ty1, code1), (ty2, code2), (ty3, code3)] -> do
          c1 <- coerceTo dom (ty1, code1)
          c2 <- coerceTo dom (ty2, code2)
          c3 <- coerceTo dom (ty3, code3)
          Right (dom, c1 ++ c2 ++ [IMul] ++ c3 ++ [IAdd])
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
            PCmpLtU -> Right (TInt64, c1 ++ c2 ++ [ICltUn, IConv ConvI8])
            PCmpLeU -> Right (TInt64, c1 ++ c2 ++ [ICgtUn, ILdcI4 0, ICeq, IConv ConvI8])
            PCmpGtU -> Right (TInt64, c1 ++ c2 ++ [ICgtUn, IConv ConvI8])
            PCmpGeU -> Right (TInt64, c1 ++ c2 ++ [ICltUn, ILdcI4 0, ICeq, IConv ConvI8])
            PDivU -> Right (dom, c1 ++ c2 ++ [IDivUn])
            PRemU -> Right (dom, c1 ++ c2 ++ [IRemUn])
        _ -> Left ("primop arity mismatch: " ++ name)
  where
    -- | Conversion inputs coerce to the widest type first (64-bit
    -- integers, 64-bit floats), so narrowing inputs widen before the
    -- truncating conversion sequence runs.
    convDomain :: String -> CilType -> CilType
    convDomain _ (TClass _) = TObject
    convDomain _ have | isValueType have = have
    convDomain _ _ = TObject

-- | Coerce lowered value code to a wanted CIL type: identity,
-- @int32@ widening, and boxing to 'TObject'. Reference payloads
-- already ride compatibly, and a 'TObject' value coerces to a
-- 'TClass' target through an explicit @castclass@ (the producer
-- guarantees the runtime type, so the check always succeeds).
-- Anything else is refused.
coerceTo :: CilType -> (CilType, [CilInstr]) -> Either String [CilInstr]
coerceTo want (have, code)
  | want == have = Right code
  | otherwise = case (have, want) of
      (TInt32, TInt64) -> Right (code ++ [IConv ConvI8])
      (TInt64, TInt32) -> Right (code ++ [IConv ConvI4])
      (TInt32, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TInt64, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TClass _, TObject) -> Right code
      (TString, TObject) -> Right code
      (haveTy, TObject) | isValueType haveTy -> Right (code ++ [IBox haveTy])
      (TObject, TClass _) -> Right (code ++ [ICastClass want])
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
  , bpEmit :: String
  , bpEmitWorker :: String
  }

-- | Callee entry: wrapper name (always callable, never depth-guarded),
-- worker name (the method holding a depth-guarded body; equal to the
-- wrapper for unguarded bindings), signature, and depth discipline.
-- Non-self calls always target the wrapper; direct self-recursion
-- targets the worker with the threaded depth token.
data Callee = Callee
  { calWorker :: String
  , calWrapper :: String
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
    fromItem (Ast.AstString binder bytes) =
      [Ast.AstBind binder (stringRhs bytes)]

-- | Static byte-string item as a nullary closure returning the string
-- literal. Real GHC documents carry @Addr#@ blobs (the @$trModule@
-- unit and module names) as 'Ast.AstString' items, and constructor
-- payloads (@TrNameS@) as well as value-position references resolve
-- through the binding. The binder's @addr@ representation rides
-- 'TObject'; the 'TString' body coerces through the reference
-- conversion in 'coerceTo'.
stringRhs :: String -> Ast.AstRhs
stringRhs bytes = Ast.AstClosure "reentrant" "current" [] []
  (Ast.AstLit (Ast.StringLiteral bytes)) Nothing Nothing

-- | Plan every binding (signature, recursion tier, worker name),
-- sorted by name for deterministic emission. Emitted method names are
-- sanitized CIL identifiers; sanitization collisions are resolved with
-- deterministic numeric suffixes.
planBindings :: [Ast.AstBind] -> Either String [BindingPlan]
planBindings binds = do
  let ordered = sortOn planName binds
  plans <- mapM planBinding ordered
  checkDistinct "name collision: " (map planKey plans)
  checkDistinct "name collision: " (concatMap workerNames plans)
  mapM_ checkParams plans
  let emitted = disambiguate (concatMap emitNames plans)
  return (assignEmitted plans emitted)
  where
    planName :: Ast.AstBind -> String
    planName (Ast.AstBind binder _) = identKey (Ast.binderIdent binder)
    workerNames :: BindingPlan -> [String]
    workerNames plan
      | bpDepth plan =
          [ planKey plan ++ if bpDirect plan then "$clrDirect" else "$fiber"
          , planKey plan
          ]
      | otherwise = [planKey plan]
    emitNames :: BindingPlan -> [String]
    emitNames plan
      | bpDepth plan = [sanitizeName (bpName plan), sanitizeName (bpWorker plan)]
      | otherwise = [sanitizeName (bpName plan)]
    checkParams :: BindingPlan -> Either String ()
    checkParams plan = checkDistinct
      ("duplicate parameter in " ++ bpName plan ++ ": ") (map fst (bpParams plan))

-- | Resolve sanitization collisions deterministically: the first
-- occurrence keeps its name, later ones take @_2@, @_3@, ... suffixes
-- in plan order.
disambiguate :: [String] -> [String]
disambiguate = go Map.empty
  where
    go :: Map.Map String Int -> [String] -> [String]
    go _ [] = []
    go seen (name : rest) = case Map.lookup name seen of
      Nothing -> name : go (Map.insert name 1 seen) rest
      Just n -> (name ++ "_" ++ show (n + 1))
        : go (Map.insert name (n + 1) seen) rest

-- | Attach the disambiguated emitted names to each plan, in the same
-- order 'planBindings' listed them.
assignEmitted :: [BindingPlan] -> [String] -> [BindingPlan]
assignEmitted [] [] = []
assignEmitted (plan : plans) names =
  let (emit, emitWorker, rest) = case (bpDepth plan, names) of
        (True, a : b : more) -> (a, b, more)
        (False, a : more) -> (a, a, more)
        _ -> ("_", "_", names)
  in plan { bpEmit = emit, bpEmitWorker = emitWorker }
    : assignEmitted plans rest
assignEmitted _ _ = []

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
      Right (BindingPlan bind name params ret worker depth direct "" "")
    Ast.AstConRhs _ _ _ _ ->
      Right (BindingPlan bind name [] TObject name False False "" "")

-- | Parameter name and type from a closure argument binder (a
-- binder with zero or many reps is refused\/defaulted, see
-- 'binderType'). The key is 'identKey' (unit, module, and name plus
-- ordinal), matching 'varRef', 'scalarArg', and the 'ptypes' map in
-- 'planBinding': a bare 'bindName' would never resolve a parameter
-- use, and would conflate same-named bindings from different modules.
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
        , Callee (bpEmitWorker plan) (bpEmit plan)
            (map snd (bpParams plan)) (bpRet plan) (bpDepth plan)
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

-- | Lowering environment: code target, callees, constructor and
-- tycon tables, enclosing worker and its depth discipline, in-scope
-- parameters, position flags, and leniency (lenient mode builds a
-- 'Pap' for value-position globals instead of refusing).
data LEnv = LEnv
  { leCode :: CilTypeRef
  , leCallees :: Map.Map String Callee
  , leSelfKey :: String
  , leHasDepth :: Bool
  , leDepthIdx :: Word32
  , leParams :: Map.Map String (Word32, CilType)
  , leTail :: Bool
  , leTmc :: Bool
  , leCons :: Map.Map String ConShape
  , leTycons :: Map.Map String [(Integer, String)]
  , leLenient :: Bool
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

-- | Resolve a parameter or let-bound local (nothing else).
localRef :: String -> Lower (Maybe (CilType, [CilInstr]))
localRef key = do
  env <- askEnv
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (Just (ty, [ILdArg idx]))
    Nothing -> Lower (\_ st -> case Map.lookup key (lsVars st) of
      Just (idx, ty) -> Right ((Just (ty, [ILdLoc idx])), st)
      Nothing -> Right (Nothing, st))

-- | Resolve a variable: parameters (argument slots) first, then
-- let-bound locals, then value-position globals (a zero-payload 'Pap'
-- carrying the full arity in lenient mode, refused strictly), else
-- unbound names are refused, never silent nulls. Nullary applications
-- take the same path through 'lowerExpr' (the producer encodes a
-- variable use in expression position as a zero-argument 'App').
varRef :: Ast.AstIdent -> Lower (CilType, [CilInstr])
varRef ident = do
  env <- askEnv
  let key = identKey ident
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (ty, [ILdArg idx])
    Nothing -> Lower (\_ st -> case Map.lookup key (lsVars st) of
      Just (idx, ty) -> Right ((ty, [ILdLoc idx]), st)
      Nothing -> case Map.lookup key (leCallees env) of
        Just cal
          | leLenient env ->
              Right ((TClass papRef, papNull (length (calParams cal))), st)
          | otherwise -> Left ("unsupported higher-order global: " ++ key)
        Nothing -> Left ("unbound variable: " ++ key))
  where
    -- | Zero-payload 'Pap': the arity rides the shape tag; both
    -- payload slots are null until applied.
    papNull :: Int -> [CilInstr]
    papNull arity =
      [ILdcI4 (fromIntegral arity :: Int32), ILdNull, ILdNull, INewObj papCtor]

-- | Box a lowered value to 'TObject'.
boxToObject :: (CilType, [CilInstr]) -> Either String [CilInstr]
boxToObject = coerceTo TObject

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
    let key = identKey fun
    mLocal <- localRef key
    case mLocal of
      Just v | null args -> return v
      _ -> case Map.lookup key (leCallees env) of
        Just cal -> lowerLocalCall env fun args cal
        Nothing -> lowerExternalCall fun args
  Ast.AstCon con args _ -> do
    env <- askEnv
    lowered <- mapM lowerArg args
    case Map.lookup (conKey con) (leCons env) of
      Just shape -> case lowerConShape (conKey con) shape lowered of
        Left err -> throwL err
        Right val -> return val
      Nothing -> case conObj (leTmc env && leTail env) lowered of
        Left err -> throwL err
        Right val -> return val
  Ast.AstOp op args _ tycon -> case op of
    Ast.PrimOp name
      | name == "tagToEnum#" -> lowerTagToEnum tycon args
      | name == "atomicModifyMutVar2#" -> lowerAtomicModify args
      | name == "dataToTagSmall#" || name == "dataToTagLarge#" ->
          lowerDataToTag name args
      | name == "quotRemInt#" -> lowerQuotRem args
      | name == "reallyUnsafePtrEquality#" || name == "sameMutVar#" ->
          lowerPtrEq name args
      | isStatefulPrimop name -> lowerStatefulOp name args
      | isPureArrayPrimop name -> lowerPureArrayOp name args
      | otherwise -> do
          lowered <- mapM lowerArg args
          case lowerPrimOp name lowered of
            Left err -> throwL err
            Right val -> return val
    Ast.PrimCall label unit -> throwL ("unsupported primcall: " ++ label ++ "@" ++ unit)
    Ast.ForeignDynamic _ _ -> throwL "unsupported foreign operation"
    Ast.ForeignStatic _ _ _ _ -> throwL "unsupported foreign operation"
  Ast.AstCase scrut binder altType alts ->
    lowerCase scrut binder altType alts
  Ast.AstLet _ binds body -> lowerLets binds body
  Ast.AstLetNoEscape _ binds body -> lowerLets binds body
  Ast.AstTick _ body -> lowerExpr body

-- | Construct a 'ConW1'\/'ConR2' (or the mutable 'ConTmcR2' tail
-- cell when the TMC heuristic applies) from lowered arguments.
-- This is the Day-1 legacy path, used when the constructor is absent
-- from the JSTG constructor table.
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

-- | Lane assignment for one constructor field: integer-like reps fill
-- the @x@ lanes, @float@\/@double@ fills the single @d@ lane, and
-- lifted\/boxed\/unlifted\/addr fill the @r@ lanes.
data ConLane = LaneX Int | LaneD | LaneR Int deriving (Eq, Ord, Show)

-- | Assign lanes to constructor fields in order; more than three
-- integer, one double, or eight object fields is refused.
assignConLanes :: String -> [Ast.AstRep] -> Either String [ConLane]
assignConLanes key reps = go reps 0 False 0
  where
    go :: [Ast.AstRep] -> Int -> Bool -> Int -> Either String [ConLane]
    go [] _ _ _ = Right []
    go (rep : rest) nx usedD nr = do
      let spelling = Ast.repSpelling rep
      (lane, nx1, usedD1, nr1) <- case laneClass spelling of
        "int"
          | nx < 3 -> Right (LaneX nx, nx + 1, usedD, nr)
          | otherwise -> Left (shapeErr key)
        "double"
          | not usedD -> Right (LaneD, nx, True, nr)
          | otherwise -> Left (shapeErr key)
        "object"
          | nr < 8 -> Right (LaneR nr, nx, usedD, nr + 1)
          | otherwise -> Left (shapeErr key)
        _ -> Left ("unsupported rep: " ++ spelling)
      more <- go rest nx1 usedD1 nr1
      Right (lane : more)
    shapeErr :: String -> String
    shapeErr k = "unsupported constructor payload shape: " ++ k

-- | Classify a representation spelling for lane assignment.
laneClass :: String -> String
laneClass spelling
  | spelling `elem` ["int", "int8", "int16", "int32", "int64"
      , "word", "word8", "word16", "word32", "word64"
      , "char", "bool"] = "int"
  | spelling `elem` ["float", "double"] = "double"
  | spelling `elem` ["lifted", "boxed", "unlifted", "addr"] = "object"
  | otherwise = spelling

-- | Coerce a constructor argument to its lane type. Integer lanes
-- sign- or zero-extend narrow inputs according to the field
-- representation; object lanes box value types.
laneCoerce :: Ast.AstRep -> ConLane -> (CilType, [CilInstr])
  -> Either String [CilInstr]
laneCoerce rep lane arg = case lane of
  LaneX _ -> case arg of
    (TInt64, code) -> Right code
    (TInt32, code) -> Right (code ++ [IConv widen, IConv ConvI8])
      where
        widen
          | spelling `elem` ["word8", "word16", "word32"] = narrowU
          | spelling `elem` ["word", "word64"] = ConvI8
          | otherwise = narrowS
        narrowS
          | spelling `elem` ["int8", "bool", "char"] = ConvI1
          | spelling == "int16" = ConvI2
          | otherwise = ConvI4
        narrowU
          | spelling == "word8" = ConvU1
          | spelling == "word16" = ConvU2
          | otherwise = ConvU4
    _ -> Left ("case binder type mismatch: int lane needs an integer, found "
      ++ show (fst arg))
    where
      spelling = Ast.repSpelling rep
  LaneD -> case arg of
    (TFloat64, code) -> Right code
    (TInt32, code) -> Right (code ++ [IConv ConvR8])
    (TInt64, code) -> Right (code ++ [IConv ConvR8])
    _ -> Left ("case binder type mismatch: double lane needs a number, found "
      ++ show (fst arg))
  LaneR _ -> boxToObject arg

-- | Lower a table-backed constructor application to 'ConData' (or
-- 'ValueTuple2' for unboxed tuples).
lowerConShape :: String -> ConShape -> [(CilType, [CilInstr])]
  -> Either String (CilType, [CilInstr])
lowerConShape key shape lowered = case shape of
  ConTuple arity
    | length lowered == arity && arity >= 0 && arity <= 2 -> do
        lanes <- mapM boxToObject lowered
        let pads = replicate (2 - arity) [ILdNull]
        Right (TClass valueTuple2Ref,
          concat lanes ++ concat pads ++ [INewObj valueTuple2Ctor])
    | otherwise -> Left ("unsupported constructor payload shape: " ++ key)
  ConFields tag reps
    | length lowered /= length reps ->
        Left ("constructor field count mismatch: " ++ key)
    | otherwise -> do
        lanes <- assignConLanes key reps
        laneCodes <- sequence (zipWith3 laneCoerce reps lanes lowered)
        let byLane = Map.fromList (zip lanes laneCodes)
            pickX i = Map.findWithDefault [ILdcI8 0] (LaneX i) byLane
            pickD = Map.findWithDefault [ILdcR8 0] LaneD byLane
            pickR i = Map.findWithDefault [ILdNull] (LaneR i) byLane
        Right (TClass conDataRef,
          [ILdcI4 (fromInteger tag)]
            ++ pickX 0 ++ pickX 1 ++ pickX 2
            ++ pickD
            ++ pickR 0 ++ pickR 1 ++ pickR 2
            ++ pickR 3 ++ pickR 4 ++ pickR 5
            ++ pickR 6 ++ pickR 7
            ++ [INewObj conDataCtor])

-- | Stateful primops: every value argument precedes the trailing
-- state argument (which is dropped: state carries no runtime
-- content). Results are 'ValueTuple2' @(null state, payload)@ pairs
-- for ordinary 'MultiAlt' casing; @touch#@ returns the bare state.
isStatefulPrimop :: String -> Bool
isStatefulPrimop name = name `elem`
  [ "newByteArray#", "newPinnedByteArray#", "getSizeofMutableByteArray#"
  , "unsafeFreezeByteArray#", "readIntArray#", "readWordArray#"
  , "readWord8Array#", "writeIntArray#", "writeWordArray#"
  , "writeWord8Array#", "copyByteArray#", "shrinkMutableByteArray#"
  , "newMutVar#", "readMutVar#", "writeMutVar#"
  , "newMVar#", "putMVar#", "takeMVar#", "tryTakeMVar#"
  , "getMaskingState#", "touch#"
  ]

-- | Lower a stateful primop application.
lowerStatefulOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerStatefulOp name args = case (name, args) of
  ("touch#", [_, _]) -> return (TObject, [ILdNull])
  _ -> do
    when (null args) (throwL ("primop arity mismatch: " ++ name))
    lowered <- mapM lowerArg (init args)
    case statefulCode name lowered of
      Left err -> throwL err
      Right code -> return (TObject, code)
  where
    -- | Pair a payload with the null state lane.
    pairNull :: [CilInstr] -> [CilInstr]
    pairNull payload = [ILdNull] ++ payload ++ [INewObj valueTuple2Ctor]
    -- | Unit payload: both lanes null.
    pairUnit :: [CilInstr]
    pairUnit = pairNull [ILdNull]
    statefulCode :: String
      -> [(CilType, [CilInstr])] -> Either String [CilInstr]
    statefulCode primop vals = case (primop, vals) of
      ("newByteArray#", [(ty, code)]) -> do
        n <- coerceTo TInt32 (ty, code)
        arr <- boxToObject (TClass byteArrayRef, n ++ [ICall byteArrayNew])
        Right (pairNull arr)
      ("newPinnedByteArray#", [(ty, code)]) -> do
        n <- coerceTo TInt32 (ty, code)
        arr <- boxToObject (TClass byteArrayRef, n ++ [ICall byteArrayNew])
        Right (pairNull arr)
      ("getSizeofMutableByteArray#", [(ty, code)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (ty, code)
        len <- coerceTo TInt64 (TInt32, arr ++ [ICall byteArrayGetLen])
        boxed <- boxToObject (TInt64, len)
        Right (pairNull boxed)
      ("unsafeFreezeByteArray#", [(ty, code)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (ty, code)
        frozen <- boxToObject
          (TClass byteArrayRef, arr ++ [ICall byteArrayFreeze])
        Right (pairNull frozen)
      ("readIntArray#", [(aty, acode), (ity, icode)]) ->
        pairBoxed <$> readWordOp byteArrayGetWord aty acode ity icode
      ("readWordArray#", [(aty, acode), (ity, icode)]) ->
        pairBoxed <$> readWordOp byteArrayGetWord aty acode ity icode
      ("readWord8Array#", [(aty, acode), (ity, icode)]) ->
        pairBoxed <$> readWordOp byteArrayGetByte aty acode ity icode
      ("writeIntArray#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
        (++ pairUnit) <$> writeWordOp byteArraySetWord aty acode ity icode vty vcode
      ("writeWordArray#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
        (++ pairUnit) <$> writeWordOp byteArraySetWord aty acode ity icode vty vcode
      ("writeWord8Array#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
        (++ pairUnit) <$> writeWordOp byteArraySetByte aty acode ity icode vty vcode
      ("copyByteArray#", [(saty, sacode), (soty, socode)
          , (daty, dacode), (doty, docode), (nty, ncode)]) -> do
        src <- coerceTo (TClass byteArrayRef) (saty, sacode)
        soff <- coerceTo TInt64 (soty, socode)
        dst <- coerceTo (TClass byteArrayRef) (daty, dacode)
        doff <- coerceTo TInt64 (doty, docode)
        n <- coerceTo TInt64 (nty, ncode)
        Right (src ++ soff ++ dst ++ doff ++ n
          ++ [ICall byteArrayCopy] ++ pairUnit)
      ("shrinkMutableByteArray#", [(aty, acode), (nty, ncode)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (aty, acode)
        n <- coerceTo TInt32 (nty, ncode)
        Right (arr ++ n ++ [ICall byteArrayShrink] ++ pairUnit)
      ("newMutVar#", [val]) -> do
        boxed <- boxToObject val
        cell <- boxToObject (TClass mutVarRef, boxed ++ [ICall mutVarNew])
        Right (pairNull cell)
      ("readMutVar#", [(ty, code)]) -> do
        mv <- coerceTo (TClass mutVarRef) (ty, code)
        Right (pairNull (mv ++ [ICall mutVarRead]))
      ("writeMutVar#", [(mty, mcode), val]) -> do
        mv <- coerceTo (TClass mutVarRef) (mty, mcode)
        boxed <- boxToObject val
        Right (mv ++ boxed ++ [ICall mutVarWrite] ++ pairUnit)
      ("newMVar#", [val]) -> do
        boxed <- boxToObject val
        cell <- boxToObject (TClass mvarRef, boxed ++ [ICall mvarNew])
        Right (pairNull cell)
      ("putMVar#", [(mty, mcode), val]) -> do
        mv <- coerceTo (TClass mvarRef) (mty, mcode)
        boxed <- boxToObject val
        Right (mv ++ boxed ++ [ICall mvarPut] ++ pairUnit)
      ("takeMVar#", [(ty, code)]) -> do
        mv <- coerceTo (TClass mvarRef) (ty, code)
        Right (pairNull (mv ++ [ICall mvarTake]))
      ("tryTakeMVar#", [(ty, code)]) -> do
        mv <- coerceTo (TClass mvarRef) (ty, code)
        Right (mv ++ [ICall mvarTryTake])
      ("getMaskingState#", []) ->
        Right (pairNull [ILdcI4 0, IBox TInt32])
      _ -> Left ("primop arity mismatch: " ++ primop)
    -- | Box an already-lowered word into the value lane.
    pairBoxed :: [CilInstr] -> [CilInstr]
    pairBoxed = pairNull

-- | Read one word\/byte lane and box it.
readWordOp :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
  -> Either String [CilInstr]
readWordOp site aty acode ity icode = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  boxToObject (TInt64, arr ++ i ++ [ICall site])

-- | Write one word\/byte lane.
writeWordOp :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
  -> CilType -> [CilInstr] -> Either String [CilInstr]
writeWordOp site aty acode ity icode vty vcode = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  v <- coerceTo TInt64 (vty, vcode)
  Right (arr ++ i ++ v ++ [ICall site])

-- | Pure (stateless) array primops over frozen arrays.
isPureArrayPrimop :: String -> Bool
isPureArrayPrimop name = name `elem`
  [ "sizeofByteArray#", "indexIntArray#", "indexWordArray#"
  , "indexWord8Array#"
  ]

-- | Lower a pure array primop application.
lowerPureArrayOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPureArrayOp name args = do
  lowered <- mapM lowerArg args
  case lowerPure name lowered of
    Left err -> throwL err
    Right val -> return val
  where
    lowerPure :: String -> [(CilType, [CilInstr])]
      -> Either String (CilType, [CilInstr])
    lowerPure primop vals = case (primop, vals) of
      ("sizeofByteArray#", [(ty, code)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (ty, code)
        n <- coerceTo TInt64 (TInt32, arr ++ [ICall byteArrayGetLen])
        Right (TInt64, n)
      ("indexIntArray#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c ++ [IUnboxAny TInt64]))
          (unboxedWord byteArrayGetWord aty acode ity icode)
      ("indexWordArray#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c ++ [IUnboxAny TInt64]))
          (unboxedWord byteArrayGetWord aty acode ity icode)
      ("indexWord8Array#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c ++ [IUnboxAny TInt64]))
          (unboxedWord byteArrayGetByte aty acode ity icode)
      _ -> Left ("primop arity mismatch: " ++ primop)
    -- | Read one lane without boxing (pure uses stay unboxed).
    unboxedWord :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
      -> Either String [CilInstr]
    unboxedWord site aty acode ity icode = do
      arr <- coerceTo (TClass byteArrayRef) (aty, acode)
      i <- coerceTo TInt64 (ity, icode)
      Right (arr ++ i ++ [ICall site])

-- | Lower @dataToTagSmall#@\/@dataToTagLarge#@: project the 'ConData'
-- info-table tag.
lowerDataToTag :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDataToTag name args = case args of
  [arg] -> do
    (ty, code) <- lowerArg arg
    case ty of
      TObject -> return (TInt64, code ++ [ILdFld conDataTagSite, IConv ConvI8])
      TClass _ -> return (TInt64, code ++ [ILdFld conDataTagSite, IConv ConvI8])
      _ -> throwL "case scrutinee must be an object"
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @quotRemInt#@: the quotient and remainder ride a
-- 'ValueTuple2' @(boxed, boxed)@ pair for 'MultiAlt' projection.
lowerQuotRem :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerQuotRem args = case args of
  [a1, a2] -> do
    (ty1, code1) <- lowerArg a1
    (ty2, code2) <- lowerArg a2
    c1 <- case coerceTo TInt64 (ty1, code1) of
      Left err -> throwL err
      Right c -> return c
    c2 <- case coerceTo TInt64 (ty2, code2) of
      Left err -> throwL err
      Right c -> return c
    t1 <- freshSlot TInt64
    t2 <- freshSlot TInt64
    return (TObject,
      c1 ++ [IStLoc t1] ++ c2 ++ [IStLoc t2]
        ++ [ILdLoc t1, ILdLoc t2, IDiv, IBox TInt64
           , ILdLoc t1, ILdLoc t2, IRem, IBox TInt64
           , INewObj valueTuple2Ctor])
  _ -> throwL "primop arity mismatch: quotRemInt#"

-- | Lower reference-identity primops over objects: @ceq@ plus widening.
lowerPtrEq :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPtrEq name args = case args of
  [a1, a2] -> do
    v1 <- lowerArg a1
    v2 <- lowerArg a2
    c1 <- case boxToObject v1 of
      Left err -> throwL err
      Right c -> return c
    c2 <- case boxToObject v2 of
      Left err -> throwL err
      Right c -> return c
    return (TInt64, c1 ++ c2 ++ [ICeq, IConv ConvI8])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @atomicModifyMutVar2#@: the update function must be a known
-- callee of one argument returning an unboxed pair @(# new, ret #)@;
-- it is called directly, the new state is written back, and the pair
-- itself is the primop result.
lowerAtomicModify :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAtomicModify args = case args of
  [mvA, Ast.AstVar f, _] -> do
    env <- askEnv
    cal <- case Map.lookup (identKey f) (leCallees env) of
      Nothing -> throwL ("unsupported atomicModify function: " ++ identKey f)
      Just c -> return c
    when (length (calParams cal) /= 1)
      (throwL ("unsupported atomicModify function: " ++ identKey f))
    case calRet cal of
      TObject -> return ()
      TClass _ -> return ()
      _ -> throwL ("unsupported atomicModify function: " ++ identKey f)
    (mty, mcode) <- lowerArg mvA
    mv <- case coerceTo (TClass mutVarRef) (mty, mcode) of
      Left err -> throwL err
      Right c -> return c
    mvS <- freshSlot TObject
    oldS <- freshSlot TObject
    pS <- freshSlot TObject
    let callSite = CallSite (leCode env) (calWrapper cal) False []
          (calRet cal) (calParams cal)
    return (TObject,
      mv ++ [IStLoc mvS]
        ++ [ILdLoc mvS, ICall mutVarRead, IStLoc oldS]
        ++ [ILdLoc oldS, ICall callSite, IStLoc pS]
        ++ [ILdLoc mvS, ILdLoc pS, ILdFld valueTuple2Item1
           , ICall mutVarWrite]
        ++ [ILdLoc pS])
  _ -> throwL "primop arity mismatch: atomicModifyMutVar2#"

-- | Lower @tagToEnum#@: the integer tag selects the nullary
-- constructor with that tag from the tycon table.
lowerTagToEnum :: Maybe Ast.AstIdent -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerTagToEnum tycon args = case args of
  [tagA] -> case tycon of
    Nothing -> throwL "tagToEnum needs a tycon annotation"
    Just ty -> do
      env <- askEnv
      entries <- case Map.lookup (tyconKey ty) (leTycons env) of
        Nothing -> throwL ("unknown tycon: " ++ tyconKey ty)
        Just es -> return es
      (tagTy, tagCode) <- lowerArg tagA
      intTag <- case tagTy of
        TInt32 -> return tagCode
        TInt64 -> return (tagCode ++ [IConv ConvI4])
        _ -> throwL "tagToEnum needs an integer tag"
      arms <- mapM (tagArm env) entries
      slot <- freshSlot TInt32
      endL <- freshLabel "tag$end"
      defL <- freshLabel "tag$default"
      let dispatch = intTag ++ [IStLoc slot]
            ++ concatMap (\(tag, lbl, _) ->
                [ILdLoc slot, ILdcI4 (fromInteger tag), IBeq lbl]) arms
            ++ [IBr defL]
      armCodes <- mapM (tagArmCode endL) arms
      return (TObject, dispatch ++ concat armCodes
        ++ [ILabel defL, ILdNull, IBr endL]
        ++ [ILabel endL, INop])
  _ -> throwL "primop arity mismatch: tagToEnum#"
  where
    -- | One arm: nullary constructor code for the tag.
    tagArm :: LEnv -> (Integer, String)
      -> Lower (Integer, Label, [CilInstr])
    tagArm env (tag, key) = do
      shape <- case Map.lookup key (leCons env) of
        Nothing -> throwL ("unknown constructor: " ++ key)
        Just s -> return s
      code <- case shape of
        ConFields tag2 []
          | tag2 == tag -> return
              [ ILdcI4 (fromInteger tag)
              , ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0
              , ILdNull, ILdNull, ILdNull, ILdNull
              , ILdNull, ILdNull, ILdNull, ILdNull
              , INewObj conDataCtor ]
        _ -> throwL ("tagToEnum needs nullary constructors: " ++ key)
      lbl <- freshLabel "tag$arm"
      return (tag, lbl, code)
    tagArmCode :: Label -> (Integer, Label, [CilInstr]) -> Lower [CilInstr]
    tagArmCode endL (_, lbl, code) =
      return ([ILabel lbl] ++ code ++ [IBr endL])

-- | Lower a same-module call: coerce arguments and emit @tail.@ for
-- tail-position scalar self-calls ('$clrDirect'); everything else is
-- a plain call (the general Fiber-stack path). Direct self-recursion
-- targets the depth-guarded worker with the threaded depth token;
-- every other call targets the wrapper, which forwards @depth 0@, so
-- lenient stubs (which replace the wrapper) satisfy all callers.
lowerLocalCall :: LEnv -> Ast.AstIdent -> [Ast.AstArg] -> Callee -> Lower (CilType, [CilInstr])
lowerLocalCall env fun args cal = do
  lowered <- mapM lowerArg args
  let wanteds = calParams cal
      selfCall = identKey fun == leSelfKey env && calDepth cal
      target = if selfCall then calWorker cal else calWrapper cal
      sigParams = if selfCall then wanteds ++ [TInt32] else wanteds
  if length lowered < length wanteds
    then lowerPap lowered
    else if length lowered > length wanteds
      then throwL ("arity mismatch calling: " ++ Ast.identName fun)
      else do
        coerced <- case zipWith coerceTo wanteds lowered of
          codes -> case sequence codes of
            Left err -> throwL err
            Right parts -> return (concat parts)
        depthCode <- if selfCall
          then if leHasDepth env
            then return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
            else return [ILdcI4 0]
          else return []
        let site = CallSite (leCode env) target False []
              (calRet cal) sigParams
            isSelfTail = leTail env
              && selfCall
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

-- | Lower a case split by its alternative type: 'PrimAlt' compares
-- integer tags down a 'Beq' chain, 'AlgAlt' switches on the 'ConData'
-- info-table tag and projects payload lanes into the arm binders,
-- 'MultiAlt' projects 'ValueTuple2' lanes positionally, and 'PolyAlt'
-- binds the scrutinee and continues. Every arm (including the
-- default) balances the stack before rejoining. A missing
-- 'DefaultAlt' falls back to a type-default null: exhaustive matches
-- never take it, and the producer guarantees exhaustiveness or a
-- default. The case binder names the scrutinee value (STG semantics),
-- so it is stored to a fresh local that arm bodies resolve through
-- 'varRef'.
lowerCase :: Ast.AstExpr -> Ast.AstBinder -> Ast.AstAltType
  -> [Ast.AstAlt] -> Lower (CilType, [CilInstr])
lowerCase scrut binder altType alts = case altType of
  Ast.PrimAlt _ -> lowerPrimCase scrut binder alts
  Ast.AlgAlt tycon -> lowerDataCase scrut binder tycon alts
  Ast.MultiAlt _ -> lowerMultiCase scrut binder alts
  Ast.PolyAlt -> lowerPolyCase scrut binder alts

-- | Lower a primitive tag-switch case: the scrutinee is evaluated
-- once to an integer tag and compared down a 'Beq' chain. A missing
-- default falls back to the type-default null (see 'lowerCase').
lowerPrimCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerPrimCase scrut binder alts = do
  env <- askEnv
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  slot <- freshSlot sty
  bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
  let bound = scode ++ [IStLoc slot, ILdLoc slot]
  isInt <- case sty of
    TInt32 -> return True
    TInt64 -> return True
    TObject -> return False
    TClass _ -> return False
    _ -> throwL "case scrutinee must have an integer tag"
  let objBind = not isInt
  let (litAlts, defAlts) = partitionAlts alts
  when (length defAlts > 1) (throwL ("duplicate default alternative in "
    ++ leSelfKey env ++ " case " ++ Ast.identName (Ast.binderIdent binder)
    ++ " alts=" ++ show (map altConName alts)))
  -- | An object scrutinee with exactly one default arm is a
  -- strictness bind (the shape real producers emit for state
  -- tokens): the binder is already bound above, so just continue.
  when (objBind && (not (null litAlts) || length defAlts /= 1))
    (throwL "case scrutinee must have an integer tag")
  litArms <- mapM (litArm sty) litAlts
  endL <- freshLabel "case$end"
  defL <- freshLabel "case$default"
  (defTy, defCode) <- case defAlts of
    (d : _) -> lowerAltBody d
    [] -> return (TObject, [ILdNull])
  armCodes <- mapM (lowerCheckedArm defTy endL) litArms
  let dispatch
        | objBind = []
        | otherwise = bound
            ++ concatMap (\(lbl, cmp, _) -> [IDup] ++ cmp ++ [IBeq lbl]) litArms
            ++ [IBr defL]
      suffix
        | objBind = defCode
        | otherwise = dispatch ++ concat armCodes
            ++ [ILabel defL, IPop] ++ defCode ++ [IBr endL]
            ++ [ILabel endL, INop]
  if objBind
    then return (defTy, scode ++ [IStLoc slot] ++ suffix)
    else return (defTy, suffix)

-- | Lower an algebraic case: switch on the 'ConData' tag and project
-- each arm's payload lanes into its binders. Missing defaults fall
-- back to the type-default null (see 'lowerCase').
lowerDataCase :: Ast.AstExpr -> Ast.AstBinder -> Ast.AstIdent
  -> [Ast.AstAlt] -> Lower (CilType, [CilInstr])
lowerDataCase scrut binder _tycon alts = do
  env <- askEnv
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  case sty of
    TObject -> return ()
    TClass _ -> return ()
    _ -> throwL "case scrutinee must be an object"
  slot <- freshSlot TObject
  bindVar (identKey (Ast.binderIdent binder)) (slot, TObject)
  objCode <- case coerceTo TObject (sty, scode) of
    Left err -> throwL err
    Right c -> return c
  let (dataAlts, defAlts) = partitionData alts
  when (length defAlts > 1) (throwL "duplicate default alternative")
  dataArms <- mapM (dataArm env) dataAlts
  endL <- freshLabel "data$end"
  defL <- freshLabel "data$default"
  rawArms <- mapM (lowerDataArmRaw slot) dataArms
  (caseTy, defCode) <- case defAlts of
    (d : _) -> lowerAltBody d
    [] -> do
      let inferred = unifyArmTypes [ty | (_, ty, _) <- rawArms]
      return (inferred, stubBody inferred)
  armCodes <- mapM (finishDataArm caseTy endL) rawArms
  let dispatch = objCode ++ [IStLoc slot]
        ++ concatMap (\(lbl, tag, _, _) ->
            [ ILdLoc slot, ILdFld conDataTagSite
            , ILdcI4 (fromInteger tag), IBeq lbl]) dataArms
        ++ [IBr defL]
  return (caseTy, dispatch ++ concat armCodes
    ++ [ILabel defL] ++ defCode ++ [IBr endL]
    ++ [ILabel endL, INop])
  where
    unifyArmTypes :: [CilType] -> CilType
    unifyArmTypes [] = TObject
    unifyArmTypes [t] = case t of
      TClass _ -> TObject
      other -> other
    unifyArmTypes (t : ts) =
      let u = unifyArmTypes ts
       in if t == u then t else TObject

-- | Split alternatives into @(data arms, default arms)@: literal arms
-- in an algebraic case are refused at arm resolution.
partitionData :: [Ast.AstAlt] -> ([Ast.AstAlt], [Ast.AstAlt])
partitionData = foldr step ([], [])
  where
    step :: Ast.AstAlt -> ([Ast.AstAlt], [Ast.AstAlt]) -> ([Ast.AstAlt], [Ast.AstAlt])
    step alt@(Ast.AstAlt con _ _) (datas, defs) = case con of
      Ast.DefaultAlt -> (datas, alt : defs)
      Ast.DataAlt _ -> (alt : datas, defs)
      Ast.LitAlt _ -> (alt : datas, defs)

-- | Resolve one data arm: branch label, constructor tag, per-binder
-- lane projections, and the alternative body.
dataArm :: LEnv -> Ast.AstAlt
  -> Lower (Label, Integer, [(FieldRefSite, Ast.AstBinder)], Ast.AstAlt)
dataArm env alt@(Ast.AstAlt con binders _) = case con of
  Ast.DataAlt conIdent -> do
    let key = conKey conIdent
    shape <- case Map.lookup key (leCons env) of
      Nothing -> throwL ("unknown constructor: " ++ key)
      Just s -> return s
    case shape of
      ConTuple _ ->
        throwL ("unsupported unboxed data alternative: " ++ key)
      ConFields tag reps
        | length binders /= length reps ->
            throwL ("constructor field count mismatch: " ++ key)
        | not (tag >= toInteger (minBound :: Int32)
            && tag <= toInteger (maxBound :: Int32)) ->
            throwL ("unsupported constructor payload shape: " ++ key)
        | otherwise -> do
            lanes <- case assignConLanes key reps of
              Left err -> throwL err
              Right ls -> return ls
            lbl <- freshLabel "data$arm"
            return (lbl, tag, zip (zipWith laneSite lanes reps) binders, alt)
  Ast.LitAlt _ -> throwL "unsupported case scrutinee"
  Ast.DefaultAlt -> throwL "unsupported case scrutinee"
  where
    laneSite :: ConLane -> Ast.AstRep -> FieldRefSite
    laneSite (LaneX i) _ = conDataXLanes !! i
    laneSite LaneD _ = conDataDLane
    laneSite (LaneR i) _ = conDataRLanes !! i

-- | Lower one data arm into @(label, bodyTy, prefixes ++ bodyCode)@
-- and then coerce to the unified case result type.
lowerDataArmRaw :: Word32
  -> (Label, Integer, [(FieldRefSite, Ast.AstBinder)], Ast.AstAlt)
  -> Lower (Label, CilType, [CilInstr])
lowerDataArmRaw slot (lbl, _tag, projs, alt) = do
  prefixes <- mapM project projs
  (ty, code) <- case alt of
    Ast.AstAlt _ _ body -> lowerExpr body
  return (lbl, ty, concat prefixes ++ code)
  where
    project :: (FieldRefSite, Ast.AstBinder) -> Lower [CilInstr]
    project (site, binder) = do
      rep <- case Ast.binderReps binder of
        [rep] -> return rep
        _ -> throwL ("case binder type mismatch: "
          ++ Ast.identName (Ast.binderIdent binder))
      want <- case repType rep of
        Left err -> throwL err
        Right ty -> return ty
      have <- case want of
        TInt64 -> return TInt64
        TInt32 -> return TInt32
        TFloat64 -> return TFloat64
        TObject -> return TObject
        TClass _ -> return TObject
        _ -> throwL ("case binder type mismatch: "
          ++ Ast.identName (Ast.binderIdent binder))
      got <- case coerceLane have (frFieldType site) of
        Left err -> throwL err
        Right c -> return c
      local <- freshSlot want
      bindVar (identKey (Ast.binderIdent binder)) (local, want)
      return ([ILdLoc slot, ILdFld site] ++ got ++ [IStLoc local])
    -- | The lane value rides the field type; coerce to the binder.
    coerceLane :: CilType -> CilType -> Either String [CilInstr]
    coerceLane TInt64 TInt64 = Right []
    coerceLane TInt32 TInt64 = Right [IConv ConvI4]
    coerceLane TFloat64 TFloat64 = Right []
    coerceLane TObject TObject = Right []
    coerceLane want have
      | want == have = Right []
      | otherwise = Left ("case binder type mismatch: lane holds "
          ++ show have ++ ", binder wants " ++ show want)

finishDataArm :: CilType -> Label -> (Label, CilType, [CilInstr]) -> Lower [CilInstr]
finishDataArm wantTy endL (lbl, ty, code) = do
  coerced <- case coerceTo wantTy (ty, code) of
    Left _ -> throwL "case arm type mismatch"
    Right c -> return c
  return ([ILabel lbl] ++ coerced ++ [IBr endL])

-- | Name an alternative constructor for diagnostics.
altConName :: Ast.AstAlt -> String
altConName (Ast.AstAlt con _ _) = case con of
  Ast.DefaultAlt -> "default"
  Ast.LitAlt _ -> "lit"
  Ast.DataAlt c -> "data:" ++ Ast.identName c

-- | Split alternatives into @(literal arms, default arms)@ for
-- primitive cases.
partitionAlts :: [Ast.AstAlt] -> ([Ast.AstAlt], [Ast.AstAlt])
partitionAlts = foldr step ([], [])
  where
    step :: Ast.AstAlt -> ([Ast.AstAlt], [Ast.AstAlt]) -> ([Ast.AstAlt], [Ast.AstAlt])
    step alt@(Ast.AstAlt con _ _) (lits, defs) = case con of
      Ast.DefaultAlt -> (lits, alt : defs)
      _ -> (alt : lits, defs)

-- | Extract the integer tag of a literal arm, emitting the width
-- the scrutinee needs. Word64-range literals wrap to two's
-- complement (the comparison is bitwise, so dispatch stays exact).
litArm :: CilType -> Ast.AstAlt -> Lower (Label, [CilInstr], Ast.AstAlt)
litArm sty alt@(Ast.AstAlt con _ _) = case con of
  Ast.LitAlt (Ast.NumberLiteral _ val) -> intTag val
  Ast.LitAlt (Ast.CharLiteral val) -> intTag val
  Ast.LitAlt _ -> throwL "unsupported case literal"
  Ast.DataAlt _ -> throwL "unsupported case scrutinee"
  Ast.DefaultAlt -> throwL "unsupported case scrutinee"
  where
    intTag :: String -> Lower (Label, [CilInstr], Ast.AstAlt)
    intTag val = case parseTag val of
      Just n -> do
        lbl <- freshLabel "case$arm"
        case sty of
          TInt32
            | n >= toInteger (minBound :: Int32)
            , n <= toInteger (maxBound :: Int32) ->
                return (lbl, [ILdcI4 (fromInteger n)], alt)
            | otherwise -> throwL ("case literal out of range: " ++ val)
          TInt64 -> return (lbl, [ILdcI8 (fromInteger n)], alt)
          _ -> throwL "case scrutinee must have an integer tag"
      Nothing -> throwL ("case literal out of range: " ++ val)
    -- | Parse a decimal literal, wrapping unsigned 64-bit values to
    -- two's complement.
    parseTag :: String -> Maybe Integer
    parseTag val = case parseDec val of
      Just n -> Just n
      Nothing -> case reads val of
        [(v, "")] | v >= 0 && v < 2 ^ (64 :: Int) ->
          Just (if v > toInteger (maxBound :: Int64) then v - 2 ^ (64 :: Int) else v)
        _ -> Nothing

-- | Lower one arm body.
lowerAltBody :: Ast.AstAlt -> Lower (CilType, [CilInstr])
lowerAltBody (Ast.AstAlt _ _ body) = lowerExpr body

-- | Lower one literal arm and check it against the case result type,
-- then emit @label, pop tag, body, br end@. The leading 'IPop'
-- discards the scrutinee copy, so every path joins balanced. The body
-- coerces to the case type.
lowerCheckedArm :: CilType -> Label -> (Label, [CilInstr], Ast.AstAlt) -> Lower [CilInstr]
lowerCheckedArm wantTy endL (lbl, _tag, alt) = do
  (ty, code) <- lowerAltBody alt
  coerced <- case coerceTo wantTy (ty, code) of
    Left _ -> throwL "case arm type mismatch"
    Right c -> return c
  return ([ILabel lbl, IPop] ++ coerced ++ [IBr endL])

-- | Lower an unboxed-tuple case: project the 'ValueTuple2' lanes
-- positionally into the arm binders. Missing defaults fall back to
-- the type-default null (see 'lowerCase'). Real GHC names the single
-- arm's unboxed constructor ('(#,#)', 'MkSolo#', '(##)'); that arm is
-- accepted when the constructor table confirms the shape.
lowerMultiCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerMultiCase scrut binder alts = do
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  case sty of
    TObject -> return ()
    TClass _ -> return ()
    _ -> throwL "case scrutinee must be an object"
  slot <- freshSlot TObject
  bindVar (identKey (Ast.binderIdent binder)) (slot, TObject)
  objCode <- case coerceTo TObject (sty, scode) of
    Left err -> throwL err
    Right c -> return c
  arm <- case alts of
    [single@(Ast.AstAlt Ast.DefaultAlt binders _)] -> return (single, binders)
    [single@(Ast.AstAlt (Ast.DataAlt con) binders _)] -> do
      -- Real GHC names the unboxed tuple constructor ('(#,#)',
      -- 'MkSolo#', '(##)') instead of a default: accept the arm when
      -- the constructor table confirms the unboxed shape and the
      -- binder count matches its arity.
      env <- askEnv
      case Map.lookup (conKey con) (leCons env) of
        Just (ConTuple n)
          | length binders == n -> return (single, binders)
        _ -> throwL "unsupported multi case"
    [_] -> throwL "unsupported multi case"
    _ -> throwL "unsupported multi case"
  when (length (snd arm) > 2)
    (throwL ("unsupported multi arity: "
      ++ show (length (snd arm))))
  endL <- freshLabel "multi$end"
  prefixes <- mapM (multiProject slot) (zip [1 ..] (snd arm))
  (defTy, defCode) <- lowerAltBody (fst arm)
  return (defTy, objCode ++ [IStLoc slot]
    ++ concat prefixes ++ defCode ++ [IBr endL]
    ++ [ILabel endL, INop])
  where
    multiProject :: Word32 -> (Int, Ast.AstBinder) -> Lower [CilInstr]
    multiProject slot (lane, laneBinder) = do
      let laneName = Ast.identName (Ast.binderIdent laneBinder)
      rep <- case Ast.binderReps laneBinder of
        [rep] -> return rep
        _ -> throwL ("case binder type mismatch: " ++ laneName)
      want <- case repType rep of
        Left err -> throwL err
        Right ty -> return ty
      let site = if lane == 1 then valueTuple2Item1 else valueTuple2Item2
      got <- case want of
        TInt64 -> return [IUnboxAny TInt64]
        TInt32 -> return [IUnboxAny TInt64, IConv ConvI4]
        TFloat64 -> return [IUnboxAny TFloat64]
        TObject -> return []
        TClass _ -> return []
        _ -> throwL ("case binder type mismatch: " ++ laneName)
      local <- freshSlot want
      bindVar (identKey (Ast.binderIdent laneBinder)) (local, want)
      return ([ILdLoc slot, ILdFld site] ++ got ++ [IStLoc local])

-- | Lower a polymorphic case: exactly one default arm binds the
-- scrutinee value and continues.
lowerPolyCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerPolyCase scrut binder alts = do
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  slot <- freshSlot sty
  bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
  case alts of
    [Ast.AstAlt Ast.DefaultAlt _ body] -> do
      (ty, code) <- lowerExpr body
      return (ty, scode ++ [IStLoc slot] ++ code)
    _ -> throwL "unsupported poly case"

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
          return ([INewObj thunkCtor, IDup]
            ++ boxed ++ [ICallVirt thunkPublish, ICallVirt thunkEvaluate, IStLoc slot])
      | otherwise -> do
          (vty, vcode) <- localEnv noTail (lowerExpr cbody)
          slot <- freshSlot vty
          bindVar key (slot, vty)
          return (vcode ++ [IStLoc slot])
    Ast.AstConRhs _ con cargs _ -> do
      env <- askEnv
      lowered <- mapM lowerArg cargs
      (cty, ccode) <- case Map.lookup (conKey con) (leCons env) of
        Just shape -> case lowerConShape (conKey con) shape lowered of
          Left err -> throwL err
          Right val -> return val
        Nothing -> case conObj False lowered of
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
-- method, or a depth-guarded worker plus a depth-0 wrapper. Method
-- names are the sanitized emission names from the plan.
lowerBinding :: CilTypeRef -> Map.Map String Callee
  -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
  -> Bool -> BindingPlan -> Either String [CilMethod]
lowerBinding codeRef table conMap tyconMap lenient plan = case bpBind plan of
  Ast.AstBind _ (Ast.AstConRhs _ con cargs _) -> do
    let env = mkEnv Map.empty False
    (lowered, _) <- execLower env (mapM lowerArg cargs)
    (cty, ccode) <- case Map.lookup (conKey con) conMap of
      Just shape -> lowerConShape (conKey con) shape lowered
      Nothing -> conObj False lowered
    finalCode <- finishBody TObject (cty, ccode)
    -- All lowered methods are static: call sites carry @hasThis =
    -- False@ and argument 0 is the first parameter (no @this@).
    Right [CilMethod (bpEmit plan) TObject [] True True False
      True [] Nothing (finalCode ++ [IRet])]
  Ast.AstBind _ (Ast.AstClosure _ _ _ _ cbody _ _) -> do
    let params = bpParams plan
        ptypes = paramSlots params
    if bpDepth plan
      then lowerWorker codeRef table conMap tyconMap lenient plan
        params ptypes cbody
      else do
        let env = mkEnv ptypes False
        (body, locals) <- execLower env (lowerExpr cbody)
        finalCode <- finishBody (bpRet plan) body
        Right [CilMethod (bpEmit plan) (bpRet plan) params True True False
          True locals Nothing (finalCode ++ [IRet])]
  where
    mkEnv :: Map.Map String (Word32, CilType) -> Bool -> LEnv
    mkEnv ptypes hasDepth = LEnv codeRef table (planKey plan) hasDepth 0
      ptypes True False conMap tyconMap lenient

-- | Lower a depth-guarded worker plus its depth-0 wrapper. The guard
-- throws 'BounceException' at the budget; tail self-calls in the
-- body carry @tail.@ (see 'lowerLocalCall').
lowerWorker :: CilTypeRef -> Map.Map String Callee
  -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
  -> Bool -> BindingPlan
  -> [(String, CilType)] -> Map.Map String (Word32, CilType)
  -> Ast.AstExpr -> Either String [CilMethod]
lowerWorker codeRef table conMap tyconMap lenient plan params ptypes body = do
  let depthIdx = fromIntegral (length params) :: Word32
      workerParams = params ++ [("depth", TInt32)]
      env = LEnv codeRef table (planKey plan) True depthIdx ptypes
        True (bpDirect plan) conMap tyconMap lenient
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
      worker = CilMethod (bpEmitWorker plan) (bpRet plan) workerParams
        True True False True locals Nothing (guard ++ finalCode ++ [IRet])
      callSite = CallSite codeRef (bpEmitWorker plan) False []
        (bpRet plan) (map snd workerParams)
      forward = concatMap (\(idx, _) -> [ILdArg idx])
        (zip [0 ..] params) ++ [ILdcI4 0, ICall callSite]
  wrapCode <- finishBody (bpRet plan) (bpRet plan, forward)
  let wrapper = CilMethod (bpEmit plan) (bpRet plan) params True True False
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

