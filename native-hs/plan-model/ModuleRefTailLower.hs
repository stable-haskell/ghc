-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Closed REF/VOID tail-body extension (GOAL29 lane D, decision d91136a):
-- lower capture-free top-level closures with VOID-only formals and direct,
-- exactly saturated global tail applications into 'FinishedMethod' values.
--
-- The carried shapes reuse the existing carrier only (@Fiber@ @r@/@next@
-- banks, @Pap.ofFunction@, @CONTINUE@): no new RTS ABI, no new carrier,
-- no new op, no Java change. Per lowered closure the emission is:
--
-- * R1 (owned jump): the tail callee is an owned global declared
--   @FUNCTION@ whose AST formals are all erased @VOID@, applied to
--   exactly its formal arity in @void#@ arguments: @setNext@ of the
--   callee info plus the @CONTINUE@ epilogue, with no bank writes.
-- * R2 (owned Pap operand): as R1, plus every value-position argument
--   that names an owned positive-arity @FUNCTION@ is banked through the
--   existing validated @Pap.ofFunction@ window into the next free @r@
--   slot. The banked function value is source-proven lifted (an owned
--   @FUNCTION@ closure), so it satisfies the lifted formal; a @Pap@
--   operand additionally needs a @FUNCTION@ caller: a @THUNK@ caller
--   method carries no same-method @FUNCTION@ info, so the existing
--   @Pap@ validator could never admit it.
-- * R3 (proven lifted static operand): as R1\/R2, plus every
--   value-position argument that resolves to a statics-table slot whose
--   authoritative static kind is a lifted-compatible evaluated value
--   (@RefCafCell@, @RefEvaluatedClosure@, @RefConValue@: CAF-cell and
--   evaluated-closure\/constructor values the carrier already fixes as
--   lifted references) is banked as a plain reference from that slot.
--   Raw address bytes (@RefAddressBytes@) are NEVER banked at a lifted
--   position: an @Addr#@ carrier is unlifted and must not masquerade as
--   a lifted reference, so the old @blobTop@-at-@combineTop@ shape stays
--   refused (negative regression, never a positive).
--
-- Everything else refuses loudly with 'Left' (the coordinator maps
-- scope declines to @UnsupportedShape@ and join contradictions to
-- @InvalidDocument@; this helper never confuses the two):
-- unsupported captures, non-@VOID@ formals, unknown representations,
-- non-application bodies (case\/heap\/let\/op\/con\/lit\/tick: incoming
-- @takeR@, heap and case lowering and new CAF semantics are EXCLUDED),
-- recursive or multi-binding groups, string and constructor items,
-- partial or oversaturated applications, non-owned or unproven callees,
-- imported function callees\/operands, unproven operands,
-- address-bytes or otherwise non-lifted static kinds at lifted value
-- positions, static slots without a proven kind, and any placement
-- disagreement (missing\/duplicate declarations, kind\/arity\/label
-- mismatches).
--
-- OWED, explicitly not claimed (GOAL29-D follow-up, Root\/shared lane):
-- direct-import arity\/reps metadata and import-bank windows live in the
-- shared Scaffold\/Produce tables (Muse owns those joins), so imported
-- callees and imported operands stay refused here and 'rcImports' stays
-- identity-only. Generic closed root\/runMainIO\/IO tails (string-CAF,
-- address-unpack, constructor-static dependencies) need
-- coordinator-supplied authoritative import tables plus validated
-- CAF\/address\/constructor static kinds; this helper claims neither
-- complete generic REF\/VOID nor actual Hello beyond the recorded
-- wrappers it re-derives.
--
-- Nothing is read from scalar @PlanModel@ plans: physical arity and
-- representations come from the validated AST (caller formals, callee
-- formal binders, @void#@ erasure), method labels\/Infos from the
-- authoritative placement declarations, and imports\/statics positions
-- plus static-value kinds from the caller-supplied tables. Hashes arrive
-- as parameters and are never computed here. The assembly join
-- ('checkRefTailJoin') re-derives the method from the same validated
-- source and context and demands exact equality, so a body lowered
-- against one layout can never join an assembly bound to another, and a
-- caller-supplied finished method can never slip in uncompared.
module ModuleRefTailLower
  ( RefStaticKind (..)
  , RefInfoDecl (..)
  , RefContext (..)
  , validateRefContext
  , lowerRefTailMethod
  , checkRefTailJoin
  , refOwner
  , refDescriptor
  , refMaxLocals
  , refEntryLabel
  , voidPrimIdentity
  ) where

import Control.Monad (unless, when)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstLitArg, AstVar)
  , AstBind (AstBind)
  , AstBinder (AstBinder)
  , AstDoc
  , AstExpr (AstApp)
  , AstExternal (AstExternal)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity)
  , astExternals
  , astItems
  , astModule
  , astUnit
  , binderExported
  , binderIdent
  , binderReps
  , identName
  , repSpelling
  )

-- | The erased external: @void#@ has no physical value and is admitted
-- in neither table.
voidPrimIdentity :: AstIdent
voidPrimIdentity =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

-- | The same identity in link-metadata form, for table membership gates.
voidStaticIdentity :: LM.Identity
voidStaticIdentity =
  LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- | The exact binder shape of one erased @VOID@ formal: a local
-- @void@ binding of ordinal 0 carrying no representations. The fixed
-- name and ordinal are representation-only: any deviation refuses at
-- 'checkVoidFormal'; no canonical-producer behavior beyond the
-- validated AST shape is asserted here.
voidFormalIdent :: AstIdent
voidFormalIdent =
  AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

-- | Instance @(Fiber)I@ ABI shared by every lowered tail method: the
-- existing finished-method contract, unchanged.
refDescriptor :: String
refDescriptor = "(Lghcjvm/rts/Fiber;)I"

-- | Receiver plus fiber: the only two physical locals the tail shapes read.
refMaxLocals :: Int
refMaxLocals = 2

-- | Single entry label every lowered method starts from.
refEntryLabel :: String
refEntryLabel = "e"

-- | Runtime fiber class touched by the bank and dispatch triples.
fiberClass :: String
fiberClass = "ghcjvm.rts.Fiber"

-- | Exact @Pap.ofFunction@ triple the current Codegen emits for a
-- function-value bank write.
papClass :: String
papClass = "ghcjvm.rts.Pap"

papMethod :: String
papMethod = "ofFunction"

papDescriptor :: String
papDescriptor = "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"

-- | Authoritative static-value kinds from the static-kind context. Only
-- the three lifted-compatible established values admit a plain
-- reference bank at a lifted formal ('RefCafCell', 'RefEvaluatedClosure',
-- 'RefConValue'); 'RefAddressBytes' names raw @Addr#@ bytes, which are
-- unlifted and never masquerade as lifted; 'RefOtherStatic' names any
-- other reported kind so the refusal can quote it. An absent entry
-- means the slot has no proven kind.
data RefStaticKind
  = RefAddressBytes
  | RefCafCell
  | RefEvaluatedClosure
  | RefConValue
  | RefOtherStatic String
  deriving (Eq, Show)

-- | Canonical spelling of one authoritative static kind, for
-- diagnostics only.
refStaticKindSpelling :: RefStaticKind -> String
refStaticKindSpelling RefAddressBytes = "address-bytes"
refStaticKindSpelling RefCafCell = "caf-cell"
refStaticKindSpelling RefEvaluatedClosure = "evaluated-closure"
refStaticKindSpelling RefConValue = "con-value"
refStaticKindSpelling (RefOtherStatic kind) = kind

-- | One authoritative placement\/Info declaration, request-derived: the
-- full seven-field binding identity, the declared info kind, the formal
-- arity (@VOID@ formals count, exactly as the existing scaffold pins),
-- the infos-table index and the method label. The lowering agrees every
-- one of these against the validated AST before minting a method.
data RefInfoDecl = RefInfoDecl
  { ridIdentity :: LM.Identity
  , ridKind :: InfoKind
  , ridArity :: Int
  , ridInfoIndex :: Int
  , ridLabel :: String
  } deriving (Eq, Show)

-- | The authoritative lowering context: the imports table (validated,
-- never loaded by this lane), the statics table (positions resolve by
-- full-identity equality), the static-kind map, and the
-- placement\/Info declarations. The coordinator derives all four from
-- the actual validated produced request, source AST and resolved
-- authoritative context; this helper only resolves through them.
data RefContext = RefContext
  { rcImports :: [LM.Identity]
  , rcStatics :: [LM.Identity]
  , rcStaticKinds :: [(LM.Identity, RefStaticKind)]
  , rcDecls :: [RefInfoDecl]
  } deriving (Eq, Show)

-- | One callee formal position: erased @VOID@ or a physical value.
data FormalClass = Erased | ValueRef
  deriving (Eq, Show)

-- | One value-operand bank: a fresh @Pap@ of an owned info, or a plain
-- reference loaded from a proven statics slot.
data OperandBank = PapBank Int | StaticBank Int
  deriving (Eq, Show)

-- | Method labels are @b@ plus a canonical block label, mirroring the
-- mechanical writer rule the finished-method carrier pins.
isRefLabelChar :: Char -> Bool
isRefLabelChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$'

isRefLabel :: String -> Bool
isRefLabel ('b' : digits) = not (null digits) && all isRefLabelChar digits
isRefLabel _ = False

-- | The enclosing owner derived from the owning document:
-- @hs/\<unit\>/\<module slash\>@. Dots in the module name become
-- slashes; anything else outside the carrier owner shape refuses.
refOwner :: AstDoc -> Either String String
refOwner doc =
  let owner = "hs/" ++ astUnit doc ++ "/" ++ slashModule (astModule doc)
  in if take 3 owner == "hs/" && '.' `notElem` owner && length owner > 3
    then Right owner
    else Left "ref tail owner is not hs/<unit>/<module slash>"
  where
    slashModule = map (\c -> if c == '.' then '/' else c)

-- | Validate the whole context before any lowering: tables carry no
-- duplicates and never the erased @void#@, every imports entry names a
-- document external, every declaration carries a well-formed label and
-- non-negative index\/arity, and static kinds name no identity twice.
validateRefContext :: AstDoc -> RefContext -> Either String ()
validateRefContext doc ctx = do
  checkTableUnique "imports" (rcImports ctx)
  checkTableUnique "statics" (rcStatics ctx)
  when (voidStaticIdentity `elem` rcImports ctx)
    (Left "ref tables carry the erased void# in imports")
  when (voidStaticIdentity `elem` rcStatics ctx)
    (Left "ref tables carry the erased void# in statics")
  mapM_ (checkKnownExternal doc) (rcImports ctx)
  mapM_ checkDecl (rcDecls ctx)
  unless (nub (map (LM.identityKey . ridIdentity) (rcDecls ctx))
    == map (LM.identityKey . ridIdentity) (rcDecls ctx))
    (Left "ref tail placement declares an identity more than once")
  unless (nub (map (LM.identityKey . fst) (rcStaticKinds ctx))
    == map (LM.identityKey . fst) (rcStaticKinds ctx))
    (Left "ref tail static kinds duplicate an identity")

-- | A scaffold table must not contain the same identity twice.
checkTableUnique :: String -> [LM.Identity] -> Either String ()
checkTableUnique what table =
  unless (nub (map LM.identityKey table) == map LM.identityKey table)
    (Left ("ref tables duplicate an identity in " ++ what))

-- | Every imports entry must name an external the validated document
-- actually declares.
checkKnownExternal :: AstDoc -> LM.Identity -> Either String ()
checkKnownExternal doc ident =
  unless (ident `elem` [e | AstExternal e _ _ _ _ _ <- astExternals doc])
    (Left ("ref tables name an imports identity outside the document externals: "
      ++ LM.prettyIdentity ident))

-- | One declaration carries a well-formed label and non-negative
-- index and arity.
checkDecl :: RefInfoDecl -> Either String ()
checkDecl decl = do
  unless (isRefLabel (ridLabel decl))
    (Left ("ref tail placement label is not b<label>: " ++ ridLabel decl))
  unless (ridInfoIndex decl >= 0)
    (Left ("ref tail info index is negative: " ++ show (ridInfoIndex decl)))
  unless (ridArity decl >= 0)
    (Left ("ref tail declared arity is negative: " ++ show (ridArity decl)))

-- | Look one declaration up by full-identity equality.
lookupDecl :: RefContext -> LM.Identity -> Maybe RefInfoDecl
lookupDecl ctx ident =
  case [d | d <- rcDecls ctx, ridIdentity d == ident] of
    [d] -> Just d
    _ -> Nothing

-- | Convert a document identity to its link-metadata key. Only
-- top-level values convert; anything else refuses so a mis-keyed table
-- can never silently resolve.
toStatic :: AstIdent -> Either String LM.Identity
toStatic ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
    Right (LM.Identity "binding" unit modul name "v" Nothing Nothing)
  _ -> Left "ref tail identity is not a top-level value"

-- | Top-level binder gate: an exported-present lifted binding with a
-- non-empty name in a non-empty module of this document.
checkTopBinder :: AstDoc -> AstBinder -> Either String LM.Identity
checkTopBinder doc binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing
    | unit == astUnit doc
    , not (null modul)
    , not (null name)
    , binderReps binder == [AstRep "lifted"]
    , binderExported binder /= Nothing -> toStatic (binderIdent binder)
  _ -> Left "ref tail binder is not an exported-present lifted top-level value"

-- | An owned global of this document: a top-level @v@-namespace binding
-- identity with no ord\/parent in exactly this unit and module. Local
-- targets (missing unit\/module, ordinals, parents), foreign units or
-- modules, other namespaces and constructor identities all fail here.
isOwnGlobal :: AstDoc -> AstIdent -> Bool
isOwnGlobal doc ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
    unit == astUnit doc && modul == astModule doc && not (null name)
  _ -> False

-- | The document externals declared as function values.
importedFunctions :: AstDoc -> [AstIdent]
importedFunctions doc =
  [ident | AstExternal ident _ lf _ _ _ <- astExternals doc, lf == "function"]

-- | Every caller formal is exactly the erased @VOID@ shape. A @VOID@
-- formal passes no physical word, so it never admits a bank slot.
checkVoidFormal :: AstBinder -> Either String ()
checkVoidFormal (AstBinder ident reps exported) =
  unless (ident == voidFormalIdent && reps == [] && exported == Nothing)
    (Left "ref tail closure formals are not VOID-only")

-- | Gate the tail callee: never the erased @void#@, never an imported
-- function, always a proven owned global with a single closure in the
-- validated document and a @FUNCTION@ declaration whose arity agrees
-- with both the AST formals and the application spine. Returns the
-- infos-table index and the per-position formal classes.
checkCallee :: RefContext -> AstDoc -> AstIdent -> Int -> Either String (Int, [FormalClass])
checkCallee ctx doc callee nargs = do
  when (callee == voidPrimIdentity)
    (Left "ref tail callee is the erased void#")
  case callee of
    AstIdent _ Nothing _ _ _ _ _ -> Left "ref tail callee is a local value"
    _ -> Right ()
  unless (isOwnGlobal doc callee)
    (if callee `elem` importedFunctions doc
      then Left "ref tail callee is an imported function value"
      else Left "ref tail callee is not a proven owned global")
  calleeRhs <- case
    [rhs | AstBindGroup False [AstBind binder rhs] <- astItems doc
         , binderIdent binder == callee] of
    [rhs] -> Right rhs
    [] -> Left "ref tail callee has no proven closure in the validated document"
    _ -> Left "ref tail callee is declared more than once in the document"
  calleeKey <- toStatic callee
  decl <- case lookupDecl ctx calleeKey of
    Just found -> Right found
    Nothing -> Left ("ref tail callee has no declared info: " ++ LM.prettyIdentity calleeKey)
  unless (ridKind decl == Function)
    (Left "ref tail callee kind is not FUNCTION")
  calleeFormals <- case calleeRhs of
    AstClosure _ _ _ formals _ _ _ -> Right formals
    AstConRhs _ _ _ _ -> Left "ref tail callee is not a function closure"
  formalClasses <- mapM classifyCalleeFormal calleeFormals
  unless (ridArity decl == length calleeFormals)
    (Left ("ref tail callee declaration disagrees with AST arity: "
      ++ show (ridArity decl) ++ " declared but " ++ show (length calleeFormals) ++ " formal(s)"))
  unless (ridArity decl >= 1)
    (Left "ref tail callee arity is not positive")
  when (nargs < ridArity decl)
    (Left ("ref tail application is partial: " ++ show nargs
      ++ " argument(s) for arity " ++ show (ridArity decl)))
  when (nargs > ridArity decl)
    (Left ("ref tail application is oversaturated: " ++ show nargs
      ++ " argument(s) for arity " ++ show (ridArity decl)))
  Right (ridInfoIndex decl, formalClasses)

-- | Classify one callee formal binder: the exact erased @VOID@ shape is
-- erased, a @lifted@ binder is a physical value position, and anything
-- else is an unknown representation for this slice.
classifyCalleeFormal :: AstBinder -> Either String FormalClass
classifyCalleeFormal (AstBinder ident reps _) = case map repSpelling reps of
  [] | ident == voidFormalIdent -> Right Erased
  ["lifted"] -> Right ValueRef
  spellings -> Left ("ref tail callee formal rep is unknown: " ++ show spellings)

-- | Gate one argument against its callee formal position: erased
-- positions take exactly @void#@, value positions take a proven lifted
-- value (a @Pap@ of an owned positive-arity @FUNCTION@, or a statics
-- slot with a lifted-compatible kind). The formal's expected rep
-- travels with the operand into 'valueOperand'\/'staticOperand', which
-- resolve the operand's real source kind before banking. Literals, the
-- erased @void#@ at a value position, imported function values,
-- unproven slots and non-lifted static kinds all refuse.
checkOperand :: RefContext -> AstDoc -> InfoKind -> FormalClass -> AstArg -> Either String (Maybe OperandBank)
checkOperand ctx doc callerKind cls arg = case (cls, arg) of
  (Erased, AstVar ident)
    | ident == voidPrimIdentity -> Right Nothing
  (Erased, _) -> Left "ref tail void position carries a value"
  (ValueRef, AstLitArg _) -> Left "ref tail operand is not a value variable"
  (ValueRef, AstVar ident)
    | ident == voidPrimIdentity -> Left "ref tail value position carries the erased void#"
    | otherwise -> case ident of
        AstIdent _ Nothing _ _ _ _ _ -> Left "ref tail operand is a local value"
        _ -> Just <$> valueOperand ctx doc callerKind cls ident

-- | Resolve one value-position variable against its formal: an owned
-- positive-arity @FUNCTION@ is a source-proven lifted function value
-- and banks a fresh @Pap@ (which additionally needs a @FUNCTION@
-- caller so the existing @Pap@ validator can admit it); anything else
-- must materialize through a proven statics slot whose authoritative
-- kind is compared against the lifted formal in 'staticOperand'.
valueOperand :: RefContext -> AstDoc -> InfoKind -> FormalClass -> AstIdent -> Either String OperandBank
valueOperand ctx doc callerKind formal ident
  | isOwnGlobal doc ident = case lookupDecl ctx =<< toStaticEither ident of
      Just decl | ridKind decl == Function && ridArity decl >= 1 -> do
        unless (formal == ValueRef)
          (Left "ref tail function operand is not at a lifted position")
        unless (callerKind == Function)
          (Left "ref tail Pap operand needs a FUNCTION caller")
        Right (PapBank (ridInfoIndex decl))
      Just decl | ridKind decl == Function ->
        Left "ref tail operand FUNCTION arity is not positive"
      _ -> staticOperand ctx doc formal ident
  | ident `elem` importedFunctions doc =
      Left "ref tail operand is an imported function value"
  | otherwise = staticOperand ctx doc formal ident
  where
    toStaticEither ident_ = case toStatic ident_ of
      Right key -> Just key
      Left _ -> Nothing

-- | Resolve one operand through the statics table against its formal:
-- the slot must exist exactly once and, at a lifted formal, carry a
-- lifted-compatible evaluated-value kind. Raw address bytes never bank
-- at a lifted position (the @Addr#@ carrier is unlifted and must not
-- masquerade as lifted); imports members without such a slot, and
-- every other unknown identity, refuse as unproven.
staticOperand :: RefContext -> AstDoc -> FormalClass -> AstIdent -> Either String OperandBank
staticOperand ctx _ formal ident = case
  [n | (n, slot) <- zip [0 :: Int ..] (rcStatics ctx), slot == staticKey] of
  [n] -> case lookup staticKey (rcStaticKinds ctx) of
    Just kind
      | formal == ValueRef
      , kind == RefCafCell || kind == RefEvaluatedClosure || kind == RefConValue ->
          Right (StaticBank n)
    Just RefAddressBytes ->
      Left ("ref tail static kind is not a lifted value kind: "
        ++ refStaticKindSpelling RefAddressBytes)
    Just (RefOtherStatic kind) ->
      Left ("ref tail static kind is not an admitted value kind: " ++ kind)
    _ -> Left ("ref tail operand has no proven static kind: " ++ LM.prettyIdentity staticKey)
  [] -> if staticKey `elem` rcImports ctx
    then Left "ref tail operand is an imported value without a proven static slot"
    else Left ("ref tail operand has no proven static slot: " ++ LM.prettyIdentity staticKey)
  _ -> Left ("ref tail statics table duplicates " ++ LM.prettyIdentity staticKey)
  where
    staticKey = case toStatic ident of
      Right key -> key
      -- Non-top-level operand identities never key a statics slot:
      -- report them as unproven rather than crashing the lookup.
      Left _ -> LM.Identity "" "" "" "" "" Nothing Nothing

-- | Read one generated info record: @aload 0@, the module @infos@
-- array, the info index and @aaload@.
infoLoad :: String -> Int -> [FinishedOp]
infoLoad owner i =
  [ FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt i
  , FArrayLoad
  ]

-- | Bank one reference value into fiber slot @r@: @aload 1@, the fiber
-- @r@ field, the bank index, the value sequence and @aastore@.
bankWriteR :: Int -> [FinishedOp] -> [FinishedOp]
bankWriteR r valseq =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt r
  ] ++ valseq ++ [FArrayStore]

-- | Point the fiber at the next info: @aload 1@, the info sequence and
-- the fiber @next@ field write.
setNext :: String -> Int -> [FinishedOp]
setNext owner infoseq =
  [FLoadRef 1] ++ infoLoad owner infoseq ++ [FPutField fiberClass "next" "Lghcjvm/rts/Info;"]

-- | Tail epilogue returning @Abi.CONTINUE@ (0) as an int.
epilogue :: [FinishedOp]
epilogue = [FLdcInt 0, FIReturn]

-- | Emit one operand bank at slot @r@ against the module owner.
emitBank :: String -> Int -> Maybe OperandBank -> [FinishedOp]
emitBank _ _ Nothing = []
emitBank owner r (Just (PapBank info)) =
  bankWriteR r (infoLoad owner info ++ [FInvokeStatic papClass papMethod papDescriptor])
emitBank owner r (Just (StaticBank slot)) =
  bankWriteR r (loadStaticWith owner slot)

-- | Read one scaffold-owned static value: @aload 0@, the module
-- @statics@ field, the table index and @aaload@. The window shape is
-- fixed; the owner threads through so every window names the actual
-- owning module.
loadStaticWith :: String -> Int -> [FinishedOp]
loadStaticWith owner s =
  [ FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt s
  , FArrayLoad
  ]

-- | Mint one finished tail method: the entry label, the given code, one
-- info record and the shared executable identity. @VOID@ formals count
-- toward the formal arity but pass no physical word.
mkRefMethod :: String -> String -> String -> RefInfoDecl -> LM.Identity -> [FinishedOp] -> Either String FinishedMethod
mkRefMethod docHash srcHash owner caller ident code =
  Right (FinishedMethod ident
    owner (ridLabel caller) refDescriptor docHash srcHash refMaxLocals
    [MethodInfo (ridInfoIndex caller) (ridKind caller) refEntryLabel (ridArity caller) 0 0 0 0 False]
    (FLabel refEntryLabel : code))

-- | Emit the method code: per-slot operand banks in argument order,
-- then the @setNext@ dispatch and the @CONTINUE@ epilogue. The window
-- shapes stay syntactically identical to the existing validated tail
-- emission; only the owner threads through.
lowerCode :: String -> Int -> [Maybe OperandBank] -> [FinishedOp]
lowerCode owner calleeIndex banks =
  concat (zipWith (emitBank owner) [0 :: Int ..] banks)
    ++ setNext owner calleeIndex
    ++ epilogue

-- | Assembly re-derivation preview: re-lower the bound item from the
-- same validated source and context and demand exact method equality.
-- This is self-consistency only, never authoritative validation: the
-- authoritative validation-from-request happens at the coordinator's
-- shared join (not here). A caller-supplied method that disagrees in
-- any byte refuses here, so the coordinator join can tell a scope
-- decline (the lowering refusals) from a self-contradictory supply
-- (this mismatch, @InvalidDocument@-class).
checkRefTailJoin :: RefContext -> String -> String -> AstDoc -> AstItem -> FinishedMethod -> Either String ()
checkRefTailJoin ctx docHash srcHash doc item supplied = do
  fresh <- lowerRefTailMethod ctx docHash srcHash doc item
  unless (fresh == supplied)
    (Left "ref tail supplied method disagrees with the re-derived method")

-- | Lower one document item to its tail-call method, threading the
-- derived owner into every table window, so banks and the @setNext@
-- dispatch always name the actual owning module. Strings,
-- constructor statics, recursive groups and multi-binding groups
-- refuse: they have no tail-call method.
lowerRefTailMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerRefTailMethod ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  owner <- refOwner doc
  case item of
    AstBindGroup True _ -> Left "ref tail group is recursive"
    AstBindGroup False [AstBind binder rhs] ->
      lowerBind ctx docHash srcHash doc owner binder rhs
    AstBindGroup False _ -> Left "ref tail group is not a single binding"
    AstString binder _ ->
      Left ("ref tail string binding has no tail-call method: " ++ identName (binderIdent binder))

-- | Lower one selected binding after the top-level gate.
lowerBind :: RefContext -> String -> String -> AstDoc -> String -> AstBinder -> AstRhs -> Either String FinishedMethod
lowerBind ctx docHash srcHash doc owner binder rhs = do
  ident <- checkTopBinder doc binder
  (update, free, args, body, reps, deadEnd) <- case rhs of
    AstClosure u _ f as b r d -> Right (u, f, as, b, r, d)
    AstConRhs _ _ _ _ -> Left "ref tail constructor static has no tail-call method"
  caller <- case lookupDecl ctx ident of
    Just decl -> Right decl
    Nothing -> Left ("ref tail caller has no declared info: " ++ LM.prettyIdentity ident)
  -- NOTE: the constructor-static item gate above fires before any
  -- declaration lookup, so a selected constructor static always names
  -- itself rather than a missing declaration.
  callerKind <- case (update, args) of
    ("reentrant", _ : _) -> Right Function
    ("updatable", []) -> Right Thunk
    _ -> Left "ref tail closure is not an admitted caller shape"
  unless (ridKind caller == callerKind)
    (Left "ref tail caller kind disagrees with closure update")
  unless (ridArity caller == length args)
    (Left ("ref tail caller declaration disagrees with AST arity: "
      ++ show (ridArity caller) ++ " declared but " ++ show (length args) ++ " formal(s)"))
  unless (null free)
    (Left ("ref tail closure captures " ++ show (length free) ++ " free variable(s)"))
  -- Inputs gate before outputs: unknown formal representations refuse
  -- before the result-representation contract is even consulted.
  mapM_ checkVoidFormal args
  unless (reps == Just [AstRep "lifted"])
    (Left "ref tail closure result rep is not lifted")
  unless (deadEnd == Nothing)
    (Left "ref tail closure has a dead end")
  (callee, operands) <- case body of
    AstApp fun operands_ -> Right (fun, operands_)
    _ -> Left "ref tail body is not a direct application"
  (calleeIndex, formalClasses) <- checkCallee ctx doc callee (length operands)
  banks <- mapM (uncurry (checkOperand ctx doc callerKind)) (zip formalClasses operands)
  mkRefMethod docHash srcHash owner caller ident (lowerCode owner calleeIndex banks)
