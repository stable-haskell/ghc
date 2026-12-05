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
-- Imported direct calls ride a validated import declaration (identity,
-- arity, argument and result representations) plus an imports-table
-- position, both coordinator-derived and resolved through
-- 'rcImportDecls'\/'rcImportInfos':
--
-- * R4 (imported jump): the tail callee is an imported @FUNCTION@
--   with a validated decl whose declared arity equals both the
--   argument-representation count and the application spine; formals
--   derive from the declared argument reps ('formalOfRep': @lifted@
--   is a value, @addr@ a raw address word, @void@ erased). The
--   dispatch reads the imports-table position through the @imports@
--   window ('importLoad' plus the @next@ write): @infos@ indices
--   admit only placed methods, so an import position into @infos@
--   could never join. Result representations are informational for
--   admission in this slice: they travel on the decl rows but never
--   gate lowering.
-- * Addr operand: an @addr@ formal takes exactly a statics slot whose
--   authoritative kind is raw address bytes ('RefAddressBytes'), banked
--   as a plain reference. A lifted-compatible value at an @addr@
--   formal, or address bytes at a @lifted@ formal, refuse.
-- * Thunk value: a 0-arity imported @THUNK@ at a @lifted@ formal falls
--   through to its proven statics slot (the coordinator derives
--   @CafCell@ for arity-0 import rows); the slot kind gate decides.
--   A uniquely source-proven lifted external function instead requires an
--   exact RefClosureValue static slot; callable Info rows never prove a value.
--
-- Everything else refuses loudly with 'Left' (the coordinator maps
-- scope declines to @UnsupportedShape@ and join contradictions to
-- @InvalidDocument@; this helper never confuses the two):
-- unsupported captures, non-@VOID@ caller formals, unknown
-- representations, non-application bodies (case\/heap\/let\/op\/con\/lit\/tick:
-- incoming @takeR@, heap and case lowering and new CAF semantics are
-- EXCLUDED), recursive or multi-binding groups, string and constructor
-- items, partial or oversaturated applications (owned or imported, same
-- messages), non-owned or unproven callees, imports without a validated
-- decl or imports-table position, unknown import argument reps,
-- unproven imported function values, unproven operands,
-- address-bytes or otherwise non-lifted static kinds at lifted value
-- positions, non-address static kinds at address positions, literals or
-- the erased @void#@ at address positions, local values at any operand
-- position, static slots without a proven kind, and any placement
-- disagreement (missing\/duplicate declarations, kind\/arity\/label
-- mismatches, import decls or infos outside the imports table, infos
-- rows without a decl, import infos disagreeing with their
-- imports-table position).
--
-- OWED, explicitly not claimed (GOAL29-D follow-up, Root\/shared lane):
-- import-bank windows live in the shared Scaffold\/Produce tables (Muse
-- owns those joins); this helper only resolves the coordinator-derived
-- import decl and infos rows through its own context. Generic closed
-- root\/runMainIO\/IO tails (string-CAF, address-unpack,
-- constructor-static dependencies) need coordinator-supplied
-- authoritative import tables plus validated CAF\/address\/constructor
-- static kinds; this helper claims neither complete generic REF\/VOID
-- nor actual Hello beyond the recorded wrappers it re-derives.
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
  , externalFunctionValue
  , RefForwardFacts (..)
  , refForwardFacts
  , refForwardDiagnosis
  , refForwardDeclined
  , lowerRefForwardMethod
  , checkRefForwardJoin
  , refForwardShape
  ) where

import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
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
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astExternals
  , astItems
  , astModule
  , astUnit
  , binderExported
  , binderIdent
  , binderReps
  , identEntity
  , identModule
  , identName
  , identNamespace
  , identOrdinal
  , identParent
  , identUnit
  , repSpelling
  )

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Table validation and lowering in this module ride prebuilt
-- 'Map'\/'Set' indexes instead of repeated linear scans:
--
-- * Duplicate-table checks are single 'Set.size' probes (@O(N log N)@,
--   same verdicts as the old @nub@ scans).
-- * 'RefIndex' maps every context table once per lowering (one linear
--   pass each); declaration, kind, slot, decl and position lookups
--   are @O(log N)@ instead of per-operand linear scans.
-- * 'RefDocIndex' maps the document externals once per lowering;
--   imported-function\/thunk membership and external-function
--   classification are @O(log N)@ probes instead of per-node
--   list rebuilds plus linear 'elem'.
-- 'AstIdent' and 'LM.Identity' carry no 'Ord' instance, so all keys
-- ride the canonical identity key or the exact 'AstIdentKey' tuple.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Prebuilt per-context table indexes, built once per lowering in
-- one linear pass per table (See Note [B3 Plan Fp Mod Perf]).
data RefIndex = RefIndex
  { rixDecls :: Map.Map String RefInfoDecl
  , rixStaticKinds :: Map.Map String RefStaticKind
  , rixStaticPos :: Map.Map String Int
  , rixImportDecls :: Map.Map String LM.Import
  , rixImportInfos :: Map.Map String Int
  , rixImportsPos :: Map.Map String Int
  , rixImportsSet :: Set.Set String
  } deriving (Eq, Show)

-- | Build every context-table index in one linear pass per table.
-- Callers validate the context first, so each key maps to its unique
-- row (See Note [B3 Plan Fp Mod Perf]).
refIndexOf :: RefContext -> RefIndex
refIndexOf ctx = RefIndex
  { rixDecls = Map.fromList [(LM.identityKey (ridIdentity d), d) | d <- rcDecls ctx]
  , rixStaticKinds = Map.fromList [(LM.identityKey k, kind) | (k, kind) <- rcStaticKinds ctx]
  , rixStaticPos = Map.fromList [(LM.identityKey k, n) | (n, k) <- zip [0 :: Int ..] (rcStatics ctx)]
  , rixImportDecls = Map.fromList [(LM.identityKey (LM.importId d), d) | d <- rcImportDecls ctx]
  , rixImportInfos = Map.fromList [(LM.identityKey k, i) | (k, i) <- rcImportInfos ctx]
  , rixImportsPos = Map.fromList [(LM.identityKey member, n) | (n, member) <- zip [0 :: Int ..] (rcImports ctx)]
  , rixImportsSet = Set.fromList (map LM.identityKey (rcImports ctx))
  }

-- | Prebuilt per-document external indexes, built once per lowering
-- (See Note [B3 Plan Fp Mod Perf]).
data RefDocIndex = RefDocIndex
  { rdxFunSet :: Set.Set AstIdentKey
  , rdxThunkSet :: Set.Set AstIdentKey
  , rdxExternalRows :: Map.Map AstIdentKey [(Integer, Maybe [AstRep], Maybe Bool)]
  , rdxExternals :: Set.Set String
  } deriving (Eq, Show)

-- | Build every document-external index in one linear pass over
-- 'astExternals' (See Note [B3 Plan Fp Mod Perf]).
refDocIndexOf :: AstDoc -> RefDocIndex
refDocIndexOf doc = RefDocIndex funSet thunkSet rows externals
  where
    funSet = Set.fromList [astIdentKey ident | AstExternal ident _ lf _ _ _ <- astExternals doc, lf == "function"]
    thunkSet = Set.fromList [astIdentKey ident | AstExternal ident _ lf _ _ _ <- astExternals doc, lf == "thunk"]
    rows = Map.fromListWith (++) [(astIdentKey target, [(arity, reps, dead)]) | AstExternal target arity lf _ reps dead <- astExternals doc, lf == "function"]
    externals = Set.fromList [LM.identityKey key | AstExternal e _ _ _ _ _ <- astExternals doc, Right key <- [toStatic e]]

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
  | RefClosureValue
  | RefOtherStatic String
  deriving (Eq, Show)

-- | Canonical spelling of one authoritative static kind, for
-- diagnostics only.
refStaticKindSpelling :: RefStaticKind -> String
refStaticKindSpelling RefAddressBytes = "address-bytes"
refStaticKindSpelling RefCafCell = "caf-cell"
refStaticKindSpelling RefEvaluatedClosure = "evaluated-closure"
refStaticKindSpelling RefConValue = "con-value"
refStaticKindSpelling RefClosureValue = "closure"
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

-- | The authoritative lowering context: the imports table (validated;
-- this lane loads it for imported-callee dispatch), the statics table
-- (positions resolve by full-identity equality), the static-kind map,
-- the placement\/Info declarations, the validated import declarations
-- (full rows: identity, arity, argument and result representations),
-- and the validated import infos-table positions (import identity to
-- imports-table position: exactly the order position the coordinator
-- resolves import targets to, as 'resolveWrapperTargets' proves). The
-- coordinator derives all six from the actual validated produced
-- request, source AST and resolved authoritative context; this helper
-- only resolves through them. 'rcImports' keeps its meaning: every
-- import-decl and import-info identity is a member, with no
-- duplicates.
data RefContext = RefContext
  { rcImports :: [LM.Identity]
  , rcStatics :: [LM.Identity]
  , rcStaticKinds :: [(LM.Identity, RefStaticKind)]
  , rcDecls :: [RefInfoDecl]
  , rcImportDecls :: [LM.Import]
  , rcImportInfos :: [(LM.Identity, Int)]
  } deriving (Eq, Show)

-- | One callee formal position: erased @VOID@, a physical lifted value,
-- or a raw address word.
data FormalClass = Erased | ValueRef | AddrRef
  deriving (Eq, Show)

-- | Classify one imported callee formal by its declared argument
-- representation: @lifted@ is a physical value, @addr@ a raw address
-- word, @void@ erased. Anything else refuses quoting the spelling.
-- Owned callees keep the binder-based 'classifyCalleeFormal'; result
-- representations are informational for admission in this slice and
-- never reach this gate.
formalOfRep :: String -> Either String FormalClass
formalOfRep rep = case rep of
  "lifted" -> Right ValueRef
  "addr" -> Right AddrRef
  "void" -> Right Erased
  _ -> Left ("ref tail import arg rep is unknown: " ++ show rep)

-- | One value-operand bank: a fresh @Pap@ of an owned info, or a plain
-- reference loaded from a proven statics slot.
data OperandBank = PapBank Int | StaticBank Int
  deriving (Eq, Show)

-- | Where the tail dispatch reads its target: owned callees jump
-- through the module @infos@ table at their infos-table index, while
-- imported callees jump through the module @imports@ table at their
-- imports-table position. The split is the frozen cross-lane
-- contract: generic import targets resolve to @cgImports@ positions
-- and the scaffold emits the @imports@ window, while @infos[i]@
-- reads admit only placed method indices, so an import position can
-- never join through @infos@.
data CalleeDispatch = InfosDispatch Int | ImportsDispatch Int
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
-- non-negative index\/arity, static kinds name no identity twice, and
-- every import decl and import infos row names an imports-table member
-- (each infos row additionally carrying a decl), with no duplicate
-- decl or infos identities.
validateRefContext :: AstDoc -> RefContext -> Either String ()
validateRefContext doc ctx = do
  checkTableUnique "imports" (rcImports ctx)
  checkTableUnique "statics" (rcStatics ctx)
  let index = refIndexOf ctx
      importsSet = Set.fromList (map LM.identityKey (rcImports ctx))
      staticsSet = Set.fromList (map LM.identityKey (rcStatics ctx))
      externalsSet = Set.fromList
        [LM.identityKey key | AstExternal e _ _ _ _ _ <- astExternals doc, Right key <- [toStatic e]]
      declSet = Set.fromList (map (LM.identityKey . LM.importId) (rcImportDecls ctx))
  when (LM.identityKey voidStaticIdentity `Set.member` importsSet)
    (Left "ref tables carry the erased void# in imports")
  when (LM.identityKey voidStaticIdentity `Set.member` staticsSet)
    (Left "ref tables carry the erased void# in statics")
  mapM_ (checkKnownExternalIn externalsSet) (rcImports ctx)
  mapM_ checkDecl (rcDecls ctx)
  unless (Set.size (Set.fromList (map (LM.identityKey . ridIdentity) (rcDecls ctx))) == length (rcDecls ctx))
    (Left "ref tail placement declares an identity more than once")
  unless (Set.size (Set.fromList (map (LM.identityKey . fst) (rcStaticKinds ctx))) == length (rcStaticKinds ctx))
    (Left "ref tail static kinds duplicate an identity")
  mapM_ (checkImportDeclIn importsSet) (rcImportDecls ctx)
  mapM_ (checkImportInfoIn importsSet declSet (rixImportsPos index)) (rcImportInfos ctx)
  unless (Set.size declSet == length (rcImportDecls ctx))
    (Left "ref tail import decl declares an identity more than once")
  unless (Set.size (Set.fromList (map (LM.identityKey . fst) (rcImportInfos ctx))) == length (rcImportInfos ctx))
    (Left "ref tail import info declares an identity more than once")

-- | One import declaration names a validated imports-table member.
-- The imports-table key set is prebuilt once per validation; the probe
-- is @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
checkImportDeclIn :: Set.Set String -> LM.Import -> Either String ()
checkImportDeclIn importsSet decl =
  unless (LM.identityKey (LM.importId decl) `Set.member` importsSet)
    (Left ("ref tables name an import decl outside the imports table: "
      ++ LM.prettyIdentity (LM.importId decl)))

-- | One import infos-table position names a validated imports-table
-- member carrying a declaration, and agrees with that member's
-- imports-table position: the coordinator resolves import targets to
-- imports-table positions, so a disagreeing row is a contradiction
-- (integrity class at the coordinator), never a scope decline. All
-- three probes ride prebuilt per-validation sets\/maps (@O(log N)@;
-- See Note [B3 Plan Fp Mod Perf]).
checkImportInfoIn :: Set.Set String -> Set.Set String -> Map.Map String Int -> (LM.Identity, Int) -> Either String ()
checkImportInfoIn importsSet declSet positions (ident, idx) = do
  let key = LM.identityKey ident
      position = Map.findWithDefault (-1) key positions
  unless (key `Set.member` importsSet)
    (Left ("ref tables name an import info outside the imports table: "
      ++ LM.prettyIdentity ident))
  unless (key `Set.member` declSet)
    (Left ("ref tables name an import info without a declared import: "
      ++ LM.prettyIdentity ident))
  unless (idx == position)
    (Left ("ref tail import info disagrees with imports position: "
      ++ LM.prettyIdentity ident ++ " supplies " ++ show idx
      ++ " but rides position " ++ show position))

-- | A scaffold table must not contain the same identity twice. The
-- check rides one 'Set.size' probe (@O(N log N)@, same verdict as the
-- old @nub@ scan; See Note [B3 Plan Fp Mod Perf]).
checkTableUnique :: String -> [LM.Identity] -> Either String ()
checkTableUnique what table =
  unless (Set.size (Set.fromList (map LM.identityKey table)) == length table)
    (Left ("ref tables duplicate an identity in " ++ what))

-- | Every imports entry must name an external the validated document
-- actually declares. Externals convert through the same 'toStatic'
-- key the join lane uses for externals, so the membership test
-- compares canonical identity keys on both sides; an external that
-- does not convert (locals, ordinals, non-value namespaces) can never
-- match a table identity and still refuses fail-closed. The externals
-- set is prebuilt once per validation; the probe is @O(log N)@
-- (See Note [B3 Plan Fp Mod Perf]).
checkKnownExternalIn :: Set.Set String -> LM.Identity -> Either String ()
checkKnownExternalIn externalsSet ident =
  unless (LM.identityKey ident `Set.member` externalsSet)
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

-- | Look one declaration up through the prebuilt declaration index:
-- @O(log N)@ instead of a per-operand linear scan. The context is
-- validated before any lowering, so each key maps to its unique row
-- (See Note [B3 Plan Fp Mod Perf]).
lookupDecl :: RefIndex -> LM.Identity -> Maybe RefInfoDecl
lookupDecl index ident = Map.lookup (LM.identityKey ident) (rixDecls index)

-- | Convert a document identity to its link-metadata key. Only
-- top-level values convert (with a floated-binder ordinal when the
-- frontend floated the binding); anything else refuses so a
-- mis-keyed table can never silently resolve.
-- See Note [Floated top-level binders carry ordinals] in ModuleRefTailJoin.
toStatic :: AstIdent -> Either String LM.Identity
toStatic ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing ordinal
    | validTopOrdinal ordinal ->
        Right (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) Nothing)
  _ -> Left "ref tail identity is not a top-level value"

-- | Floated-binder ordinals stay in the identity range the admission
-- gate keys: absent for source-level names, otherwise the
-- non-negative GHC unique the reader bounds. Anything else is not a
-- top-level value.
-- See Note [Floated top-level binders carry ordinals] in ModuleRefTailJoin.
validTopOrdinal :: Maybe Integer -> Bool
validTopOrdinal ordinal = maybe True (\n -> n >= 0 && n <= 2147483647) ordinal

-- | Top-level binder gate: an exported-present lifted binding with a
-- non-empty name in a non-empty module of this document, with a
-- floated-binder ordinal when the frontend floated the binding.
-- See Note [Floated top-level binders carry ordinals] in ModuleRefTailJoin.
checkTopBinder :: AstDoc -> AstBinder -> Either String LM.Identity
checkTopBinder doc binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing ordinal
    | unit == astUnit doc
    , not (null modul)
    , not (null name)
    , validTopOrdinal ordinal
    , binderReps binder == [AstRep "lifted"]
    , binderExported binder /= Nothing -> toStatic (binderIdent binder)
  _ -> Left "ref tail binder is not an exported-present lifted top-level value"

-- | An owned global of this document: a top-level @v@-namespace binding
-- identity in exactly this unit and module, with a floated-binder
-- ordinal when the frontend floated the binding; nested parents stay
-- excluded. Local targets (missing unit\/module, parents), foreign
-- units or modules, other namespaces and constructor identities all
-- fail here.
-- See Note [Floated top-level binders carry ordinals] in ModuleRefTailJoin.
isOwnGlobal :: AstDoc -> AstIdent -> Bool
isOwnGlobal doc ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing ordinal ->
    unit == astUnit doc && modul == astModule doc && not (null name)
      && validTopOrdinal ordinal
  _ -> False

-- | Every caller formal is exactly the erased @VOID@ shape. A @VOID@
-- formal passes no physical word, so it never admits a bank slot.
checkVoidFormal :: AstBinder -> Either String ()
checkVoidFormal (AstBinder ident reps exported) =
  unless (ident == voidFormalIdent && reps == [] && exported == Nothing)
    (Left "ref tail closure formals are not VOID-only")

-- | Gate the tail callee: never the erased @void#@, never a local,
-- then either a proven owned global (a single closure in the validated
-- document with a @FUNCTION@ declaration whose arity agrees with both
-- the AST formals and the application spine) or an imported function
-- with a validated import declaration and imports-table position.
-- Returns the dispatch window (owned @infos@ index or imported
-- @imports@ position) and the per-position formal classes.
checkCallee :: RefIndex -> RefDocIndex -> AstDoc -> AstIdent -> Int -> Either String (CalleeDispatch, [FormalClass])
checkCallee index rdx doc callee nargs = do
  when (callee == voidPrimIdentity)
    (Left "ref tail callee is the erased void#")
  case callee of
    AstIdent _ Nothing _ _ _ _ _ -> Left "ref tail callee is a local value"
    _ -> Right ()
  if isOwnGlobal doc callee
    then ownedCallee index doc callee nargs
    else if Set.member (astIdentKey callee) (rdxFunSet rdx)
      then importedCallee index callee nargs
      else Left "ref tail callee is not a proven owned global"

-- | Gate an owned tail callee: a single closure in the validated
-- document with a @FUNCTION@ declaration whose arity agrees with both
-- the AST formals and the application spine. The owned path is
-- byte-identical to the pre-import slice: same checks, same messages,
-- same banks.
ownedCallee :: RefIndex -> AstDoc -> AstIdent -> Int -> Either String (CalleeDispatch, [FormalClass])
ownedCallee index doc callee nargs = do
  calleeRhs <- case
    [rhs | AstBindGroup False [AstBind binder rhs] <- astItems doc
         , binderIdent binder == callee] of
    [rhs] -> Right rhs
    [] -> Left "ref tail callee has no proven closure in the validated document"
    _ -> Left "ref tail callee is declared more than once in the document"
  calleeKey <- toStatic callee
  decl <- case lookupDecl index calleeKey of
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
  Right (InfosDispatch (ridInfoIndex decl), formalClasses)

-- | Gate an imported tail callee: the import needs a validated decl row
-- (naming it on refusal), the application saturates exactly the
-- declared arity (same partial\/oversaturated messages as the owned
-- path), and the imports-table position resolves through the
-- import infos table (naming it on refusal; the agreement with the
-- imports-table order is enforced at context validation). Formal
-- classes derive from the declared argument reps, which must count
-- exactly the declared arity; result reps are informational for
-- admission in this slice and never gate.
importedCallee :: RefIndex -> AstIdent -> Int -> Either String (CalleeDispatch, [FormalClass])
importedCallee index callee nargs = do
  calleeKey <- toStatic callee
  decl <- case lookupImportDecl index callee of
    Just found -> Right found
    Nothing -> Left ("ref tail imported callee has no declared import: " ++ LM.prettyIdentity calleeKey)
  when (nargs < LM.importArity decl)
    (Left ("ref tail application is partial: " ++ show nargs
      ++ " argument(s) for arity " ++ show (LM.importArity decl)))
  when (nargs > LM.importArity decl)
    (Left ("ref tail application is oversaturated: " ++ show nargs
      ++ " argument(s) for arity " ++ show (LM.importArity decl)))
  importPos <- case lookupImportInfo index calleeKey of
    Just found -> Right found
    Nothing -> Left ("ref tail imported callee has no info index: " ++ LM.prettyIdentity calleeKey)
  unless (LM.importArity decl == length (LM.importArgReps decl))
    (Left ("ref tail import decl arity disagrees with arg reps: "
      ++ show (LM.importArity decl) ++ " declared but "
      ++ show (length (LM.importArgReps decl)) ++ " rep(s)"))
  formalClasses <- mapM formalOfRep (LM.importArgReps decl)
  Right (ImportsDispatch importPos, formalClasses)

-- | Look one validated import declaration up through the prebuilt
-- decl index: @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
lookupImportDecl :: RefIndex -> AstIdent -> Maybe LM.Import
lookupImportDecl index ident = case toStatic ident of
  Right key -> Map.lookup (LM.identityKey key) (rixImportDecls index)
  Left _ -> Nothing

-- | Look one import infos-table position up through the prebuilt
-- infos index: @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
lookupImportInfo :: RefIndex -> LM.Identity -> Maybe Int
lookupImportInfo index key = Map.lookup (LM.identityKey key) (rixImportInfos index)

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
-- value (a @Pap@ of an owned positive-arity @FUNCTION@, a proven
-- statics slot with a lifted-compatible kind, or a 0-arity imported
-- @THUNK@ through its proven slot), and address positions take exactly
-- a statics slot with the address-bytes kind. The formal's expected rep
-- travels with the operand into 'valueOperand'\/'staticOperand', which
-- resolve the operand's real source kind before banking. Literals, the
-- erased @void#@ at a value or address position, positive-arity
-- imported identities as values, unproven slots, non-lifted static
-- kinds at value positions and non-address static kinds at address
-- positions all refuse.
checkOperand :: RefIndex -> RefDocIndex -> AstDoc -> InfoKind -> FormalClass -> AstArg -> Either String (Maybe OperandBank)
checkOperand index rdx doc callerKind cls arg = case (cls, arg) of
  (Erased, AstVar ident)
    | ident == voidPrimIdentity -> Right Nothing
  (Erased, _) -> Left "ref tail void position carries a value"
  (ValueRef, AstLitArg _) -> Left "ref tail operand is not a value variable"
  (ValueRef, AstVar ident)
    | ident == voidPrimIdentity -> Left "ref tail value position carries the erased void#"
    | otherwise -> case ident of
        AstIdent _ Nothing _ _ _ _ _ -> Left "ref tail operand is a local value"
        _ -> Just <$> valueOperand index rdx doc callerKind cls ident
  (AddrRef, AstLitArg _) -> Left "ref tail addr operand is not a value variable"
  (AddrRef, AstVar ident)
    | ident == voidPrimIdentity -> Left "ref tail addr position carries the erased void#"
    | otherwise -> case ident of
        AstIdent _ Nothing _ _ _ _ _ -> Left "ref tail operand is a local value"
        _ -> Just <$> staticOperand index AddrRef ident

-- | A callable external's declaration proves a lifted value only when the
-- full identity and declaration are unique. Its runtime closure comes from
-- the source-joined closure static slot, never the callable Info table.
externalFunctionValue :: AstDoc -> AstIdent -> Bool
externalFunctionValue doc ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name _ Nothing
    | not (null unit), not (null modul), not (null name) -> case
        [(arity,lf,reps,dead) | AstExternal target arity lf _ reps dead <- astExternals doc, target == ident] of
        [(arity,"function",Just [AstRep "lifted"],dead)] -> arity > 0 && dead /= Just True
        _ -> False
  _ -> False

-- | Resolve one value-position variable against its formal: an owned
-- positive-arity @FUNCTION@ is a source-proven lifted function value
-- and banks a fresh @Pap@ (which additionally needs a @FUNCTION@
-- caller so the existing @Pap@ validator can admit it); a 0-arity
-- imported @THUNK@ with a validated decl falls through to its proven
-- statics slot; anything else must materialize through a proven
-- statics slot whose authoritative kind is compared against the lifted
-- formal in 'staticOperand'. Positive-arity imported functions require
-- the independent source proof and closure static slot below; decl-less
-- imported thunks keep the legacy slot lookup.
valueOperand :: RefIndex -> RefDocIndex -> AstDoc -> InfoKind -> FormalClass -> AstIdent -> Either String OperandBank
valueOperand index rdx doc callerKind formal ident
  | isOwnGlobal doc ident = case lookupDecl index =<< toStaticEither ident of
      Just decl | ridKind decl == Function && ridArity decl >= 1 -> do
        unless (formal == ValueRef)
          (Left "ref tail function operand is not at a lifted position")
        unless (callerKind == Function)
          (Left "ref tail Pap operand needs a FUNCTION caller")
        Right (PapBank (ridInfoIndex decl))
      Just decl | ridKind decl == Function ->
        Left "ref tail operand FUNCTION arity is not positive"
      _ -> staticOperand index formal ident
  | externalFunctionValueIn rdx ident = do
      key <- toStatic ident
      unless (Map.lookup (LM.identityKey key) (rixStaticKinds index) == Just RefClosureValue)
        (Left "ref tail external function value needs a proven closure static slot")
      staticClosureOperand key
  | Set.member identKey (rdxFunSet rdx) || Set.member identKey (rdxThunkSet rdx) =
      case lookupImportDecl index ident of
        Just decl
          | LM.importArity decl > 0 ->
              Left "ref tail operand is an imported function value"
          | Set.member identKey (rdxThunkSet rdx) ->
              staticOperand index formal ident
          | otherwise ->
              Left "ref tail operand is an imported function value"
        Nothing
          | Set.member identKey (rdxFunSet rdx) ->
              Left "ref tail operand is an imported function value"
          | otherwise ->
              staticOperand index formal ident
  | otherwise = staticOperand index formal ident
  where
    identKey = astIdentKey ident
    -- | Indexed replica of 'externalFunctionValue': the same shape gate
    -- and row match, resolved through the prebuilt externals-row map
    -- (@O(log N)@; See Note [B3 Plan Fp Mod Perf]).
    externalFunctionValueIn rdx_ ident_ = case ident_ of
      AstIdent BindingEntity (Just unit) (Just modul) "v" name _ Nothing
        | not (null unit), not (null modul), not (null name) ->
            case Map.lookup (astIdentKey ident_) (rdxExternalRows rdx_) of
              Just [(arity, reps, dead)] | reps == Just [AstRep "lifted"] ->
                arity > 0 && dead /= Just True
              _ -> False
      _ -> False
    staticClosureOperand key = do
      unless (formal == ValueRef)
        (Left "ref tail external function value is not at a lifted position")
      case Map.lookup (LM.identityKey key) (rixStaticPos index) of
        Just n -> Right (StaticBank n)
        Nothing -> Left "ref tail external function value has no unique closure static slot"
    toStaticEither ident_ = case toStatic ident_ of
      Right key -> Just key
      Left _ -> Nothing

-- | Resolve one operand through the statics table against its formal:
-- the slot must exist exactly once and, at a lifted formal, carry a
-- lifted-compatible evaluated-value kind, while at an address formal it
-- must carry raw address bytes. Raw address bytes never bank at a
-- lifted position (the @Addr#@ carrier is unlifted and must not
-- masquerade as lifted); dually, no lifted-compatible value banks at
-- an address position. Imports members without such a slot, and every
-- other unknown identity, refuse as unproven.
staticOperand :: RefIndex -> FormalClass -> AstIdent -> Either String OperandBank
staticOperand index formal ident =
  case Map.lookup staticKindKey (rixStaticPos index) of
    Just n -> case Map.lookup staticKindKey (rixStaticKinds index) of
      Just kind
        | formal == ValueRef
        , kind == RefCafCell || kind == RefEvaluatedClosure || kind == RefConValue ->
            Right (StaticBank n)
      Just RefAddressBytes
        | formal == AddrRef -> Right (StaticBank n)
        | otherwise ->
            Left ("ref tail static kind is not a lifted value kind: "
              ++ refStaticKindSpelling RefAddressBytes)
      Just kind
        | formal == AddrRef ->
            Left ("ref tail static kind is not address bytes: "
              ++ refStaticKindSpelling kind)
      Just (RefOtherStatic kind) ->
        Left ("ref tail static kind is not an admitted value kind: " ++ kind)
      _ -> Left ("ref tail operand has no proven static kind: " ++ LM.prettyIdentity staticKey)
    Nothing -> if Set.member staticKindKey (rixImportsSet index)
      then Left "ref tail operand is an imported value without a proven static slot"
      else Left ("ref tail operand has no proven static slot: " ++ LM.prettyIdentity staticKey)
  where
    staticKey = case toStatic ident of
      Right key -> key
      -- Non-top-level operand identities never key a statics slot:
      -- report them as unproven rather than crashing the lookup.
      Left _ -> LM.Identity "" "" "" "" "" Nothing Nothing
    staticKindKey = LM.identityKey staticKey

-- | Read one generated owned info record: @aload 0@, the module
-- @infos@ array, the info index and @aaload@.
infoLoad :: String -> Int -> [FinishedOp]
infoLoad owner i =
  [ FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt i
  , FArrayLoad
  ]

-- | Read one imported info record: @aload 0@, the module @imports@
-- array, the imports-table position and @aaload@. The window replays
-- the frozen generic import-transfer shape (the scaffold emits it for
-- every resolved import target, as the frozen Hello wrappers record:
-- @b0@ reads @imports[0]@, @b1@ reads @imports[1]@, @b3@ reads
-- @imports[2]@).
importLoad :: String -> Int -> [FinishedOp]
importLoad owner i =
  [ FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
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

-- | Point the fiber at the next imported entry: @aload 1@, the
-- imports-window sequence and the fiber @next@ field write. Imported
-- callees dispatch through the caller-supplied imports array at their
-- imports-table position, never through @infos@ (whose indices admit
-- only placed methods).
setNextImport :: String -> Int -> [FinishedOp]
setNextImport owner importseq =
  [FLoadRef 1] ++ importLoad owner importseq ++ [FPutField fiberClass "next" "Lghcjvm/rts/Info;"]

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
-- then the callee dispatch and the @CONTINUE@ epilogue. Owned
-- callees dispatch through the @infos@ window, imported callees
-- through the @imports@ window at their imports-table position. The
-- window shapes stay syntactically identical to the existing
-- validated tail emission; only the owner threads through. Bank
-- slots number densely over physical values only: erased @VOID@
-- positions pass no word, so they consume no @r@ slot (a leading
-- @[void,addr]@ banks its address at @r0@, a middle
-- @[lifted,void,addr]@ at @r0,@r1@). Haskell formal arity and the
-- @VOID@ admission gates are untouched: the dense counter only
-- renumbers the banked values.
lowerCode :: String -> CalleeDispatch -> [Maybe OperandBank] -> [FinishedOp]
lowerCode owner dispatch banks =
  concat (zipWith (emitBank owner) [0 :: Int ..] justBanks)
    ++ dispatchNext owner dispatch
    ++ epilogue
  where
    justBanks = [slot | slot@(Just _) <- banks]

-- | Point the fiber at the next entry through the callee's own table
-- window: @infos@ for owned targets, @imports@ for imported ones.
dispatchNext :: String -> CalleeDispatch -> [FinishedOp]
dispatchNext owner (InfosDispatch i) = setNext owner i
dispatchNext owner (ImportsDispatch i) = setNextImport owner i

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
  -- Indexes are built once per lowering after validation: every
  -- declaration, kind, slot, decl and position lookup below rides
  -- them at @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
  let index = refIndexOf ctx
      rdx = refDocIndexOf doc
  owner <- refOwner doc
  case item of
    AstBindGroup True _ -> Left "ref tail group is recursive"
    AstBindGroup False [AstBind binder rhs] ->
      lowerBind index rdx docHash srcHash doc owner binder rhs
    AstBindGroup False _ -> Left "ref tail group is not a single binding"
    AstString binder _ ->
      Left ("ref tail string binding has no tail-call method: " ++ identName (binderIdent binder))

-- | Lower one selected binding after the top-level gate.
lowerBind :: RefIndex -> RefDocIndex -> String -> String -> AstDoc -> String -> AstBinder -> AstRhs -> Either String FinishedMethod
lowerBind index rdx docHash srcHash doc owner binder rhs = do
  ident <- checkTopBinder doc binder
  (update, free, args, body, reps, deadEnd) <- case rhs of
    AstClosure u _ f as b r d -> Right (u, f, as, b, r, d)
    AstConRhs _ _ _ _ -> Left "ref tail constructor static has no tail-call method"
  caller <- case lookupDecl index ident of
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
  (dispatch, formalClasses) <- checkCallee index rdx doc callee (length operands)
  banks <- mapM (uncurry (checkOperand index rdx doc callerKind)) (zip formalClasses operands)
  mkRefMethod docHash srcHash owner caller ident (lowerCode owner dispatch banks)

-- | Facts for one recognized REF/REF/VOID forwarding tail (GOAL29
-- follow-up, Child-A source family): a closed reentrant closure with
-- exactly three formals (two lifted locals plus the erased @VOID@)
-- whose direct tail application forwards both reference formals by
-- full identity plus the erased @void#@ to an owned global carrying
-- the identical formal shape. The physical footprint is 0 words and 2
-- references: each lifted formal passes one reference while the erased
-- @VOID@ passes nothing. Recognition is source-only: this slice mints
-- no method for the family (see 'refForwardDeclined'), so the old
-- VOID-only lane keeps priority by construction (the shapes are
-- disjoint: this caller always carries two physical refs, and no bank
-- below is relaxed).
data RefForwardFacts = RefForwardFacts
  { rffCaller :: LM.Identity
  , rffCallee :: LM.Identity
  , rffRefFormals :: [AstIdent]
  , rffWords :: Int
  , rffRefs :: Int
  } deriving (Eq, Show)

-- | Recognize the forwarding family, returning 'Nothing' for every
-- non-member. Total over 'refForwardDiagnosis': every refusal maps to
-- 'Nothing' here.
refForwardFacts :: AstDoc -> AstItem -> Maybe RefForwardFacts
refForwardFacts doc item = either (const Nothing) Just (refForwardDiagnosis doc item)

-- | Diagnose one item against the forwarding family: 'Right' carries
-- the physical facts for the exact @Main.child@ shape, 'Left' names
-- the first source deviation. Every message starts with @ref forward @
-- so the join taxonomy keeps it a scope decline, never a derivation
-- contradiction.
refForwardDiagnosis :: AstDoc -> AstItem -> Either String RefForwardFacts
refForwardDiagnosis doc item = do
  (binder, rhs) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    _ -> Left "ref forward group is not a single non-recursive binding"
  callerKey <- case checkTopBinder doc binder of
    Right key -> Right key
    Left _ -> Left "ref forward caller is not an exported-present lifted top-level value"
  (update, free, args, body, reps, deadEnd) <- case rhs of
    AstClosure u _ f as b r d -> Right (u, f, as, b, r, d)
    AstConRhs _ _ _ _ -> Left "ref forward constructor static has no forwarding tail"
  unless (update == "reentrant")
    (Left "ref forward caller is not a reentrant closure")
  unless (null free)
    (Left ("ref forward closure captures " ++ show (length free) ++ " free variable(s)"))
  unless (reps == Just [AstRep "lifted"])
    (Left "ref forward closure result rep is not lifted")
  unless (deadEnd == Nothing)
    (Left "ref forward closure has a dead end")
  (first, second) <- case args of
    [a, b, c] | isVoidBinder c -> Right (a, b)
    [_, _, _] -> Left "ref forward formal 2 is not the erased VOID shape"
    _ -> Left ("ref forward caller does not carry exactly 3 formals: " ++ show (length args))
  unless (isRefFormal first && isRefFormal second)
    (Left "ref forward formals 0 and 1 are not lifted local values")
  unless (binderIdent first /= binderIdent second)
    (Left "ref forward ref formals are not distinct")
  (callee, actuals) <- case body of
    AstApp fun operands_ -> Right (fun, operands_)
    _ -> Left "ref forward body is not a direct application"
  when (callee == voidPrimIdentity)
    (Left "ref forward callee is the erased void#")
  unless (isOwnGlobal doc callee)
    (Left "ref forward callee is not an owned global")
  calleeKey <- case toStatic callee of
    Right key -> Right key
    Left _ -> Left "ref forward callee is not a top-level value"
  calleeRhs <- case
    [cand | AstBindGroup False [AstBind target cand] <- astItems doc
          , binderIdent target == callee] of
    [found] -> Right found
    [] -> Left "ref forward callee has no proven closure in the validated document"
    _ -> Left "ref forward callee is declared more than once in the document"
  calleeFormals <- case calleeRhs of
    AstClosure _ _ _ formals _ _ _ -> Right formals
    AstConRhs _ _ _ _ -> Left "ref forward callee is not a function closure"
  unless (calleeCarries calleeFormals)
    (Left "ref forward callee does not carry the [lifted, lifted, VOID] formal shape")
  case actuals of
    [AstVar a0, AstVar a1, AstVar a2] -> do
      unless (a0 == binderIdent first)
        (Left "ref forward actual 0 does not forward formal 0 by full identity")
      unless (a1 == binderIdent second)
        (Left "ref forward actual 1 does not forward formal 1 by full identity")
      unless (a2 == voidPrimIdentity)
        (Left "ref forward actual 2 is not the erased void#")
      Right (RefForwardFacts callerKey calleeKey [a0, a1] 0 2)
    [_, _, _] -> Left "ref forward spine carries a non-variable actual"
    _ -> Left ("ref forward spine is not exactly 3 actuals: " ++ show (length actuals))
  where
    isVoidBinder (AstBinder ident reps exported) =
      ident == voidFormalIdent && reps == [] && exported == Nothing
    isRefFormal (AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing _) [AstRep "lifted"] Nothing) =
      not (null name)
    isRefFormal _ = False
    calleeCarries formals = case mapM classifyCalleeFormal formals of
      Right [ValueRef, ValueRef, Erased] -> True
      _ -> False

-- | The truthful lane verdict for a recognized forwarding tail: no
-- method is minted in this slice. The caller carries two physical
-- references, so the VOID-only REF lane cannot bank it (banks
-- unchanged); the Apply lane keeps exact-arity owned functions on the
-- direct-call path ('applyValueCallee' is 'False' here); and no
-- explicit-stack forwarding exists for two live references at a tail
-- edge (that state would have to ride the Fiber explicitly under
-- INV-STACK-002). A scope decline, never a contradiction: the document
-- is coherent, the lane is absent.
refForwardDeclined :: RefForwardFacts -> String
refForwardDeclined facts =
  "ref forward REF/REF/VOID tail needs explicit-stack forwarding for "
    ++ show (rffRefs facts)
    ++ " physical ref(s): Apply keeps the exact-arity function on the direct path"

-- | Mint one runnable forwarding method: the entry label, the callee
-- dispatch through the module @infos@ window naming the SOURCE-PROVEN
-- placed callee info, and the @CONTINUE@ epilogue. No operand banks:
-- @f.r0@/@f.r1@ ride through unchanged in original source order while
-- the erased @VOID@ passes nothing. The info record carries formal
-- arity 3 with incoming 0W2R.
mkForwardMethod :: String -> String -> String -> RefInfoDecl -> LM.Identity -> [FinishedOp] -> Either String FinishedMethod
mkForwardMethod docHash srcHash owner caller ident code =
  Right (FinishedMethod ident
    owner (ridLabel caller) refDescriptor docHash srcHash refMaxLocals
    [MethodInfo (ridInfoIndex caller) Function refEntryLabel 3 0 2 0 0 False]
    (FLabel refEntryLabel : code))

-- | Lower one recognized forwarding item to its runnable tail method.
-- Every geometry fact is re-proven against the validated source and
-- the coordinator-derived placement: the caller decl must exist with
-- kind FUNCTION and arity 3, the recognition must succeed, and the
-- callee must resolve to a placed FUNCTION decl of arity 3. No global
-- indices are guessed; every refusal names the first deviation.
lowerRefForwardMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerRefForwardMethod ctx docHash srcHash doc item = do
  validateRefContext doc ctx
  -- One index build serves both declaration lookups below
  -- (See Note [B3 Plan Fp Mod Perf]).
  let index = refIndexOf ctx
  owner <- refOwner doc
  (binder, _) <- case item of
    AstBindGroup False [AstBind b r] -> Right (b, r)
    _ -> Left "ref forward group is not a single non-recursive binding"
  callerKey <- case checkTopBinder doc binder of
    Right key -> Right key
    Left _ -> Left "ref forward caller is not an exported-present lifted top-level value"
  caller <- case lookupDecl index callerKey of
    Just decl -> Right decl
    Nothing -> Left ("ref forward caller has no declared info: " ++ LM.prettyIdentity callerKey)
  unless (ridKind caller == Function)
    (Left "ref forward caller kind is not FUNCTION")
  unless (ridArity caller == 3)
    (Left ("ref forward caller declaration disagrees with AST arity: "
      ++ show (ridArity caller) ++ " declared but 3 formal(s)"))
  facts <- refForwardDiagnosis doc item
  unless (rffCaller facts == callerKey)
    (Left "ref forward caller identity disagrees with the placement declaration")
  callee <- case lookupDecl index (rffCallee facts) of
    Just decl -> Right decl
    Nothing -> Left ("ref forward callee has no declared info: " ++ LM.prettyIdentity (rffCallee facts))
  unless (ridKind callee == Function)
    (Left "ref forward callee kind is not FUNCTION")
  unless (ridArity callee == 3)
    (Left ("ref forward callee declaration disagrees with AST arity: "
      ++ show (ridArity callee) ++ " declared but 3 formal(s)"))
  unless (rffWords facts == 0 && rffRefs facts == 2)
    (Left "ref forward physical footprint is not 0W2R")
  mkForwardMethod docHash srcHash owner caller callerKey (setNext owner (ridInfoIndex callee) ++ epilogue)

-- | Assembly re-derivation for one forwarding method: re-lower from
-- the same validated source and context and demand exact equality.
checkRefForwardJoin :: RefContext -> String -> String -> AstDoc -> AstItem -> FinishedMethod -> Either String ()
checkRefForwardJoin ctx docHash srcHash doc item supplied = do
  fresh <- lowerRefForwardMethod ctx docHash srcHash doc item
  unless (fresh == supplied)
    (Left "ref forward supplied method disagrees with the re-derived method")

-- | Producer/envelope probe for the forwarding family: resolve the
-- bound document item by full top-level identity and recognize it.
-- Returns the item plus its physical facts for a member, 'Nothing'
-- otherwise (old VOID-only probe and scalar lanes keep priority by
-- construction elsewhere).
refForwardShape :: AstDoc -> LM.Identity -> Maybe (AstItem, RefForwardFacts)
refForwardShape doc ident = case
  [ (item, facts)
  | item@(AstBindGroup False [AstBind binder _]) <- astItems doc
  , Right key <- [checkTopBinder doc binder]
  , key == ident
  , Just facts <- [refForwardFacts doc item]
  ] of
  [(item, facts)] -> Just (item, facts)
  _ -> Nothing
