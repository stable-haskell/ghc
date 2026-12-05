-- SPDX-License-Identifier: Apache-2.0
-- | MSTG 3.0 (Managed STG): closed algebraic IR shared by all managed
-- backends (JVM, CoreCLR, LLVM Phase B, WasmGC).
--
-- One unified 'MstgModule' type covers both the unoptimized @-O0@ subset
-- emitted by @GHC.StgToMstg@ (directly consumable by every backend) and
-- every @Mstg2Mstg@ optimization node. Any pass count (0, 1 or N) is valid
-- input to codegen. See @docs/architecture/MSTG-MANAGED-STG-RATIONALE.md@.
module MstgAst
  ( MstgIdent (..)
  , MstgRep (..)
  , MstgBinder (..)
  , MstgLit (..)
  , MstgOp (..)
  , MstgArg (..)
  , MstgAltType (..)
  , MstgAltCon (..)
  , MstgAlt (..)
  , MstgExpr (..)
  , MstgRhs (..)
  , MstgBind (..)
  , MstgItem (..)
  , MstgDataCon (..)
  , MstgConLayout (..)
  , MstgTyCon (..)
  , MstgExternal (..)
  , MstgModule (..)
  , PubMode (..)
  , TargetProfile (..)
  , jvm25Profile
  , clr10Profile
  , llvmPhaseBProfile
  , wasmGcProfile
  , targetProfileFor
  , mstgVersion
  , maxPureRecDepth
  , freeVarsExpr
  , freeVarsRhs
  , freeVarsExprSet
  , freeVarsRhsSet
  , freeVarsExprStrict
  , freeVarsRhsStrict
  , boundBindersItem
  , localIdent
  , isLocalIdent
  ) where

import qualified Data.Set as Set
import Jstg.Json (JVal)

-- Note [B3 Mstg Driver Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes the MSTG AST\/codec\/opt\/lint\/multi-target
-- driver pipeline from quadratic list scans to @O(N log N)@ set\/map
-- passes: order-preserving deduplication over 'Set.Set' (never 'nub'
-- or @`elem`@ over a seen list), membership over one prebuilt set per
-- scope (never per-element @`elem`@\/@`notElem`@ over a rebuilt list),
-- single-pass difference-list accumulation (never @xs ++ [x]@ or
-- @concatMap ... ++ ...@ in hot traversals), single-pass
-- 'ByteString.Builder' emission, and bulk 'Set.difference' binder
-- deletion. Every rewrite preserves exact observable output (order,
-- multiplicity, and refusal text); 'PerfNativeMstgDriverB3Check' pins
-- old\/new agreement, visit-count decreases, and determinism. The
-- derived 'Ord' instances below are the canonical structural ordering
-- used for those set\/map keys only. No new flags, passes, or
-- benchmark-specific cases (INV-QUAL-006).

-- | Closed MSTG schema version carried on the wire.
mstgVersion :: String
mstgVersion = "3.0"

-- | Default (and maximum) recursion depth for 'MPureRecCall' tiers.
maxPureRecDepth :: Int
maxPureRecDepth = 64

-- | Fully qualified binder identity. Mirrors the JSTG identity contract
-- losslessly: local binders carry @ord@ and no unit\/module, top-level and
-- constructor\/tycon identities carry unit\/module and no @ord@.
data MstgIdent = MstgIdent
  { miUnit :: Maybe String
  , miModule :: Maybe String
  , miNamespace :: String
  , miName :: String
  , miParent :: Maybe String
  , miOrdinal :: Maybe Integer
  } deriving (Eq, Ord, Show)

-- | Local binder identity helper (no unit\/module, @ord@ required).
localIdent :: String -> Integer -> MstgIdent
localIdent name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

-- | True for module-local binders (no unit\/module qualification).
isLocalIdent :: MstgIdent -> Bool
isLocalIdent ident = miUnit ident == Nothing && miModule ident == Nothing

-- | Representation spelling (scalar lanes such as @int@\/@word64@\/@addr@,
-- or @vec:N:E@ SIMD lanes). Interpretation stays a later compiler pass.
newtype MstgRep = MstgRep { repSpelling :: String }
  deriving (Eq, Ord, Show)

-- | Typed binder: identity plus representation lanes and optional
-- top-level export flag.
data MstgBinder = MstgBinder
  { binderIdent :: MstgIdent
  , binderReps :: [MstgRep]
  , binderExported :: Maybe Bool
  } deriving (Eq, Ord, Show)

-- | Literals mirror the JSTG literal contract losslessly.
data MstgLit
  = NumberLit String String
  | CharLit String
  | StringLit String
  | NullAddrLit
  | FloatBits String
  | DoubleBits String
  | RubbishLit [MstgRep]
  | LabelLit String String
  deriving (Eq, Ord, Show)

-- | Primitive and foreign operations mirror the JSTG operation contract.
data MstgOp
  = MPrimOp String
  | MPrimCall String String
  | MForeignDynamic String String
  | MForeignStatic String String String Bool
  deriving (Eq, Ord, Show)

-- | Call \/ constructor arguments are variables or literals.
data MstgArg
  = MVarArg MstgIdent
  | MLitArg MstgLit
  deriving (Eq, Ord, Show)

-- | Case discriminant kinds.
data MstgAltType
  = MPolyAlt
  | MMultiAlt Integer
  | MAlgAlt MstgIdent
  | MPrimAlt MstgRep
  deriving (Eq, Ord, Show)

-- | Case alternative heads.
data MstgAltCon
  = MDefaultAlt
  | MDataAlt MstgIdent
  | MLitAlt MstgLit
  deriving (Eq, Ord, Show)

-- | Case alternative: head, field binders, right-hand side.
data MstgAlt = MstgAlt MstgAltCon [MstgBinder] MstgExpr
  deriving (Eq, Ord, Show)

-- | Explicit memory-model publication tag for constructor writes.
-- 'InitPlain' relies on the host freeze barrier (JVM JLS 17.5 @final@),
-- 'PublishConRef' emits an explicit release barrier (ARM64 CoreCLR where
-- ECMA-335 @initonly@ carries no barrier), and 'PublishSharedRelease'
-- publishes into shared mutable cells under @!IsFixedSingleCap@.
data PubMode
  = InitPlain
  | PublishConRef
  | PublishSharedRelease
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Managed STG expressions. The first block is the @-O0@ base subset
-- (lossless with JSTG); the second block holds @MSTG 3.0@ managed nodes
-- introduced or classified by @Mstg2Mstg@ passes.
data MstgExpr
  = MApp MstgIdent [MstgArg]
  | MVar MstgIdent
  | MLit MstgLit
  | MCon MstgIdent [MstgArg]
  | MOp MstgOp [MstgArg] [MstgRep] (Maybe MstgIdent)
  | MCase MstgExpr MstgBinder MstgAltType [MstgAlt]
  | MLet Bool [MstgBind] MstgExpr
  | MLetNoEscape Bool [MstgBind] MstgExpr
  | MTick String MstgExpr
  -- Managed call\/return tiers (pillar 1).
  | MDirectCall MstgIdent [MstgArg] [MstgRep]
  | MPureRecCall MstgIdent [MstgArg] Int [MstgRep]
  | MUnboxedReturn MstgIdent [MstgArg]
  -- Managed heap lifecycle and virtualization (pillar 2).
  | MAllocCon PubMode MstgIdent [MstgArg]
  | MAllocSelector Int MstgIdent MstgArg
  | MSpeculativeEval Int MstgExpr MstgExpr
  | MRegionVirtualCon MstgIdent [MstgArg]
  | MTmcLoop MstgBinder MstgArg MstgExpr MstgIdent MstgIdent MstgIdent
  -- Block-local slices, SIMD tiles, ephemerons, accounting (pillars 3-5).
  | MManagedSlice MstgArg MstgArg MstgArg
  | MSimdCountedLoop Int MstgBinder MstgArg MstgExpr
  | MMakeHaskellWeak MstgArg MstgArg (Maybe MstgArg)
  | MChargeBytes Integer MstgExpr
  deriving (Eq, Ord, Show)

-- | Right-hand sides of (possibly recursive) bindings.
data MstgRhs
  = MClosure
      { rhsUpdate :: String
      , rhsCcs :: String
      , rhsFree :: [MstgIdent]
      , rhsArgs :: [MstgBinder]
      , rhsBody :: MstgExpr
      , rhsTypeReps :: Maybe [MstgRep]
      , rhsDeadEnd :: Maybe Bool
      }
  | MConRhs String MstgIdent [MstgArg] (Maybe [String])
  | MThunk MstgExpr
  | MSingleEntry MstgExpr
  | MSelector Int MstgIdent MstgArg
  deriving (Eq, Ord, Show)

-- | Single binding: typed binder plus right-hand side.
data MstgBind = MstgBind MstgBinder MstgRhs
  deriving (Eq, Ord, Show)

-- | Top-level items: recursive binding groups and string literals.
data MstgItem
  = MBindGroup Bool [MstgBind]
  | MStringItem MstgBinder String
  deriving (Eq, Show)

-- | Constructor table entries.
data MstgConLayout
  = FieldReps [MstgRep]
  | UnboxedLayout String
  deriving (Eq, Show)

-- | Constructor descriptor: identity, parent tycon, tag, representation
-- arity, and field layout.
data MstgDataCon = MstgDataCon MstgIdent MstgIdent Integer Integer MstgConLayout
  deriving (Eq, Show)

-- | Tycon descriptor: identity plus ordered constructor\/tag pairs.
data MstgTyCon = MstgTyCon MstgIdent [(MstgIdent, Integer)]
  deriving (Eq, Show)

-- | External reference: identity, arity, lambda-form, details, optional
-- result reps and dead-end flag.
data MstgExternal = MstgExternal MstgIdent Integer String String (Maybe [MstgRep]) (Maybe Bool)
  deriving (Eq, Show)

-- | Closed managed module. 'mstgHeader' retains every unmodeled document
-- field in order (lossless envelope); 'mstgAdvisory' surfaces known
-- 2.2\/2.3 advisory facts (@tag_sig@, @cpr@, @one_shot@, @strictness@)
-- when the producer stashed them as header strings.
data MstgModule = MstgModule
  { mstgUnit :: String
  , mstgName :: String
  , mstgTarget :: String
  , mstgJstgVersion :: String
  , mstgHeader :: [(String, JVal)]
  , mstgAdvisory :: [(String, String)]
  , mstgDataCons :: [MstgDataCon]
  , mstgTyCons :: [MstgTyCon]
  , mstgExternals :: [MstgExternal]
  , mstgItems :: [MstgItem]
  } deriving (Eq, Show)

-- | Managed-target tuning profile. Parameterizes 'MRegionVirtualCon'
-- field budgets, 'MSimdCountedLoop' tile widths, unboxed-return lane
-- budgets, and constructor publication barriers.
data TargetProfile = TargetProfile
  { tpName :: String
  , tpMaxUnboxedLanes :: Int
  , tpVirtualConBudget :: Int
  , tpSimdTile :: Int
  , tpNeedsPublishBarrier :: Bool
  } deriving (Eq, Show)

-- | JVM 25 (JLS 17.5 @final@ freeze is free).
jvm25Profile :: TargetProfile
jvm25Profile = TargetProfile "jvm25" 8 8 8 False

-- | CoreCLR 10 (ARM64 ECMA-335 @initonly@ needs an explicit barrier).
clr10Profile :: TargetProfile
clr10Profile = TargetProfile "clr10" 8 8 4 True

-- | Native LLVM Phase B (fences are emitted downstream explicitly).
llvmPhaseBProfile :: TargetProfile
llvmPhaseBProfile = TargetProfile "llvm-phaseB" 16 16 8 False

-- | WasmGC (conservative lanes and tiles).
wasmGcProfile :: TargetProfile
wasmGcProfile = TargetProfile "wasmgc" 4 4 4 False

-- | Resolve a target id to its profile; unknown ids fall back to 'jvm25Profile'.
targetProfileFor :: String -> TargetProfile
targetProfileFor name = case name of
  "jvm25" -> jvm25Profile
  "clr10" -> clr10Profile
  "llvm-phaseB" -> llvmPhaseBProfile
  "wasmgc" -> wasmGcProfile
  _ -> jvm25Profile

-- Free-variable analysis (capture-avoiding backbone for lint and passes).

freeVarsArgSet :: MstgArg -> Set.Set MstgIdent
freeVarsArgSet (MVarArg ident) = Set.singleton ident
freeVarsArgSet (MLitArg _) = Set.empty

-- | Free identifiers of an expression (binders removed, duplicates
-- dropped). Set-valued internally for @O(N log N)@ behaviour on large
-- modules; the list form is sorted.
freeVarsExpr :: MstgExpr -> [MstgIdent]
freeVarsExpr = Set.toList . freeVarsExprSet

-- | Set-valued worker behind 'freeVarsExpr'.
freeVarsExprSet :: MstgExpr -> Set.Set MstgIdent
freeVarsExprSet expr = case expr of
  MApp fun args -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MVar ident -> Set.singleton ident
  MLit _ -> Set.empty
  MCon con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MOp _ args _ tycon ->
    Set.unions (map freeVarsArgSet args)
      `Set.union` maybe Set.empty Set.singleton tycon
  MCase scrut binder _ alts ->
    freeVarsExprSet scrut
      `Set.union` Set.delete (binderIdent binder) (Set.unions (map freeVarsAltSet alts))
  MLet _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees =
          Set.unions (map (freeVarsRhsSet . rhsOf) binds)
            `Set.union` freeVarsExprSet body
     -- B3: bulk binder deletion via Set.difference (linear).
     in frees `Set.difference` Set.fromList bound
  MLetNoEscape _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees =
          Set.unions (map (freeVarsRhsSet . rhsOf) binds)
            `Set.union` freeVarsExprSet body
     -- B3: bulk binder deletion via Set.difference (linear).
     in frees `Set.difference` Set.fromList bound
  MTick _ body -> freeVarsExprSet body
  MDirectCall fun args _ -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MPureRecCall fun args _ _ -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MUnboxedReturn con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MAllocCon _ con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MAllocSelector _ con scrut -> Set.insert con (freeVarsArgSet scrut)
  MSpeculativeEval _ fast fallback -> freeVarsExprSet fast `Set.union` freeVarsExprSet fallback
  MRegionVirtualCon con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MTmcLoop hole input nil cons elemFn tailFn ->
    Set.delete
      (binderIdent hole)
      ( freeVarsArgSet input
          `Set.union` freeVarsExprSet nil
          `Set.union` Set.fromList [cons, elemFn, tailFn]
      )
  MManagedSlice owner off len -> Set.unions (map freeVarsArgSet [owner, off, len])
  MSimdCountedLoop _ idx bound body ->
    freeVarsArgSet bound
      `Set.union` Set.delete (binderIdent idx) (freeVarsExprSet body)
  MMakeHaskellWeak key val fin ->
    Set.unions (map freeVarsArgSet (key : val : maybe [] (: []) fin))
  MChargeBytes _ body -> freeVarsExprSet body
  where
    rhsOf (MstgBind _ rhs) = rhs

freeVarsAltSet :: MstgAlt -> Set.Set MstgIdent
freeVarsAltSet (MstgAlt altCon binders body) =
  let bound = map binderIdent binders
   -- B3: bulk binder deletion via Set.difference (linear).
   in (altConFree altCon `Set.union` freeVarsExprSet body)
        `Set.difference` Set.fromList bound
  where
    altConFree MDefaultAlt = Set.empty
    altConFree (MDataAlt con) = Set.singleton con
    altConFree (MLitAlt _) = Set.empty

-- | Free identifiers of a right-hand side (duplicates dropped, sorted).
freeVarsRhs :: MstgRhs -> [MstgIdent]
freeVarsRhs = Set.toList . freeVarsRhsSet

-- | Set-valued worker behind 'freeVarsRhs'.
--
-- A closure's parameters bind its body: they are never free at the
-- definition site, so both the declared capture list and the body
-- frees are reported minus the parameter set. Forgetting the
-- subtraction leaks a nested join's parameters into every enclosing
-- scope (observed as @closure free variable out of scope@ once
-- 'refreshFreesItem' recomputed declared lists bottom-up on
-- @BenchmarkHarness@): a parameter is bound only inside its own
-- closure and can never appear in an outer scope.
freeVarsRhsSet :: MstgRhs -> Set.Set MstgIdent
freeVarsRhsSet rhs = case rhs of
  MClosure _ _ free args body _ _ ->
    (Set.fromList free `Set.union` freeVarsExprSet body)
      `Set.difference` Set.fromList (map binderIdent args)
  MConRhs _ con args _ -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MThunk body -> freeVarsExprSet body
  MSingleEntry body -> freeVarsExprSet body
  MSelector _ con scrut -> Set.insert con (freeVarsArgSet scrut)

-- Note [Scope-correct free variables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'freeVarsRhsSet' (and through it 'freeVarsExprSet') reports a
-- closure's own parameters as free: the 'MClosure' case unions the
-- declared free list with the body's free variables without deleting
-- the closure's argument binders. Every pre-existing consumer
-- compensates at its own use site -- external argument filtering (as
-- in 'refsTop') or expression-level traversal with an explicit
-- argument list -- so the shared predicate is left unchanged.
-- Analyses that close over an expression wholesale need the
-- scope-correct set: the 'Strict' variants repeat exactly the same
-- traversal but delete closure parameters, so a locally bound
-- identifier (a join-point binder, a loop worker argument) never
-- reads as a free reference.
freeVarsExprStrict :: MstgExpr -> Set.Set MstgIdent
freeVarsExprStrict expr = case expr of
  MApp fun args -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MVar ident -> Set.singleton ident
  MLit _ -> Set.empty
  MCon con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MOp _ args _ tycon ->
    Set.unions (map freeVarsArgSet args)
      `Set.union` maybe Set.empty Set.singleton tycon
  MCase scrut binder _ alts ->
    freeVarsExprStrict scrut
      `Set.union` Set.delete (binderIdent binder) (Set.unions (map freeVarsAltStrict alts))
  MLet _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees =
          Set.unions (map (freeVarsRhsStrict . rhsOf) binds)
            `Set.union` freeVarsExprStrict body
     -- B3: bulk binder deletion via Set.difference (linear).
     in frees `Set.difference` Set.fromList bound
  MLetNoEscape _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees =
          Set.unions (map (freeVarsRhsStrict . rhsOf) binds)
            `Set.union` freeVarsExprStrict body
     -- B3: bulk binder deletion via Set.difference (linear).
     in frees `Set.difference` Set.fromList bound
  MTick _ body -> freeVarsExprStrict body
  MDirectCall fun args _ -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MPureRecCall fun args _ _ -> Set.insert fun (Set.unions (map freeVarsArgSet args))
  MUnboxedReturn con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MAllocCon _ con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MAllocSelector _ con scrut -> Set.insert con (freeVarsArgSet scrut)
  MSpeculativeEval _ fast fallback -> freeVarsExprStrict fast `Set.union` freeVarsExprStrict fallback
  MRegionVirtualCon con args -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MTmcLoop hole input nil cons elemFn tailFn ->
    Set.delete
      (binderIdent hole)
      ( freeVarsArgSet input
          `Set.union` freeVarsExprStrict nil
          `Set.union` Set.fromList [cons, elemFn, tailFn]
      )
  MManagedSlice owner off len -> Set.unions (map freeVarsArgSet [owner, off, len])
  MSimdCountedLoop _ idx bound body ->
    freeVarsArgSet bound
      `Set.union` Set.delete (binderIdent idx) (freeVarsExprStrict body)
  MMakeHaskellWeak key val fin ->
    Set.unions (map freeVarsArgSet (key : val : maybe [] (: []) fin))
  MChargeBytes _ body -> freeVarsExprStrict body
  where
    rhsOf (MstgBind _ rhs) = rhs

-- | Scope-correct alt traversal behind 'freeVarsExprStrict'.
-- See Note [Scope-correct free variables].
freeVarsAltStrict :: MstgAlt -> Set.Set MstgIdent
freeVarsAltStrict (MstgAlt altCon binders body) =
  let bound = map binderIdent binders
   -- B3: bulk binder deletion via Set.difference (linear).
   in (altConFree altCon `Set.union` freeVarsExprStrict body)
        `Set.difference` Set.fromList bound
  where
    altConFree MDefaultAlt = Set.empty
    altConFree (MDataAlt con) = Set.singleton con
    altConFree (MLitAlt _) = Set.empty

-- | Scope-correct right-hand-side traversal: identical to
-- 'freeVarsRhsSet' except closure parameters are deleted.
-- See Note [Scope-correct free variables].
freeVarsRhsStrict :: MstgRhs -> Set.Set MstgIdent
freeVarsRhsStrict rhs = case rhs of
  MClosure _ _ free args body _ _ ->
    (Set.fromList free `Set.union` freeVarsExprStrict body)
      `Set.difference` Set.fromList (map binderIdent args)
  MConRhs _ con args _ -> Set.insert con (Set.unions (map freeVarsArgSet args))
  MThunk body -> freeVarsExprStrict body
  MSingleEntry body -> freeVarsExprStrict body
  MSelector _ con scrut -> Set.insert con (freeVarsArgSet scrut)

-- | Binders introduced by one top-level item.
boundBindersItem :: MstgItem -> [MstgBinder]
boundBindersItem (MBindGroup _ binds) = [binder | MstgBind binder _ <- binds]
boundBindersItem (MStringItem binder _) = [binder]
