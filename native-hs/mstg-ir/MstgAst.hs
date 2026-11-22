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
  , boundBindersItem
  , localIdent
  , isLocalIdent
  ) where

import Jstg.Json (JVal)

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
  } deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | Primitive and foreign operations mirror the JSTG operation contract.
data MstgOp
  = MPrimOp String
  | MPrimCall String String
  | MForeignDynamic String String
  | MForeignStatic String String String Bool
  deriving (Eq, Show)

-- | Call \/ constructor arguments are variables or literals.
data MstgArg
  = MVarArg MstgIdent
  | MLitArg MstgLit
  deriving (Eq, Show)

-- | Case discriminant kinds.
data MstgAltType
  = MPolyAlt
  | MMultiAlt Integer
  | MAlgAlt MstgIdent
  | MPrimAlt MstgRep
  deriving (Eq, Show)

-- | Case alternative heads.
data MstgAltCon
  = MDefaultAlt
  | MDataAlt MstgIdent
  | MLitAlt MstgLit
  deriving (Eq, Show)

-- | Case alternative: head, field binders, right-hand side.
data MstgAlt = MstgAlt MstgAltCon [MstgBinder] MstgExpr
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | Single binding: typed binder plus right-hand side.
data MstgBind = MstgBind MstgBinder MstgRhs
  deriving (Eq, Show)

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

freeVarsArg :: MstgArg -> [MstgIdent]
freeVarsArg (MVarArg ident) = [ident]
freeVarsArg (MLitArg _) = []

-- | Free identifiers of an expression (binders removed, duplicates kept
-- minimal via 'nub').
freeVarsExpr :: MstgExpr -> [MstgIdent]
freeVarsExpr expr = case expr of
  MApp fun args -> fun : concatMap freeVarsArg args
  MVar ident -> [ident]
  MLit _ -> []
  MCon con args -> con : concatMap freeVarsArg args
  MOp _ args _ tycon -> concatMap freeVarsArg args ++ maybe [] (: []) tycon
  MCase scrut binder _ alts ->
    freeVarsExpr scrut ++ filter (/= binderIdent binder) (concatMap freeVarsAlt alts)
  MLet _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees = concatMap (freeVarsRhs . rhsOf) binds ++ freeVarsExpr body
     in filter (`notElem` bound) frees
  MLetNoEscape _ binds body ->
    let bound = [binderIdent binder | MstgBind binder _ <- binds]
        frees = concatMap (freeVarsRhs . rhsOf) binds ++ freeVarsExpr body
     in filter (`notElem` bound) frees
  MTick _ body -> freeVarsExpr body
  MDirectCall fun args _ -> fun : concatMap freeVarsArg args
  MPureRecCall fun args _ _ -> fun : concatMap freeVarsArg args
  MUnboxedReturn con args -> con : concatMap freeVarsArg args
  MAllocCon _ con args -> con : concatMap freeVarsArg args
  MAllocSelector _ con scrut -> con : freeVarsArg scrut
  MSpeculativeEval _ fast fallback -> freeVarsExpr fast ++ freeVarsExpr fallback
  MRegionVirtualCon con args -> con : concatMap freeVarsArg args
  MTmcLoop hole input nil cons elemFn tailFn ->
    filter (/= binderIdent hole)
      (freeVarsArg input ++ freeVarsExpr nil ++ [cons, elemFn, tailFn])
  MManagedSlice owner off len -> concatMap freeVarsArg [owner, off, len]
  MSimdCountedLoop _ idx bound body ->
    freeVarsArg bound ++ filter (/= binderIdent idx) (freeVarsExpr body)
  MMakeHaskellWeak key val fin ->
    concatMap freeVarsArg (key : val : maybe [] (: []) fin)
  MChargeBytes _ body -> freeVarsExpr body
  where
    rhsOf (MstgBind _ rhs) = rhs

freeVarsAlt :: MstgAlt -> [MstgIdent]
freeVarsAlt (MstgAlt altCon binders body) =
  let bound = map binderIdent binders
   in filter (`notElem` bound) (altConFree altCon ++ freeVarsExpr body)
  where
    altConFree MDefaultAlt = []
    altConFree (MDataAlt con) = [con]
    altConFree (MLitAlt _) = []

-- | Free identifiers of a right-hand side.
freeVarsRhs :: MstgRhs -> [MstgIdent]
freeVarsRhs rhs = case rhs of
  MClosure _ _ free _ body _ _ -> free ++ freeVarsExpr body
  MConRhs _ con args _ -> con : concatMap freeVarsArg args
  MThunk body -> freeVarsExpr body
  MSingleEntry body -> freeVarsExpr body
  MSelector _ con scrut -> con : freeVarsArg scrut

-- | Binders introduced by one top-level item.
boundBindersItem :: MstgItem -> [MstgBinder]
boundBindersItem (MBindGroup _ binds) = [binder | MstgBind binder _ <- binds]
boundBindersItem (MStringItem binder _) = [binder]
