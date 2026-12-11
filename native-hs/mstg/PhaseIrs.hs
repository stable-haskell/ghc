-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Canonical resumable compiler IRs across every GHC phase.
--
-- Unlike GHC's lossy @-ddump-*@ 'SDoc' text dumps, these types preserve
-- 100% of compiler metadata across 'Freeze'/'Thaw': full 'IdInfo'
-- ('DemandSig', 'CprSig', manifest 'Arity', 'OneShotInfo', 'TagSig',
-- 'CafInfo', 'InlinePragma', 'UnfoldingSummary'), full 'TyCon'/'DataCon'
-- representation and constructor tag layouts, 'Unique' namespaces, and
-- System FC coercions in 'CoreIr'; explicit closure free-variable
-- captures, update flags and 'PrimRep' lists in 'StgIr'; the
-- unboxed-tuple-eliminated 'UstgIr' ('unarise' post-condition); and
-- explicit 'CmmProc'/'CmmGraph' with 'Sp'/'Hp' and 'MachOp' in 'CmmIr'.
module PhaseIrs
  ( Unique (..)
  , DemandSig (..), CprSig (..), OneShotInfo (..), TagSig (..)
  , CafInfo (..), InlineSpec (..), InlinePragma (..)
  , UnfoldingSummary (..), IdInfo (..), stdIdInfo
  , PrimRep (..), UpdateFlag (..)
  , TyCon (..), TyConRep (..), DataCon (..)
  , CoreType (..), Coercion (..), Literal (..)
  , CoreId (..), CoreExpr (..), CoreBind (..), CoreAlt (..), AltCon (..)
  , ForeignStub (..), CoreModule (..)
  , StgId (..), StgArg (..), ClosureInfo (..), StgRhs (..)
  , StgExpr (..), StgAlt (..), StgBind (..), StgModule (..)
  , UstgId (..), UstgArg (..), UstgClosure (..), UstgRhs (..)
  , UstgExpr (..), UstgAlt (..), UstgBind (..), UstgModule (..)
  , MachWidth (..), MachOp (..), CmmReg (..), CmmExpr (..)
  , CmmStmt (..), CmmExit (..), BlockId (..), CmmBlock (..)
  , CmmProc (..), CmmModule (..)
  , sampleCoreModule, sampleStgModule, sampleUstgModule, sampleCmmModule
  , irWireVersion, coreIrMagic, stgIrMagic, ustgIrMagic, cmmIrMagic
  , coreManifestLams, coreExprType, coSource, coTarget
  , intTyCon, wordTyCon, doubleTyCon, floatTyCon, charTyCon, addrTyCon
  , boolTyCon, trueDc, falseDc
  , PhaseTag (..), FrozenIr (..)
  , allPhaseTags, tagName, tagMagicOf, tagExtension
  , tagForMagic, tagForExtension
  , frozenTag, frozenMagic, frozenPhaseName, frozenModuleName
  , frozenBindCount, canonicalTyCons, frozenCanonical
  ) where

import Data.List (isSuffixOf, sortBy)
import Data.Ord (comparing)

-- ------------------------------------------------------------ wire header

-- | Canonical resumable-IR binary header contract: a 4-byte ASCII
-- magic naming the phase, followed by the wire version as a
-- big-endian 'Word32'. 'DualWireCodec.encodeBinary' emits exactly
-- this header and its reader refuses any other magic or version
-- before decoding a payload byte; 'PhasePipeline' re-checks the
-- same constants fail-closed before every checked thaw, so version
-- drift in a frozen file or pipe stream is refused at the seam
-- instead of being misdecoded downstream.
irWireVersion :: Int
irWireVersion = 1

coreIrMagic, stgIrMagic, ustgIrMagic, cmmIrMagic :: String
coreIrMagic = "BCOR"
stgIrMagic = "BSTG"
ustgIrMagic = "BUST"
cmmIrMagic = "BCMM"

-- ------------------------------------------------------------ Uniques

-- | A 'Unique' carries its GHC namespace (@ns@) and number (@id@), so
-- freeze/thaw never collapses distinct namespaces the way textual
-- dumps (which print only the number) do.
data Unique = Unique { uniqNs :: String, uniqId :: Int }
  deriving (Eq, Ord, Show)

-- ------------------------------------------------------------ IdInfo

-- | Strictness/demand payload. The 'String' discriminant preserves the
-- exact pretty-printed demand the simplifier recorded, losslessly.
data DemandSig
  = DemandSig { demandStrictness :: String, demandDetail :: String }
  | NoDemandSig
  deriving (Eq, Show)

-- | Constructed-product-return signature: either bottom, top, or a
-- known constructor applied to nested signatures.
data CprSig
  = CprBot
  | CprTop
  | CprCon String [CprSig]
  | NoCprSig
  deriving (Eq, Show)

data OneShotInfo = OneShot | NotOneShot | NoOneShotInfo
  deriving (Eq, Show)

data TagSig = TagSig (Maybe Int) | NoTagSig
  deriving (Eq, Show)

data CafInfo = IsCaf | NoCaf | MayBeCaf
  deriving (Eq, Show)

data InlineSpec = Inline | Inlinable | NoInline | OpaquePragma
  deriving (Eq, Show)

data InlinePragma = InlinePragma
  { inlAct :: Int, inlSpec :: InlineSpec, inlRuleMatch :: String }
  | NoInlinePragma
  deriving (Eq, Show)

-- | Unfolding summary. 'CoreUnfold' carries the source text and the
-- stable unfolding flag so inlining decisions resume identically.
data UnfoldingSummary
  = NoUnfold
  | BootUnfold String
  | DFunUnfold String
  | CoreUnfold String Bool
  deriving (Eq, Show)

-- | Full per-binder metadata. Every field round-trips.
data IdInfo = IdInfo
  { iiDemand :: DemandSig
  , iiCpr :: CprSig
  , iiArity :: Int
  , iiOneShot :: OneShotInfo
  , iiTag :: TagSig
  , iiCaf :: CafInfo
  , iiInline :: InlinePragma
  , iiUnfold :: UnfoldingSummary
  } deriving (Eq, Show)

stdIdInfo :: IdInfo
stdIdInfo = IdInfo NoDemandSig NoCprSig 0 NoOneShotInfo NoTagSig MayBeCaf
  NoInlinePragma NoUnfold

-- ------------------------------------------------------------ Reps

data PrimRep
  = LiftedRep | UnliftedRep | IntRep | Int64Rep | Word64Rep | WordRep
  | DoubleRep | FloatRep | AddrRep | VoidRep | TupleRep [PrimRep]
  deriving (Eq, Show)

data UpdateFlag = ReEntrant | Updatable | SingleEntry
  deriving (Eq, Show)

-- ------------------------------------------------------------ TyCons

data TyConRep = AlgTyCon | TupleTyCon Int | SumTyCon | PrimTyCon PrimRep
  deriving (Eq, Show)

data TyCon = TyCon
  { tcName :: String, tcUnique :: Unique, tcArity :: Int
  , tcCons :: [DataCon], tcRep :: TyConRep
  } deriving (Eq, Show)

data DataCon = DataCon
  { dcName :: String, dcUnique :: Unique, dcTag :: Int
  , dcArgTys :: [CoreType], dcArgReps :: [PrimRep], dcTyCon :: String
  } deriving (Eq, Show)

-- ------------------------------------------------------------ Core

data CoreType
  = TyVarTy String
  | TyConApp TyCon [CoreType]
  | FunTy CoreType CoreType
  | ForAllTy String CoreType
  | LitTy String
  deriving (Eq, Show)

-- | System FC coercions. 'UnsafeCo' models @UnivCo@ evidence that the
-- linter rejects; the other constructors are the checkable fragment.
data Coercion
  = ReflCo CoreType
  | SymCo Coercion
  | TransCo Coercion Coercion
  | NewtypeCo String [CoreType] Coercion
  | InstCo String [Coercion]
  | UnsafeCo CoreType CoreType
  deriving (Eq, Show)

data Literal
  = MachInt Integer PrimRep
  | MachWord Integer PrimRep
  | MachDouble Double
  | MachFloat Float
  | MachChar Char
  | MachStr String
  | NullAddr
  deriving (Eq, Show)

data CoreId = CoreId
  { cidName :: String, cidUnique :: Unique, cidType :: CoreType
  , cidInfo :: IdInfo, cidExported :: Bool
  } deriving (Eq, Show)

data CoreExpr
  = CVar CoreId
  | CLit Literal
  | CApp CoreExpr CoreExpr
  | CLam CoreId CoreExpr
  | CLet CoreBind CoreExpr
  | CCase CoreExpr CoreId CoreType [CoreAlt]
  | CCast CoreExpr Coercion
  | CTick String CoreExpr
  | CType CoreType
  deriving (Eq, Show)

data CoreBind
  = CNonRec CoreId CoreExpr
  | CRec [(CoreId, CoreExpr)]
  deriving (Eq, Show)

data AltCon
  = DataAltCon DataCon
  | LitAltCon Literal
  | DefaultAltCon
  deriving (Eq, Show)

data CoreAlt = CoreAlt AltCon [CoreId] CoreExpr
  deriving (Eq, Show)

data ForeignStub = ForeignStub
  { fsName :: String, fsConv :: String, fsType :: CoreType }
  deriving (Eq, Show)

data CoreModule = CoreModule
  { cmodName :: String
  , cmodTyCons :: [TyCon]
  , cmodBinds :: [CoreBind]
  , cmodExtIds :: [CoreId]
  , cmodForeign :: [ForeignStub]
  } deriving (Eq, Show)

-- ------------------------------------------------------------ STG

data StgId = StgId
  { sidName :: String, sidUnique :: Unique, sidType :: CoreType
  , sidReps :: [PrimRep], sidInfo :: IdInfo
  } deriving (Eq, Show)

data StgArg = StgVarArg StgId | StgLitArg Literal
  deriving (Eq, Show)

-- | Explicit closure layout: update discipline, captured free
-- variables, and one 'PrimRep' per payload slot.
data ClosureInfo = ClosureInfo
  { ciUpdate :: UpdateFlag, ciCaptures :: [StgId], ciReps :: [PrimRep] }
  deriving (Eq, Show)

data StgRhs
  = StgCon DataCon [StgArg]
  | StgThunk ClosureInfo StgExpr
  | StgFun ClosureInfo [StgId] StgExpr
  deriving (Eq, Show)

data StgExpr
  = SVar StgId
  | SLit Literal
  | SApp StgId [StgArg]
  | SCon DataCon [StgArg]
  | SOp String [StgArg]
  | SLet StgBind StgExpr
  | SCase StgExpr StgId [StgAlt]
  | STick String StgExpr
  deriving (Eq, Show)

data StgAlt = StgAlt AltCon [StgId] StgExpr
  deriving (Eq, Show)

data StgBind
  = StgNonRec StgId StgRhs
  | StgRec [(StgId, StgRhs)]
  deriving (Eq, Show)

data StgModule = StgModule
  { smodName :: String
  , smodTyCons :: [TyCon]
  , smodBinds :: [StgBind]
  } deriving (Eq, Show)

-- ------------------------------------------------------------ USTG

-- | Unarised STG: identical in spirit to 'StgIr', but every binder
-- carries exactly one non-tuple 'PrimRep' ('unarise' post-condition:
-- unboxed tuples are eliminated, never nested or multi-slot).
data UstgId = UstgId
  { uidName :: String, uidUnique :: Unique, uidType :: CoreType
  , uidRep :: PrimRep, uidInfo :: IdInfo
  } deriving (Eq, Show)

data UstgArg = UstgVarArg UstgId | UstgLitArg Literal
  deriving (Eq, Show)

data UstgClosure = UstgClosure
  { ucUpdate :: UpdateFlag, ucCaptures :: [UstgId] }
  deriving (Eq, Show)

data UstgRhs
  = UstgCon DataCon [UstgArg]
  | UstgThunk UstgClosure UstgExpr
  | UstgFun UstgClosure [UstgId] UstgExpr
  deriving (Eq, Show)

data UstgExpr
  = UVar UstgId
  | ULit Literal
  | UApp UstgId [UstgArg]
  | UCon DataCon [UstgArg]
  | UOp String [UstgArg]
  | ULet UstgBind UstgExpr
  | UCase UstgExpr UstgId [UstgAlt]
  | UTick String UstgExpr
  deriving (Eq, Show)

data UstgAlt = UstgAlt AltCon [UstgId] UstgExpr
  deriving (Eq, Show)

data UstgBind
  = UstgNonRec UstgId UstgRhs
  | UstgRec [(UstgId, UstgRhs)]
  deriving (Eq, Show)

data UstgModule = UstgModule
  { umodName :: String
  , umodTyCons :: [TyCon]
  , umodBinds :: [UstgBind]
  } deriving (Eq, Show)

-- ------------------------------------------------------------ Cmm

data MachWidth = W8 | W16 | W32 | W64 | F32 | F64
  deriving (Eq, Show)

data MachOp
  = MoAdd MachWidth | MoSub MachWidth | MoMul MachWidth
  | MoAnd MachWidth | MoOr MachWidth | MoXor MachWidth
  | MoShl MachWidth | MoShrU MachWidth | MoShrS MachWidth
  | MoEq MachWidth | MoNe MachWidth
  | MoLtU MachWidth | MoLtS MachWidth | MoLeU MachWidth | MoLeS MachWidth
  | MoNeg MachWidth | MoNot MachWidth
  deriving (Eq, Show)

-- | Virtual registers carry an explicit width-typed representation.
data CmmReg = CmmReg String MachWidth
  deriving (Eq, Show)

data CmmExpr
  = CReg CmmReg
  | CLitI Integer MachWidth
  | CLitF Double MachWidth
  | CMachOp MachOp [CmmExpr]
  | CSp
  | CHp
  | CLoad MachWidth CmmExpr
  deriving (Eq, Show)

data CmmStmt
  = CAssign CmmReg CmmExpr
  | CStore MachWidth CmmExpr CmmExpr
  deriving (Eq, Show)

data CmmExit
  = CJump BlockId
  | CCondJump CmmExpr BlockId BlockId
  | CReturn [CmmExpr]
  | CUnreachable
  deriving (Eq, Show)

newtype BlockId = BlockId Int
  deriving (Eq, Ord, Show)

data CmmBlock = CmmBlock
  { cbId :: BlockId, cbStmts :: [CmmStmt], cbExit :: CmmExit }
  deriving (Eq, Show)

data CmmProc = CmmProc
  { cpName :: String, cpEntry :: BlockId, cpBlocks :: [CmmBlock] }
  deriving (Eq, Show)

data CmmModule = CmmModule
  { cmmodName :: String, cmmodProcs :: [CmmProc] }
  deriving (Eq, Show)

-- ------------------------------------------------------------ helpers
--
-- B3 audit (See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'): every
-- helper here is a single already-total traversal over small
-- metadata ('coreManifestLams' counts down one spine,
-- 'coreExprType'\/'coSource'\/'coTarget' recurse once per node), so
-- no rewrite was needed.

-- | Count manifest leading lambdas of a Core RHS.
coreManifestLams :: CoreExpr -> Int
coreManifestLams (CLam _ e) = 1 + coreManifestLams e
coreManifestLams (CTick _ e) = coreManifestLams e
coreManifestLams _ = 0

-- | Erasable type skeleton of an expression (used by the linter for
-- 'Cast' source/target and 'Case' scrutinee checks).
coreExprType :: CoreExpr -> Maybe CoreType
coreExprType (CVar v) = Just (cidType v)
coreExprType (CLit l) = Just (litType l)
coreExprType (CApp f _) = case coreExprType f of
  Just (FunTy _ r) -> Just r
  _ -> Nothing
coreExprType (CLam b e) = case coreExprType e of
  Just r -> Just (FunTy (cidType b) r)
  Nothing -> Nothing
coreExprType (CLet _ e) = coreExprType e
coreExprType (CCase _ _ t _) = Just t
coreExprType (CCast _ c) = Just (coTarget c)
coreExprType (CTick _ e) = coreExprType e
coreExprType (CType t) = Just t

litType :: Literal -> CoreType
litType (MachInt _ _) = TyConApp intTyCon []
litType (MachWord _ _) = TyConApp wordTyCon []
litType (MachDouble _) = TyConApp doubleTyCon []
litType (MachFloat _) = TyConApp floatTyCon []
litType (MachChar _) = TyConApp charTyCon []
litType (MachStr _) = TyConApp addrTyCon []
litType NullAddr = TyConApp addrTyCon []

intTyCon, wordTyCon, doubleTyCon, floatTyCon, charTyCon, addrTyCon :: TyCon
intTyCon = TyCon "Int" (Unique "tc" 1) 0 [] (PrimTyCon IntRep)
wordTyCon = TyCon "Word" (Unique "tc" 2) 0 [] (PrimTyCon WordRep)
doubleTyCon = TyCon "Double" (Unique "tc" 3) 0 [] (PrimTyCon DoubleRep)
floatTyCon = TyCon "Float" (Unique "tc" 4) 0 [] (PrimTyCon FloatRep)
charTyCon = TyCon "Char" (Unique "tc" 5) 0 [] (PrimTyCon IntRep)
addrTyCon = TyCon "Addr#" (Unique "tc" 6) 0 [] (PrimTyCon AddrRep)

-- | Source type witnessed by a coercion.
coSource :: Coercion -> CoreType
coSource (ReflCo t) = t
coSource (SymCo c) = coTarget c
coSource (TransCo c _) = coSource c
coSource (NewtypeCo nt args _) = TyConApp (TyCon nt (Unique "tc" 0) (length args) [] AlgTyCon) args
coSource (InstCo _ _) = LitTy "inst-src"
coSource (UnsafeCo s _) = s

-- | Target type witnessed by a coercion.
coTarget :: Coercion -> CoreType
coTarget (ReflCo t) = t
coTarget (SymCo c) = coSource c
coTarget (TransCo _ c) = coTarget c
coTarget (NewtypeCo nt args _) = TyConApp (TyCon nt (Unique "tc" 0) (length args) [] AlgTyCon) args
coTarget (InstCo _ _) = LitTy "inst-tgt"
coTarget (UnsafeCo _ t) = t

-- ------------------------------------------------------------ fixtures

mkId :: String -> Int -> CoreType -> IdInfo -> CoreId
mkId n i t info = CoreId n (Unique "v" i) t info False

intT :: CoreType
intT = TyConApp intTyCon []

plusId :: CoreId
plusId = mkId "plus" 90 (FunTy intT (FunTy intT intT))
  (stdIdInfo { iiArity = 2 })

-- | Canonical sample 'CoreModule': exercises lambdas, let, case over a
-- two-constructor type, casts (refl/sym/trans), a rich 'IdInfo', and a
-- foreign stub.
sampleCoreModule :: CoreModule
sampleCoreModule = CoreModule
  { cmodName = "Sample"
  , cmodTyCons = [boolTyCon]
  , cmodBinds =
      [ CNonRec plusId (CLam aId (CLam bId (CApp (CApp (CVar plusId) (CVar aId)) (CVar bId))))
      , CNonRec mainId (CCase (CVar trueId) caseBndr intT [altT, altF])
      , CNonRec castId (CCast (CLit (MachInt 9 IntRep))
          (TransCo (SymCo (ReflCo intT)) (ReflCo intT)))
      ]
  , cmodExtIds = [trueId]
  , cmodForeign = [ForeignStub "ccall_plus" "ccall" (FunTy intT (FunTy intT intT))]
  }
  where
    aInfo = stdIdInfo { iiDemand = DemandSig "Strict" "S"
      , iiCpr = CprTop, iiOneShot = OneShot, iiTag = TagSig (Just 0)
      , iiCaf = NoCaf
      , iiInline = InlinePragma 1 Inlinable "match-all"
      , iiUnfold = CoreUnfold "a" True }
    aId = mkId "a" 1 intT aInfo
    bId = mkId "b" 2 intT stdIdInfo
    trueId = mkId "True" 3 (TyConApp boolTyCon []) stdIdInfo
    caseBndr = mkId "scr" 4 (TyConApp boolTyCon []) stdIdInfo
    mainId = mkId "main" 5 intT (stdIdInfo { iiArity = 0, iiCaf = IsCaf })
    castId = mkId "casted" 6 intT stdIdInfo
    altT = CoreAlt (DataAltCon trueDc) [] (CLit (MachInt 1 IntRep))
    altF = CoreAlt (DataAltCon falseDc) [] (CLit (MachInt 0 IntRep))

boolTyCon :: TyCon
boolTyCon = TyCon "Bool" (Unique "tc" 10) 0 [trueDc, falseDc] AlgTyCon

trueDc, falseDc :: DataCon
trueDc = DataCon "True" (Unique "dc" 11) 1 [] [] "Bool"
falseDc = DataCon "False" (Unique "dc" 12) 0 [] [] "Bool"

-- | Canonical sample 'StgModule': a saturated function with explicit
-- captures, an updatable thunk, and a constructor closure.
sampleStgModule :: StgModule
sampleStgModule = StgModule
  { smodName = "Sample"
  , smodTyCons = [boolTyCon]
  , smodBinds =
      [ StgNonRec plusS (StgFun (ClosureInfo ReEntrant [plusS] [LiftedRep, LiftedRep])
          [aS, bS] (SOp "plus" [StgVarArg aS, StgVarArg bS]))
      , StgNonRec thunkS (StgThunk (ClosureInfo Updatable [aS, plusS] [LiftedRep])
          (SApp plusS [StgVarArg aS, StgLitArg (MachInt 1 IntRep)]))
      , StgNonRec conS (StgCon trueDc [])
      ]
  }
  where
    aS = StgId "a" (Unique "v" 1) intT [LiftedRep] stdIdInfo
    bS = StgId "b" (Unique "v" 2) intT [LiftedRep] stdIdInfo
    plusS = StgId "plus" (Unique "v" 90)
      (FunTy intT (FunTy intT intT)) [LiftedRep, LiftedRep] stdIdInfo
    thunkS = StgId "thunk" (Unique "v" 91) intT [LiftedRep] stdIdInfo
    conS = StgId "con" (Unique "v" 92) (TyConApp boolTyCon []) [LiftedRep] stdIdInfo

-- | Canonical sample 'UstgModule': single-slot binders only.
sampleUstgModule :: UstgModule
sampleUstgModule = UstgModule
  { umodName = "Sample"
  , umodTyCons = [boolTyCon]
  , umodBinds =
      [ UstgNonRec plusU (UstgFun (UstgClosure ReEntrant []) [aU, bU]
          (UOp "plus" [UstgVarArg aU, UstgVarArg bU]))
      , UstgNonRec caseU (UstgThunk (UstgClosure Updatable [])
          (UCase (UCon trueDc []) scrU
            [ UstgAlt (DataAltCon trueDc) [] (ULit (MachInt 1 IntRep))
            , UstgAlt DefaultAltCon [] (ULit (MachInt 0 IntRep)) ]))
      ]
  }
  where
    aU = UstgId "a" (Unique "v" 1) intT LiftedRep stdIdInfo
    bU = UstgId "b" (Unique "v" 2) intT LiftedRep stdIdInfo
    plusU = UstgId "plus" (Unique "v" 90)
      (FunTy intT (FunTy intT intT)) LiftedRep stdIdInfo
    caseU = UstgId "cased" (Unique "v" 91) intT LiftedRep stdIdInfo
    scrU = UstgId "scr" (Unique "v" 92) (TyConApp boolTyCon []) LiftedRep stdIdInfo

-- | Canonical sample 'CmmModule': two blocks joined by a conditional
-- jump, using 'Sp'/'Hp' and a widened 'MachOp'.
sampleCmmModule :: CmmModule
sampleCmmModule = CmmModule
  { cmmodName = "Sample"
  , cmmodProcs =
      [ CmmProc "plus_entry" (BlockId 0)
          [ CmmBlock (BlockId 0)
              [ CAssign (CmmReg "r1" W64) (CLoad W64 CSp)
              , CAssign (CmmReg "r2" W64) (CLoad W64 CHp)
              , CStore W64 CSp (CMachOp (MoAdd W64) [CReg (CmmReg "r1" W64), CLitI 1 W64])
              ]
              (CCondJump (CMachOp (MoEq W64) [CReg (CmmReg "r1" W64), CLitI 0 W64])
                (BlockId 1) (BlockId 2))
          , CmmBlock (BlockId 1) [] (CReturn [CReg (CmmReg "r1" W64)])
          , CmmBlock (BlockId 2) [] (CReturn [CLitI 0 W64])
          ]
      ]
  }

-- ------------------------------------------------------------ composition
--
-- Note [FrozenIr composition]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One closed sum over the four resumable phase modules, so a driver
-- (@MstgDriverPipeline@) can freeze, hash, pipe and re-enter a module
-- from any phase through a single deterministic entry point instead
-- of four near-identical per-phase paths. Dispatch on re-entry is by
-- exact 4-byte magic ('tagForMagic'): no prefix or suffix guessing, so
-- a @BCOR@ stream is never silently thawed as STG. Serialization
-- itself lives in 'DualWireCodec' (this module stays dependency-free
-- below @base@ and cannot import it back); this section supplies only
-- the pure composition: tags, magics, extensions, names, counts and
-- the canonical form. Canonicalization sorts 'TyCon' tables by
-- (namespace, unique id, name) -- tycon table order is declaration
-- metadata, not semantics -- while bind and block order (which *is*
-- semantic) is preserved exactly. Two modules differing only in
-- tycon order therefore freeze to identical bytes, and re-entry can
-- refuse any non-canonical byte stream by re-freezing and comparing.

-- | Closed set of resumable phases, in pipeline order.
data PhaseTag = TagCore | TagStg | TagUstg | TagCmm
  deriving (Eq, Ord, Show, Bounded, Enum)

-- | Every phase tag in pipeline order (explicit list: a new phase
-- must be named here and in every tag function below).
allPhaseTags :: [PhaseTag]
allPhaseTags = [TagCore, TagStg, TagUstg, TagCmm]

-- | Short phase name used in fingerprints, file names and errors.
tagName :: PhaseTag -> String
tagName tag = case tag of
  TagCore -> "core"
  TagStg -> "stg"
  TagUstg -> "ustg"
  TagCmm -> "cmm"

-- | 4-byte binary magic naming the phase, as emitted by
-- @DualWireCodec.encodeBinary@ after 'irWireVersion'.
tagMagicOf :: PhaseTag -> String
tagMagicOf tag = case tag of
  TagCore -> coreIrMagic
  TagStg -> stgIrMagic
  TagUstg -> ustgIrMagic
  TagCmm -> cmmIrMagic

-- | Binary file extension for a frozen module of this phase.
tagExtension :: PhaseTag -> String
tagExtension tag = case tag of
  TagCore -> ".bcore"
  TagStg -> ".bstg"
  TagUstg -> ".bustg"
  TagCmm -> ".bcmm"

-- | Resolve a 4-byte magic to its phase. Exact match only: unknown,
-- truncated or padded magics refuse ('Nothing') instead of guessing.
tagForMagic :: String -> Maybe PhaseTag
tagForMagic magic = case magic of
  "BCOR" -> Just TagCore
  "BSTG" -> Just TagStg
  "BUST" -> Just TagUstg
  "BCMM" -> Just TagCmm
  _ -> Nothing

-- | Resolve a file path's binary extension to its phase. The full
-- suffix must match, so @x.bstgx@ and @x.bcor@ refuse.
tagForExtension :: FilePath -> Maybe PhaseTag
tagForExtension path = go allPhaseTags
  where
    go [] = Nothing
    go (tag : rest)
      | tagExtension tag `isSuffixOf` path = Just tag
      | otherwise = go rest

-- | One frozen module from any resumable phase: the single value a
-- composable @ghc | ghc | ghc@ pipeline hands across a freeze/thaw
-- seam without knowing the phase statically.
data FrozenIr
  = FrozenCore CoreModule
  | FrozenStg StgModule
  | FrozenUstg UstgModule
  | FrozenCmm CmmModule
  deriving (Eq, Show)

-- | Phase of a frozen module. Total over every constructor.
frozenTag :: FrozenIr -> PhaseTag
frozenTag frozen = case frozen of
  FrozenCore _ -> TagCore
  FrozenStg _ -> TagStg
  FrozenUstg _ -> TagUstg
  FrozenCmm _ -> TagCmm

-- | Binary magic a re-entry dispatcher peeks at bytes 0-3.
frozenMagic :: FrozenIr -> String
frozenMagic = tagMagicOf . frozenTag

-- | Short phase name of a frozen module.
frozenPhaseName :: FrozenIr -> String
frozenPhaseName = tagName . frozenTag

-- | Source module name carried by the frozen module.
frozenModuleName :: FrozenIr -> String
frozenModuleName frozen = case frozen of
  FrozenCore m -> cmodName m
  FrozenStg m -> smodName m
  FrozenUstg m -> umodName m
  FrozenCmm m -> cmmodName m

-- | Top-level bind count (procedure count for Cmm): the cheap
-- structural summary drivers log without a full traversal.
frozenBindCount :: FrozenIr -> Int
frozenBindCount frozen = case frozen of
  FrozenCore m -> length (cmodBinds m)
  FrozenStg m -> length (smodBinds m)
  FrozenUstg m -> length (umodBinds m)
  FrozenCmm m -> length (cmmodProcs m)

-- | Canonical 'TyCon' order: (namespace, unique id, name). Stable
-- for equal keys, total, and idempotent.
canonicalTyCons :: [TyCon] -> [TyCon]
canonicalTyCons =
  sortBy (comparing (\tc -> (uniqNs (tcUnique tc), uniqId (tcUnique tc), tcName tc)))

-- | Canonical form of a frozen module: tycon tables sorted, every
-- bind, block and procedure left in its original (semantic) order.
-- 'CmmModule' has no tycon table and is already canonical.
frozenCanonical :: FrozenIr -> FrozenIr
frozenCanonical frozen = case frozen of
  FrozenCore m -> FrozenCore m {cmodTyCons = canonicalTyCons (cmodTyCons m)}
  FrozenStg m -> FrozenStg m {smodTyCons = canonicalTyCons (smodTyCons m)}
  FrozenUstg m -> FrozenUstg m {umodTyCons = canonicalTyCons (umodTyCons m)}
  FrozenCmm m -> FrozenCmm m
