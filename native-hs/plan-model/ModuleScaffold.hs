-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-module scaffold assembly: joins one validated Hello tail-call
-- lowering run into the single record the downstream Code emitter consumes.
--
-- The assembly owns no lowering and emits no code: it pins the module
-- context (the enclosing owner, the five methods in @b0@..@b4@ order with
-- per-position info agreement), resolves the callable-import triple and
-- the four statics positions internally from the bound document and
-- tables through 'resolveTailTables' (the single source of truth), and
-- carries the 64-char hash provenance, then reuses
-- 'validateFinishedMethod' with the five methods as their own module
-- context for every structural gate. A binding gate re-lowers the bound
-- document against the same tables and demands equality, so a method body
-- lowered against one layout can never join an assembly bound to another.
-- Anything else — a wrong count or order, a foreign owner, a duplicate
-- @(owner,index)@ declaration, an info index/kind/formal/physical
-- disagreement, a binding disagreement with the five tail targets, a
-- non-triple imports table, a statics table in another layout or carrying
-- @void#@, a method that is not the lowering of the bound tables, or a
-- hash grammar or agreement failure — refuses with 'Left' and yields no
-- assembly.
--
-- The CAF/static registration facts below are admitted DATA for the
-- downstream Code emitter, recorded here so the emitter and this join
-- cannot drift; the emitter owns every byte:
--
-- * the module extends @Code@ with @run(label,Fiber)->int@ and
--   @info(label)->Info@, and its constructor takes
--   @(Info[],Object[],Info[])@ (imported infos, static values,
--   constructor infos), exactly as the current Codegen emits;
-- * each own FUNCTION info is built with an explicit @blockWithFormal@
--   while the @b0@ THUNK uses @thunkBlock@;
-- * function values ride @Pap.ofFunction@;
-- * @stdout@, the own @main2@ CAF value and the canonical @True@ value
--   ride @statics@, while the @main3@ address bytes ride
--   @Addr.staticBytes@;
-- * the six data bindings keep their identities and document order;
-- * the compiler entry is @Main.main@ with formal-1/empty representations.
--
-- 'assembleCollection' joins the same carriers beyond the Hello
-- shape: any entry-method count, any bank geometry the collection
-- profiles admit, general imports/statics/data tables, and any placed
-- entry label. Selection is document-driven (every placed entry
-- resolves against the admitted document inventory with full
-- identities, module-global labels and declared Info); pure bodies
-- adapt through the pure adapter, tail-transfer wrappers lower
-- through the generic tail template with actual resolved
-- sibling/import targets, and frame bodies refuse loudly on the v1.11
-- seam. The geometry travels from the validated request through the
-- shared 'CollectionGeometry' interface and must equal the request's
-- own derivation; the exact-Hello path above is untouched.
module ModuleScaffold
  ( ModuleAssembly (..)
  , StaticFacts (..)
  , helloUnit
  , expectedImports
  , expectedStatics
  , expectedBindings
  , expectedNames
  , expectedDataBindings
  , importUnpack
  , importHPutStr2
  , importRunMainIO1
  , main3Identity
  , stdoutIdentity
  , main2Identity
  , trueIdentity
  , voidIdentity
  , trNameSIdentity
  , moduleIdentity
  , staticFacts
  , checkPos
  , assembleModule
  , CollectionAssembly (..)
  , assembleCollection
  ) where

import Control.Monad (guard, unless, when)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody, adaptPureOp)
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp
    ( FArrayLoad
    , FGetField
    , FLabel
    , FLdcInt
    , FLoadInt
    , FLoadRef
    , FLoadWord
    , FPutField
    , FStoreInt
    , FStoreRef
    , FStoreWord
    )
  , InfoKind (..)
  , MethodInfo
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmDocHash
  , fmInfos
  , fmMaxLocals
  , fmName
  , fmOwner
  , fmSrcHash
  , miCaptureFullWidth
  , miFormalArity
  , miIncomingR
  , miIncomingW
  , miIndex
  , miKind
  , miSavedR
  , miSavedW
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstBind (AstBind)
  , AstBinder
  , AstDoc
  , AstExpr (AstApp, AstCase)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , astItems
  , binderIdent
  )
import ModuleCollection
  ( CollectionGeometry
  , CollectionMethod
  , admitTopIdentity
  , bgCaptureFullWidth
  , bgFormalArity
  , bgIncomingR
  , bgIncomingW
  , bgSavedR
  , bgSavedW
  , cgData
  , cgEntryLabel
  , cgImports
  , cgMethods
  , cgOwner
  , cgStatics
  , cmBinding
  , cmGeometry
  , cmKind
  , cmLabel
  , collectEntryMethods
  , collectionGeometry
  )
import ModuleRequest (ModuleRequest, mrDocHash, mrSrcHash)
import PlanModel
  ( Admission (..)
  , MethodRef (mName)
  , Op (..)
  , Plan (pAdmission, pReserved)
  , TargetBinding (..)
  , WorkerIdent (..)
  , exactReserved
  , mOwner
  , pCode
  , pDocHash
  , pMethod
  , pSrcHash
  , pWorker
  , planDescriptor
  , planGateV15
  , validatePlan
  )
import ModuleTailLower
  ( TailTables (..)
  , lowerHelloTailCalls
  , resolveTailTables
  , tailDescriptor
  , tailEntryLabel
  , tailMaxLocals
  , tailOwner
  , tailTargets
  )

-- | The Hello document unit every scaffold identity lives in, pinned by
-- the lowering header gate (unit @main@, module @Main@). The assembly
-- takes no document, so the unit is carried here, never inferred.
helloUnit :: String
helloUnit = "main"

-- | The single callable import: @unpackCString#@ at imports position 0.
importUnpack :: LM.Identity
importUnpack = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing

-- | @hPutStr2@ at imports position 1.
importHPutStr2 :: LM.Identity
importHPutStr2 = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

-- | @runMainIO1@ at imports position 2.
importRunMainIO1 :: LM.Identity
importRunMainIO1 = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

-- | The pinned callable-import triple in document order: the executable
-- runtime import contract, hence the actual collection ownership.
expectedImports :: [LM.Identity]
expectedImports = [importUnpack, importHPutStr2, importRunMainIO1]

-- | The @main3@ address bytes at statics position 0 in first-use order.
main3Identity :: LM.Identity
main3Identity = LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing

-- | The imported @stdout@ value at statics position 1.
stdoutIdentity :: LM.Identity
stdoutIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

-- | The own @main2@ CAF cell at statics position 2.
main2Identity :: LM.Identity
main2Identity = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing

-- | The canonical @True@ value at statics position 3.
trueIdentity :: LM.Identity
trueIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

-- | The four scaffold statics in first-use order across @b0@..@b4@.
expectedStatics :: [LM.Identity]
expectedStatics = [main3Identity, stdoutIdentity, main2Identity, trueIdentity]

-- | The erased external: @void#@ has no physical value and is admitted
-- in neither table.
voidIdentity :: LM.Identity
voidIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- | The @TrNameS@ constructor identity behind the @$trModule3@ and
-- @$trModule1@ statics.
trNameSIdentity :: LM.Identity
trNameSIdentity = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "TrNameS" "d" Nothing Nothing

-- | The @Module@ constructor identity behind the @$trModule@ static.
moduleIdentity :: LM.Identity
moduleIdentity = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "Module" "d" Nothing Nothing

-- | The five tail bindings in @b0@..@b4@ document order, projected from
-- 'tailTargets' so the lowering order and this join cannot drift.
expectedBindings :: [LM.Identity]
expectedBindings =
  [ LM.Identity "binding" helloUnit modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

-- | The five method names in document order.
expectedNames :: [String]
expectedNames = [method | (_, _, method) <- tailTargets]

-- | The six data bindings the Hello inventory keeps, in document order:
-- the three interned strings (@$trModule2@, @$trModule4@, @main3@) then
-- the three constructor statics (@$trModule3@, @$trModule1@, @$trModule@).
expectedDataBindings :: [LM.Identity]
expectedDataBindings =
  [ LM.Identity "binding" helloUnit "Main" name "v" Nothing Nothing
  | name <- ["$trModule2", "$trModule4", "main3", "$trModule3", "$trModule1", "$trModule"]
  ]

-- | Downstream Code-emitter registration facts, admitted as DATA: which
-- identities ride the CAF cell, the value statics and the address bytes,
-- which constructor identities back the constructor statics, and the six
-- data bindings in document order.
data StaticFacts = StaticFacts
  { sfMain2Caf :: LM.Identity
  , sfStdout :: LM.Identity
  , sfTrueVal :: LM.Identity
  , sfMain3Addr :: LM.Identity
  , sfTrNameS :: LM.Identity
  , sfModuleCon :: LM.Identity
  , sfDataOrder :: [LM.Identity]
  } deriving (Eq, Show)

-- | The pinned registration facts for the Hello scaffold.
staticFacts :: StaticFacts
staticFacts = StaticFacts
  { sfMain2Caf = main2Identity
  , sfStdout = stdoutIdentity
  , sfTrueVal = trueIdentity
  , sfMain3Addr = main3Identity
  , sfTrNameS = trNameSIdentity
  , sfModuleCon = moduleIdentity
  , sfDataOrder = expectedDataBindings
  }

-- | One joined module: the enclosing owner, the carried hash provenance,
-- the imports and statics tables as supplied, the resolved table
-- positions, the five validated methods in @b0@..@b4@ order, and the
-- downstream registration facts.
data ModuleAssembly = ModuleAssembly
  { asmOwner :: String
  , asmDocHash :: String
  , asmSrcHash :: String
  , asmImports :: [LM.Identity]
  , asmStatics :: [LM.Identity]
  , asmTables :: TailTables
  , asmMethods :: [FinishedMethod]
  , asmFacts :: StaticFacts
  } deriving (Eq, Show)

-- | Join one validated lowering run: document hash, source hash, the
-- lowered document, imports table, statics table, five methods. Hashes
-- are carried, never computed, and every joined method must carry exactly
-- the bound hashes: grammar alone never admits foreign provenance. The
-- scaffold tables resolve internally through 'resolveTailTables', the
-- single source of truth, and the binding gate re-lowers the bound
-- document against the same tables and demands equality: a method body
-- lowered against one layout can never join an assembly bound to another,
-- so the emitted @ldc@ indices stay bound to the actual same table
-- layout. Refuses every other scaffold disagreement, then reuses
-- 'validateFinishedMethod' with the methods as their own module context,
-- so no second info map is hardcoded here.
assembleModule :: String -> String -> AstDoc -> [LM.Identity] -> [LM.Identity] -> [FinishedMethod] -> Either String ModuleAssembly
assembleModule docHash srcHash doc importsTable staticsTable methods = do
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  checkHashAgreement docHash srcHash methods
  tables <- resolveTailTables doc importsTable staticsTable
  unless (importsTable == expectedImports)
    (Left "scaffold imports table is not the callable triple in document order")
  unless (ttUnpack tables == 0 && ttHPutStr2 tables == 1 && ttRunMainIO1 tables == 2)
    (Left "scaffold imports positions are not the callable triple positions")
  checkPos "main3" staticsTable (ttMain3Addr tables) main3Identity
  checkPos "stdout" staticsTable (ttStdout tables) stdoutIdentity
  checkPos "main2" staticsTable (ttMain2Val tables) main2Identity
  checkPos "True" staticsTable (ttTrueVal tables) trueIdentity
  fresh <- lowerHelloTailCalls docHash srcHash doc importsTable staticsTable
  unless (length methods == 5)
    (Left "scaffold expects exactly the five tail methods b0..b4")
  unless (map fmName methods == expectedNames)
    (Left "scaffold methods are not b0..b4 in document order")
  mapM_ checkOwner methods
  unless (map fmBinding methods == expectedBindings)
    (Left "scaffold bindings disagree with the five tail targets")
  checkDuplicateDecls methods
  mapM_ (uncurry checkMethod) (zip methods [0 :: Int ..])
  let provided = map fmBinding methods
      labelMap = zip provided ([0, 1, 2, 3, 4] :: [Integer])
  mapM_ (validateFinishedMethod provided labelMap methods) methods
  unless (fresh == methods)
    (Left "scaffold methods are not the lowering of the bound tables")
  pure (ModuleAssembly tailOwner docHash srcHash importsTable staticsTable tables methods staticFacts)

-- | Every joined method lives under the single scaffold owner.
checkOwner :: FinishedMethod -> Either String ()
checkOwner m =
  unless (fmOwner m == tailOwner)
    (Left ("foreign method owner: " ++ fmOwner m))

-- | Module info uniqueness: every declared info belongs to exactly one
-- @(owner,index)@ declaration across the joined methods. Checked before
-- the per-method agreement so a duplicated index names this gate.
checkDuplicateDecls :: [FinishedMethod] -> Either String ()
checkDuplicateDecls methods = do
  let decls = [(fmOwner m, miIndex info) | m <- methods, info <- fmInfos m]
  unless (nub decls == decls)
    (Left "scaffold carries a duplicate (owner,index) info declaration")

-- | Per-method scaffold agreement at @bN@ position @n@: the shared
-- descriptor and local count, the single tail entry label, and exactly
-- one owned info whose index, kind and formal arity are pinned (@b0@ is
-- the THUNK of formal 0, the rest are FUNCTIONs of formal 1). Every
-- physical word count is pinned at zero: saturated tail calls pass no
-- incoming or saved words, and no info captures a full word. A @VOID@
-- formal counts toward the formal arity but passes no physical word, so
-- it never admits a nonzero count here.
checkMethod :: FinishedMethod -> Int -> Either String ()
checkMethod m n = do
  let ctx = "scaffold." ++ fmName m
  unless (fmDescriptor m == tailDescriptor)
    (Left ("method descriptor disagrees at " ++ ctx))
  unless (fmMaxLocals m == tailMaxLocals)
    (Left ("method max_locals disagrees at " ++ ctx))
  case fmCode m of
    (FLabel entry : _) | entry == tailEntryLabel -> pure ()
    _ -> Left ("method misses the single tail entry label at " ++ ctx)
  case fmInfos m of
    [info] -> do
      unless (miIndex info == n)
        (Left ("info index disagrees at " ++ ctx))
      unless (miKind info == expectedKind n)
        (Left ("info kind disagrees at " ++ ctx))
      unless (miFormalArity info == expectedArity n)
        (Left ("info arity disagrees at " ++ ctx))
      unless (miIncomingW info == 0)
        (Left ("info incoming_w disagrees at " ++ ctx))
      unless (miIncomingR info == 0)
        (Left ("info incoming_r disagrees at " ++ ctx))
      unless (miSavedW info == 0)
        (Left ("info saved_w disagrees at " ++ ctx))
      unless (miSavedR info == 0)
        (Left ("info saved_r disagrees at " ++ ctx))
      unless (not (miCaptureFullWidth info))
        (Left ("info capture disagrees at " ++ ctx))
    _ -> Left ("method does not declare exactly one info at " ++ ctx)

-- | Pinned info kind by @bN@ position: only @b0@ is a THUNK.
expectedKind :: Int -> InfoKind
expectedKind 0 = Thunk
expectedKind _ = Function

-- | Pinned formal arity by @bN@ position: only @b0@ takes no formals.
expectedArity :: Int -> Int
expectedArity 0 = 0
expectedArity _ = 1

-- | Hash agreement: every joined method carries exactly the bound
-- document and source hashes. Grammar alone never admits a method
-- recorded under different provenance.
checkHashAgreement :: String -> String -> [FinishedMethod] -> Either String ()
checkHashAgreement docHash srcHash methods = do
  unless (all ((== docHash) . fmDocHash) methods)
    (Left "scaffold method doc_sha256 disagrees with the bound document hash")
  unless (all ((== srcHash) . fmSrcHash) methods)
    (Left "scaffold method source_sha256 disagrees with the bound source hash")

-- | Pin one internally resolved table position: the wanted identity must
-- sit exactly where the resolved position addresses it, so the method
-- bodies' emitted @ldc@ indices stay bound to the actual same table
-- layout. A negative index refuses instead of throwing on '(!!)'.
checkPos :: String -> [LM.Identity] -> Int -> LM.Identity -> Either String ()
checkPos what table pos want =
  unless (0 <= pos && pos < length table && table !! pos == want)
    (Left ("scaffold statics layout disagrees at " ++ what))

-- | Exact carrier hash grammar, mirroring the finished-method side:
-- 64 lowercase hex characters, carried but never computed here.
checkHex :: String -> String -> Either String ()
checkHex ctx text =
  unless (length text == 64 && all isLowerHexChar text)
    (Left (ctx ++ " is not 64 lowercase hex characters"))
  where
    isLowerHexChar c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | One joined generic collection: the module owner, the carried hash
-- provenance, the shared geometry the join agreed against the
-- validated request, the entry methods in module-global order, and the
-- single joined CAF registration (registry binding, statics slot and
-- info slot). The canonical CAF key itself renders Java-side from the
-- binding; Haskell records the placement the Loader cells.
data CollectionAssembly = CollectionAssembly
  { cAsmOwner :: String
  , cAsmDocHash :: String
  , cAsmSrcHash :: String
  , cAsmGeometry :: CollectionGeometry
  , cAsmMethods :: [FinishedMethod]
  , cAsmCafBinding :: LM.Identity
  , cAsmCafStatics :: Int
  , cAsmCafInfo :: Int
  } deriving (Eq, Show)

-- | Join one generic collection beyond the Hello shape: the bound
-- document, the shared geometry, the validated request it was derived
-- from, and one supplied entry method per placement in module-global
-- order. The geometry must equal the request's own derivation, so a
-- caller geometry can never smuggle a foreign layout in; placed
-- entries resolve against the admitted document inventory with full
-- identities, module-global labels and declared Info, so a body
-- recorded under a foreign layout can never join an assembly bound
-- to another. The bound backend entry plans re-adapt per content:
-- pure bodies through the pure body adapter (tail-transfer and frame
-- bodies refuse there with their owning seam named), tail-transfer
-- wrappers through the generic tail template with actual resolved
-- sibling/import targets, and frame bodies take the bounded
-- continuation path (non-matching shapes still refuse loudly on the
-- v1.11 seam); the supplied methods must equal that re-adaptation.
-- Then every structural gate reuses 'validateFinishedMethod' with the
-- methods as their own module context. Anything else -- a count, name,
-- owner, binding, table, entry, target or CAF disagreement, a per-method
-- geometry disagreement, or a re-adaptation mismatch -- refuses with
-- 'Left' and yields no assembly. The exact-Hello path above is
-- untouched; this profile only opens the method count, the info
-- geometry and the table layout.
assembleCollection
  :: AstDoc
  -> CollectionGeometry
  -> ModuleRequest
  -> [FinishedMethod]
  -> Either String CollectionAssembly
assembleCollection doc geo req methods = do
  derived <- collectionGeometry req
  unless (derived == geo)
    (Left "collection geometry disagrees with the validated request")
  let docHash = mrDocHash req
      srcHash = mrSrcHash req
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  checkHashAgreement docHash srcHash methods
  placed <- collectEntryMethods doc req
  mapM_ (checkPlacedPlan docHash srcHash (cgOwner geo)) placed
  fresh <- mapM (adaptPlaced doc geo placed) placed
  let placements = cgMethods geo
  unless (length methods == length placements)
    (Left "collection expects one entry method per placed binding")
  unless (map fmName methods == ["b" ++ show (cmLabel cm) | cm <- placements])
    (Left "collection methods are not the placed entry labels in module-global order")
  mapM_ (checkCollectionOwner (cgOwner geo)) methods
  unless (map fmBinding methods == map cmBinding placements)
    (Left "collection bindings disagree with the placed methods")
  checkDuplicateDecls methods
  checkCollectionTables geo
  checkCollectionEntry geo
  (cafBinding, cafStatics, cafInfo) <- joinCollectionCaf geo methods
  mapM_ (checkPlacedMethod (cgStatics geo)) (zip placements methods)
  let provided = map cmBinding placements
      labelMap = zip provided (map cmLabel placements)
  mapM_ (validateFinishedMethod provided labelMap methods) methods
  unless (fresh == methods)
    (Left "collection methods are not the adaptation of the bound entry plans")
  pure (CollectionAssembly (cgOwner geo) docHash srcHash geo methods cafBinding cafStatics cafInfo)

-- | Every joined method lives under the collection owner.
checkCollectionOwner :: String -> FinishedMethod -> Either String ()
checkCollectionOwner owner m =
  unless (fmOwner m == owner)
    (Left ("foreign method owner: " ++ fmOwner m))

-- | Every bound entry plan agrees with the request it rides: its own
-- method ref names the collection owner, and its hashes bind the bound
-- document. The producer already pins this at admission; the join
-- re-pins it so a hand-built request cannot smuggle a foreign plan in.
checkPlacedPlan :: String -> String -> String -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String ()
checkPlacedPlan docHash srcHash owner (_, _, plan, _) = do
  unless (mOwner (pMethod plan) == owner)
    (Left ("collection entry plan owner disagrees with the module owner: " ++ mOwner (pMethod plan)))
  unless (pDocHash plan == docHash && pSrcHash plan == srcHash)
    (Left "collection entry plan hashes differ from the request")

-- | One resolved wrapper-transfer target: a placed sibling method by
-- its module-global label, or a declared request import by its table
-- position. Both resolve against the actual collection tables, never
-- against numbers the plan records.
data WrapperTarget
  = SiblingTarget Integer
  | ImportTarget Int
  deriving (Eq, Show)

-- | Content classes of one entry plan. Pure bodies adapt through the
-- pure body adapter; tail-transfer bodies lower through the generic
-- tail template below; frame bodies refuse on the v1.11 seam.
isTailOp :: Op -> Bool
isTailOp (OGetOwnInfo _) = True
isTailOp OPutNext = True
isTailOp _ = False

isFrameOp :: Op -> Bool
isFrameOp (OReserve _ _) = True
isFrameOp OReserveFailed = True
isFrameOp OPushW = True
isFrameOp OPushInfo = True
isFrameOp OPopInfo = True
isFrameOp OPopW = True
isFrameOp (OGetCalleeInfo _) = True
isFrameOp (OResumeInfo _) = True
isFrameOp _ = False

-- | Adapt one bound entry plan with its actual resolved context. Pure
-- bodies re-adapt through the pure body adapter (tail-transfer and
-- frame bodies refuse there with their owning seam named, exactly as
-- before); tail-transfer wrappers lower through the generic tail
-- template with the actual resolved targets; frame bodies take the
-- bounded continuation path ('continueOrRefuse') and otherwise refuse
-- loudly on the v1.11 reserve/resume seam. No allocation or frame
-- protocol is introduced, and no JVM escape is invented: the template
-- reuses only the admitted table-window, bank-store and dispatch
-- shapes the validators already accept.
adaptPlaced :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String FinishedMethod
adaptPlaced doc geo placed (ident, label, plan, infos) =
  case (any isTailOp (pCode plan), any isFrameOp (pCode plan)) of
    (_, True) -> continueOrRefuse doc geo placed (ident, label, plan, infos)
    (True, False) -> do
      targets <- resolveWrapperTargets geo (cgMethods geo) ident plan
      adaptTailWrapper geo targets ident label infos plan
    (False, False) -> adaptPureBody ident label infos plan

-- | Resolve every tail-transfer target of one wrapper plan against
-- the actual collection. Sibling targets resolve by full identity
-- with the recorded method ref pinned to the placed @(owner,
-- b<label>)@; external targets resolve by full identity to their
-- imports-table position. A target naming nothing the module
-- provides, or a recorded method ref disagreeing with the placed
-- method, refuses: the join never invents a target.
resolveWrapperTargets
  :: CollectionGeometry
  -> [CollectionMethod]
  -> LM.Identity
  -> Plan
  -> Either String [(TargetBinding, WrapperTarget)]
resolveWrapperTargets geo placements ident plan =
  mapM resolveOne [tb | OGetOwnInfo tb <- pCode plan]
  where
    ctx = "collection wrapper target (" ++ LM.prettyIdentity ident ++ ")"
    resolveOne tb = do
      let target = LM.Identity (tbEntity tb) (tbUnit tb) (tbModule tb)
            (tbName tb) (tbNs tb) (fmap fromInteger (tbOrd tb)) (tbParent tb)
      case [cm | cm <- placements, cmBinding cm == target] of
        [cm] -> do
          unless (mOwner (tbMethod tb) == cgOwner geo
              && mName (tbMethod tb) == "b" ++ show (cmLabel cm))
            (Left (ctx ++ ": recorded target disagrees with the placed method: "
              ++ LM.prettyIdentity target))
          Right (tb, SiblingTarget (cmLabel cm))
        [] -> case [n | (n, imp) <- zip [0 :: Int ..] (cgImports geo), imp == target] of
          [found] -> Right (tb, ImportTarget found)
          _ -> Left (ctx ++ ": target resolves to nothing the module provides: "
            ++ LM.prettyIdentity target)
        _ -> Left (ctx ++ ": target matches more than one placed method: "
          ++ LM.prettyIdentity target)

-- | Lower one tail-transfer wrapper plan through the generic tail
-- template with its actual resolved targets. Every other op maps
-- through the pure adapter one by one (transfer-operand loads replay
-- as dead loads: they are plan-level stack discipline for the
-- transfer, and the transfer itself is the @setNext@ window below);
-- @OGetOwnInfo@ becomes the owned table-window load plus the fiber
-- @next@ write against the resolved sibling label or import
-- position; @OPutNext@ is the consumed transfer marker. The method
-- carries its declared info, the plan descriptor and the bound
-- hashes; the local count covers every slot the emitted code
-- touches. Anything the template cannot carry refuses here.
--
-- Sibling-targeted wrappers run the frozen 'validatePlan' gate
-- unchanged. Import-targeted wrappers cannot: the frozen target
-- gate pins own owner/unit/module, which no genuine import target
-- can satisfy by construction. They run 'checkImportWrapper'
-- instead -- the mirrored frozen top checks (owner/name shape,
-- exact reserved slots, admission agreement, the @v1.5@ tail gate,
-- exactly one transfer plus one @put_next@) with the frozen
-- ownership rule replaced by the strictly resolving import gate
-- below (full-identity table membership plus int-range/parent
-- discipline). The frozen guard itself is untouched, and no target
-- is ever rewritten to fit it.
adaptTailWrapper :: CollectionGeometry -> [(TargetBinding, WrapperTarget)] -> LM.Identity -> Integer -> [MethodInfo] -> Plan -> Either String FinishedMethod
adaptTailWrapper geo targets ident label infos plan = do
  checkTailIdentity ident label plan
  case [tb | (tb, ImportTarget _) <- targets] of
    [] -> validatePlan plan
    _ : _ -> checkImportWrapper targets ident plan
  code <- concat <$> mapM (adaptTailOp geo targets ident) (pCode plan)
  unless (not (null code))
    (Left ("collection wrapper method without code: " ++ LM.prettyIdentity ident))
  Right (FinishedMethod ident (cgOwner geo) (mName (pMethod plan)) planDescriptor
    (pDocHash plan) (pSrcHash plan) (emittedMaxLocals code) infos code)

-- | Frozen top-gate mirror for one import-targeted wrapper plan: the
-- worker identity is nonempty, the method names the collection
-- owner under the @"b"@-label law, the reserved slots are exactly
-- receiver plus fiber, the admission agrees with the plan worker and
-- hashes, the gate is exactly @native-plan-v1.5@ (the only gate the
-- frozen vocabulary admits tail ops under), and the plan carries
-- exactly one resolved transfer plus one @put_next@. Each import
-- target then passes the mirrored frozen target discipline
-- (int-range ord, no parent). Per-op mapping stays with the frozen
-- pure adapter; the emitted code stays bound downstream by
-- 'validateFinishedMethod' plus byte-equality against this same
-- template.
checkImportWrapper :: [(TargetBinding, WrapperTarget)] -> LM.Identity -> Plan -> Either String ()
checkImportWrapper targets ident plan = do
  let ctx = "collection wrapper (" ++ LM.prettyIdentity ident ++ ")"
      worker = pWorker plan
      method = pMethod plan
      admission = pAdmission plan
  unless (all (not . null) [wUnit worker, wModule worker, wName worker, wNs worker])
    (Left (ctx ++ ": worker has an empty identity string"))
  unless (take 3 (mOwner method) == "hs/" && '.' `notElem` mOwner method && length (mOwner method) > 3)
    (Left (ctx ++ ": method owner is not hs/<unit>/<module slash>"))
  unless (take 1 (mName method) == "b" && length (mName method) > 1)
    (Left (ctx ++ ": method name is not b<label>"))
  unless (pReserved plan == exactReserved)
    (Left (ctx ++ ": reserved is not exactly [receiver 0, fiber 1]"))
  unless (aWorker admission == worker)
    (Left (ctx ++ ": admission worker differs from plan worker"))
  unless (aDocHash admission == pDocHash plan && aSrcHash admission == pSrcHash plan)
    (Left (ctx ++ ": admission hashes differ from plan hashes"))
  unless (aGate admission == planGateV15)
    (Left (ctx ++ ": admission gate is not native-plan-v1.5"))
  unless (length targets == 1)
    (Left (ctx ++ ": wrapper has not exactly one resolved transfer target"))
  unless (length [() | OPutNext <- pCode plan] == 1)
    (Left (ctx ++ ": wrapper has not exactly one put_next"))
  mapM_ (checkImportTarget ctx) [tb | (tb, ImportTarget _) <- targets]

-- | Mirrored frozen target discipline for one resolved import
-- target: no parent on @ns=v@, ord inside the wire int32 range. Full
-- identity agreement is already enforced by the imports-table
-- resolution that produced the target; these two rules mirror the
-- frozen gate arms that table equality alone cannot see (a wrapped
-- out-of-range ord, a smuggled parent).
checkImportTarget :: String -> TargetBinding -> Either String ()
checkImportTarget ctx tb = do
  unless (tbParent tb == Nothing)
    (Left (ctx ++ ": parent admitted on ns=v import target"))
  case tbOrd tb of
    Just n | n < 0 || n > 2147483647 ->
      Left (ctx ++ ": import target ord out of int range")
    _ -> Right ()

-- | Boundary agreement for one tail-wrapper plan, mirroring the pure
-- adapter's boundary (which stays untouched): the full placed
-- identity resolves to the plan worker, and the plan method names
-- the module-global label.
checkTailIdentity :: LM.Identity -> Integer -> Plan -> Either String ()
checkTailIdentity ident label plan = do
  let ctx = "collection wrapper (" ++ LM.prettyIdentity ident ++ ")"
  unless (LM.identEntity ident == "binding")
    (Left (ctx ++ ": identity entity is not binding"))
  let worker = pWorker plan
  unless (LM.identUnit ident == wUnit worker
      && LM.identModule ident == wModule worker
      && LM.identName ident == wName worker
      && LM.identNs ident == wNs worker)
    (Left (ctx ++ ": plan worker disagrees with the placed identity"))
  unless (mName (pMethod plan) == "b" ++ show label)
    (Left (ctx ++ ": plan method is not the module-global label"))

-- | Map one wrapper-plan op to its finished carrier ops: transfer ops
-- through the resolved-target template, the consumed @OPutNext@
-- marker to nothing, and every pure physical op through the existing
-- pure mapping.
adaptTailOp :: CollectionGeometry -> [(TargetBinding, WrapperTarget)] -> LM.Identity -> Op -> Either String [FinishedOp]
adaptTailOp geo targets ident op = case op of
  OGetOwnInfo tb -> case lookup tb targets of
    Just target -> Right (tailTransferOps (cgOwner geo) target)
    Nothing -> Left ("collection wrapper target without a resolution: "
      ++ LM.prettyIdentity ident)
  OPutNext -> Right []
  _ -> (: []) <$> adaptPureOp op

-- | The generic tail-transfer window against the actual owner: load
-- the resolved sibling info (or declared import) through the owned
-- table-read window and point the fiber at it. The shapes replay the
-- established tail lowering (info/import load plus @setNext@) with
-- actual positions, so the table-window and field validators see
-- exactly the Codegen shapes they admit.
tailTransferOps :: String -> WrapperTarget -> [FinishedOp]
tailTransferOps owner target =
  [FLoadRef 1] ++ window ++ [FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"]
  where
    window = case target of
      SiblingTarget targetLabel ->
        [ FLoadRef 0
        , FGetField owner "infos" "[Lghcjvm/rts/Info;"
        , FLdcInt (fromInteger targetLabel)
        , FArrayLoad
        ]
      ImportTarget importIndex ->
        [ FLoadRef 0
        , FGetField owner "imports" "[Lghcjvm/rts/Info;"
        , FLdcInt importIndex
        , FArrayLoad
        ]

-- | Physical local count for one lowered wrapper method: the receiver
-- plus the fiber, plus every slot the emitted code touches. Long
-- (word-bank) locals occupy two slots -- a @long@ at slot 4 needs six
-- locals, not five -- matching the frozen frame layout (@SlotDecl@
-- @cat 2@ pairs 2-3, 4-5 and 6-7) and the @checkSlots@ interval rule;
-- reference and int locals occupy one. The count derives from the
-- emitted code itself, never from a second table, so the slot bound
-- always agrees with what the method reads and writes.
emittedMaxLocals :: [FinishedOp] -> Int
emittedMaxLocals code = maximum (2 : concatMap opSlots code)
  where
    opSlots (FLoadWord slot) = [slot + 2]
    opSlots (FLoadRef slot) = [slot + 1]
    opSlots (FLoadInt slot) = [slot + 1]
    opSlots (FStoreWord slot) = [slot + 2]
    opSlots (FStoreRef slot) = [slot + 1]
    opSlots (FStoreInt slot) = [slot + 1]
    opSlots _ = []

-- | One bounded continuation call: a result-using caller that tail
-- shapes cannot carry. The callee resolves to exactly one placed
-- sibling method (with its module-global label), and the resume is
-- the entry's own symbolic resume reference. The callee method
-- itself joins the collection normally through the pure adapter;
-- this record only names what the continuation would transfer to
-- and resume from.
data ContinueCall = ContinueCall
  { ccCallee :: LM.Identity
  , ccCalleeLabel :: Integer
  , ccResume :: String
  } deriving (Eq, Show)

-- | Frame bodies take the bounded continuation path before the
-- owning-seam refusal below: a body matching 'matchContinue' lowers
-- through 'lowerContinue' (which reports the exact missing-carrier
-- gap), while any other frame body refuses loudly on the v1.11
-- reserve/resume seam with its seam named.
continueOrRefuse :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String FinishedMethod
continueOrRefuse doc geo placed entry@(ident, _, plan, _) =
  case matchContinue doc geo placed entry of
    Just spec -> lowerContinue geo entry spec
    Nothing -> Left (frameRefusal ident plan)

-- | Bounded continuation admission from actual bound artifacts: the
-- entry plan is frame-shaped with exactly one sibling callee and one
-- resume reference (never a tail transfer), the callee resolves to
-- exactly one placed method whose own bound plan is pure (a
-- classifier-admitted worker body, which joins through the pure
-- adapter on its own placement), and the caller's own document body
-- is a case on that callee with printable string candidates. Purity
-- of the callee reuses the classifier verdict transitively: only a
-- (False, False) bound plan admits. Anything else is not the
-- continuation shape and falls back to the owning-seam refusal.
matchContinue :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Maybe (ContinueCall, [(String, Int)])
matchContinue doc geo placed (ident, label, plan, infos) = do
  call <- matchContinueCall geo placed ident label plan infos
  strings <- matchMainCase doc geo ident (ccCallee call)
  Just (call, strings)

-- | Plan-level half of the continuation match: boundary agreement
-- through the shared tail-identity gate, exactly one FUNCTION info
-- (placements never carry RETURN_POINT infos), no tail ops, at
-- least one pushed info (the resume reference), exactly one sibling
-- callee with recorded-method agreement against its placed label,
-- and a pure bound callee plan. Ord discipline mirrors the frozen
-- target gate (int32 range) because the placed-identity equality
-- below wraps before comparing.
matchContinueCall :: CollectionGeometry -> [(LM.Identity, Integer, Plan, [MethodInfo])] -> LM.Identity -> Integer -> Plan -> [MethodInfo] -> Maybe ContinueCall
matchContinueCall geo placed ident label plan infos = do
  case checkTailIdentity ident label plan of
    Right () -> Just ()
    Left _ -> Nothing
  case infos of
    [info] -> guard (miKind info == Function)
    _ -> Nothing
  guard (not (any isTailOp (pCode plan)))
  guard (not (null [() | OPushInfo <- pCode plan]))
  (tb, resume) <- case ([tb | OGetCalleeInfo tb <- pCode plan], [name | OResumeInfo name <- pCode plan]) of
    ([single], [name]) -> Just (single, name)
    _ -> Nothing
  guard (case tbOrd tb of Just n -> 0 <= n && n <= 2147483647; Nothing -> True)
  let target = LM.Identity (tbEntity tb) (tbUnit tb) (tbModule tb)
        (tbName tb) (tbNs tb) (fmap fromInteger (tbOrd tb)) (tbParent tb)
  calleeLabel <- case [label' | (ident', label', _, _) <- placed, ident' == target] of
    [unique] -> Just unique
    _ -> Nothing
  guard (mOwner (tbMethod tb) == cgOwner geo && mName (tbMethod tb) == "b" ++ show calleeLabel)
  boundPlan <- lookup target [(i, p) | (i, _, p, _) <- placed]
  guard (not (any isTailOp (pCode boundPlan) || any isFrameOp (pCode boundPlan)))
  Just (ContinueCall target calleeLabel resume)

-- | Document-level half of the continuation match, derived from the
-- actual bound document (never a caller list): the caller's own
-- top-level body is a case whose scrutinee applies the resolved
-- callee, and the module carries printable string candidates in its
-- data bindings. Arm details stay with the future emission step;
-- this gate only admits the casing shape.
matchMainCase :: AstDoc -> CollectionGeometry -> LM.Identity -> LM.Identity -> Maybe [(String, Int)]
matchMainCase doc geo caller callee = do
  body <- callerBody doc caller
  case body of
    AstCase (AstApp fun _) _ _ _ -> do
      funIdent <- astTopIdent fun
      guard (funIdent == callee)
    _ -> Nothing
  stringTable doc geo

-- | The caller's own closure body from the bound document: exactly
-- one top-level item admitted under the caller's full identity.
callerBody :: AstDoc -> LM.Identity -> Maybe AstExpr
callerBody doc ident = case filter isCaller (astItems doc) of
  [AstBindGroup False [AstBind _ rhs]] -> case rhs of
    AstClosure _ _ _ _ body _ _ -> Just body
    _ -> Nothing
  _ -> Nothing
  where
    isCaller item = case itemBinder item of
      Just binder -> case admitTopIdentity "continuation.caller" binder of
        Right (full, _) -> full == ident
        Left _ -> False
      Nothing -> False

-- | The bound binder of one top-level item, if it binds exactly one.
itemBinder :: AstItem -> Maybe AstBinder
itemBinder item = case item of
  AstString binder _ -> Just binder
  AstBindGroup _ [AstBind binder _] -> Just binder
  _ -> Nothing

-- | Full identity of a top-level value reference: @binding@ entity,
-- @v@ namespace, no ordinal, no parent. Anything else (locals,
-- constructors, qualified shapes) is not a resolvable callee.
astTopIdent :: AstIdent -> Maybe LM.Identity
astTopIdent ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
    Just (LM.Identity "binding" unit modul name "v" Nothing Nothing)
  _ -> Nothing

-- | Printable string candidates from the actual document: every
-- string item resolved to its data-binding position. Strings ride
-- the data bindings (address cells), never the statics table, so
-- the positions below are data positions. At least one candidate
-- is required: a print continuation with nothing to print is not
-- the admitted shape.
stringTable :: AstDoc -> CollectionGeometry -> Maybe [(String, Int)]
stringTable doc geo = do
  rows <- mapM stringRow [item | item <- astItems doc, isString item]
  guard (not (null rows))
  Just rows
  where
    isString (AstString _ _) = True
    isString _ = False
    stringRow (AstString binder bytes) =
      case admitTopIdentity "continuation.string" binder of
        Right (full, _) -> case [n | (n, have) <- zip [0 :: Int ..] (cgData geo), have == full] of
          [found] -> Just (bytes, found)
          _ -> Nothing
        Left _ -> Nothing
    stringRow _ = Nothing

-- | Lower one matched continuation up to the frame-stack wall. The
-- pure entry prefix replays through the frozen pure adapter (any
-- non-pure prefix op refuses there), and the first frame op stops
-- the lowering with the exact gap: the five frame-stack carriers
-- (@reserve@, @reserve_failed@, @push_w@, @pop_info@, @pop_w@) have
-- no 'FinishedOp' vocabulary, and print strings additionally need
-- a data-table read window. The report carries the resolved callee
-- (sibling label plus declared FUNCTION geometry), the derived
-- resume geometry (one incoming result word, saved counts from the
-- entry's own pushes) and the resolved string table, so the
-- coordinated Java replay step has the exact landing spec. The
-- entry owns reserve-before-mutation: the refusal fires at the
-- first frame op, before any push, bank or transfer mutation could
-- emit.
lowerContinue :: CollectionGeometry -> (LM.Identity, Integer, Plan, [MethodInfo]) -> (ContinueCall, [(String, Int)]) -> Either String FinishedMethod
lowerContinue geo (ident, label, plan, _) (call, strings) = do
  mapM_ adaptPureOp (takeWhile (not . isFrameOp) (pCode plan))
  firstOp <- case dropWhile (not . isFrameOp) (pCode plan) of
    (op : _) -> Right op
    [] -> Left ("continuation entry without a frame op: " ++ LM.prettyIdentity ident)
  let savedW = length [() | OPushW <- pCode plan]
      savedR = length [() | OPushInfo <- pCode plan] - 1
  Left ("collection continuation needs frame-stack carriers in "
    ++ cgOwner geo ++ ": "
    ++ LM.prettyIdentity ident ++ " b" ++ show label
    ++ " calls " ++ LM.prettyIdentity (ccCallee call)
    ++ " b" ++ show (ccCalleeLabel call)
    ++ " resume " ++ ccResume call
    ++ " incoming 1W/0R saved " ++ show savedW ++ "W/" ++ show savedR ++ "R"
    ++ " strings " ++ show strings
    ++ " stops at " ++ frameOpName firstOp
    ++ ": missing FinishedOp carriers reserve/reserve_failed/push_w/pop_info/pop_w"
    ++ " and a data-table read window for print strings;"
    ++ " the coordinated Java replay step must land first")

-- | Diagnostic name of one frame op, mirroring the frozen frame-op
-- vocabulary. Gating uses 'isFrameOp'; this only names the wall
-- the continuation lowering stops at.
frameOpName :: Op -> String
frameOpName op = case op of
  OReserve _ _ -> "reserve"
  OReserveFailed -> "reserve_failed"
  OPushW -> "push_w"
  OPushInfo -> "push_info"
  OPopInfo -> "pop_info"
  OPopW -> "pop_w"
  OGetCalleeInfo _ -> "get_callee_info"
  OResumeInfo _ -> "resume_info"
  _ -> "non-frame op"

-- | Refuse one frame-carrying wrapper body loudly on its owning seam.
-- Resume labels name resume blocks whose module-global labels are not
-- on the request wire (per-block globals stay producer-internal), so
-- there is no actual resume context to resolve on this seam: the v1.11
-- reserve/resume frame seam owns these bodies, never this join.
frameRefusal :: LM.Identity -> Plan -> String
frameRefusal ident plan =
  "collection frame body joins on the v1.11 reserve/resume seam: "
    ++ LM.prettyIdentity ident
    ++ " resumes " ++ show resumes
    ++ " callees " ++ show callees
  where
    resumes = [name | OResumeInfo name <- pCode plan]
    callees = [LM.prettyIdentity (calleeIdent tb) | OGetCalleeInfo tb <- pCode plan]
    calleeIdent tb = LM.Identity (tbEntity tb) (tbUnit tb) (tbModule tb)
      (tbName tb) (tbNs tb) (fmap fromInteger (tbOrd tb)) (tbParent tb)

-- | Table placement for the generic join: every table carries distinct
-- full identities, and the erased @void#@ value is admitted in neither
-- the imports nor the statics table. No table contents are pinned:
-- the geometry derives them from the validated request.
checkCollectionTables :: CollectionGeometry -> Either String ()
checkCollectionTables geo = do
  mapM_ distinctTable [("imports", cgImports geo), ("statics", cgStatics geo), ("data bindings", cgData geo)]
  unless (voidIdentity `notElem` cgImports geo)
    (Left "collection imports table carries the erased void#")
  unless (voidIdentity `notElem` cgStatics geo)
    (Left "collection statics table carries the erased void#")
  where
    distinctTable (what, ids) =
      unless (nub ids == ids)
        (Left ("collection " ++ what ++ " table is not distinct full identities"))

-- | Entry placement: the recorded entry label resolves to exactly one
-- placed method label. The @run@ dispatcher switches on this label;
-- an unplaced entry would dispatch into a fault, so it refuses here.
checkCollectionEntry :: CollectionGeometry -> Either String ()
checkCollectionEntry geo =
  unless (cgEntryLabel geo `elem` map cmLabel (cgMethods geo))
    (Left "collection entry label is not a placed method label")

-- | The single CAF join, mirroring the Hello join and the Loader
-- contract: exactly one method binding lives in the statics table, and
-- it declares a THUNK info. The statics slot is the identity position
-- and the info slot is the method's recorded global index.
joinCollectionCaf :: CollectionGeometry -> [FinishedMethod] -> Either String (LM.Identity, Int, Int)
joinCollectionCaf geo methods = do
  let owners = [m | m <- methods, fmBinding m `elem` cgStatics geo]
  case owners of
    [caf] -> do
      info <- case fmInfos caf of
        [single] -> Right single
        _ -> Left "collection CAF method does not declare exactly one info"
      unless (miKind info == Thunk)
        (Left "collection CAF method does not declare a THUNK info (declared-THUNK requirement)")
      slot <- case [n | (n, ident) <- zip [0 :: Int ..] (cgStatics geo), ident == fmBinding caf] of
        [found] -> Right found
        _ -> Left "collection CAF binding is not exactly one statics position"
      pure (fmBinding caf, slot, miIndex info)
    _ -> Left "collection CAF join is not exactly one static-bound method"

-- | One placed method agrees with its geometry: exactly one info whose
-- index is the module-global label, whose kind, formal arity and
-- incoming counts replay the placement, and whose saved counts and
-- capture replay the seam pins. A frame resume refuses with its
-- owning seam named; a THUNK off the static cell, or a non-THUNK on
-- it, refuses at the cell join.
checkPlacedMethod :: [LM.Identity] -> (CollectionMethod, FinishedMethod) -> Either String ()
checkPlacedMethod statics (cm, m) =
  checkCollectionMethod cm (cmBinding cm `elem` statics) m

-- | Per-method collection agreement against one placement.
checkCollectionMethod :: CollectionMethod -> Bool -> FinishedMethod -> Either String ()
checkCollectionMethod cm isCaf m = do
  let ctx = "collection." ++ fmName m
      geo = cmGeometry cm
  unless (fmDescriptor m == planDescriptor)
    (Left ("method descriptor disagrees at " ++ ctx))
  info <- case fmInfos m of
    [single] -> Right single
    _ -> Left ("method does not declare exactly one info at " ++ ctx)
  when (miKind info == ReturnPoint)
    (Left ("info kind is a frame resume at " ++ ctx ++ ": v1.11 reserve/resume frames join on a later seam"))
  unless (miIndex info == fromInteger (cmLabel cm))
    (Left ("info index disagrees at " ++ ctx))
  unless (miKind info == cmKind cm)
    (Left ("info kind disagrees at " ++ ctx))
  unless (miFormalArity info == bgFormalArity geo)
    (Left ("info arity disagrees at " ++ ctx))
  unless (miIncomingW info == bgIncomingW geo && miIncomingR info == bgIncomingR geo)
    (Left ("info incoming counts disagree at " ++ ctx))
  unless (miSavedW info == bgSavedW geo && miSavedR info == bgSavedR geo)
    (Left ("info saved counts disagree at " ++ ctx ++ ": explicit stacks join on the v1.11 frame seam"))
  unless (miCaptureFullWidth info == bgCaptureFullWidth geo)
    (Left ("info capture disagrees at " ++ ctx))
  unless ((miKind info == Thunk) == isCaf)
    (Left ("thunk placement disagrees with the static cell join at " ++ ctx))
