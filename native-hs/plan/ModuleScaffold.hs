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
  , joinCafRegistration
  , joinCafRegistrations
  , joinCafRegistrationsWithPrivate
  , joinCafRegistrationsWithContexts
  , joinCafRegistrationsWithAlgebraic
  , joinCafRegistrationsWithLocalFunctions
  , continueOrRefuse
  , lowerContinue
  , emittedMaxLocals
  , mainCapturedPairs
  , mainGroupDecls
  , isMainAssemblyShape
  ) where

import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody, adaptPureOp)
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp
    ( FArrayLoad
    , FArrayLoadLong
    , FArrayStore
    , FArrayStoreLong
    , FGetField
    , FGoto
    , FIfEq
    , FIfNe
    , FInvokeStatic
    , FInvokeVirtual
    , FIReturn
    , FLabel
    , FLdcInt
    , FLoadInt
    , FLoadRef
    , FLoadWord
    , FNew
    , FPop
    , FPutField
    , FStoreInt
    , FStoreRef
    , FStoreWord
    )
  , InfoKind (..)
  , MethodInfo (..)
  , SpineMethodScope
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
  ( AstDoc
  )
import ModuleCollection
  ( BankGeometry
  , CollectionGeometry
  , CollectionMethod
  , ContinueSpec (..)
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
  , checkImportWrapper
  , cmBinding
  , cmGeometry
  , cmKind
  , cmLabel
  , collectEntryMethods
  , collectionGeometry
  , findQuad
  , matchContinuation
  , parseDiamond
  , parseEntryTail
  , parseResumeBody
  , resumeIndexFor
  , splitPushRegion
  , targetIdent
  )
import ModuleListConstructorLetLower (listConstructorLetShape)
import ModuleLazyListTakePlan (lazyListTakeSourceShape)
import ModuleLazyListTakeMethods (lowerLazyListTakeMethods)
import ModuleLexicalThunkMethods (lowerLexicalThunkMethods)
import ModuleAlgebraicCaseMethods (lowerAlgebraicEntryMethods)
import ModuleAlgebraicSource
import ModuleConstructorWorkerPlan (constructorWorkerShape)
import ModuleAlgebraicInfo
import ModuleLexicalInfo (LexicalInfo, lexicalInfoLabel, lexicalInfoOwner, lexicalMethodInfo)
import ModuleLexicalCarrierContext (validateRequestFinishedMethodsWithScopesAndCapturedInfos)
import ModuleListConstructorLetMethods (lowerListConstructorLetMethods)
import ModulePrivateInfo (PrivateInfo (..), privateInfoMethodInfo, closedLetShape)
import ModuleLocalFunctionInfo (LocalFunctionInfo (..), localFunctionMethodInfo)
import ModuleLocalThunkMethods (lowerClosedLetMethods)
import ModuleRequest (bodyAltAlgebraicInfos, bodyAltLexicalInfos, bodyAltLocalFunctionInfos, bodyAltPrivateInfos, ModuleRequest, RefBodyAlt, mrConstructors, mrDocHash, mrSrcHash, mrImports, mrStatics, mrBodyAlts, rbaIdent)
import ModuleRefCaseLower (lowerRefCaseMethods, caseShape, requestSpineScopes)
import ModuleParkedInputLower (lowerParkedInputMethods, parkedInputShape, parkedSpineScopes)
import ModuleBoxedWordCall (boxedWordCallShape, lowerBoxedWordCallMethods)
import ModuleRefTailLower (RefInfoDecl (..), refForwardShape)
import ModuleRaiseTail (lowerRaiseTailMethod, raiseTailShape)
import ModuleTerminalForward (lowerTerminalForwardMethod, terminalForwardShape)
import ModuleRefTailJoin (RefJoinRefusal (..), mainAttempt, mainExtraDecls, refAdaptEntry, refDeclFor, refForwardTailAttempt)
import ModuleStmMainLower (mainMain1Shape, mainRunContinuationShape, mainRunForwardShape, mainWMainShape, mainWRunImportShape)
import PlanModel
  ( MethodRef (mName)
  , Op (..)
  , Plan
  , TargetBinding (..)
  , WorkerIdent (..)
  , mOwner
  , pCode
  , pDocHash
  , pMethod
  , pSrcHash
  , pWorker
  , planDescriptor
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

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Assembly validation and CAF joins in this module ride
-- prebuilt 'Map'\/'Set' indexes instead of repeated linear scans:
-- duplicate-table and label checks are single 'Set.size' probes;
-- per-row method/placement/triple lookups resolve through maps
-- built once per assembly (@O(log N)@); order-preserving reference
-- lists ride keyed 'ordNubOn'. 'LM.Identity' carries no 'Ord'
-- instance, so table keys ride the canonical 'LM.identityKey'.

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | Hide exact method values in one linear pass: the hidden set is
-- keyed by method rendering ('FinishedMethod' has a derived 'Show',
-- so the key mirrors full equality), and membership probes are
-- @O(log N)@ instead of a per-method linear scan
-- (See Note [B3 Plan Fp Mod Perf]).
hideMethods :: [FinishedMethod] -> [FinishedMethod] -> [FinishedMethod]
hideMethods methods hidden =
  [m | m <- methods, Set.notMember (show m) hiddenSet]
  where
    hiddenSet = Set.fromList (map show hidden)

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
  unless (Set.size (Set.fromList decls) == length decls)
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
-- | Total table position probe: explicit recursion, never partial
-- '(!!)' (INV-QUAL-004). A negative or past-the-end index yields
-- 'Nothing' so the layout refuses instead of crashing.
tableAt :: [LM.Identity] -> Int -> Maybe LM.Identity
tableAt [] _ = Nothing
tableAt (ident : _) 0 = Just ident
tableAt (_ : rest) n | n > 0 = tableAt rest (n - 1)
tableAt _ _ = Nothing

checkPos :: String -> [LM.Identity] -> Int -> LM.Identity -> Either String ()
checkPos what table pos want =
  unless (0 <= pos && tableAt table pos == Just want)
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
-- complete joined CAF registrations (registry binding, statics slot and
-- info slot). The canonical CAF key itself renders Java-side from the
-- binding; Haskell records the placement the Loader cells.
data CollectionAssembly = CollectionAssembly
  { cAsmOwner :: String
  , cAsmDocHash :: String
  , cAsmSrcHash :: String
  , cAsmGeometry :: CollectionGeometry
  , cAsmMethods :: [FinishedMethod]
  , cAsmCafRegistrations :: [(LM.Identity, Int, Int)]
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
--
-- Parked suspension bindings derive their scheduling-spine scopes
-- from the same source proof the emitter uses (never the sequencing
-- family); every other binding keeps the exact previous behavior.
-- The base rides the placed collection label the emitter lowered
-- with, so scope info and method info agree by construction.
assemblyParkedScopes :: AstDoc -> [CollectionMethod] -> LM.Identity -> Either String [SpineMethodScope]
assemblyParkedScopes doc placements ident
  | parkedInputShape doc ident = case [cmLabel cm | cm <- placements, cmBinding cm == ident] of
      [label] -> parkedSpineScopes doc ident label
      _ -> Left "collection parked binding is not exactly one placed method"
  | otherwise = Right []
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
  let altsByIdent = Map.fromListWith (flip (++)) [(LM.identityKey (rbaIdent a), [a]) | a <- mrBodyAlts req]
  adapted <- mapM (adaptPlaced doc geo req altsByIdent placed) placed
  let placements = cgMethods geo
      freshMethods = concat adapted
      placedGroups = Map.fromListWith (flip (++)) [(LM.identityKey i, [(i, l, plan, infos)]) | (i, l, plan, infos) <- placed]
  expectNames <- concat <$> mapM (expectedPlacementMethods doc geo placedGroups) placements
  expectBindings <- concat <$> mapM (expectedPlacementBindings doc geo placedGroups) placements
  unless (length methods == length expectNames)
    (Left "collection expects one entry method per placed binding plus one resume method per continuation")
  unless (map fmName methods == expectNames)
    (Left "collection methods are not the placed entry labels in module-global order")
  mapM_ (checkCollectionOwner (cgOwner geo)) methods
  unless (map fmBinding methods == expectBindings)
    (Left "collection bindings disagree with the placed methods")
  checkDuplicateDecls methods
  checkCollectionTables geo
  checkCollectionEntry geo
  unhidden <- hideMainThunkBodies doc placed methods
  caf <- joinCafRegistrationsWithLocalFunctions (concatMap bodyAltLocalFunctionInfos (mrBodyAlts req)) (concatMap bodyAltAlgebraicInfos (mrBodyAlts req)) (concatMap bodyAltPrivateInfos (mrBodyAlts req)) (concatMap bodyAltLexicalInfos (mrBodyAlts req)) (cgStatics geo) unhidden
  grouped <- groupPlacementMethods doc geo placedGroups placements methods
  let staticsSet = Set.fromList (map LM.identityKey (cgStatics geo))
  mapM_ (checkPlacedMethod staticsSet doc geo placedGroups placed) grouped
  let provided = map cmBinding placements
  labelLists <- mapM (placementLabels doc geo placedGroups) placements
  let labelMap = [(cmBinding cm, label) | (cm, labels) <- zip placements labelLists, label <- labels]
  let spineBindings = ordNubOn LM.identityKey (map fmBinding methods)
  spineScopes <- requestSpineScopes doc spineBindings
  parkedScopes <- concat <$> mapM (assemblyParkedScopes doc placements) spineBindings
  capturedPairs <- mainCapturedPairs doc placed
  validateRequestFinishedMethodsWithScopesAndCapturedInfos req provided labelMap (spineScopes ++ parkedScopes) capturedPairs methods
  unless (freshMethods == methods)
    (Left "collection methods are not the adaptation of the bound entry plans")
  pure (CollectionAssembly (cgOwner geo) docHash srcHash geo methods caf)

-- | The five STM Main shapes engage Main-lane assembly gates exactly
-- where the envelope lowering engages the Main lane: same shapes, no
-- name hook, so lowering and assembly agree by construction.
isMainAssemblyShape :: AstDoc -> LM.Identity -> Bool
isMainAssemblyShape doc ident =
  mainWRunImportShape doc ident || mainRunForwardShape doc ident
  || mainRunContinuationShape doc ident || mainWMainShape doc ident
  || mainMain1Shape doc ident

-- | Coordinator decls for one Main-placed binding: the entry decl
-- plus the OWN 'mainExtraDecls' rows (resumes, print rows), in
-- dispatch order. Worker, target and driver decls resolve to other
-- placed entries and prove their own groups. Mirrors the
-- lowering join's context derivation exactly (same triple lookup,
-- same entry-decl rule, same extra decls), so the count, name,
-- binding and per-method gates prove the group the lowering emits.
mainGroupDecls :: AstDoc -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> LM.Identity -> Either String [RefInfoDecl]
mainGroupDecls doc placed ident = do
  let triples = [(i, l, inss) | (i, l, _, inss) <- placed]
      triplesByKey = Map.fromListWith (flip (++)) [(LM.identityKey i, [(l, infs)]) | (i, l, infs) <- triples]
  (labelNum, infos) <- case Map.findWithDefault [] (LM.identityKey ident) triplesByKey of
    [(l, infs)] -> Right (l, infs)
    _ -> Left ("assembly Main placement without exactly one placed entry triple: " ++ LM.prettyIdentity ident)
  entryDecl <- case refDeclFor ident labelNum infos of
    Just decl -> Right decl
    Nothing -> Left ("assembly Main entry decl disagrees with source block allocation: " ++ LM.prettyIdentity ident)
  extraDecls <- case mainExtraDecls doc triples ident (ridInfoIndex entryDecl) of
    Right decls -> Right decls
    Left (RefScopeDecline why) -> Left ("assembly Main extra decls scope-decline: " ++ why)
    Left (RefJoinContradiction why) -> Left ("assembly Main extra decls contradict: " ++ why)
  -- Only the decls the coordinator files beside this entry dispatch
  -- as its own methods (resumes, print rows): worker, target and
  -- driver decls resolve to OTHER placed entries (their own groups
  -- prove those methods), so they ride along for dispatch but never
  -- join this group's method count. An extra decl naming no placed
  -- triple is, by construction, a role-keyed resume or print row of
  -- this entry: role keys are never admitted document bindings, so
  -- the collection never places them.
  let hasTriple key = any (\(i, _, _) -> i == key) triples
      ownExtras = [d | d <- extraDecls, not (hasTriple (ridIdentity d))]
  pure (entryDecl : ownExtras)

-- | Module-global labels dispatched by one placement: the entry label
-- plus, for frame continuations, the allocated resume label; for the
-- five STM Main shapes, the coordinator-placed group (entry plus
-- every extra decl). Derived from the native-resolved placement and
-- the actual bound entry plans, never from adapted output, so the
-- count, name and binding gates above stay independent of the emission
-- they prove.
placementLabels :: AstDoc -> CollectionGeometry -> PlacedGroups -> CollectionMethod -> Either String [Integer]
placementLabels doc geo placedGroups cm
  | isMainAssemblyShape doc (cmBinding cm) =
      map (toInteger . ridInfoIndex) <$> mainGroupDecls doc (concat (Map.elems placedGroups)) (cmBinding cm)
  | otherwise = Right (placementLabelsGeneric geo placedGroups cm)
  where
    placementLabelsGeneric _ groups _ =
      cmLabel cm : case [infos | (_,_,Nothing,infos) <- Map.findWithDefault [] (LM.identityKey (cmBinding cm)) groups] of
        [infos] | length infos > 1 -> [toInteger (miIndex info) | info <- drop 1 infos]
        _ -> [resumeIndexFor geo (cmLabel cm) | isContinuationEntry]
      where
        isContinuationEntry = any isFrameEntry [plan | (_, _, plan, _) <- Map.findWithDefault [] (LM.identityKey (cmBinding cm)) groups]
        isFrameEntry (Just plan) = any isFrameOp (pCode plan)
        -- A plan-less REF entry is a single dispatched tail method, never
        -- a frame continuation: no resume label is allocated for it.
        isFrameEntry Nothing = False

-- | Expected dispatchable method names for one placement in emission
-- order: the entry method plus the resume method for continuations,
-- or the full coordinator group for a Main placement.
expectedPlacementMethods :: AstDoc -> CollectionGeometry -> PlacedGroups -> CollectionMethod -> Either String [String]
expectedPlacementMethods doc geo placedGroups cm = do
  labels <- placementLabels doc geo placedGroups cm
  pure ["b" ++ show label | label <- labels]

-- | Expected owning binding per dispatched method: entry and resume
-- methods share the placed entry binding (the label map carries both
-- labels for that binding, and each dispatched method still declares
-- exactly one Info); Main group methods share it the same way.
expectedPlacementBindings :: AstDoc -> CollectionGeometry -> PlacedGroups -> CollectionMethod -> Either String [LM.Identity]
expectedPlacementBindings doc geo placedGroups cm = do
  labels <- placementLabels doc geo placedGroups cm
  pure [cmBinding cm | _ <- labels]

-- | Split the supplied methods into one group per placement in
-- module-global order: one entry method, plus the resume method where
-- the placement is a frame continuation, or the full coordinator
-- group for a Main placement. A group of any other shape refuses
-- here, before any per-method gate runs.
type PlacedGroups = Map.Map String [(LM.Identity, Integer, Maybe Plan, [MethodInfo])]

groupPlacementMethods :: AstDoc -> CollectionGeometry -> PlacedGroups -> [CollectionMethod] -> [FinishedMethod] -> Either String [(CollectionMethod, [FinishedMethod])]
groupPlacementMethods _ _ _ [] [] = Right []
groupPlacementMethods doc geo placedGroups (cm : cms) ms = do
  want <- length <$> placementLabels doc geo placedGroups cm
  let (mine, rest) = splitAt want ms
  unless (length mine == want)
    (Left ("collection methods do not split into one entry method per placed binding plus one resume method per continuation: " ++ LM.prettyIdentity (cmBinding cm)))
  more <- groupPlacementMethods doc geo placedGroups cms rest
  Right ((cm, mine) : more)
groupPlacementMethods _ _ _ _ _ =
  Left "collection methods do not split into one entry method per placed binding plus one resume method per continuation"

-- | Every joined method lives under the collection owner.
checkCollectionOwner :: String -> FinishedMethod -> Either String ()
checkCollectionOwner owner m =
  unless (fmOwner m == owner)
    (Left ("foreign method owner: " ++ fmOwner m))

-- | Every bound entry plan agrees with the request it rides: its own
-- method ref names the collection owner, and its hashes bind the bound
-- document. The producer already pins this at admission; the join
-- re-pins it so a hand-built request cannot smuggle a foreign plan in.
checkPlacedPlan :: String -> String -> String -> (LM.Identity, Integer, Maybe Plan, [MethodInfo]) -> Either String ()
checkPlacedPlan docHash srcHash owner (_, _, mplan, _) = case mplan of
  Nothing -> pure ()
  -- A plan-less REF entry carries no plan hashes or owner to check
  -- here: its alternative-to-placement agreement is pinned at entry
  -- collection, its alternative-to-row agreement at validation, its
  -- AST agreement at lowering, and the assembly re-derives and
  -- exact-compares. Splitting those pins across layers keeps each
  -- check honest about what it owns.
  Just plan -> do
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
adaptPlaced :: AstDoc -> CollectionGeometry -> ModuleRequest -> Map.Map String [RefBodyAlt] -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Maybe Plan, [MethodInfo]) -> Either String [FinishedMethod]
adaptPlaced doc geo req altsByIdent placed (ident, label, mplan, infos)
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, listConstructorLetShape doc ident] = lowerListConstructorLetMethods doc req alt
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, closedLetShape doc ident] = lowerClosedLetMethods doc req alt
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, lazyListTakeSourceShape doc ident] = lowerLazyListTakeMethods doc req alt
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, not (null (bodyAltLexicalInfos a))] = lowerLexicalThunkMethods doc req alt
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, constructorWorkerShape doc ident || algebraicTreeMainShape doc ident || algebraicFunctionShape doc ident] = lowerAlgebraicEntryMethods doc req alt
  -- The imported word-call CAF family re-derives through the SAME
  -- source-proven lowering as the envelope dispatch, before the
  -- established case lane: the assembly equality then compares the
  -- identical derivation, never a foreign-lane fallback. The generic
  -- REF fallback below stays strict and untouched.
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, boxedWordCallShape doc ident] = lowerBoxedWordCallMethods doc req alt
  -- The STM Main families re-derive through the same coordinator
  -- attempt as the envelope dispatch: the entry pushes its resume
  -- frame and enters the proven driver/continuation, so the generic
  -- REF fallback below (whose 'refBodyShape' rightly does not
  -- recognize Main alternatives) must not claim them. The Main arm
  -- sits ahead of the parked and generic case arms, exactly as on
  -- the envelope lane; every other family above keeps its priority,
  -- and engagement is the same five source-proven shapes on both
  -- sides, so lowering and assembly agree by construction. The
  -- refused and declined verdicts keep their taxonomy; only the
  -- assembly seam is named.
  | isMainAssemblyShape doc ident =
      scaffoldMainResult ident
        (mainAttempt doc (mrImports req) (mrStatics req) (mrConstructors req)
           [(i, l, inss) | (i, l, _, inss) <- placed] (ident, label, infos)
           (mrDocHash req) (mrSrcHash req))
  -- The parked input families re-derive through the same
  -- source-proven whole-program lowering as the envelope
  -- dispatch, so lowering and assembly agree by construction.
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, parkedInputShape doc ident] = lowerParkedInputMethods doc req alt
  | [alt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, caseShape doc ident] = lowerRefCaseMethods doc req alt
  -- The exact terminal raise# worker re-derives through its checked
  -- lowering, exactly as on the envelope dispatch.
  | [raiseAlt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, raiseTailShape doc ident] = case lowerRaiseTailMethod doc req raiseAlt of
      Right raiseMethod -> Right [raiseMethod]
      Left why -> Left ("scaffold raise tail contradicts its source shape: " ++ why)
  -- The owned terminal-forward worker re-derives through its checked
  -- lowering, exactly as on the envelope dispatch.
  | [fwdAlt] <- [a | a <- Map.findWithDefault [] (LM.identityKey ident) altsByIdent, terminalForwardShape doc ident] = case lowerTerminalForwardMethod doc req fwdAlt of
      Right fwdMethod -> Right [fwdMethod]
      Left why -> Left ("scaffold terminal forward contradicts its source shape: " ++ why)
  -- The REF/REF/VOID forwarding tail re-derives through its own lane,
  -- mirroring the envelope dispatch; the VOID-only REF fallback below
  -- stays strict and untouched.
  | Just _ <- refForwardShape doc ident =
      scaffoldForwardResult ident
        (refForwardTailAttempt doc (mrImports req) (mrStatics req) [(i, l, inss) | (i, l, _, inss) <- placed] (ident, label, infos) (mrDocHash req) (mrSrcHash req))
  | otherwise = case mplan of
    Nothing -> do
      -- A plan-less entry re-derives through the REF lane against the
      -- assembly-built tables and placement declarations, then
      -- exact-compares with the supplied method at the caller's
      -- equality gate (the same 'freshMethods == methods' demand as
      -- scalar entries). A re-derivation failure contradicts the
      -- assembly: a supplied method that cannot be re-derived from the
      -- same request and placement is unsound, whatever lowering said.
      method <- either (Left . assemblyRefRefusal) Right
        (refAdaptEntry doc req [(i, l, inss) | (i, l, _, inss) <- placed] (ident, label, infos))
      pure [method]
    Just plan -> case (any isTailOp (pCode plan), any isFrameOp (pCode plan)) of
      (_, True) -> continueOrRefuse doc geo placed (ident, label, plan, infos)
      (True, False) -> do
        targets <- resolveWrapperTargets geo (cgMethods geo) ident plan
        (: []) <$> adaptTailWrapper geo targets ident label infos plan
      (False, False) -> (: []) <$> adaptPureBody ident label infos plan

-- Keep this exhaustive result match outside the accumulated family guards.
scaffoldForwardResult :: LM.Identity -> Maybe (Either RefJoinRefusal [FinishedMethod]) -> Either String [FinishedMethod]
scaffoldForwardResult _ (Just (Right methods)) = Right methods
scaffoldForwardResult _ (Just (Left (RefScopeDecline why))) =
  Left ("scaffold forwarding entry scope-declines: " ++ why)
scaffoldForwardResult _ (Just (Left (RefJoinContradiction why))) =
  Left ("scaffold forwarding entry contradicts: " ++ why)
scaffoldForwardResult ident Nothing =
  Left ("scaffold forwarding entry does not engage: " ++ LM.prettyIdentity ident)

-- Keep Main refusal decoding separate from the guarded family
-- dispatcher, exactly as for the forwarding lane above, so the host
-- compiler's pattern checker need not duplicate the Main attempt's
-- accumulated guards.
scaffoldMainResult :: LM.Identity -> Maybe (Either RefJoinRefusal [FinishedMethod]) -> Either String [FinishedMethod]
scaffoldMainResult _ (Just (Right mainMethods)) = Right mainMethods
scaffoldMainResult _ (Just (Left (RefScopeDecline why))) =
  Left ("assembly Main re-derivation scope-declines: " ++ why)
scaffoldMainResult _ (Just (Left (RefJoinContradiction why))) =
  Left ("assembly Main re-derivation contradicts: " ++ why)
scaffoldMainResult ident Nothing =
  Left ("assembly Main entry does not engage: " ++ LM.prettyIdentity ident)

-- Keep refusal decoding separate from the guarded family dispatcher so the
-- host compiler's pattern checker need not duplicate its accumulated guards.
assemblyRefRefusal :: RefJoinRefusal -> String
assemblyRefRefusal (RefScopeDecline msg) = "assembly REF re-derivation scope-declines: " ++ msg
assemblyRefRefusal (RefJoinContradiction msg) = "assembly REF re-derivation contradicts: " ++ msg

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
    -- Import-targeted wrappers cannot ride the frozen gate (its
    -- target check pins the owning module, which no genuine import
    -- satisfies by construction), so they validate through the
    -- shared wrapper profile with resolved sibling and import
    -- context: same budgets, slots, stack, definite-init, branches,
    -- bank templates and terminal ordering, never weaker checks.
    _ : _ -> checkImportWrapper sibPool importPool (cgOwner geo) ident label plan
  code <- concat <$> mapM (adaptTailOp geo targets ident) (pCode plan)
  unless (not (null code))
    (Left ("collection wrapper method without code: " ++ LM.prettyIdentity ident))
  Right (FinishedMethod ident (cgOwner geo) (mName (pMethod plan)) planDescriptor
    (pDocHash plan) (pSrcHash plan) (emittedMaxLocals code) infos code)
  where
    sibPool = [cmBinding cm | cm <- cgMethods geo]
    importPool = cgImports geo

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
-- | Total strict slot bound: explicit tail recursion with an
-- evaluated accumulator, never partial 'maximum' (INV-QUAL-004).
-- The seed 2 keeps the receiver plus fiber live on empty code,
-- matching the old @maximum (2 : ...)@ on every input.
maxSlotBound :: Int -> [Int] -> Int
maxSlotBound bound [] = bound
maxSlotBound bound (need : rest) =
  let bound' = if need > bound then need else bound
  in bound' `seq` maxSlotBound bound' rest

emittedMaxLocals :: [FinishedOp] -> Int
emittedMaxLocals code = maxSlotBound 2 (concatMap opSlots code)
  where
    opSlots (FLoadWord slot) = [slot + 2]
    opSlots (FLoadRef slot) = [slot + 1]
    opSlots (FLoadInt slot) = [slot + 1]
    opSlots (FStoreWord slot) = [slot + 2]
    opSlots (FStoreRef slot) = [slot + 1]
    opSlots (FStoreInt slot) = [slot + 1]
    opSlots _ = []

-- | Frame bodies take the bounded continuation path: a body matching
-- the shared continuation guard ('matchContinuation') lowers through
-- 'lowerContinue' to actual frame-stack carriers; any other frame
-- body refuses loudly on the v1.11 reserve/resume seam with its seam
-- named. The guard carries the same strength as the frozen plan
-- validator, so the join and the emission cannot admit different
-- shapes.
continueOrRefuse :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String [FinishedMethod]
continueOrRefuse doc geo placed entry =
  case matchContinuation doc geo placed entry of
    Right spec -> lowerContinue geo entry spec
    Left err -> Left err

-- | Lower one matched continuation to actual frame-stack carriers.
-- The pure entry prefix replays through the frozen pure adapter (any
-- non-pure prefix op refuses there with the v1.11 seam named); the
-- reserve diamond, saved-word pushes, resume-info push, callee
-- transfer and resume pops lower to the exact-triple
-- 'FInvokeVirtual' carriers the finished-method allowlist and the
-- Java replay both admit. Entry and resume lower to DISTINCT
-- dispatchable methods with distinct module-global labels and one
-- Info each: the entry method carries the placed FUNCTION info under
-- the entry label, and the resume method carries the allocated
-- RETURN_POINT resume info (index 'resumeIndexFor', one incoming
-- result word, saved counts from the entry's own pushes) under its
-- own allocated label. The writer dispatches the first Info of each
-- emitted method, so concatenating both regions into one two-Info
-- method would dispatch only the entry and strand the resume.
lowerContinue :: CollectionGeometry -> (LM.Identity, Integer, Plan, [MethodInfo]) -> ContinueSpec -> Either String [FinishedMethod]
lowerContinue geo (ident, label, plan, infos) spec = do
  entryInfo <- case infos of
    [info] -> Right info
    _ -> Left ("collection continuation without exactly one placed info: " ++ LM.prettyIdentity ident)
  let ctx = "collection." ++ LM.prettyIdentity ident ++ ".continuation"
      resumeIdx = csResumeIndex spec
  unless (0 <= resumeIdx && resumeIdx <= 2147483647)
    (Left (ctx ++ ": allocated resume index out of int range"))
  unless (resumeIdx /= label)
    (Left (ctx ++ ": allocated resume label collides with the entry label"))
  unless (0 <= csCalleeLabel spec && csCalleeLabel spec <= 2147483647)
    (Left (ctx ++ ": resolved callee label out of int range"))
  unless (not (null (csResumeName spec)))
    (Left (ctx ++ ": allocated resume without a symbolic name"))
  entryCode <- emitEntryRegion (cgOwner geo) spec (csEntryOps spec)
  resumeCode <- emitResumeRegion (cgOwner geo) spec (csResumeOps spec)
  Right [ FinishedMethod ident (cgOwner geo) (mName (pMethod plan)) planDescriptor
            (pDocHash plan) (pSrcHash plan) (emittedMaxLocals entryCode)
            [entryInfo] entryCode
        , FinishedMethod ident (cgOwner geo) ("b" ++ show resumeIdx) planDescriptor
            (pDocHash plan) (pSrcHash plan) (emittedMaxLocals resumeCode)
            [resumeMethodInfo entryInfo spec] resumeCode
        ]

-- | Emit the entry region: the entry label, the replayed pure prefix,
-- the reserve request before any mutation, the failure diamond
-- returning the failure status untouched, the saved-word pushes plus
-- the natively resolved resume-info push, the pinned setup, the
-- callee transfer against the resolved sibling label and the int
-- status return. Positions replay the validated decomposition, so a
-- region the guard did not pin cannot emit.
emitEntryRegion :: String -> ContinueSpec -> [Op] -> Either String [FinishedOp]
emitEntryRegion owner spec entryOps = do
  let ctx = "continuation entry"
  (lead, afterLead) <- case entryOps of
    (OLabel name _ : rest) -> Right (name, rest)
    _ -> Left (ctx ++ ": entry region does not start with a label")
  (prefix, _quad, w, r, afterQuad) <- findQuad ctx afterLead
  (failName, _failDecl, okName, _okDecl, afterDiamond) <- parseDiamond ctx afterQuad
  (pushRegion, afterPush) <- splitPushRegion ctx (csResumeName spec) w afterDiamond
  calleeTb <- case [tb | OGetCalleeInfo tb <- entryOps] of
    [tb] -> Right tb
    _ -> Left (ctx ++ ": entry region without exactly one callee")
  (setup, _transferTb, contStatus) <- parseEntryTail ctx (targetIdent calleeTb) afterPush
  prefixCode <- mapM adaptPureOp prefix
  setupCode <- mapM adaptPureOp setup
  pushCode <- emitPushes ctx owner (csResumeIndex spec) pushRegion
  let quadCode =
        [ FLoadRef 1
        , FLdcInt w
        , FLdcInt r
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
        ]
      diamondCode =
        [ FIfEq failName
        , FGoto okName
        , FLabel failName
        , FLoadRef 1
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
        , FIReturn
        , FLabel okName
        ]
      transferCode =
        [ FLoadRef 1
        , FLoadRef 0
        , FGetField owner "infos" "[Lghcjvm/rts/Info;"
        , FLdcInt (fromInteger (csCalleeLabel spec))
        , FArrayLoad
        , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
        ]
  Right ([FLabel lead] ++ prefixCode ++ quadCode ++ diamondCode
    ++ pushCode ++ setupCode ++ transferCode
    ++ [FLdcInt (fromInteger contStatus), FIReturn])

-- | Emit the saved-word pushes plus the resume-info push. The word
-- pushes replay the validated LIFO order against their own slots;
-- the resume-info push is join-resolved to the allocated
-- RETURN_POINT index through the owned infos window: the plan triple
-- is shape-only (the plan vocabulary has no table-load op, so the
-- source local cannot name the info), while the value pushed must be
-- the natively resolved resume info or the fiber would resume into
-- the wrong info at runtime.
emitPushes :: String -> String -> Integer -> [Op] -> Either String [FinishedOp]
emitPushes ctx owner resumeIdx ops = go ops
  where
    go [OALoad 1, OALoad _, OResumeInfo _, OPushInfo] = Right
      [ FLoadRef 1
      , FLoadRef 0
      , FGetField owner "infos" "[Lghcjvm/rts/Info;"
      , FLdcInt (fromInteger resumeIdx)
      , FArrayLoad
      , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      ]
    go (OALoad 1 : OLLoad slot : OPushW : rest) =
      ([FLoadRef 1, FLoadWord slot, FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V"] ++) <$> go rest
    go _ = Left (ctx ++ ": saved words do not push in word order")

-- | The allocated RETURN_POINT resume info: the fresh module-global
-- index, the resume role, the symbolic resume name, one incoming
-- result word, and the saved counts from the entry's own pushes
-- (the return Info itself is excluded, accounted by the reserve
-- request). Formal arity is zero: the resume takes no closure
-- arguments, only the result word. Capture repeats the entry
-- closure's, so the pair never disagrees on width.
resumeMethodInfo :: MethodInfo -> ContinueSpec -> MethodInfo
resumeMethodInfo entryInfo spec = MethodInfo
  { miIndex = fromInteger (csResumeIndex spec)
  , miKind = ReturnPoint
  , miName = csResumeName spec
  , miFormalArity = 0
  , miIncomingW = 1
  , miIncomingR = 0
  , miSavedW = csSavedW spec
  , miSavedR = 0
  , miCaptureFullWidth = miCaptureFullWidth entryInfo
  }

-- | Resume agreement for one continuation pair: the second info is
-- the allocated RETURN_POINT resume with the resume geometry (one
-- incoming result word, saved counts from the entry's own pushes,
-- zero arity, the entry's capture width). The shape alone cannot
-- smuggle a resume: the byte-equality gate below admits only the
-- pair the matched continuation emits.
checkResumeInfo :: ContinueSpec -> MethodInfo -> MethodInfo -> String -> Either String ()
checkResumeInfo spec entryInfo info ctx = do
  unless (miKind info == ReturnPoint)
    (Left ("resume info kind is not a frame resume at " ++ ctx))
  unless (miIndex info == fromInteger (csResumeIndex spec))
    (Left ("resume info index disagrees at " ++ ctx))
  unless (miName info == csResumeName spec)
    (Left ("resume info name disagrees at " ++ ctx))
  unless (miFormalArity info == 0)
    (Left ("resume info arity disagrees at " ++ ctx))
  unless (miIncomingW info == 1 && miIncomingR info == 0)
    (Left ("resume info incoming counts disagree at " ++ ctx))
  unless (miSavedW info == csSavedW spec && miSavedR info == 0)
    (Left ("resume info saved counts disagree at " ++ ctx))
  unless (miCaptureFullWidth info == miCaptureFullWidth entryInfo)
    (Left ("resume info capture disagrees at " ++ ctx))

-- | Emit the resume region: the symbolic resume label, the
-- return-Info pop discarded with @pop@ (the PopInfo shape), the
-- saved-word pops in order, the replayed straight-line suffix and
-- the int status return. Locals do not cross methods, so every load
-- below reads a slot the resume itself restored.
emitResumeRegion :: String -> ContinueSpec -> [Op] -> Either String [FinishedOp]
emitResumeRegion _owner spec resumeOps = do
  let ctx = "continuation resume"
  (_decl, popRegion, suffixOps, resStatus) <-
    parseResumeBody ctx (csResumeName spec) (csSavedW spec) resumeOps
  suffixCode <- mapM adaptPureOp suffixOps
  popsCode <- emitPops ctx popRegion
  Right ([FLabel (csResumeName spec), FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop]
    ++ popsCode ++ suffixCode ++ [FLdcInt (fromInteger resStatus), FIReturn])

-- | Emit the saved-word pops in validated order: each pop reads the
-- fiber, takes one word and banks it to its own restored slot.
emitPops :: String -> [Op] -> Either String [FinishedOp]
emitPops ctx ops = go ops
  where
    go [] = Right []
    go (OALoad 1 : OPopW : OLStore slot : rest) =
      ([FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J", FStoreWord slot] ++) <$> go rest
    go _ = Left (ctx ++ ": resume does not pop the saved words in order")

-- * Closed frame carriers.
--
-- The six exact-triple 'FInvokeVirtual' carriers the emission above
-- lowers frame ops to (@pushInfo@, @reserve@, @reserveFailed@,
-- @pushW@, @popR@, @popW@ on @ghcjvm.rts.Fiber@). The literals stay
-- adjacent to their single use so each triple reads exactly as the
-- finished-method allowlist and the Java replay admit it; any drift
-- between the three lanes refuses at validation, never at runtime.
-- Operands arrive via preceding stack ops (fiber loads, int and word
-- constants, owned-table windows), mirroring the frozen frame
-- template: the replay emits only the consuming invoke, verbatim.

-- | Table placement for the generic join: every table carries distinct
-- full identities, and the erased @void#@ value is admitted in neither
-- the imports nor the statics table. No table contents are pinned:
-- the geometry derives them from the validated request.
checkCollectionTables :: CollectionGeometry -> Either String ()
checkCollectionTables geo = do
  mapM_ distinctTable [("imports", cgImports geo), ("statics", cgStatics geo), ("data bindings", cgData geo)]
  unless (LM.identityKey voidIdentity `Set.notMember` Set.fromList (map LM.identityKey (cgImports geo)))
    (Left "collection imports table carries the erased void#")
  unless (LM.identityKey voidIdentity `Set.notMember` Set.fromList (map LM.identityKey (cgStatics geo)))
    (Left "collection statics table carries the erased void#")
  where
    distinctTable (what, ids) =
      unless (Set.size (Set.fromList (map LM.identityKey ids)) == length ids)
        (Left ("collection " ++ what ++ " table is not distinct full identities"))

-- | Entry placement: the recorded entry label resolves to exactly one
-- placed method label. The @run@ dispatcher switches on this label;
-- an unplaced entry would dispatch into a fault, so it refuses here.
checkCollectionEntry :: CollectionGeometry -> Either String ()
checkCollectionEntry geo =
  unless (Set.member (cgEntryLabel geo) (Set.fromList (map cmLabel (cgMethods geo))))
    (Left "collection entry label is not a placed method label")

-- | The complete source-replayed collection CAF registrations. Each
-- owned THUNK keeps its exact static-slot/info-slot join; this evidence
-- is internal to the assembly.

-- | Shared entry/library CAF gate. Absence of a static-bound method is
-- valid only when no method declares a THUNK: dropping a CAF's static
-- cell must not turn a broken one-CAF collection into a zero-CAF one.
-- More than one owner remains outside this assembly's existing scope.
joinCafRegistration :: [LM.Identity] -> [FinishedMethod] -> Either String (Maybe (LM.Identity, Int, Int))
joinCafRegistration statics methods = do
  let staticsSet = Set.fromList (map LM.identityKey statics)
      staticsPos = Map.fromList [(LM.identityKey ident, n) | (n, ident) <- zip [0 :: Int ..] statics]
  unless (Map.size staticsPos == length statics)
    (Left "collection CAF binding is not exactly one statics position")
  let owners = [m | m <- methods, Set.member (LM.identityKey (fmBinding m)) staticsSet]
  case owners of
    [] -> do
      unless (all (all ((/= Thunk) . miKind) . fmInfos) methods)
        (Left "collection THUNK method is missing its static CAF cell")
      pure Nothing
    [caf] -> do
      info <- case fmInfos caf of
        [single] -> Right single
        _ -> Left "collection CAF method does not declare exactly one info"
      unless (miKind info == Thunk)
        (Left "collection CAF method does not declare a THUNK info (declared-THUNK requirement)")
      slot <- case Map.lookup (LM.identityKey (fmBinding caf)) staticsPos of
        Just found -> Right found
        Nothing -> Left "collection CAF binding is not exactly one statics position"
      pure (Just (fmBinding caf, slot, miIndex info))
    _ -> Left "collection CAF join is not exactly one static-bound method"

-- | Generic collection/library registration evidence. Every owned THUNK
-- needs exactly one static cell. A checked boxed-Int CAF group additionally
-- owns two return points; only its entry registers a CAF cell.
-- The legacy zero/one gate above remains unchanged for exact-profile callers.
-- Private THUNK code entries share the public owner identity but have no
-- static cell. Only explicitly declared, exact Info/method matches are removed
-- from the legacy CAF join; source replay separately proves the declarations.
-- Source-bound lexical methods are private physical entries, including resume
-- methods, rather than additional global CAFs for the same public owner.
--
-- Private local-function methods are likewise not additional CAFs or
-- resumes of their public owner: each declared row keeps its exact
-- typed owned method in the emitted class, but the CAF-discovery view
-- hides exactly those matches before the legacy join runs. The filter
-- admits only unique global labels with @fmBinding == lfiOwner@,
-- @fmName == "b" ++ show label@ and @fmInfos@ exactly
-- @[localFunctionMethodInfo row]@ (so FUNCTION kind, logical arity,
-- physical banks, name and index geometry all agree); unknown,
-- missing, duplicate, wrong-kind, wrong-owner or mismatched-Info
-- declarations refuse here. The algebraic/private/lexical hiding and
-- the legacy CAF validation below run unchanged on the remaining
-- public methods, and every physical method stays in the emitted
-- class and registration.
joinCafRegistrationsWithLocalFunctions :: [LocalFunctionInfo] -> [AlgebraicInfo] -> [PrivateInfo] -> [LexicalInfo] -> [LM.Identity] -> [FinishedMethod] -> Either String [(LM.Identity,Int,Int)]
joinCafRegistrationsWithLocalFunctions localRows rows privateRows lexicalRows statics methods = do
  unless (Set.size (Set.fromList (map lfiLabel localRows)) == length localRows) (Left "duplicate local-function Info labels")
  let byName = Map.fromListWith (++) [(fmName m, [m]) | m <- methods]
  hidden <- mapM (findLocal byName) localRows
  joinCafRegistrationsWithAlgebraic rows privateRows lexicalRows statics (hideMethods methods hidden)
  where
    findLocal byName row = case Map.findWithDefault [] ("b" ++ show (lfiLabel row)) byName of
      [m] | fmBinding m == lfiOwner row && fmInfos m == [localFunctionMethodInfo row] -> Right m
      _ -> Left "local-function declaration lacks exactly one owned physical method"
joinCafRegistrationsWithAlgebraic :: [AlgebraicInfo] -> [PrivateInfo] -> [LexicalInfo] -> [LM.Identity] -> [FinishedMethod] -> Either String [(LM.Identity,Int,Int)]
joinCafRegistrationsWithAlgebraic rows privateRows lexicalRows statics methods=do
  unless (Set.size (Set.fromList (map algebraicInfoLabel rows))==length rows) (Left "duplicate algebraic Info labels")
  let byName = Map.fromListWith (++) [(fmName m, [m]) | m <- methods]
  hidden<-mapM (one byName) rows
  joinCafRegistrationsWithContexts privateRows lexicalRows statics (hideMethods methods hidden)
  where
    one byName row=case Map.findWithDefault [] ("b"++show (algebraicInfoLabel row)) byName of
      [m] | fmBinding m==algebraicInfoOwner row && fmInfos m==[algebraicMethodInfo row]->Right m
      _->Left "algebraic declaration lacks exactly one owned physical method"

joinCafRegistrationsWithContexts :: [PrivateInfo] -> [LexicalInfo] -> [LM.Identity] -> [FinishedMethod] -> Either String [(LM.Identity,Int,Int)]
joinCafRegistrationsWithContexts privateRows lexicalRows statics methods = do
  unless (Set.size (Set.fromList (map lexicalInfoLabel lexicalRows)) == length lexicalRows)
    (Left "duplicate lexical Info labels")
  let byName = Map.fromListWith (++) [(fmName m, [m]) | m <- methods]
  hidden <- mapM (findLexical byName) lexicalRows
  joinCafRegistrationsWithPrivate privateRows statics (hideMethods methods hidden)
  where
    findLexical byName row = case Map.findWithDefault [] ("b" ++ show (lexicalInfoLabel row)) byName of
      [m] | fmBinding m == lexicalInfoOwner row && fmInfos m == [lexicalMethodInfo row] -> Right m
      _ -> Left "lexical declaration lacks exactly one owned physical method"

joinCafRegistrationsWithPrivate :: [PrivateInfo] -> [LM.Identity] -> [FinishedMethod] -> Either String [(LM.Identity,Int,Int)]
joinCafRegistrationsWithPrivate rows statics methods=do
  unless (Set.size (Set.fromList (map piLabel rows))==length rows) (Left "duplicate private Info labels")
  let byName = Map.fromListWith (++) [(fmName m, [m]) | m <- methods]
  privateMethods<-mapM (findPrivate byName) rows
  joinCafRegistrations statics (hideMethods methods privateMethods)
  where
    findPrivate byName row=case Map.findWithDefault [] ("b"++show (piLabel row)) byName of
      [m] | fmBinding m==piOwner row && fmInfos m==[privateInfoMethodInfo row] -> Right m
      _ -> Left "private thunk declaration lacks exactly one owned THUNK0 method"

joinCafRegistrations :: [LM.Identity] -> [FinishedMethod] -> Either String [(LM.Identity, Int, Int)]
joinCafRegistrations statics methods = do
  let staticsSet = Set.fromList (map LM.identityKey statics)
      staticsPos = Map.fromList [(LM.identityKey ident, n) | (n, ident) <- zip [0 :: Int ..] statics]
      owners = [m | m <- methods, Set.member (LM.identityKey (fmBinding m)) staticsSet]
      thunks = [m | m <- methods, any ((== Thunk) . miKind) (fmInfos m)]
      byBinding = Map.fromListWith (flip (++)) [(LM.identityKey (fmBinding m), [m]) | m <- owners]
      methodPos = Map.fromListWith (flip (++)) [(LM.identityKey (fmBinding m), [n]) | (n, m) <- zip [0 :: Int ..] methods]
      refLists = [(m, frameRefs m) | m <- methods]
  unless (all (\m -> Set.member (LM.identityKey (fmBinding m)) staticsSet) thunks)
    (Left "collection THUNK method is missing its static CAF cell")
  unless (Map.size staticsPos == length statics)
    (Left "collection CAF binding is not exactly one statics position")
  let identities = ordNubOn LM.identityKey (map fmBinding owners)
  entries <- mapM (groupEntry byBinding methodPos refLists) identities
  registrations <- mapM (one staticsPos) entries
  unless (Set.size (Set.fromList [i | (_, _, i) <- registrations]) == length registrations)
    (Left "collection CAF info slots are not distinct")
  pure registrations
  where
    groupEntry byBinding methodPos refLists ident = case Map.findWithDefault [] (LM.identityKey ident) byBinding of
      [single] -> Right single
      [entry,resume] -> do
        start <- case fmInfos entry of
          [i] | miKind i == Thunk, miFormalArity i == 0, miIncomingW i == 0, miIncomingR i == 0
            , miSavedW i == 0, miSavedR i == 0, not (miCaptureFullWidth i) -> Right (miIndex i)
          _ -> Left "collection CAF owners are not distinct"
        let label = start+1
            positions = Map.findWithDefault [] (LM.identityKey ident) methodPos
            contiguous = case positions of [a,b] -> b == a+1; _ -> False
            foreignRefs = [n | (m, refs) <- refLists, fmBinding m /= ident, n <- refs, n==label]
            wordRead = FGetField "ghcjvm.rts.Con$W1" "w0" "J"
            pops m = [name | FInvokeVirtual "ghcjvm.rts.Fiber" name _<-fmCode m,name `elem` ["popR","popW"]]
        let doubleProfile = validResume entry label resume && fmMaxLocals entry == 4 && fmMaxLocals resume == 2
              && map miSavedW (fmInfos resume) == [0]
              && length (filter (==wordRead) (fmCode entry)) == 1 && wordRead `notElem` fmCode resume
              && reservePrefix "reserveCurrentSegment" 0 4 (fmCode resume)
            wordProfile = validWordResume entry label resume && fmMaxLocals entry == 2 && fmMaxLocals resume == 4
              && wordRead `notElem` fmCode entry && wordRead `notElem` fmCode resume
              && length (filter (==FArrayStoreLong) (fmCode entry)) == 3
              && length (filter (==FArrayLoadLong) (fmCode resume)) == 1
              && reservePrefix "reserveCurrentSegment" 0 2 (fmCode resume)
            -- The imported word-call CAF profile: the entry applies one
            -- imported value to a source literal through the generic
            -- word transfer (no bank staging, hence no word stores),
            -- and the resume boxes the single result word into one
            -- constructor cell with the exact charge, roots it once,
            -- and returns through the CAF update. Every count replays
            -- the family lowering exactly; the two established
            -- profiles are untouched.
            boxedWordProfile = validWordResume entry label resume && fmMaxLocals entry == 2 && fmMaxLocals resume == 5
              && wordRead `notElem` fmCode entry && wordRead `notElem` fmCode resume
              && null (filter (==FArrayStoreLong) (fmCode entry))
              && length (filter (==FArrayLoadLong) (fmCode resume)) == 1
              && length [() | FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" <- fmCode entry] == 1
              && length [() | FNew "ghcjvm.rts.Con$W1" <- fmCode resume] == 1
              && length [() | FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V" <- fmCode resume] == 1
              && length (filter (==FArrayStore) (fmCode resume)) == 1
              && take 2 (reverse (fmCode resume)) == [FIReturn, FLdcInt 1]
              && reservePrefix "reserveCurrentSegment" 0 0 (fmCode resume)
        unless ((doubleProfile || wordProfile || boxedWordProfile) && contiguous && null foreignRefs
            && map frameRefs [entry,resume] == [[label],[]]
            && null (pops entry) && pops resume == ["popR"]
            && reservePrefix "reserve" 0 1 (fmCode entry))
          (Left "collection CAF resume group disagrees with source-owned Double/word-result geometry")
        pure entry
      entry:resumes | length resumes == 2 -> do
        start <- case fmInfos entry of
          [i] | miKind i == Thunk, miFormalArity i == 0, miIncomingW i == 0, miIncomingR i == 0
            , miSavedW i == 0, miSavedR i == 0, not (miCaptureFullWidth i) -> Right (miIndex i)
          _ -> Left "collection CAF owners are not distinct"
        let labels = [start+1..start+length resumes]
            refs = concatMap frameRefs (entry:resumes)
        let positions = [n | (n,m)<-zip [0::Int ..] methods,fmBinding m == ident]
            contiguous = case positions of [a,b,c] -> b == a+1 && c == b+1; _ -> False
            foreignRefs = [n | m<-methods,fmBinding m /= ident,n<-frameRefs m,n `elem` labels]
        unless (refs == labels && contiguous && null foreignRefs
            && map frameRefs (entry:resumes) == [[start+1],[start+2],[]]
            && map (map miSavedW . fmInfos) resumes == [[0],[1]]
            && and [validResume entry label m | (label,m)<-zip labels resumes])
          (Left "collection CAF resume group disagrees with source-owned word geometry")
        pure entry
      _ -> Left "collection CAF owners are not distinct"
    validWordResume entry label m = fmOwner m==fmOwner entry && fmDocHash m==fmDocHash entry && fmSrcHash m==fmSrcHash entry
      && fmName m=="b"++show label && case fmInfos m of
        [i] -> miIndex i==label && miKind i==ReturnPoint && miFormalArity i==1
          && miIncomingW i==1 && miIncomingR i==0 && miSavedW i==0 && miSavedR i==0 && not (miCaptureFullWidth i)
        _ -> False
    reservePrefix helper wordsNeeded refsNeeded code = case code of
      FLabel _:FLoadRef 1:FLdcInt w:FLdcInt r:FInvokeVirtual "ghcjvm.rts.Fiber" name "(II)Z"
        :FIfNe ok:FLoadRef 1:FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I":FIReturn:FLabel ready:_ ->
          helper == name && wordsNeeded == w && refsNeeded == r && ok == ready
      _ -> False
    validResume entry label m = fmOwner m == fmOwner entry && fmDocHash m == fmDocHash entry && fmSrcHash m == fmSrcHash entry
      && fmName m == "b"++show label && case fmInfos m of
        [i] -> miIndex i == label && miKind i == ReturnPoint && miFormalArity i == 1
          && miIncomingW i == 0 && miIncomingR i == 1 && miSavedW i `elem` [0,1]
          && miSavedR i == 0 && not (miCaptureFullWidth i)
        _ -> False
    frameRefs m = scan (fmCode m)
      where
        scan (FLoadRef 1:FLoadRef 0:FGetField owner "infos" "[Lghcjvm/rts/Info;":FLdcInt label:FArrayLoad:FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V":rest)
          | owner == fmOwner m = label:scan rest
        scan (_:rest) = scan rest
        scan [] = []
    one staticsPos caf = do
      info <- case fmInfos caf of
        [single] | miKind single == Thunk -> Right single
        _ -> Left "collection CAF method does not declare exactly one THUNK info"
      slot <- case Map.lookup (LM.identityKey (fmBinding caf)) staticsPos of
        Just found -> Right found
        _ -> Left "collection CAF binding is not exactly one statics position"
      pure (fmBinding caf, slot, miIndex info)

-- | One placed method agrees with its geometry: exactly one info whose
-- index is the module-global label, whose kind, formal arity and
-- incoming counts replay the placement, and whose saved counts and
-- capture replay the seam pins. A frame resume refuses with its
-- owning seam named; a THUNK off the static cell, or a non-THUNK on
-- it, refuses at the cell join.
checkPlacedMethod :: Set.Set String -> AstDoc -> CollectionGeometry -> Map.Map String [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (CollectionMethod, [FinishedMethod]) -> Either String ()
checkPlacedMethod _ doc _ _ placed (cm, ms)
  | isMainAssemblyShape doc (cmBinding cm) = checkMainGroupPlaced doc placed cm ms
checkPlacedMethod staticsSet doc geo placedGroups placed (cm, ms) = do
  entry <- case Map.findWithDefault [] (LM.identityKey (cmBinding cm)) placedGroups of
    [e] -> Right e
    _ -> Left ("collection placement without exactly one placed entry: " ++ LM.prettyIdentity (cmBinding cm))
  let onStatics = Set.member (LM.identityKey (cmBinding cm)) staticsSet
  case (entry,ms) of
    ((_,_,Nothing,infos),first:rest) | length infos > 1 -> do
      checkSinglePlacedMethod cm onStatics first
      unless (concatMap fmInfos (first:rest) == infos)
        (Left "REF case method infos disagree with source-derived placement")
    _ -> case ms of
      [m] -> checkSinglePlacedMethod cm onStatics m
      -- Legacy plan-less tail alternatives remain single-method. Source
      -- case alternatives were checked against their complete infos above.
      [entryM, resumeM] -> case entry of
        (_, _, Nothing, _) -> Left ("collection REF entry carries no continuation pair: " ++ LM.prettyIdentity (cmBinding cm))
        (ident, label, Just plan, infos) -> checkContinuationPair cm onStatics doc geo placed (ident, label, plan, infos) entryM resumeM
      _ -> Left ("collection placement without one entry method or one entry/resume pair: " ++ LM.prettyIdentity (cmBinding cm))

-- | Coordinator-declared Main print-THUNK bodies, hidden from the
-- legacy zero/one CAF join: private code entries sharing the
-- public driver owner with no static cell, exactly the case that
-- join's comment already describes. Each body must match its
-- coordinator decl (binding, "b<label>" name, single THUNK info at
-- the decl index); a missing, duplicated or mismatched body refuses
-- here with the decl named. Entry, resume and hput methods are
-- never hidden: only THUNK-kind own decls select bodies, and Main
-- entries are Function while resumes are ReturnPoint.
hideMainThunkBodies :: AstDoc -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [FinishedMethod] -> Either String [FinishedMethod]
hideMainThunkBodies doc placed methods = do
  bodies <- concat <$> mapM thunkBodiesFor placed
  pure (hideMethods methods bodies)
  where
    thunkBodiesFor (ident, _, _, _)
      | not (isMainAssemblyShape doc ident) = Right []
      | otherwise = do
          decls <- mainGroupDecls doc placed ident
          mapM (findBody ident) (filter ((== Thunk) . ridKind) decls)
    findBody ident decl = case
      [m | m <- methods, fmBinding m == ident, fmName m == ridLabel decl] of
      [m] -> case fmInfos m of
        [single]
          | miKind single == Thunk
          , toInteger (miIndex single) == toInteger (ridInfoIndex decl) -> Right m
        _ -> Left ("Main print THUNK body does not declare exactly its coordinator THUNK info: " ++ fmName m)
      _ -> Left ("Main print THUNK decl lacks exactly one owned method: " ++ ridLabel decl)

-- | Source-proven captured-THUNK provenance for Main-placed bindings:
-- the (binding, info-index) pairs of the OWN THUNK-kind coordinator
-- decls from 'mainGroupDecls'. Non-Main bindings contribute nothing;
-- entry and resume decls are not captured THUNKs. The carrier
-- validates each pair (recorded label, exactly one owned capture
-- method) and feeds them alongside the closed private pairs to the
-- existing capture validators, so exactly the rows the Main lowering
-- stages are admitted without touching closed rows or THUNK0
-- exactness. Decl index and method info index coincide by
-- 'checkMainGroupPlaced', so the pair key matches both spaces.
mainCapturedPairs :: AstDoc -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> Either String [(LM.Identity, Integer)]
mainCapturedPairs doc placed =
  concat <$> mapM pairsFor placed
  where
    pairsFor (ident, _, _, _)
      | not (isMainAssemblyShape doc ident) = Right []
      | otherwise = do
          decls <- mainGroupDecls doc placed ident
          Right [(ident, toInteger (ridInfoIndex decl)) | decl <- decls, ridKind decl == Thunk]

-- | Per-method collection agreement for one Main-placed group: every
-- group method declares exactly one info, and the info index, kind
-- and arity agree with the coordinator decl for its dispatch
-- position (entry plus every extra decl, in order). The decls are the
-- same 'mainGroupDecls' the count, name and binding gates use, so a
-- forged, dropped, reordered or mis-typed group method refuses here
-- with the coordinator position named.
checkMainGroupPlaced :: AstDoc -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> CollectionMethod -> [FinishedMethod] -> Either String ()
checkMainGroupPlaced doc placed cm ms = do
  decls <- mainGroupDecls doc placed (cmBinding cm)
  unless (length ms == length decls)
    (Left ("collection Main group method count disagrees with the coordinator decls: " ++ LM.prettyIdentity (cmBinding cm)))
  mapM_ (uncurry checkOne) (zip decls ms)
  where
    checkOne decl m = do
      unless (fmBinding m == cmBinding cm)
        (Left ("collection Main group binding disagrees with the placed method: " ++ LM.prettyIdentity (cmBinding cm)))
      unless (fmName m == ridLabel decl)
        (Left ("collection Main group method name disagrees with the coordinator decl: " ++ fmName m))
      single <- case fmInfos m of
        [one] -> Right one
        _ -> Left ("collection Main group method does not declare exactly one info: " ++ fmName m)
      unless (toInteger (miIndex single) == toInteger (ridInfoIndex decl))
        (Left ("collection Main group info index disagrees with the coordinator decl at " ++ fmName m))
      unless (miKind single == ridKind decl)
        (Left ("collection Main group info kind disagrees with the coordinator decl at " ++ fmName m))
      -- Arity agrees except for coordinator-filed THUNK bodies: the
      -- decl pins the empty closure formals (arity 0, enforced by
      -- the lowering's own 'requirePrintThunkDecl' gate) while the
      -- lowered method pins the staged word lane (arity 1, enforced
      -- by the lowering's own construction and checks). Both sides
      -- stay pinned in their own lanes; the assembly agreement here
      -- pins what the coordinator determines for thunk bodies
      -- (binding, name, single THUNK info, index, kind).
      unless (ridKind decl == Thunk
              || toInteger (miFormalArity single) == toInteger (ridArity decl))
        (Left ("collection Main group info arity disagrees with the coordinator decl at " ++ fmName m))

-- | Per-method collection agreement for a single dispatched entry
-- method. Pure and tail-transfer methods declare exactly one info
-- with placement geometry; a lone resume info refuses here (it
-- dispatches as its own method, joined through the pair below).
checkSinglePlacedMethod :: CollectionMethod -> Bool -> FinishedMethod -> Either String ()
checkSinglePlacedMethod cm isCaf m = do
  let ctx = "collection." ++ fmName m
      methodGeo = cmGeometry cm
  unless (fmDescriptor m == planDescriptor)
    (Left ("method descriptor disagrees at " ++ ctx))
  case fmInfos m of
    [single] -> do
      when (miKind single == ReturnPoint)
        (Left ("info kind is a frame resume at " ++ ctx ++ ": resume methods dispatch through their continuation pair"))
      checkSingleInfo cm isCaf methodGeo ctx single
    _ -> Left ("method does not declare exactly one entry info at " ++ ctx)

-- | Pair agreement for one continuation: the entry method declares
-- the placed FUNCTION info, and the resume method -- a DISTINCT
-- dispatchable method under the allocated module-global label --
-- declares the allocated RETURN_POINT resume info whose geometry the
-- shared guard pins. The join checks the ACTUAL native-resolved
-- pair (pair shape, saved layout, Info geometry, callsite geometry):
-- role-local method checks plus this pair agreement replace the old
-- same-method aggregate counts, which no genuine dispatched shape
-- can satisfy.
checkContinuationPair :: CollectionMethod -> Bool -> AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> FinishedMethod -> FinishedMethod -> Either String ()
checkContinuationPair cm isCaf doc geo placed entry entryM resumeM = do
  let ctx = "collection." ++ fmName entryM ++ "+" ++ fmName resumeM
      methodGeo = cmGeometry cm
  spec <- case matchContinuation doc geo placed entry of
    Right s -> Right s
    Left err -> Left ("collection resume pair without a matched continuation at " ++ ctx ++ ": " ++ err)
  unless (csResumeIndex spec == resumeIndexFor geo (cmLabel cm))
    (Left ("resume index disagrees with the allocated continuation label at " ++ ctx))
  unless (fmDescriptor entryM == planDescriptor)
    (Left ("entry method descriptor disagrees at " ++ ctx))
  unless (fmBinding entryM == cmBinding cm)
    (Left ("entry method binding disagrees at " ++ ctx))
  entryInfo <- case fmInfos entryM of
    [single] -> Right single
    _ -> Left ("entry method does not declare exactly one info at " ++ ctx)
  when (miKind entryInfo == ReturnPoint)
    (Left ("entry info kind is a frame resume at " ++ ctx))
  checkSingleInfo cm isCaf methodGeo ctx entryInfo
  unless (fmDescriptor resumeM == planDescriptor)
    (Left ("resume method descriptor disagrees at " ++ ctx))
  unless (fmBinding resumeM == cmBinding cm)
    (Left ("resume method binding disagrees at " ++ ctx))
  unless (fmName resumeM == "b" ++ show (csResumeIndex spec))
    (Left ("resume method is not the allocated module-global label at " ++ ctx))
  case fmInfos resumeM of
    [resumeInfo] -> checkResumeInfo spec entryInfo resumeInfo ctx
    _ -> Left ("resume method does not declare exactly one info at " ++ ctx)

-- | Placement agreement for one entry info: the module-global index,
-- the placement kind, formal arity, incoming and saved counts and
-- the capture width replay the placement, and THUNK agrees with the
-- static cell join.
checkSingleInfo :: CollectionMethod -> Bool -> BankGeometry -> String -> MethodInfo -> Either String ()
checkSingleInfo cm isCaf geo ctx info = do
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
