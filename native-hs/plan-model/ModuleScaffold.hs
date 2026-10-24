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
-- entry label. The geometry travels from the validated request through
-- the shared 'CollectionGeometry' interface and must equal the
-- request's own derivation; the exact-Hello path above is untouched.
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

import Control.Monad (unless, when)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedBodyAdapter (adaptPureBody)
import FinishedMethod
  ( FinishedMethod
  , FinishedOp (FLabel)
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
import Jstg.Ast (AstDoc)
import ModuleCollection
  ( CollectionGeometry
  , CollectionMethod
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
import PlanModel (Plan, mOwner, pDocHash, pMethod, pSrcHash, planDescriptor)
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

-- | Join one generic collection beyond the Hello shape: the shared
-- geometry, the validated request it was derived from, and one
-- supplied entry method per placement in module-global order. The
-- geometry must equal the request's own derivation, so a caller
-- geometry can never smuggle a foreign layout in; the bound backend
-- entry plans re-adapt through the pure body adapter (tail-transfer
-- and frame bodies refuse there with their owning seam named) and the
-- supplied methods must equal that re-adaptation, so a method adapted
-- under one layout can never join an assembly bound to another. Then
-- every structural gate reuses 'validateFinishedMethod' with the
-- methods as their own module context. Anything else -- a count, name,
-- owner, binding, table, entry or CAF disagreement, a per-method
-- geometry disagreement, or a re-adaptation mismatch -- refuses with
-- 'Left' and yields no assembly. The exact-Hello path above is
-- untouched; this profile only opens the method count, the info
-- geometry and the table layout.
assembleCollection
  :: CollectionGeometry
  -> ModuleRequest
  -> [FinishedMethod]
  -> Either String CollectionAssembly
assembleCollection geo req methods = do
  derived <- collectionGeometry req
  unless (derived == geo)
    (Left "collection geometry disagrees with the validated request")
  let docHash = mrDocHash req
      srcHash = mrSrcHash req
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  checkHashAgreement docHash srcHash methods
  placed <- collectEntryMethods req
  mapM_ (checkPlacedPlan docHash srcHash (cgOwner geo)) placed
  fresh <- mapM adaptPlaced placed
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

-- | Re-adapt one bound entry plan through the pure body adapter. A
-- plan carrying resolved tail transfers or reserve/resume frames
-- refuses here with its owning seam named; no allocation or frame
-- protocol is introduced.
adaptPlaced :: (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String FinishedMethod
adaptPlaced (ident, label, plan, infos) = adaptPureBody ident label infos plan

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
