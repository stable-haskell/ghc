-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the closed REF/VOID tail producer: synthetic and
-- real compiler-recorded wrappers lower to methods that validate
-- against their placement identities with canonical round-trips and
-- byte-identity re-encoding, while every out-of-slice shape refuses
-- with its exact diagnostic. Reads the synthetic fixtures (first three
-- @argv@ entries, else the repo-root-relative defaults below) plus
-- the retained Hello and int documents; no JVM execution.
--
-- Scope labels (honest): @ref-tail-synth.jstg.json@ is a hand-authored
-- synthetic document (unit @refsynth@, module @ReSynth@) proving the
-- lane is independent of Hello names and table positions: owned jumps
-- (R1), an owned @Pap@ operand (R2), proven lifted-kind static
-- operands (R3: the @lazyTop@ CAF cell under @RefCafCell@ and the
-- @conTop@ constructor static under @RefConValue@, each banked from
-- its statics slot with its source shape matching the context kind)
-- and a @THUNK@ caller. There is no @RefEvaluatedClosure@ positive:
-- no validated source shape distinguishes an evaluated closure (see
-- the boundary OWED note). The old address-bytes-at-@combineTop@ shape
-- (@mixTop@) stays in the fixture as a negative addr->lifted refusal
-- regression: an @Addr#@ carrier never masquerades as lifted.
-- @ref-tail-refused.jstg.json@ is a hand-authored
-- synthetic document (unit @refsynth@, module @ReBad@) whose selected
-- items each refuse for exactly one named reason. The standing-in
-- refused-document context carries no import decls, so its imported
-- callee refuses for want of a validated decl, naming the import.
-- @ref-tail-import.jstg.json@ is a hand-authored synthetic document
-- (unit @refimport@, module @ReImport@) proving the imported-call slice
-- independent of real prim names and table positions: an unpack-style
-- imported jump dispatching its imports-table position with one @addr@
-- formal banking address bytes (R4 plus the addr-static positive),
-- a 0-arity imported @THUNK@ riding its
-- proven CAF slot as a lifted value, and one named negative per
-- imported refusal (partial\/oversaturated imported spine, import
-- without decl, import without info index, unknown arg-rep spelling,
-- imported function as value, lifted value at an addr formal, @void#@
-- and literal at addr positions, local at an addr position in code),
-- a @main2@-style updatable-thunk caller jumping the same unpack
-- import from no formals, and two dense-@VOID@ positives pinning the
-- R-bank numbering (leading @[void,addr]@ banks at @r0@, middle
-- @[lifted,void,addr]@ at @r0,@r1@: erased positions consume no
-- slot).
-- The decl rows, infos positions and statics kinds below stand in for
-- the coordinator derivation (an arity-0 import row yields @CafCell@);
-- result reps travel on the decls but never gate. The Hello document
-- contributes the real compiler-recorded root wrappers (@Main.main@
-- and @:Main.main@, proved by AST identity); the int document
-- contributes a real unknown-representation formal. Contexts below play
-- the coordinator role: they are built from the same fixture source as
-- the documents, standing in for the validated request placements,
-- Infos, imports and static kinds the integration will derive. The
-- authoritative derivation happens at the shared join, not here.
--
-- Taxonomy note: every lowering refusal here is scope-decline class
-- (@UnsupportedShape@ at the coordinator); only a supplied method that
-- disagrees with the assembly re-derivation is integrity class
-- (@InvalidDocument@). The check asserts the exact string of every
-- refusal, so either taxonomy renaming breaks loudly here first.
module Main (main) where

import Control.Monad (unless)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , FinishedOp (..)
  , InfoKind (..)
  , encodeFinishedMethod
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmInfos
  , fmName
  , fmOwner
  , miFormalArity
  , miIndex
  , miKind
  , parseFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (AstBinder)
  , AstDoc (..)
  , AstExpr (AstApp)
  , AstExternal (AstExternal)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , astExternals
  , astItems
  , astUnit
  , binderIdent
  , binderReps
  , closureDeadEnd
  , closureTypeReps
  , identModule
  , identName
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleRefTailLower
  ( RefContext (..)
  , RefInfoDecl (..)
  , RefStaticKind (..)
  , checkRefTailJoin
  , lowerRefTailMethod
  , voidPrimIdentity
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let (synthPath, refusedPath, importPath) = case argv of
        (a : b : c : _) -> (a, b, c)
        (a : b : _) -> (a, b, "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json")
        (a : _) -> (a, "native-hs/plan/fixtures/plan-model/ref-tail-check/ref-tail-refused.jstg.json"
                       , "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json")
        _ -> ( "tests/e2e/fixtures-finished-method/ref-tail-synth.jstg.json"
             , "native-hs/plan/fixtures/plan-model/ref-tail-check/ref-tail-refused.jstg.json"
             , "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json"
             )
  synthText <- readFile synthPath
  synth <- case parseJson synthText >>= readAstDoc of
    Left why -> ioError (userError ("synth fixture refused: " ++ why))
    Right parsed -> pure parsed
  refusedText <- readFile refusedPath
  refused <- case parseJson refusedText >>= readAstDoc of
    Left why -> ioError (userError ("refused fixture refused: " ++ why))
    Right parsed -> pure parsed
  importText <- readFile importPath
  importDoc <- case parseJson importText >>= readAstDoc of
    Left why -> ioError (userError ("import fixture refused: " ++ why))
    Right parsed -> pure parsed
  helloText <- readFile "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
  hello <- case parseJson helloText >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  intText <- readFile "tests/e2e/fixtures-finished-method/int-main.jstg.json"
  intDoc <- case parseJson intText >>= readAstDoc of
    Left why -> ioError (userError ("int fixture refused: " ++ why))
    Right parsed -> pure parsed
  positiveSynth synth
  refusalFile refused
  positiveImport importDoc
  refusalImport importDoc
  positiveThunkJump importDoc
  positiveDenseVoid importDoc
  ordFloatedThunkLowers
  positiveReal hello
  refusalReal hello
  boundaryInt intDoc
  boundaryCode synth refused hello importDoc
  putStrLn "ModuleRefTailLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

assertRefuses :: String -> Either String a -> String -> IO ()
assertRefuses label result expected = case result of
  Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
  Right _ -> ioError (userError (label ++ ": lowered instead of refusing"))

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

-- | The synthetic placed identities, mirroring the fixture document.
synthIdent :: String -> LM.Identity
synthIdent name = LM.Identity "binding" "refsynth" "ReSynth" name "v" Nothing Nothing

-- | Authoritative placement declarations for the synthetic document:
-- every carried closure plus the @combineTop@ callee, with real
-- infos-table indices and method labels.
synthDecls :: [RefInfoDecl]
synthDecls =
  [ RefInfoDecl (synthIdent "leafTop") Function 1 0 "b0"
  , RefInfoDecl (synthIdent "stepTop") Function 1 1 "b1"
  , RefInfoDecl (synthIdent "finTop") Function 1 2 "b2"
  , RefInfoDecl (synthIdent "helperTop") Function 1 3 "b3"
  , RefInfoDecl (synthIdent "combineTop") Function 2 4 "b4"
  , RefInfoDecl (synthIdent "useTop") Function 1 5 "b5"
  , RefInfoDecl (synthIdent "mixTop") Function 1 6 "b6"
  , RefInfoDecl (synthIdent "lazyTop") Thunk 0 7 "b7"
  , RefInfoDecl (synthIdent "cafUseTop") Function 1 8 "b8"
  , RefInfoDecl (synthIdent "conUseTop") Function 1 9 "b9"
  ]

-- | The synthetic statics table: the two string-address cells in
-- first-use order, then the @lazyTop@ CAF cell and the @conTop@
-- constructor static. The address cells keep their true
-- 'RefAddressBytes' kind so @mixTop@ proves the addr->lifted refusal;
-- the CAF cell carries 'RefCafCell', the lifted-compatible kind the
-- carrier fixes for evaluated CAF cells, so @cafUseTop@ proves the
-- valid R3 positive; the constructor static carries 'RefConValue',
-- the lifted-compatible kind the carrier fixes for constructor
-- values, so @conUseTop@ proves the second R3 positive from a
-- source-shape-matching item (its right-hand side genuinely is @con@).
-- Each kind below stands in for the authoritative kind the shared
-- join derives; the source-shape pairing is documented, not derived.
synthStatics :: [LM.Identity]
synthStatics = [synthIdent "blobTop", synthIdent "blob2Top", synthIdent "lazyTop", synthIdent "conTop"]

synthKinds :: [(LM.Identity, RefStaticKind)]
synthKinds =
  [ (synthIdent "blobTop", RefAddressBytes)
  , (synthIdent "blob2Top", RefAddressBytes)
  , (synthIdent "lazyTop", RefCafCell)
  , (synthIdent "conTop", RefConValue)
  ]

synthCtx :: RefContext
synthCtx = RefContext [] synthStatics synthKinds synthDecls [] []

-- | The refused-document placed identities.
badIdent :: String -> LM.Identity
badIdent name = LM.Identity "binding" "refsynth" "ReBad" name "v" Nothing Nothing

extFunIdent :: LM.Identity
extFunIdent = LM.Identity "binding" "ghc-internal" "ExtMod" "extFun" "v" Nothing Nothing

extValIdent :: LM.Identity
extValIdent = LM.Identity "binding" "ghc-internal" "IO" "extVal" "v" Nothing Nothing

badDecls :: [RefInfoDecl]
badDecls =
  [ RefInfoDecl (badIdent "stepBad") Function 1 0 "b0"
  , RefInfoDecl (badIdent "finBad") Function 1 1 "b1"
  , RefInfoDecl (badIdent "lazyBad") Thunk 0 2 "b2"
  , RefInfoDecl (badIdent "helperBad") Function 1 3 "b3"
  , RefInfoDecl (badIdent "pairBad") Function 2 4 "b4"
  , RefInfoDecl (badIdent "badImport") Function 1 5 "b5"
  , RefInfoDecl (badIdent "badPartial") Function 1 6 "b6"
  , RefInfoDecl (badIdent "badOver") Function 1 7 "b7"
  , RefInfoDecl (badIdent "badGhost") Function 1 8 "b8"
  , RefInfoDecl (badIdent "badThunkCallee") Function 1 9 "b9"
  , RefInfoDecl (badIdent "badLiftedCaller") Function 2 10 "b10"
  , RefInfoDecl (badIdent "badVoidVal") Function 1 11 "b11"
  , RefInfoDecl (badIdent "badCafOp") Function 1 12 "b12"
  , RefInfoDecl (badIdent "badExtOp") Function 1 13 "b13"
  , RefInfoDecl (badIdent "badCapture") Function 1 14 "b14"
  , RefInfoDecl (badIdent "badCase") Function 1 15 "b15"
  , RefInfoDecl (badIdent "badUpArgs") Function 1 16 "b16"
  , RefInfoDecl (badIdent "badReNull") Function 1 17 "b17"
  , RefInfoDecl (badIdent "badThunkPap") Thunk 0 18 "b18"
  ]

badCtx :: RefContext
badCtx = RefContext [extFunIdent, extValIdent] [] [] badDecls [] []

-- | The import-document placed identities: owned closures under
-- @ReImport@, imported values under @ExtPrim@.
impIdent :: String -> LM.Identity
impIdent name = LM.Identity "binding" "refimport" "ReImport" name "v" Nothing Nothing

extImpIdent :: String -> LM.Identity
extImpIdent name = LM.Identity "binding" "ghc-internal" "ExtPrim" name "v" Nothing Nothing

-- | Authoritative placement declarations for the import document:
-- every carried closure, with real infos-table indices and labels.
importDecls :: [RefInfoDecl]
importDecls =
  [ RefInfoDecl (impIdent "leafImp") Function 1 0 "b0"
  , RefInfoDecl (impIdent "finImp") Function 1 1 "b1"
  , RefInfoDecl (impIdent "combineImp") Function 2 2 "b2"
  , RefInfoDecl (impIdent "callImpTop") Function 1 3 "b3"
  , RefInfoDecl (impIdent "useThunkTop") Function 1 4 "b4"
  , RefInfoDecl (impIdent "badPartialImp") Function 1 5 "b5"
  , RefInfoDecl (impIdent "badOverImp") Function 1 6 "b6"
  , RefInfoDecl (impIdent "badGhostImp") Function 1 7 "b7"
  , RefInfoDecl (impIdent "badNoIdxImp") Function 1 8 "b8"
  , RefInfoDecl (impIdent "badWeirdImp") Function 1 9 "b9"
  , RefInfoDecl (impIdent "badFunValImp") Function 1 10 "b10"
  , RefInfoDecl (impIdent "badAddrOpImp") Function 1 11 "b11"
  , RefInfoDecl (impIdent "badVoidAddrImp") Function 1 12 "b12"
  , RefInfoDecl (impIdent "badLitAddrImp") Function 1 13 "b13"
  , RefInfoDecl (impIdent "thunkJumpTop") Thunk 0 14 "b14"
  , RefInfoDecl (impIdent "denseLeadTop") Function 1 15 "b15"
  , RefInfoDecl (impIdent "denseMidTop") Function 1 16 "b16"
  ]

-- | The import-document tables: every document external rides the
-- imports table; the statics table holds the @blobImp@ address bytes
-- and the 0-arity imported thunk, whose kinds stand in for the
-- coordinator derivation (string item to @RefAddressBytes@, arity-0
-- import row to @RefCafCell@).
importImports :: [LM.Identity]
importImports = map extImpIdent ["unpackBytes", "extThunkVal", "ghostImp", "noIdxImp", "weirdImp", "densePairImp", "denseTripleImp"]

importStatics :: [LM.Identity]
importStatics = [impIdent "blobImp", extImpIdent "extThunkVal"]

importKinds :: [(LM.Identity, RefStaticKind)]
importKinds =
  [ (impIdent "blobImp", RefAddressBytes)
  , (extImpIdent "extThunkVal", RefCafCell)
  ]

-- | The validated import declarations standing in for the coordinator
-- rows: identity, arity, argument reps and (informational) result reps.
-- @ghostImp@ deliberately carries no row; @noIdxImp@ carries a row but
-- no infos index. @densePairImp@ (@void,addr@) and @denseTripleImp@
-- (@lifted,void,addr@) pin the dense-@VOID@ bank numbering.
importDeclRows :: [LM.Import]
importDeclRows =
  [ LM.Import (extImpIdent "unpackBytes") 1 ["addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "extThunkVal") 0 [] (Just ["lifted"])
  , LM.Import (extImpIdent "noIdxImp") 1 ["addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "weirdImp") 1 ["int"] (Just ["lifted"])
  , LM.Import (extImpIdent "densePairImp") 2 ["void", "addr"] (Just ["lifted"])
  , LM.Import (extImpIdent "denseTripleImp") 3 ["lifted", "void", "addr"] (Just ["lifted"])
  ]

-- | The validated import infos-table positions, exactly the
-- imports-table order positions above: @noIdxImp@ deliberately
-- carries none, so its call refuses naming it. The dense pair and
-- triple ride positions 5 and 6.
importInfos :: [(LM.Identity, Int)]
importInfos =
  [ (extImpIdent "unpackBytes", 0)
  , (extImpIdent "extThunkVal", 1)
  , (extImpIdent "weirdImp", 4)
  , (extImpIdent "densePairImp", 5)
  , (extImpIdent "denseTripleImp", 6)
  ]

importCtx :: RefContext
importCtx = RefContext importImports importStatics importKinds importDecls importDeclRows importInfos

-- | The imported positives: the unpack-style imported jump banks
-- address bytes from its statics slot and dispatches its
-- imports-table position through the @imports@ window, while the
-- 0-arity imported thunk rides its proven CAF slot as a lifted value.
-- Result reps travel on the decl rows but never gate.
positiveImport :: AstDoc -> IO ()
positiveImport doc = do
  call <- lowerNamed importCtx doc "ReImport" "callImpTop"
  use <- lowerNamed importCtx doc "ReImport" "useThunkTop"
  let methods = [call, use]
  assert "imported methods are b3,b4" (map fmName methods == ["b3", "b4"])
  assert "imported owner derives from the document"
    (all (== "hs/refimport/ReImport") (map fmOwner methods))
  assert "callImpTop banks the address slot at r0 then dispatches the imports position"
    (bankStores call == [(0, "r")] && tableLoads "statics" call == [0]
      && tableLoads "imports" call == [0])
  assert "callImpTop reads no infos table"
    (tableLoads "infos" call == [])
  assert "useThunkTop banks the proven thunk slot at r0 then dispatches combineImp"
    (bankStores use == [(0, "r")] && tableLoads "statics" use == [1]
      && tableLoads "infos" use == [2])
  assertUniqueAssembly "import" methods
  let provided = map fmBinding methods
      labelMap = zip provided ([3, 4] :: [Integer])
  mapM_ (checkMethod provided labelMap methods) methods
  case findItem "ReImport" "callImpTop" doc of
    Nothing -> ioError (userError "import fixture is missing callImpTop")
    Just item -> case checkRefTailJoin importCtx docHash srcHash doc item call of
      Left why -> ioError (userError ("import join refused: " ++ why))
      Right () -> pure ()

-- | Every import-document selected refusal, each with its exact string.
refusalImport :: AstDoc -> IO ()
refusalImport doc = do
  badPartial <- lowerEither importCtx doc "ReImport" "badPartialImp"
  assertRefuses "partial imported application refuses" badPartial
    "ref tail application is partial: 0 argument(s) for arity 1"
  badOver <- lowerEither importCtx doc "ReImport" "badOverImp"
  assertRefuses "oversaturated imported application refuses" badOver
    "ref tail application is oversaturated: 2 argument(s) for arity 1"
  badGhost <- lowerEither importCtx doc "ReImport" "badGhostImp"
  assertRefuses "import without a decl refuses" badGhost
    "ref tail imported callee has no declared import: ExtPrim.ghostImp"
  badNoIdx <- lowerEither importCtx doc "ReImport" "badNoIdxImp"
  assertRefuses "import without an info index refuses" badNoIdx
    "ref tail imported callee has no info index: ExtPrim.noIdxImp"
  badWeird <- lowerEither importCtx doc "ReImport" "badWeirdImp"
  assertRefuses "unknown import arg rep refuses" badWeird
    "ref tail import arg rep is unknown: \"int\""
  badFunVal <- lowerEither importCtx doc "ReImport" "badFunValImp"
  -- unpackBytes has a source-proven external FUNCTION shape, but this
  -- context supplies no RefClosureValue slot; callable import membership
  -- alone cannot materialize the function value.
  assertRefuses "imported function value without closure slot refuses" badFunVal
    "ref tail external function value needs a proven closure static slot"
  badAddrOp <- lowerEither importCtx doc "ReImport" "badAddrOpImp"
  assertRefuses "lifted value at an addr formal refuses" badAddrOp
    "ref tail static kind is not address bytes: caf-cell"
  badVoidAddr <- lowerEither importCtx doc "ReImport" "badVoidAddrImp"
  assertRefuses "void# at an addr formal refuses" badVoidAddr
    "ref tail addr position carries the erased void#"
  badLitAddr <- lowerEither importCtx doc "ReImport" "badLitAddrImp"
  assertRefuses "literal at an addr formal refuses" badLitAddr
    "ref tail addr operand is not a value variable"
  -- The carried VOID-shaped control closures still lower, proving the
  -- refusals are per-shape and not per-document. @combineImp@ takes a
  -- lifted formal, so it only ever rides as a callee: selected as a
  -- caller it refuses at the VOID-formal gate.
  leaf <- lowerNamed importCtx doc "ReImport" "leafImp"
  fin <- lowerNamed importCtx doc "ReImport" "finImp"
  assert "control closures are b0,b1"
    (map fmName [leaf, fin] == ["b0", "b1"])
  combineCaller <- lowerEither importCtx doc "ReImport" "combineImp"
  assertRefuses "lifted-formal callee is not a VOID caller" combineCaller
    "ref tail closure formals are not VOID-only"

-- | The @main2@-style positive: an updatable-thunk caller with no
-- formals jumps the unpack import, banking address bytes from its
-- statics slot at @r0@ and dispatching imports-table position 0
-- through the @imports@ window, never @infos@. Mirrors the real
-- compiler-recorded @Main.main2 -> unpackCString#@ body shape (thunk
-- caller, single @addr@ actual) under synthetic names.
positiveThunkJump :: AstDoc -> IO ()
positiveThunkJump doc = do
  jump <- lowerNamed importCtx doc "ReImport" "thunkJumpTop"
  assert "thunkJumpTop is b14" (fmName jump == "b14")
  assert "thunkJumpTop keeps the document owner"
    (fmOwner jump == "hs/refimport/ReImport")
  assert "thunkJumpTop banks the address slot at r0 then dispatches the imports position"
    (bankStores jump == [(0, "r")] && tableLoads "statics" jump == [0]
      && tableLoads "imports" jump == [0])
  assert "thunkJumpTop reads no infos table"
    (tableLoads "infos" jump == [])
  assert "thunkJumpTop owns a THUNK info of formal arity 0"
    (case fmInfos jump of
      [info] -> miKind info == Thunk && miFormalArity info == 0 && miIndex info == 14
      _ -> False)
  assertUniqueAssembly "thunk-jump" [jump]
  let provided = [fmBinding jump]
      labelMap = zip provided ([14] :: [Integer])
  checkMethod provided labelMap [jump] jump
  case findItem "ReImport" "thunkJumpTop" doc of
    Nothing -> ioError (userError "import fixture is missing thunkJumpTop")
    Just item -> case checkRefTailJoin importCtx docHash srcHash doc item jump of
      Left why -> ioError (userError ("thunk-jump join refused: " ++ why))
      Right () -> pure ()

-- | Dense-@VOID@ R-bank positives: erased positions pass no word and
-- consume no @r@ slot. Leading @[void,addr]@ banks its address at
-- @r0@ (not @r1@); middle @[lifted,void,addr]@ banks the thunk slot
-- and the address at @r0,@r1@ (not @r0,@r2@). Both dispatch their
-- imports-table positions (5, 6) through the @imports@ window, never
-- @infos@. Haskell formal arity and the @VOID@ admission gates are
-- unchanged: partial\/oversaturated imported spines still refuse
-- above, and the addr->lifted refusal stands.
positiveDenseVoid :: AstDoc -> IO ()
positiveDenseVoid doc = do
  lead <- lowerNamed importCtx doc "ReImport" "denseLeadTop"
  mid <- lowerNamed importCtx doc "ReImport" "denseMidTop"
  let methods = [lead, mid]
  assert "dense methods are b15,b16" (map fmName methods == ["b15", "b16"])
  assert "dense methods keep the document owner"
    (all (== "hs/refimport/ReImport") (map fmOwner methods))
  assert "denseLeadTop banks the address at r0 past the leading VOID"
    (bankStores lead == [(0, "r")] && tableLoads "statics" lead == [0]
      && tableLoads "imports" lead == [5])
  assert "denseLeadTop reads no infos table"
    (tableLoads "infos" lead == [])
  assert "denseMidTop banks the thunk and address at r0,r1 past the middle VOID"
    (bankStores mid == [(0, "r"), (1, "r")] && tableLoads "statics" mid == [1, 0]
      && tableLoads "imports" mid == [6])
  assert "denseMidTop reads no infos table"
    (tableLoads "infos" mid == [])
  assertUniqueAssembly "dense-void" methods
  let provided = map fmBinding methods
      labelMap = zip provided ([15, 16] :: [Integer])
  mapM_ (checkMethod provided labelMap methods) methods
  case findItem "ReImport" "denseLeadTop" doc of
    Nothing -> ioError (userError "import fixture is missing denseLeadTop")
    Just item -> case checkRefTailJoin importCtx docHash srcHash doc item lead of
      Left why -> ioError (userError ("dense-void join refused: " ++ why))
      Right () -> pure ()

-- | Floated top-level callers lower: an ordinal-carrying nullary
-- updatable thunk applying an imported function to a proven closure
-- static and a proven owned constructor static mints its method under
-- the full ord-carrying identity (the upstream @arith001@
-- @Main.r42#0@ shape: @toRational $fRealDouble d42#0@; see Note
-- [Floated top-level binders carry ordinals] in ModuleRefTailJoin).
-- The huge-ordinal twin refuses at the binder gate, never lowering.
ordFloatedThunkLowers :: IO ()
ordFloatedThunkLowers = do
  method <- case lowerRefTailMethod ordCtx docHash srcHash ordDoc ordItem of
    Left why -> ioError (userError ("floated thunk refused: " ++ why))
    Right lowered -> pure lowered
  assert "floated method binds the ord-carrying identity"
    (fmBinding method == ordCallerKey)
  assert "floated method takes the placement label" (fmName method == "b0")
  assert "floated method keeps the document owner"
    (fmOwner method == "hs/ordsynth/OrdSynth")
  assert "floated method banks both statics then dispatches the imports position"
    (bankStores method == [(0, "r"), (1, "r")]
      && tableLoads "statics" method == [0, 1]
      && tableLoads "imports" method == [0])
  assert "floated descriptor is (Fiber)I"
    (fmDescriptor method == "(Lghcjvm/rts/Fiber;)I")
  case checkRefTailJoin ordCtx docHash srcHash ordDoc ordItem method of
    Left why -> ioError (userError ("floated re-derivation refused: " ++ why))
    Right () -> pure ()
  case lowerRefTailMethod ordCtx docHash srcHash ordBadDoc ordBadItem of
    Left why -> assert "huge ordinal names the binder gate"
      (why == "ref tail binder is not an exported-present lifted top-level value")
    Right bad -> ioError (userError ("huge ordinal lowered: " ++ fmName bad))

-- | One floated-thunk document plus its item: the caller mirrors the
-- upstream floated CAF (nullary updatable, direct application, GHC
-- unique ordinal, exported flag present); the callee and the
-- dictionary are imported functions, the constructor static is owned.
-- Context rows stand in for the coordinator derivation, exactly as
-- the synthetic rows above do.
ordCallerKey :: LM.Identity
ordCallerKey =
  LM.Identity "binding" "ordsynth" "OrdSynth" "satTop" "v" (Just 0) Nothing

ordConKey :: LM.Identity
ordConKey =
  LM.Identity "binding" "ordsynth" "OrdSynth" "conTop" "v" (Just 0) Nothing

ordExtFunKey :: LM.Identity
ordExtFunKey =
  LM.Identity "binding" "ghc-internal" "ExtMod" "extFun" "v" Nothing Nothing

ordExtDictKey :: LM.Identity
ordExtDictKey =
  LM.Identity "binding" "ghc-internal" "ExtMod" "extDict" "v" Nothing Nothing

ordCallerIdent :: Maybe Integer -> AstIdent
ordCallerIdent ord = AstIdent BindingEntity
  (Just "ordsynth") (Just "OrdSynth") "v" "satTop" Nothing ord

ordDoc :: AstDoc
ordDoc = ordDocWith (Just 0)

ordItem :: AstItem
ordItem = ordItemWith (Just 0)

ordBadDoc :: AstDoc
ordBadDoc = ordDocWith (Just 2147483648)

ordBadItem :: AstItem
ordBadItem = ordItemWith (Just 2147483648)

ordDocWith :: Maybe Integer -> AstDoc
ordDocWith ord = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "ordsynth"
  , astModule = "OrdSynth"
  , astHeader = []
  , astItems = [ordItemWith ord]
  , astConstructors = []
  , astTycons = []
  , astExternals =
      [ AstExternal (toExtIdent "extFun") 2 "function" "other"
          (Just [AstRep "lifted"]) Nothing
      , AstExternal (toExtIdent "extDict") 1 "function" "other"
          (Just [AstRep "lifted"]) Nothing
      ]
  }
  where
    toExtIdent name = AstIdent BindingEntity
      (Just "ghc-internal") (Just "ExtMod") "v" name Nothing Nothing

ordItemWith :: Maybe Integer -> AstItem
ordItemWith ord = AstBindGroup False
  [ AstBind
      (AstBinder (ordCallerIdent ord) [AstRep "lifted"] (Just True))
      (AstClosure "updatable" "caf" [] []
        (AstApp (toExtIdent "extFun")
          [ AstVar (toExtIdent "extDict")
          , AstVar (AstIdent BindingEntity
              (Just "ordsynth") (Just "OrdSynth") "v" "conTop" Nothing (Just 0))
          ])
        (Just [AstRep "lifted"]) Nothing)
  ]
  where
    toExtIdent name = AstIdent BindingEntity
      (Just "ghc-internal") (Just "ExtMod") "v" name Nothing Nothing

ordCtx :: RefContext
ordCtx = RefContext
  [ordExtFunKey]
  [ordExtDictKey, ordConKey]
  [(ordExtDictKey, RefClosureValue), (ordConKey, RefConValue)]
  [ RefInfoDecl ordCallerKey Thunk 0 0 "b0"
  , RefInfoDecl ordConKey Thunk 0 1 "b1"
  ]
  [LM.Import ordExtFunKey 2 ["lifted", "lifted"] (Just ["lifted"])]
  [(ordExtFunKey, 0)]

-- | Find one named closure item by owning module and binder name.
findItem :: String -> String -> AstDoc -> Maybe AstItem
findItem modul name doc = case filter wanted (astItems doc) of
  (found : _) -> Just found
  _ -> Nothing
  where
    wanted (AstBindGroup _ [AstBind binder _]) =
      identModule (binderIdent binder) == Just modul
        && identName (binderIdent binder) == name
    wanted _ = False

-- | Find one named string binding; string items are outside the closure
-- selector by design, but their refusal is part of this suite.
findStringItem :: String -> String -> AstDoc -> Maybe AstItem
findStringItem modul name doc = case
    [item | item@(AstString binder _) <- astItems doc
          , identModule (binderIdent binder) == Just modul
          , identName (binderIdent binder) == name] of
  (found : _) -> Just found
  _ -> Nothing

-- | Lower one named item or fail the check.
lowerNamed :: RefContext -> AstDoc -> String -> String -> IO FinishedMethod
lowerNamed ctx doc modul name = case findItem modul name doc of
  Nothing -> ioError (userError ("fixture is missing closure " ++ modul ++ "." ++ name))
  Just item -> case lowerRefTailMethod ctx docHash srcHash doc item of
    Left why -> ioError (userError ("ref lowering refused " ++ name ++ ": " ++ why))
    Right method -> pure method

-- | Lower one selected item, returning the refusal or the method.
lowerEither :: RefContext -> AstDoc -> String -> String -> IO (Either String FinishedMethod)
lowerEither ctx doc modul name = case findItem modul name doc of
  Nothing -> ioError (userError ("fixture is missing closure " ++ modul ++ "." ++ name))
  Just item -> pure (lowerRefTailMethod ctx docHash srcHash doc item)

-- | Every table load of one module field in a method body, in order:
-- only the read window @getfield,ldc,aaload@ admits the array.
tableLoads :: String -> FinishedMethod -> [Int]
tableLoads field method = go (fmCode method)
  where
    go (FGetField _ f _ : FLdcInt n : FArrayLoad : rest)
      | f == field = n : go rest
    go (_ : rest) = go rest
    go [] = []

-- | The fiber bank stores a method body performs, in order: each store
-- is the bank header @aload 1, getfield bank, ldc slot@ closed by the
-- value sequence's @aastore@. The field discriminates word (@w@) from
-- reference (@r@) banks.
bankStores :: FinishedMethod -> [(Int, String)]
bankStores method = go (fmCode method)
  where
    go (FLoadRef 1 : FGetField _ f _ : FLdcInt r : rest)
      | f == "r" || f == "w" = case closeStore rest of
          Just after -> (r, f) : go after
          Nothing -> go rest
    go (_ : rest) = go rest
    go [] = []
    closeStore (FArrayStore : after) = Just after
    closeStore (FArrayStoreLong : after) = Just after
    closeStore (_ : rest) = closeStore rest
    closeStore [] = Nothing

-- | A synthetic word-bank write shape: the inspector control proving
-- the bank reader discriminates @w@ from @r@.
wordBankCode :: [FinishedOp]
wordBankCode =
  [ FLabel "e"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
  , FLdcLong 9
  , FArrayStoreLong
  ]

-- | Assembly completeness: method labels and info indices are unique
-- across one lowering set, so no two methods share a name or an info.
assertUniqueAssembly :: String -> [FinishedMethod] -> IO ()
assertUniqueAssembly tag methods = do
  assert (tag ++ " method labels are unique")
    (nub (map fmName methods) == map fmName methods)
  assert (tag ++ " info indices are unique")
    (let indices = concatMap (map miIndex . fmInfos) methods in nub indices == indices)

-- | The eight carried synthetic closures lower to validating methods
-- with exact identities, code shapes and round-trips, while the old
-- address-bytes operand stays refused (addr->lifted negative
-- regression, never a positive) and the constructor static stays
-- refused as a selected item (it has no tail-call method; it only
-- ever rides a statics slot as an operand).
positiveSynth :: AstDoc -> IO ()
positiveSynth doc = do
  leaf <- lowerNamed synthCtx doc "ReSynth" "leafTop"
  step <- lowerNamed synthCtx doc "ReSynth" "stepTop"
  fin <- lowerNamed synthCtx doc "ReSynth" "finTop"
  helper <- lowerNamed synthCtx doc "ReSynth" "helperTop"
  use <- lowerNamed synthCtx doc "ReSynth" "useTop"
  cafUse <- lowerNamed synthCtx doc "ReSynth" "cafUseTop"
  lazy <- lowerNamed synthCtx doc "ReSynth" "lazyTop"
  conUse <- lowerNamed synthCtx doc "ReSynth" "conUseTop"
  let methods = [leaf, step, fin, helper, use, cafUse, lazy, conUse]
  assert "eight synthetic methods" (length methods == 8)
  assert "synthetic names are b0,b1,b2,b3,b5,b8,b7,b9"
    (map fmName methods == ["b0", "b1", "b2", "b3", "b5", "b8", "b7", "b9"])
  assert "synthetic owner derives from the document"
    (all (== "hs/refsynth/ReSynth") (map fmOwner methods))
  assert "synthetic descriptor is (Fiber)I"
    (all (== "(Lghcjvm/rts/Fiber;)I") (map fmDescriptor methods))
  assert "leafTop jumps to stepTop info 1 with no banks"
    (tableLoads "infos" leaf == [1] && bankStores leaf == [])
  assert "useTop banks the helper Pap at r0 then dispatches combineTop"
    (bankStores use == [(0, "r")] && tableLoads "infos" use == [3, 4])
  assert "cafUseTop banks the proven CAF cell at r0 then dispatches"
    (bankStores cafUse == [(0, "r")]
      && tableLoads "statics" cafUse == [2]
      && tableLoads "infos" cafUse == [4])
  assert "conUseTop banks the proven constructor static at r0 then dispatches"
    (bankStores conUse == [(0, "r")]
      && tableLoads "statics" conUse == [3]
      && tableLoads "infos" conUse == [4])
  conTop <- lowerEither synthCtx doc "ReSynth" "conTop"
  assertRefuses "constructor static selected item refuses" conTop
    "ref tail constructor static has no tail-call method"
  mix <- lowerEither synthCtx doc "ReSynth" "mixTop"
  assertRefuses "address-bytes static at a lifted position refuses" mix
    "ref tail static kind is not a lifted value kind: address-bytes"
  assert "lazyTop owns a THUNK info of formal arity 0"
    (case fmInfos lazy of
      [info] -> miKind info == Thunk && miFormalArity info == 0 && miIndex info == 7
      _ -> False)
  assert "word bank store discriminated"
    (bankStores leaf { fmCode = wordBankCode } == [(0, "w")])
  assertUniqueAssembly "synthetic" methods
  permutedStatics doc
  let provided = map fmBinding methods
      labelMap = zip provided ([0, 1, 2, 3, 5, 8, 7, 9] :: [Integer])
  mapM_ (checkMethod provided labelMap methods) methods

-- | A permuted statics table resolves by identity, not position: the
-- same document lowered against the reversed table loads the reversed
-- positions while banks and infos stay put.
permutedStatics :: AstDoc -> IO ()
permutedStatics doc = do
  let permuted = RefContext [] (reverse synthStatics) synthKinds synthDecls [] []
  cafUse <- lowerNamed permuted doc "ReSynth" "cafUseTop"
  assert "permuted statics resolve lazyTop at 1" (tableLoads "statics" cafUse == [1])
  assert "permuted statics keep bank slot" (bankStores cafUse == [(0, "r")])
  assert "permuted statics keep dispatch" (tableLoads "infos" cafUse == [4])

checkMethod :: [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> IO ()
checkMethod provided labelMap methods method = do
  let text = encodeFinishedMethod method
  back <- case parseFinishedMethod text of
    Left why -> ioError (userError ("ref method refused: " ++ why))
    Right decoded -> pure decoded
  assert ("ref method round-trips: " ++ fmName method) (back == method)
  assert ("ref method re-encodes byte-identically: " ++ fmName method)
    (encodeFinishedMethod back == text)
  case validateFinishedMethod provided labelMap methods method of
    Left why -> ioError (userError ("ref method invalid: " ++ why))
    Right () -> pure ()

-- | Every refused-document selected item refuses with its exact string.
refusalFile :: AstDoc -> IO ()
refusalFile doc = do
  badImport <- lowerEither badCtx doc "ReBad" "badImport"
  assertRefuses "imported callee without a decl refuses" badImport
    "ref tail imported callee has no declared import: ExtMod.extFun"
  badPartial <- lowerEither badCtx doc "ReBad" "badPartial"
  assertRefuses "partial application refuses" badPartial
    "ref tail application is partial: 0 argument(s) for arity 1"
  badOver <- lowerEither badCtx doc "ReBad" "badOver"
  assertRefuses "oversaturated application refuses" badOver
    "ref tail application is oversaturated: 2 argument(s) for arity 1"
  badGhost <- lowerEither badCtx doc "ReBad" "badGhost"
  assertRefuses "unknown callee refuses" badGhost
    "ref tail callee has no proven closure in the validated document"
  badThunk <- lowerEither badCtx doc "ReBad" "badThunkCallee"
  assertRefuses "thunk callee refuses" badThunk
    "ref tail callee kind is not FUNCTION"
  badLifted <- lowerEither badCtx doc "ReBad" "badLiftedCaller"
  assertRefuses "non-VOID caller formal refuses" badLifted
    "ref tail closure formals are not VOID-only"
  badVoid <- lowerEither badCtx doc "ReBad" "badVoidVal"
  assertRefuses "void# at a value position refuses" badVoid
    "ref tail value position carries the erased void#"
  badCaf <- lowerEither badCtx doc "ReBad" "badCafOp"
  assertRefuses "unproven CAF operand refuses" badCaf
    "ref tail operand has no proven static slot: ReBad.lazyBad"
  badExt <- lowerEither badCtx doc "ReBad" "badExtOp"
  assertRefuses "imported value operand without a slot refuses" badExt
    "ref tail operand is an imported value without a proven static slot"
  badCapture <- lowerEither badCtx doc "ReBad" "badCapture"
  assertRefuses "capturing closure refuses" badCapture
    "ref tail closure captures 1 free variable(s)"
  badCase <- lowerEither badCtx doc "ReBad" "badCase"
  assertRefuses "case body refuses" badCase
    "ref tail body is not a direct application"
  badUp <- lowerEither badCtx doc "ReBad" "badUpArgs"
  assertRefuses "updatable closure with formals refuses" badUp
    "ref tail closure is not an admitted caller shape"
  badNull <- lowerEither badCtx doc "ReBad" "badReNull"
  assertRefuses "reentrant closure without formals refuses" badNull
    "ref tail closure is not an admitted caller shape"
  badPap <- lowerEither badCtx doc "ReBad" "badThunkPap"
  assertRefuses "Pap operand under a THUNK caller refuses" badPap
    "ref tail Pap operand needs a FUNCTION caller"
  case findItem "ReBad" "recBad" doc of
    Nothing -> ioError (userError "refused fixture is missing recBad")
    Just item -> assertRefuses "recursive group refuses"
      (lowerRefTailMethod badCtx docHash srcHash doc item)
      "ref tail group is recursive"
  case findItem "ReBad" "conBad" doc of
    Nothing -> ioError (userError "refused fixture is missing conBad")
    Just item -> assertRefuses "constructor static refuses"
      (lowerRefTailMethod badCtx docHash srcHash doc item)
      "ref tail constructor static has no tail-call method"
  case findStringItem "ReBad" "blobBad" doc of
    Nothing -> ioError (userError "refused fixture is missing blobBad")
    Just item -> assertRefuses "string item refuses"
      (lowerRefTailMethod badCtx docHash srcHash doc item)
      "ref tail string binding has no tail-call method: blobBad"
  -- The carried control bindings of the refused document still lower,
  -- proving the refusals above are per-shape and not per-document.
  step <- lowerNamed badCtx doc "ReBad" "stepBad"
  lazy <- lowerNamed badCtx doc "ReBad" "lazyBad"
  assert "control stepBad is b0" (fmName step == "b0")
  assert "control lazyBad owns a THUNK info"
    (case fmInfos lazy of
      [info] -> miKind info == Thunk
      _ -> False)

-- | Placement declarations for the real Hello wrappers, by AST
-- identity: the actual callable triple and the four Hello statics ride
-- the context exactly as the existing scaffold resolves them.
helloIdent :: String -> String -> LM.Identity
helloIdent modul name = LM.Identity "binding" "main" modul name "v" Nothing Nothing

helloDecls :: [RefInfoDecl]
helloDecls =
  [ RefInfoDecl (helloIdent "Main" "main2") Thunk 0 0 "b0"
  , RefInfoDecl (helloIdent "Main" "main1") Function 1 1 "b1"
  , RefInfoDecl (helloIdent "Main" "main") Function 1 2 "b2"
  , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
  , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
  ]

helloImports :: [LM.Identity]
helloImports =
  [ LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing
  ]

helloStatics :: [LM.Identity]
helloStatics =
  [ helloIdent "Main" "main3"
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing
  , helloIdent "Main" "main2"
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing
  ]

helloCtx :: RefContext
helloCtx = RefContext helloImports helloStatics [] helloDecls [] []

-- | The first narrow result: the real compiler-recorded root wrappers
-- lower by AST identity, independent of Hello names and of the exact
-- imports-table order.
positiveReal :: AstDoc -> IO ()
positiveReal doc = do
  mainMethod <- lowerNamed helloCtx doc "Main" "main"
  root <- lowerNamed helloCtx doc ":Main" "main"
  assert "Main.main is b2" (fmName mainMethod == "b2")
  assert ":Main.main is b4" (fmName root == "b4")
  assert "real wrappers keep the document owner"
    (fmOwner mainMethod == "hs/main/Main" && fmOwner root == "hs/main/Main")
  assert "Main.main dispatches main1 info 1 with no banks"
    (tableLoads "infos" mainMethod == [1] && bankStores mainMethod == [])
  assert ":Main.main dispatches main4 info 3 with no banks"
    (tableLoads "infos" root == [3] && bankStores root == [])
  assert "real wrappers read no tables but infos"
    (tableLoads "statics" mainMethod == [] && tableLoads "imports" mainMethod == []
      && tableLoads "statics" root == [] && tableLoads "imports" root == [])
  assertUniqueAssembly "real" [mainMethod, root]
  let checkOne method label = do
        let provided = [fmBinding method]
            labelMap = [(fmBinding method, label)]
        checkMethod provided labelMap [method] method
        case checkRefTailJoin helloCtx docHash srcHash doc (mustFind method) method of
          Left why -> ioError (userError ("real join refused: " ++ why))
          Right () -> pure ()
  checkOne mainMethod 2
  checkOne root 4
  -- Imports-table order is irrelevant to this lane: the reversed triple
  -- lowers byte-identical methods.
  let reversed = RefContext (reverse helloImports) helloStatics [] helloDecls [] []
  mainAgain <- lowerNamed reversed doc "Main" "main"
  rootAgain <- lowerNamed reversed doc ":Main" "main"
  assert "imports order does not move the lowering" (mainAgain == mainMethod && rootAgain == root)
  where
    mustFind method = case filter ((== fmBinding method) . itemBinding) (astItems doc) of
      (found : _) -> found
      _ -> error "positiveReal: lowered item vanished"
    itemBinding (AstBindGroup _ [AstBind binder _]) = toIdent binder
    itemBinding _ = LM.Identity "" "" "" "" "" Nothing Nothing
    toIdent binder = case binderIdent binder of
      AstIdent BindingEntity (Just u) (Just m) ns n _ _ ->
        LM.Identity "binding" u m n ns Nothing Nothing
      _ -> LM.Identity "" "" "" "" "" Nothing Nothing

-- | The three imported-callee Hello bodies stay refused in this lane:
-- the standing-in Hello context carries no import decls (the join
-- derivation is coordinator-owned), so each refuses for want of a
-- validated decl, naming the import.
refusalReal :: AstDoc -> IO ()
refusalReal doc = do
  main2 <- lowerEither helloCtx doc "Main" "main2"
  assertRefuses "main2 imported callee refuses" main2
    "ref tail imported callee has no declared import: GHC.Internal.CString.unpackCString#"
  main1 <- lowerEither helloCtx doc "Main" "main1"
  assertRefuses "main1 imported callee refuses" main1
    "ref tail imported callee has no declared import: GHC.Internal.IO.Handle.Text.hPutStr2"
  main4 <- lowerEither helloCtx doc "Main" "main4"
  assertRefuses "main4 imported callee refuses" main4
    "ref tail imported callee has no declared import: GHC.Internal.TopHandler.runMainIO1"

-- | The int document contributes a real unknown representation: the
-- @int@ formal is neither erased @VOID@ nor a lifted value position.
boundaryInt :: AstDoc -> IO ()
boundaryInt doc = do
  let decls = [RefInfoDecl
        (LM.Identity "binding" "main" "Main" "rawCallee" "v" Nothing Nothing)
        Function 1 0 "b0"]
      ctx = RefContext [] [] [] decls [] []
  rawCallee <- lowerEither ctx doc "Main" "rawCallee"
  assertRefuses "int formal refuses" rawCallee
    "ref tail closure formals are not VOID-only"

-- | In-code boundary rows: declaration and context disagreements, AST
-- surgery the file fixtures cannot express, and the assembly join with
-- supplied-method mismatches.
boundaryCode :: AstDoc -> AstDoc -> AstDoc -> AstDoc -> IO ()
boundaryCode synth refused hello importDoc = do
  helloMain <- case findItem "Main" "main" hello of
    Just item -> pure item
    Nothing -> ioError (userError "hello fixture is missing Main.main")
  assertRefuses "caller arity disagreement refuses"
    (lowerRefTailMethod (helloCtxWith arityDecls) docHash srcHash hello helloMain)
    "ref tail caller declaration disagrees with AST arity: 2 declared but 1 formal(s)"
  assertRefuses "caller kind disagreement refuses"
    (lowerRefTailMethod (helloCtxWith kindDecls) docHash srcHash hello helloMain)
    "ref tail caller kind disagrees with closure update"
  assertRefuses "missing caller declaration refuses"
    (lowerRefTailMethod (helloCtxWith []) docHash srcHash hello helloMain)
    "ref tail caller has no declared info: Main.main"
  assertRefuses "missing callee declaration refuses"
    (lowerRefTailMethod (helloCtxWith noCalleeDecls) docHash srcHash hello helloMain)
    "ref tail callee has no declared info: Main.main1"
  assertRefuses "callee AST arity disagreement refuses"
    (lowerRefTailMethod (helloCtxWith calleeArityDecls) docHash srcHash hello helloMain)
    "ref tail callee declaration disagrees with AST arity: 2 declared but 1 formal(s)"
  assertRefuses "duplicate declaration refuses"
    (lowerRefTailMethod (helloCtxWith (helloDecls ++ take 1 helloDecls)) docHash srcHash hello helloMain)
    "ref tail placement declares an identity more than once"
  assertRefuses "bad placement label refuses"
    (lowerRefTailMethod (helloCtxWith labelDecls) docHash srcHash hello helloMain)
    "ref tail placement label is not b<label>: qx"
  assertRefuses "negative info index refuses"
    (lowerRefTailMethod (helloCtxWith negDecls) docHash srcHash hello helloMain)
    "ref tail info index is negative: -1"
  assertRefuses "duplicate statics table refuses"
    (lowerRefTailMethod dupStaticCtx docHash srcHash hello helloMain)
    "ref tables duplicate an identity in statics"
  assertRefuses "void# in statics refuses"
    (lowerRefTailMethod voidStaticCtx docHash srcHash hello helloMain)
    "ref tables carry the erased void# in statics"
  assertRefuses "imports outside the externals refuse"
    (lowerRefTailMethod outsideCtx docHash srcHash hello helloMain)
    "ref tables name an imports identity outside the document externals: ExtMod.extFun"
  assertRefuses "import decl outside imports refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [strayImportDecl] []) docHash srcHash hello helloMain)
    "ref tables name an import decl outside the imports table: ExtMod.extFun"
  assertRefuses "import info outside imports refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [] [(extFunIdent, 0)]) docHash srcHash hello helloMain)
    "ref tables name an import info outside the imports table: ExtMod.extFun"
  assertRefuses "import info without a decl refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [] [(unpackImpIdent, 7)]) docHash srcHash hello helloMain)
    "ref tables name an import info without a declared import: GHC.Internal.CString.unpackCString#"
  assertRefuses "duplicate import decl refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [unpackImpDecl, unpackImpDecl] [(unpackImpIdent, 0)]) docHash srcHash hello helloMain)
    "ref tail import decl declares an identity more than once"
  assertRefuses "duplicate import info refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [unpackImpDecl] [(unpackImpIdent, 0), (unpackImpIdent, 0)]) docHash srcHash hello helloMain)
    "ref tail import info declares an identity more than once"
  assertRefuses "import info disagreeing with imports position refuses"
    (lowerRefTailMethod (importCtxWith helloDecls [unpackImpDecl] [(unpackImpIdent, 1)]) docHash srcHash hello helloMain)
    "ref tail import info disagrees with imports position: GHC.Internal.CString.unpackCString# supplies 1 but rides position 0"
  assertRefuses "non-lifted result rep refuses"
    (lowerRefTailMethod helloCtx docHash srcHash helloIntRep helloIntRepMain)
    "ref tail closure result rep is not lifted"
  assertRefuses "dead end refuses"
    (lowerRefTailMethod helloCtx docHash srcHash helloDeadEnd helloDeadEndMain)
    "ref tail closure has a dead end"
  assertRefuses "dotted unit refuses"
    (lowerRefTailMethod helloCtx docHash srcHash dottedHello helloMain)
    "ref tail owner is not hs/<unit>/<module slash>"
  assertRefuses "multi-binding group refuses"
    (lowerRefTailMethod badCtx docHash srcHash refused (doubleBind refused))
    "ref tail group is not a single binding"
  assertRefuses "unknown callee formal rep refuses"
    (lowerRefTailMethod synthCtx docHash srcHash synthIntFormal synthIntUse)
    "ref tail callee formal rep is unknown: [\"int\"]"
  assertRefuses "local callee refuses"
    (lowerRefTailMethod badCtx docHash srcHash refused localCalleeItem)
    "ref tail callee is a local value"
  assertRefuses "local operand refuses"
    (lowerRefTailMethod badCtx docHash srcHash refused localOperandItem)
    "ref tail operand is a local value"
  assertRefuses "local addr operand refuses"
    (lowerRefTailMethod importCtx docHash srcHash importDoc localAddrItem)
    "ref tail operand is a local value"
  assertRefuses "void# callee refuses"
    (lowerRefTailMethod badCtx docHash srcHash refused voidCalleeItem)
    "ref tail callee is the erased void#"
  assertRefuses "non-lifted other static kind refuses"
    (lowerRefTailMethod otherKindCtx docHash srcHash synth synthCafUse)
    "ref tail static kind is not an admitted value kind: word"
  -- Source-kind-matched R3 positive: @conUseTop@ banks the @conTop@
  -- slot under @RefConValue@, and @conTop@'s validated right-hand side
  -- genuinely is a constructor static (selected-item refusal pinned in
  -- 'positiveSynth' and in the refused document's @conBad@ row). The
  -- context kind stands in for the authoritative kind the shared join
  -- derives; the pairing — @con@ source shape with @RefConValue@ — is
  -- documented, not derived, here, and no producer claim beyond the
  -- helper gate is made here.
  conUse <- lowerNamed synthCtx synth "ReSynth" "conUseTop"
  assert "conUseTop banks the constructor static at r0"
    (bankStores conUse == [(0, "r")] && tableLoads "statics" conUse == [3])
  -- OWED honesty gap (audit 2056): no @RefEvaluatedClosure@ positive.
  -- The earlier revision banked the @lazyTop@ CAF cell relabeled as
  -- @RefEvaluatedClosure@ (and as @RefConValue@); a relabeled binder
  -- is not source evidence for those kinds, so both relabelings are
  -- dropped. No validated source shape distinguishes an evaluated
  -- closure: the fixture vocabulary marks CAF cells (updatable @caf@
  -- closures, kept as the R3 positive), functions (reentrant closures,
  -- banked via @Pap@), and constructor statics (@con@ right-hand
  -- sides, now the @RefConValue@ positive) — nothing else. The helper
  -- gate keeps admitting the kind (settled production semantics for
  -- the coordinator's authoritative kinds); this check claims no
  -- evidence for it until a source-shape-matching fixture item exists.
  -- Assembly join (self-consistency only; the authoritative
  -- validation-from-request happens at the coordinator's shared join):
  -- the re-derivation accepts the produced method and rejects every
  -- supplied-method mismatch class.
  mainMethod <- lowerNamed helloCtx hello "Main" "main"
  case checkRefTailJoin helloCtx docHash srcHash hello helloMain mainMethod of
    Left why -> ioError (userError ("join refused the re-derived method: " ++ why))
    Right () -> pure ()
  let mismatch label method = assertRefuses label
        (checkRefTailJoin helloCtx docHash srcHash hello helloMain method)
        "ref tail supplied method disagrees with the re-derived method"
  mismatch "renamed supply refuses" mainMethod { fmName = "b9" }
  mismatch "re-coded supply refuses" mainMethod { fmCode = drop 1 (fmCode mainMethod) }
  mismatch "re-bound supply refuses"
    mainMethod { fmBinding = LM.Identity "binding" "main" "Main" "main4" "v" Nothing Nothing }
  where
    helloCtxWith decls = RefContext helloImports helloStatics [] decls [] []
    importCtxWith decls idecls iinfos = RefContext helloImports helloStatics [] decls idecls iinfos
    unpackImpIdent = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing
    unpackImpDecl = LM.Import unpackImpIdent 1 ["addr"] (Just ["lifted"])
    strayImportDecl = LM.Import extFunIdent 1 ["addr"] (Just ["lifted"])
    arityDecls =
      [ RefInfoDecl (helloIdent "Main" "main1") Function 1 1 "b1"
      , RefInfoDecl (helloIdent "Main" "main") Function 2 2 "b2"
      , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
      , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
      ]
    kindDecls =
      [ RefInfoDecl (helloIdent "Main" "main1") Function 1 1 "b1"
      , RefInfoDecl (helloIdent "Main" "main") Thunk 1 2 "b2"
      , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
      , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
      ]
    noCalleeDecls =
      [ RefInfoDecl (helloIdent "Main" "main") Function 1 2 "b2"
      ]
    calleeArityDecls =
      [ RefInfoDecl (helloIdent "Main" "main1") Function 2 1 "b1"
      , RefInfoDecl (helloIdent "Main" "main") Function 1 2 "b2"
      , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
      , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
      ]
    labelDecls =
      [ RefInfoDecl (helloIdent "Main" "main1") Function 1 1 "b1"
      , RefInfoDecl (helloIdent "Main" "main") Function 1 2 "qx"
      , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
      , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
      ]
    negDecls =
      [ RefInfoDecl (helloIdent "Main" "main1") Function 1 1 "b1"
      , RefInfoDecl (helloIdent "Main" "main") Function 1 (-1) "b2"
      , RefInfoDecl (helloIdent "Main" "main4") Function 1 3 "b3"
      , RefInfoDecl (helloIdent ":Main" "main") Function 1 4 "b4"
      ]
    dupStaticCtx = RefContext helloImports (helloStatics ++ take 1 helloStatics) [] helloDecls [] []
    voidStaticCtx = RefContext helloImports
      (LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing
        : helloStatics) [] helloDecls [] []
    outsideCtx = RefContext [extFunIdent, extValIdent] helloStatics [] helloDecls [] []
    otherKindCtx = RefContext [] synthStatics otherKinds synthDecls [] []
    otherKinds =
      [ (synthIdent "blobTop", RefAddressBytes)
      , (synthIdent "blob2Top", RefAddressBytes)
      , (synthIdent "lazyTop", RefOtherStatic "word")
      ]
    synthCafUse = mustFindIn "ReSynth" "cafUseTop" synth
    helloIntRep = mapRhs setIntRep "Main" "main" hello
    helloIntRepMain = mustFindIn "Main" "main" helloIntRep
    helloDeadEnd = mapRhs setDeadEnd "Main" "main" hello
    helloDeadEndMain = mustFindIn "Main" "main" helloDeadEnd
    dottedHello = hello { astUnit = "bad.unit" }
    synthIntFormal = mapIntFormal synth
    synthIntUse = mustFindIn "ReSynth" "useTop" synthIntFormal
    localCalleeItem = mapBodyItem setLocalCallee "ReBad" "stepBad" refused
    localOperandItem = mapBodyItem setLocalOperand "ReBad" "badCafOp" refused
    localAddrItem = mapBodyItem setLocalAddrOperand "ReImport" "callImpTop" importDoc
    voidCalleeItem = mapBodyItem setVoidCallee "ReBad" "stepBad" refused
    mustFindIn modul name doc = case findItem modul name doc of
      Just item -> item
      Nothing -> error "boundaryCode: mutated item vanished"

-- | Rewrite the right-hand side of one named closure.
mapRhs :: (AstRhs -> AstRhs) -> String -> String -> AstDoc -> AstDoc
mapRhs change modul name doc = doc { astItems = map fix (astItems doc) }
  where
    fix (AstBindGroup False [AstBind binder rhs])
      | identModule (binderIdent binder) == Just modul
      , identName (binderIdent binder) == name =
          AstBindGroup False [AstBind binder (change rhs)]
    fix item = item

setIntRep :: AstRhs -> AstRhs
setIntRep rhs@AstClosure {} = rhs { closureTypeReps = Just [AstRep "int"] }
setIntRep rhs = rhs

setDeadEnd :: AstRhs -> AstRhs
setDeadEnd rhs@AstClosure {} = rhs { closureDeadEnd = Just True }
setDeadEnd rhs = rhs

-- | Rewrite the formal binders of one named closure.
mapArgs :: ([AstBinder] -> [AstBinder]) -> String -> String -> AstDoc -> AstDoc
mapArgs change modul name = mapRhs fix modul name
  where
    fix (AstClosure u c f args body reps dead) = AstClosure u c f (change args) body reps dead
    fix rhs = rhs

mapIntFormal :: AstDoc -> AstDoc
mapIntFormal = mapArgs intFirst "ReSynth" "combineTop"
  where
    intFirst (first : rest) = (first { binderReps = [AstRep "int"] }) : rest
    intFirst [] = []

-- | Rewrite the body of one named closure group, returning the mutated
-- document with the mutated item re-selected.
mapBodyWith :: (AstExpr -> AstExpr) -> String -> String -> AstDoc -> AstDoc
mapBodyWith change modul name doc = doc { astItems = map fix (astItems doc) }
  where
    fix (AstBindGroup rec [AstBind binder (AstClosure u c f args body reps dead)])
      | identModule (binderIdent binder) == Just modul
      , identName (binderIdent binder) == name =
          AstBindGroup rec [AstBind binder (AstClosure u c f args (change body) reps dead)]
    fix item = item

mapBodyItem :: (AstDoc -> AstExpr) -> String -> String -> AstDoc -> AstItem
mapBodyItem change modul name doc = case findItem modul name (mapBodyWith (\_ -> change doc) modul name doc) of
  Just item -> item
  Nothing -> error "mapBodyItem: item vanished"

setLocalCallee :: AstDoc -> AstExpr
setLocalCallee _ = AstApp localFun [AstVar voidPrimIdentity]
  where
    localFun = AstIdent BindingEntity Nothing Nothing "v" "g" Nothing (Just 1)

setLocalOperand :: AstDoc -> AstExpr
setLocalOperand _ = AstApp pairBadFun [AstVar localArg, AstVar voidPrimIdentity]
  where
    pairBadFun = AstIdent BindingEntity (Just "refsynth") (Just "ReBad") "v" "pairBad" Nothing Nothing
    localArg = AstIdent BindingEntity Nothing Nothing "v" "h" Nothing (Just 2)

setLocalAddrOperand :: AstDoc -> AstExpr
setLocalAddrOperand _ = AstApp unpackFun [AstVar localArg]
  where
    unpackFun = AstIdent BindingEntity (Just "ghc-internal") (Just "ExtPrim") "v" "unpackBytes" Nothing Nothing
    localArg = AstIdent BindingEntity Nothing Nothing "v" "h" Nothing (Just 2)

setVoidCallee :: AstDoc -> AstExpr
setVoidCallee _ = AstApp voidPrimIdentity [AstVar voidPrimIdentity]

-- | Double the single binding of the @stepBad@ group: the decoder
-- would reject a multi-binding non-recursive group, so this case is
-- built in code.
doubleBind :: AstDoc -> AstItem
doubleBind doc = case findItem "ReBad" "stepBad" doc of
  Just (AstBindGroup rec [bind]) -> AstBindGroup rec [bind, bind]
  _ -> error "doubleBind: stepBad vanished"
