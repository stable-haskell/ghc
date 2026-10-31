-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived parked-input facts and refusal controls, mirroring
-- the @ModuleSchedSeqCheck@ idiom: synthetic miniatures prove every
-- shape gate, layout, info row and emission window, and the captured
-- parked program (@jstg\/Main.jstg.json@) proves the per-binding survey
-- below.
--
-- Per-binding survey (existing path accepts vs declines):
--
-- * @awaitPark@ declines at @ModuleProduce.hs:663@ (@nested case is
--   outside the producer scope@ via @extractSkeleton@:607@): the
--   outer @threadStatus#@ case nests a literal-@Int#@ case nesting a
--   @yield#@ case. @schedSeqValidate@ (@ModuleSchedSeq.hs:292@) refuses
--   first with @scheduling spine formals are outside the
--   VOID\/lifted contract@ (the unlifted @ThreadId#@ formal).
-- * @emit@ declines at @ModuleProduce.hs:656@ (@primcall and foreign
--   operations are outside the producer scope@): the scrutinee is a
--   @capi@ foreign call. @schedSeqValidate@ refuses first (addr\/word
--   formals, void result).
-- * @readerChild@ declines at @ModuleProduce.hs:663@ (three nested
--   single-alternative cases). @schedSeqValidate@ refuses first
--   (unlifted formal, @Int#@ result); @classifyPrimop@
--   (@ModuleSchedSeq.hs:423@) has no @waitRead#@ arm
--   (@scheduling primop is outside the admitted set@), and its
--   @putMVar#@ arm demands the @()@ worker while the source passes
--   the @lvl@ global.
-- * @emitReady@ declines at @ModuleProduce.hs:656@ (@ccall@
--   @errorBelch2@ scrutinee). Its @caseShape@ admission is spurious:
--   @assembleCaseAlt@ re-derives through @caseResumeLayout@, whose
--   @validateSource@ walk has no foreign arm
--   (@REF case contains unsupported effect/control flow@), so
--   assembly fails there.
-- * @$wprog@ declines at @ModuleProduce.hs:663@ (nested cases) and
--   would die at @validateSource@ all the same (@newMVar#@
--   scrutinee). @schedSeqValidate@ refuses (void result);
--   @classifySat@ cannot carry the sat body (a sibling tail call, not
--   a sub-spine) and @classifyScrutinee@
--   (@ModuleSchedSeq.hs:379@) refuses the @awaitPark@ sibling-call
--   scrutinee (@scheduling call target lacks a unique lifted external
--   function declaration@).
-- * @c_write@ declines at @ModuleProduce.hs:656@ (@capi@ write
--   scrutinee); @c_belch@ declines there too (@ccall@ @errorBelch2@).
-- * @prog@ routes to @caseShape@ (@ModuleRefCaseLower.hs:60@) and
--   @assembleCaseAlt@ (@ModuleProduce.hs:1623@): every verified guard
--   (validateSource over the sibling-call scrutinee, points, layout)
--   passes, so the established REF case lane likely carries it;
--   terminal codegen acceptance is UNCONFIRMED (no execution
--   permitted here).
-- * @main@, @main1@ and @:Main.main@ (pure tail applications) route
--   to @refBodyShape@ (@ModuleRefTailJoin.hs:218@) and the REF tail
--   lane; acceptance is UNCONFIRMED for the same reason.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRequest
import ModuleParkedInputLower
import ModuleRuntimeMVar (mvarPutOps)
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleParkedInputLowerCheck [captured-parked-Main.jstg.json]"
  assert "yield installs ContinueResume and returns YIELD"
    (parkedYieldOps ==
      [ FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLdcInt 4, FIReturn
      ])
  assert "waitRead clears, installs, calls, dup-tests, clears, returns"
    (parkedWaitReadOps 3 "parked_wait_ready" ==
      [ FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V"
      , FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLoadRef 1, FLoadWord 3
      , FInvokeStatic "ghcjvm.rts.FdWaitOps" "waitRead" "(Lghcjvm/rts/Fiber;J)I"
      , FDup, FIfEq "parked_wait_ready", FIReturn
      , FLabel "parked_wait_ready", FPop
      , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V"
      , FLdcInt 2, FIReturn
      ])
  assert "int return publishes w0 and returns RETURN"
    (parkedIntReturnOps 0 ==
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
      , FLdcInt 0, FI2L, FArrayStoreLong
      , FLdcInt 2, FIReturn
      ])
  assert "admission proposal names only FArrayLoadInt"
    (proposedParkedAdmission ==
      [("FArrayLoadInt", "iaload", "int-array lane load for the ThreadOps.status snapshot unpack")])
  assert "awaitPark shape admits" (parkedInputShape awaitDoc awaitIdentity)
  awaitLayout <- right "awaitPark layout" (parkedResumeLayout awaitDoc awaitIdentity)
  assert "awaitPark layout is snapshot plus yield" (awaitLayout == [(1, 1, 0), (1, 1, 0)])
  awaitInfos <- right "awaitPark infos" (parkedMethodInfos awaitDoc awaitIdentity 10)
  assert "awaitPark infos cover entry plus two resumes"
    (map miIndex awaitInfos == [10, 11, 12]
      && all (\i -> miName i == "b" ++ show (miIndex i)) awaitInfos)
  case lowerParkedInputMethods awaitDoc awaitReq awaitAlt of
    Left got -> assert "awaitPark refuses on the snapshot unpack"
      (got == "parked awaitPark threadStatus# snapshot needs an int-array lane load outside FinishedMethod (ghcjvm.rts.ThreadOps.status (Lghcjvm/rts/ThreadId;)[I unpack needs iaload); see proposedParkedAdmission")
    Right _ -> fail "awaitPark lowering unexpectedly admitted"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadLabel of
    Left got -> assert "placement disagreement refuses"
      (got == "parked placement disagrees with source block allocation")
    Right _ -> fail "misplaced alternative unexpectedly admitted"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadResume of
    Left got -> assert "resume label disagreement refuses"
      (got == "parked resume labels disagree with source block allocation")
    Right _ -> fail "misplaced resume unexpectedly admitted"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadMeta of
    Left got -> assert "entry metadata disagreement refuses"
      (got == "parked entry metadata disagrees with source")
    Right _ -> fail "metadata-forged alternative unexpectedly admitted"
  assert "non-3 literal refuses" (not (parkedInputShape awaitDocBadLit awaitIdentity))
  assert "non-self back edge refuses" (not (parkedInputShape awaitDocBadSelf awaitIdentity))
  assert "renamed status primop refuses" (not (parkedInputShape awaitDocBadPrim awaitIdentity))
  putStrLn "ModuleParkedInputLowerCheck: awaitPark shape, layout, infos and refusals passed"
  checkReader
  checkWorkProg
  checkForeign
  where
    awaitAltBadLabel = RefCaseBodyAlt awaitIdentity 11 Function 2 11
      [awaitIdentity] [] ["lifted", "void"] []
      [CaseResume 12 1 1, CaseResume 13 1 1]
    awaitAltBadResume = RefCaseBodyAlt awaitIdentity 10 Function 2 10
      [awaitIdentity] [] ["lifted", "void"] []
      [CaseResume 11 1 1, CaseResume 99 1 1]
    awaitAltBadMeta = RefCaseBodyAlt awaitIdentity 10 Function 2 10
      [awaitIdentity] [] ["lifted", "lifted"] []
      [CaseResume 11 1 1, CaseResume 12 1 1]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

unit, modul :: String
unit = "parksynth"
modul = "ParkMini"

intR, liftedR, unliftedR :: AstRep
intR = AstRep "int"
liftedR = AstRep "lifted"
unliftedR = AstRep "unlifted"

voidTok :: AstIdent
voidTok = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

-- | A source-local binder: no unit\/module, so it never classifies as
-- a global.
localB :: String -> Integer -> [AstRep] -> AstBinder
localB name ord reps =
  AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) reps Nothing

-- | A top-level binder of the miniature document.
topB :: String -> [AstRep] -> AstBinder
topB name reps =
  AstBinder (AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing) reps (Just True)

-- | A top-level stub binder for a captured @Main@-module callee.
mainTopB :: String -> [AstRep] -> AstBinder
mainTopB name reps = AstBinder (mainGlobal name) reps (Just True)

tripC, soloC, unitC :: AstIdent
tripC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(#,,#)" Nothing Nothing
soloC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
unitC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing

voidCon :: AstExpr
voidCon = AstCon unitC [] []

-- | A global code reference into the captured @Main@ module.
mainGlobal :: String -> AstIdent
mainGlobal name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

mainIdentity :: String -> LM.Identity
mainIdentity name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

awaitIdent :: AstIdent
awaitIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "awaitPark" Nothing Nothing

awaitIdentity :: LM.Identity
awaitIdentity = LM.Identity "binding" unit modul "awaitPark" "v" Nothing Nothing

-- | The captured @awaitPark@ skeleton, parameterized by status-primop
-- name, success literal and back-edge target for the refusal rows.
mkAwaitBody :: String -> AstLiteral -> AstIdent -> AstExpr
mkAwaitBody prim lit selfFun = AstCase
  (AstOp (PrimOp prim) [AstVar tidV, AstVar voidTok] [intR, intR, intR] Nothing)
  (localB "ds" 0 [intR, intR, intR])
  (MultiAlt 3)
  [AstAlt (DataAlt tripC) [localB "ipv1" 0 [intR], localB "ipv2" 0 [intR], localB "ipv3" 0 [intR]] inner]
  where
    tidV = binderIdent (localB "tid" 0 [unliftedR])
    inner = AstCase (AstApp (binderIdent (localB "ipv1" 0 [intR])) []) (localB "wild" 0 [intR])
      (PrimAlt intR)
      [AstAlt DefaultAlt [] yieldBody, AstAlt (LitAlt lit) [] voidCon]
    yieldBody = AstCase (AstOp (PrimOp "yield#") [AstVar voidTok] [] Nothing)
      (localB "s2" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] (AstApp selfFun [AstVar tidV, AstVar voidTok])]

mkAwaitDoc :: String -> AstLiteral -> AstIdent -> AstDoc
mkAwaitDoc prim lit selfFun = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "awaitPark" [liftedR]) awaitRhs]] [] [] []
  where
    awaitRhs = AstClosure "reentrant" "dont-care" []
      [localB "tid" 0 [unliftedR], localB "void" 0 []] (mkAwaitBody prim lit selfFun)
      (Just []) Nothing

awaitDoc, awaitDocBadLit, awaitDocBadSelf, awaitDocBadPrim :: AstDoc
awaitDoc = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "3") awaitIdent
awaitDocBadLit = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "2") awaitIdent
awaitDocBadSelf = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "3") (mainGlobal "prog")
awaitDocBadPrim = mkAwaitDoc "threadStatus2#" (NumberLiteral "int" "3") awaitIdent

awaitReq :: ModuleRequest
awaitReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [awaitRow]
  , mrInventory = [awaitIdentity]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    awaitRow = ModuleBinding awaitIdentity LM.KindFunction (Just 10) (Just 2)
      (Just ["lifted", "void"]) (Just []) Nothing Nothing [awaitIdentity] Nothing Nothing

awaitAlt :: RefBodyAlt
awaitAlt = RefCaseBodyAlt
  { rbaIdent = awaitIdentity
  , rbaLabel = 10
  , rbaKind = Function
  , rbaArity = 2
  , rbaInfoIndex = 10
  , rbaRefs = [awaitIdentity]
  , rbaCaptures = []
  , rbaArgSpells = ["lifted", "void"]
  , rbaResultReps = []
  , rbaResumes = [CaseResume 11 1 1, CaseResume 12 1 1]
  }

readerIdentity :: LM.Identity
readerIdentity = LM.Identity "binding" unit modul "readerChild" "v" Nothing Nothing

lvlIdent, lvl1Ident :: AstIdent
lvlIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "lvl" Nothing Nothing
lvl1Ident = AstIdent BindingEntity (Just unit) (Just modul) "v" "lvl1" Nothing Nothing

lvlIdentity, lvl1Identity :: LM.Identity
lvlIdentity = LM.Identity "binding" unit modul "lvl" "v" Nothing Nothing
lvl1Identity = LM.Identity "binding" unit modul "lvl1" "v" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing

-- | The captured @readerChild@ skeleton, parameterized by fd
-- argument, put value and int result for the refusal rows.
mkReaderBody :: AstArg -> AstIdent -> AstLiteral -> AstExpr
mkReaderBody fdArg valArg resLit = AstCase
  (AstOp (PrimOp "waitRead#") [fdArg, AstVar voidTok] [] Nothing)
  (localB "s1" 0 [])
  (MultiAlt 0)
  [AstAlt (DataAlt unitC) [] afterWait]
  where
    afterWait = AstCase
      (AstApp (mainGlobal "emit") [AstVar lvl1Ident, AstLitArg (NumberLiteral "word" "10"), AstVar voidTok])
      (localB "s2" 0 [])
      (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterEmit]
    afterEmit = AstCase
      (AstOp (PrimOp "putMVar#") [AstVar doneV, AstVar valArg, AstVar voidTok] [] Nothing)
      (localB "s3" 0 [])
      (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] altTail]
    doneV = binderIdent (localB "done" 0 [unliftedR])
    altTail = AstCon soloC [AstLitArg resLit] []

mkReaderDoc :: AstArg -> AstIdent -> AstLiteral -> AstDoc
mkReaderDoc fdArg valArg resLit = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "readerChild" [liftedR]) readerRhs]
  , AstBindGroup False [AstBind (mainTopB "emit" [liftedR]) emitRhs]
  , AstBindGroup False
      [AstBind (topB "lvl" [liftedR]) (AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "6")] Nothing)]
  , AstString (topB "lvl1" [liftedR]) "addr-bytes"
  ] [] [] []
  where
    readerRhs = AstClosure "reentrant" "dont-care" []
      [localB "done" 0 [unliftedR], localB "void" 0 []] (mkReaderBody fdArg valArg resLit)
      (Just [intR]) Nothing
    emitRhs = AstClosure "reentrant" "dont-care" []
      [localB "addr" 0 [AstRep "addr"], localB "n" 0 [AstRep "word"], localB "void" 0 []]
      (AstCon unitC [] []) (Just []) Nothing

readerDoc :: AstDoc
readerDoc = mkReaderDoc (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "0")

readerReq :: ModuleRequest
readerReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics =
      [ LM.StaticEntry lvl1Identity "addr"
      , LM.StaticEntry lvlIdentity "static"
      ]
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [readerRow, emitRow]
  , mrInventory = [readerIdentity, mainIdentity "emit", lvlIdentity, lvl1Identity]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    readerRow = ModuleBinding readerIdentity LM.KindFunction (Just 20) (Just 2)
      (Just ["lifted", "void"]) (Just ["int"]) Nothing Nothing
      [mainIdentity "emit", lvl1Identity, lvlIdentity] Nothing Nothing
    emitRow = ModuleBinding (mainIdentity "emit") LM.KindFunction (Just 40) (Just 3)
      (Just ["addr", "word", "void"]) (Just []) Nothing Nothing [] Nothing Nothing

readerAlt :: RefBodyAlt
readerAlt = RefCaseBodyAlt
  { rbaIdent = readerIdentity
  , rbaLabel = 20
  , rbaKind = Function
  , rbaArity = 2
  , rbaInfoIndex = 20
  , rbaRefs = [mainIdentity "emit", lvl1Identity, lvlIdentity]
  , rbaCaptures = []
  , rbaArgSpells = ["lifted", "void"]
  , rbaResultReps = ["int"]
  , rbaResumes = [CaseResume 21 0 1, CaseResume 22 0 1, CaseResume 23 0 0]
  }

checkReader :: IO ()
checkReader = do
  assert "readerChild shape admits" (parkedInputShape readerDoc readerIdentity)
  layout <- right "readerChild layout" (parkedResumeLayout readerDoc readerIdentity)
  assert "readerChild layout saves done across wait and emit"
    (layout == [(0, 1, 0), (0, 1, 0), (0, 0, 0)])
  infos <- right "readerChild infos" (parkedMethodInfos readerDoc readerIdentity 20)
  assert "readerChild infos cover entry plus three resumes"
    (map miIndex infos == [20, 21, 22, 23]
      && [miKind i | i <- infos] == [Function, ReturnPoint, ReturnPoint, ReturnPoint])
  methods <- right "readerChild lowering" (lowerParkedInputMethods readerDoc readerReq readerAlt)
  assert "readerChild lowers to entry plus three resumes"
    (map fmName methods == ["b20", "b21", "b22", "b23"])
  assert "readerChild methods carry the request hashes and descriptor"
    (all (\m -> fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
      && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
      && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 5) methods)
  assert "wait transfer window is present"
    (parkedWaitReadOps 3 "parked_wait_ready" `isInfixOf` fmCode (methods !! 0))
  assert "emit call points at the placed sibling entry"
    ([ FLoadRef 0, FGetField "hs/parksynth/ParkMini" "infos" "[Lghcjvm/rts/Info;"
     , FLdcInt 40, FArrayLoad
     ] `isInfixOf` fmCode (methods !! 1))
  assert "put transfer window is present"
    (mvarPutOps [FLoadRef 2] [FLoadRef 4] `isInfixOf` fmCode (methods !! 2))
  assert "int return publishes the captured literal"
    (parkedIntReturnOps 0 `isInfixOf` fmCode (methods !! 3))
  assert "non-literal fd refuses"
    (not (parkedInputShape (mkReaderDoc (AstVar (binderIdent (localB "fd" 4 [intR]))) lvlIdent (NumberLiteral "int" "0")) readerIdentity))
  assert "local put value refuses"
    (not (parkedInputShape (mkReaderDoc (AstLitArg (NumberLiteral "int" "0")) (binderIdent (localB "val" 5 [liftedR])) (NumberLiteral "int" "0")) readerIdentity))
  case lowerParkedInputMethods
      (mkReaderDoc (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "4294967296"))
      readerReq readerAlt of
    Left got -> assert "wide int result refuses"
      (got == "parked int result is outside the 32-bit return lane")
    Right _ -> fail "wide int result unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: readerChild lowering and refusals passed"

workIdentity :: LM.Identity
workIdentity = LM.Identity "binding" unit modul "$wprog" "v" Nothing Nothing

workSatB :: AstBinder
workSatB = localB "sat" 0 [liftedR]

-- | The captured @$wprog@ skeleton, parameterized by fork action and
-- extra sat frees for the refusal rows.
mkWorkBody :: AstIdent -> [AstIdent] -> AstExpr
mkWorkBody forkAction extraFrees = AstCase
  (AstOp (PrimOp "newMVar#") [AstVar voidTok] [unliftedR] Nothing)
  (localB "ds" 0 [unliftedR])
  (MultiAlt 1)
  [AstAlt (DataAlt soloC) [localB "ipv1" 0 [unliftedR]] letBody]
  where
    ipv1V = binderIdent (localB "ipv1" 0 [unliftedR])
    letBody = AstLet False [AstBind workSatB satRhs] afterLet
    satRhs = AstClosure "reentrant" "dont-care" (ipv1V : extraFrees)
      [localB "void" 1 []] satApp (Just [intR]) Nothing
    satApp = AstApp (mainGlobal "readerChild") [AstVar ipv1V, AstVar voidTok]
    afterLet = AstCase
      (AstOp (PrimOp "fork#") [AstVar forkAction, AstVar voidTok] [unliftedR] Nothing)
      (localB "ds1" 0 [unliftedR])
      (MultiAlt 1)
      [AstAlt (DataAlt soloC) [localB "ipv3" 0 [unliftedR]] afterFork]
    afterFork = AstCase
      (AstApp (mainGlobal "awaitPark") [AstVar ipv3V, AstVar voidTok])
      (localB "s3" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterAwait]
    ipv3V = binderIdent (localB "ipv3" 0 [unliftedR])
    afterAwait = AstCase
      (AstApp (mainGlobal "emitReady") [AstVar voidTok])
      (localB "s4" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterReady]
    afterReady = AstCase
      (AstOp (PrimOp "takeMVar#") [AstVar ipv1V, AstVar voidTok] [liftedR] Nothing)
      (localB "ds2" 0 [liftedR]) (MultiAlt 1)
      [AstAlt (DataAlt soloC) [localB "ipv5" 0 [liftedR]] voidCon]

mkWorkDoc :: AstIdent -> [AstIdent] -> AstDoc
mkWorkDoc forkAction extraFrees = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "$wprog" [liftedR]) workRhs]
  , AstBindGroup False [AstBind (mainTopB "awaitPark" [liftedR]) awaitStub]
  , AstBindGroup False [AstBind (mainTopB "emitReady" [liftedR]) readyStub]
  , AstBindGroup False [AstBind (mainTopB "readerChild" [liftedR]) readerStub]
  ] [] [] []
  where
    workRhs = AstClosure "reentrant" "dont-care" []
      [localB "void" 0 []] (mkWorkBody forkAction extraFrees) (Just []) Nothing
    awaitStub = AstClosure "reentrant" "dont-care" []
      [localB "tid" 0 [unliftedR], localB "void" 0 []] (AstCon unitC [] []) (Just []) Nothing
    readyStub = AstClosure "reentrant" "dont-care" []
      [localB "void" 0 []] (AstCon unitC [] []) (Just []) Nothing
    readerStub = AstClosure "reentrant" "dont-care" []
      [localB "done" 0 [unliftedR], localB "void" 0 []] (AstCon unitC [] []) (Just [liftedR]) Nothing

workDoc :: AstDoc
workDoc = mkWorkDoc (binderIdent workSatB) []

workReq :: ModuleRequest
workReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [workRow, awaitRow, readyRow, readerRow]
  , mrInventory = [workIdentity, mainIdentity "awaitPark", mainIdentity "emitReady", mainIdentity "readerChild"]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    workRow = ModuleBinding workIdentity LM.KindFunction (Just 30) (Just 1)
      (Just ["void"]) (Just []) Nothing Nothing
      [mainIdentity "readerChild", mainIdentity "awaitPark", mainIdentity "emitReady"] Nothing Nothing
    awaitRow = ModuleBinding (mainIdentity "awaitPark") LM.KindFunction (Just 40) (Just 2)
      (Just ["lifted", "void"]) (Just []) Nothing Nothing [] Nothing Nothing
    readyRow = ModuleBinding (mainIdentity "emitReady") LM.KindFunction (Just 41) (Just 1)
      (Just ["void"]) (Just []) Nothing Nothing [] Nothing Nothing
    readerRow = ModuleBinding (mainIdentity "readerChild") LM.KindFunction (Just 42) (Just 2)
      (Just ["lifted", "void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing

workAlt :: RefBodyAlt
workAlt = RefCaseBodyAlt
  { rbaIdent = workIdentity
  , rbaLabel = 30
  , rbaKind = Function
  , rbaArity = 1
  , rbaInfoIndex = 30
  , rbaRefs = [mainIdentity "readerChild", mainIdentity "awaitPark", mainIdentity "emitReady"]
  , rbaCaptures = []
  , rbaArgSpells = ["void"]
  , rbaResultReps = []
  , rbaResumes =
      [ CaseResume 31 1 0
      , CaseResume 32 1 1
      , CaseResume 33 1 1
      , CaseResume 34 0 1
      , CaseResume 35 0 1
      , CaseResume 36 1 0
      ]
  }

checkWorkProg :: IO ()
checkWorkProg = do
  assert "$wprog shape admits" (parkedInputShape workDoc workIdentity)
  layout <- right "$wprog layout" (parkedResumeLayout workDoc workIdentity)
  assert "$wprog layout carries the MVar across the spine"
    (layout == [(1, 0, 0), (1, 1, 0), (1, 1, 0), (0, 1, 0), (0, 1, 0), (1, 0, 0)])
  infos <- right "$wprog infos" (parkedMethodInfos workDoc workIdentity 30)
  assert "$wprog infos cover entry, six resumes and the sat action"
    (map miIndex infos == [30, 31, 32, 33, 34, 35, 36, 37]
      && miFormalArity (last infos) == 1 && miIncomingR (last infos) == 1)
  methods <- right "$wprog lowering" (lowerParkedInputMethods workDoc workReq workAlt)
  let codes = concatMap fmCode methods
  assert "$wprog lowers to entry, six resumes and the sat action"
    (map fmName methods == ["b30", "b31", "b32", "b33", "b34", "b35", "b36", "b37"])
  assert "newMVar window is present"
    (FInvokeSpecial "ghcjvm.rts.MVar" "<init>" "()V" `elem` codes)
  assert "sat capture window is present"
    (FNew "ghcjvm.rts.Pap" `elem` codes)
  assert "fork window is present"
    (FInvokeStatic "ghcjvm.rts.ForkOps" "fork" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;" `elem` codes)
  assert "take window is present"
    (FInvokeVirtual "ghcjvm.rts.MVar" "take" "(Lghcjvm/rts/Fiber;)I" `elem` codes)
  assert "sat action tail-calls the reader at its placed entry"
    ([FLdcInt 42, FArrayLoad] `isInfixOf` fmCode (last methods))
  assert "fork over a non-sat local refuses"
    (not (parkedInputShape (mkWorkDoc (binderIdent (localB "other" 5 [liftedR])) []) workIdentity))
  assert "sat capture outside the spine scope refuses"
    (not (parkedInputShape (mkWorkDoc (binderIdent workSatB) [binderIdent (localB "stray" 6 [liftedR])]) workIdentity))
  putStrLn "ModuleParkedInputLowerCheck: $wprog lowering and refusals passed"

-- | One foreign-write case over the named operation.
foreignCase :: String -> String -> [AstArg] -> [AstRep] -> AstExpr -> AstExpr
foreignCase conv label args reps altTail = AstCase
  (AstOp (ForeignStatic conv "unsafe" label True) (args ++ [AstVar voidTok]) reps Nothing)
  (localB "wild" 9 reps) (MultiAlt (toInteger (length reps)))
  [AstAlt (DataAlt (if null reps then unitC else soloC))
    (if null reps then [] else [localB "ds" 9 reps]) altTail]

unitTupleGlobal :: AstIdent
unitTupleGlobal = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

unitTupleIdentity :: LM.Identity
unitTupleIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing

mkForeignDoc :: String -> [AstBinder] -> [AstArg] -> String -> [AstRep] -> AstExpr -> AstDoc
mkForeignDoc name formals args label reps altTail = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB name [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] formals (foreignCase "capi" label args reps altTail)
      (Just reps) Nothing

-- | The four captured foreign bodies as miniatures. @emit@ and
-- @c_write@ scrutinize the @capi@ write wrapper; @c_belch@ and
-- @emitReady@ scrutinize @ccall errorBelch2@.
emitForeignDoc, cWriteForeignDoc, cBelchForeignDoc, emitReadyForeignDoc :: AstDoc
emitForeignDoc = mkForeignDoc "emit"
  [localB "addr" 0 [AstRep "addr"], localB "n" 0 [AstRep "word"], localB "void" 0 []]
  [ AstLitArg (NumberLiteral "int" "1")
  , AstVar (binderIdent (localB "addr" 0 [AstRep "addr"]))
  , AstVar (binderIdent (localB "n" 0 [AstRep "word"]))
  ]
  "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] voidCon
cWriteForeignDoc = mkForeignDoc "c_write"
  [localB "ds" 0 [intR], localB "ds1" 0 [AstRep "addr"], localB "ds2" 0 [AstRep "word"], localB "void" 0 []]
  [ AstVar (binderIdent (localB "ds" 0 [intR]))
  , AstVar (binderIdent (localB "ds1" 0 [AstRep "addr"]))
  , AstVar (binderIdent (localB "ds2" 0 [AstRep "word"]))
  ]
  "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] voidCon
cBelchForeignDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "ds" 0 [AstRep "addr"], localB "ds1" 0 [AstRep "addr"], localB "void" 0 []]
      (foreignCase "ccall" "errorBelch2"
        [ AstVar (binderIdent (localB "ds" 0 [AstRep "addr"]))
        , AstVar (binderIdent (localB "ds1" 0 [AstRep "addr"]))
        ] []
        (AstCon soloC [AstVar unitTupleGlobal] []))
      (Just [liftedR]) Nothing
emitReadyForeignDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" "errorBelch2" [] [] voidCon) (Just []) Nothing

foreignReq :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity] -> ModuleRequest
foreignReq ident label arity spells result refs = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [row]
  , mrInventory = [ident]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    row = ModuleBinding ident LM.KindFunction (Just label) (Just (toInteger arity))
      (Just spells) (Just result) Nothing Nothing refs Nothing Nothing

foreignAlt :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity] -> RefBodyAlt
foreignAlt ident label arity spells result refs = RefBodyAlt ident label Function
  arity (fromInteger label) refs [] spells result

checkForeign :: IO ()
checkForeign = do
  assert "emit shape admits" (parkedInputShape emitForeignDoc emitWIdentity)
  assert "c_write shape admits" (parkedInputShape cWriteForeignDoc cWriteIdentity)
  assert "c_belch shape admits" (parkedInputShape cBelchForeignDoc cBelchIdentity)
  assert "emitReady shape admits" (parkedInputShape emitReadyForeignDoc emitReadyIdentity)
  assert "lifted-formal emit refuses"
    (not (parkedInputShape liftEmitForeignDoc emitWIdentity))
  case lowerParkedInputMethods emitForeignDoc (foreignReq emitWIdentity 50 3 ["addr", "word", "void"] ["int"] [])
      (foreignAlt emitWIdentity 50 3 ["addr", "word", "void"] ["int"] []) of
    Left got -> assert "emit refuses on the foreign call"
      (got == "parked emit body is a foreign call outside the closed vocabulary: ghczuwrapperZC0ZCmainZCMainZCwrite")
    Right _ -> fail "emit lowering unexpectedly admitted"
  case lowerParkedInputMethods cWriteForeignDoc (foreignReq cWriteIdentity 51 4 ["int", "addr", "word", "void"] ["int"] [])
      (foreignAlt cWriteIdentity 51 4 ["int", "addr", "word", "void"] ["int"] []) of
    Left got -> assert "c_write refuses on the foreign call"
      (got == "parked c_write body is a foreign call outside the closed vocabulary: ghczuwrapperZC0ZCmainZCMainZCwrite")
    Right _ -> fail "c_write lowering unexpectedly admitted"
  case lowerParkedInputMethods cBelchForeignDoc (foreignReq cBelchIdentity 52 3 ["addr", "addr", "void"] ["lifted"] [unitTupleIdentity])
      (foreignAlt cBelchIdentity 52 3 ["addr", "addr", "void"] ["lifted"] [unitTupleIdentity]) of
    Left got -> assert "c_belch refuses on the foreign call"
      (got == "parked c_belch body is a foreign call outside the closed vocabulary: errorBelch2")
    Right _ -> fail "c_belch lowering unexpectedly admitted"
  case lowerParkedInputMethods emitReadyForeignDoc (foreignReq emitReadyIdentity 53 1 ["void"] [] [])
      (foreignAlt emitReadyIdentity 53 1 ["void"] [] []) of
    Left got -> assert "emitReady refuses on the foreign call"
      (got == "parked emitReady body is a foreign call outside the closed vocabulary: errorBelch2")
    Right _ -> fail "emitReady lowering unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: foreign bodies refuse with their labels"
  where
    emitWIdentity = LM.Identity "binding" unit modul "emit" "v" Nothing Nothing
    cWriteIdentity = LM.Identity "binding" unit modul "c_write" "v" Nothing Nothing
    cBelchIdentity = LM.Identity "binding" unit modul "c_belch" "v" Nothing Nothing
    emitReadyIdentity = LM.Identity "binding" unit modul "emitReady" "v" Nothing Nothing
    -- One address formal replaced by a lifted formal: outside the
    -- captured contract, so the shape refuses.
    liftEmitForeignDoc = mkForeignDoc "emit"
      [localB "addr" 0 [liftedR], localB "n" 0 [AstRep "word"], localB "void" 0 []]
      [ AstLitArg (NumberLiteral "int" "1")
      , AstVar (binderIdent (localB "addr" 0 [liftedR]))
      , AstVar (binderIdent (localB "n" 0 [AstRep "word"]))
      ]
      "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] voidCon

-- | The captured parked program proves the survey: the seven code
-- bindings engage the parked family with the exact miniature layouts,
-- while the already-carried entry bindings stay outside it. Lowering
-- without a request placement row fails closed on the placement
-- gate, proving the gate engages on real input.
checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured parked JSON" (parseJson raw)
  doc <- right "captured parked JSTG" (readAstDoc value)
  let cap name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing
      capMain modName name = LM.Identity "binding" "main" modName name "v" Nothing Nothing
      bareReq = ModuleRequest "main" "Main" "captured" "captured" [] Nothing [] [] [] [] [] [] [] [] [] []
      bareAlt ident = RefBodyAlt ident 0 Function 0 0 [] [] [] []
  assert "awaitPark admits captured" (parkedInputShape doc (cap "awaitPark"))
  assert "readerChild admits captured" (parkedInputShape doc (cap "readerChild"))
  assert "$wprog admits captured" (parkedInputShape doc (cap "$wprog"))
  assert "emit admits captured" (parkedInputShape doc (cap "emit"))
  assert "c_write admits captured" (parkedInputShape doc (cap "c_write"))
  assert "c_belch admits captured" (parkedInputShape doc (cap "c_belch"))
  assert "emitReady admits captured" (parkedInputShape doc (cap "emitReady"))
  assert "prog stays outside the parked family" (not (parkedInputShape doc (cap "prog")))
  assert "main stays outside the parked family" (not (parkedInputShape doc (cap "main")))
  assert "main1 stays outside the parked family" (not (parkedInputShape doc (cap "main1")))
  assert ":Main.main stays outside the parked family"
    (not (parkedInputShape doc (capMain ":Main" "main")))
  awaitLayout <- right "captured awaitPark layout" (parkedResumeLayout doc (cap "awaitPark"))
  assert "captured awaitPark layout matches the miniature" (awaitLayout == [(1, 1, 0), (1, 1, 0)])
  readerLayout <- right "captured readerChild layout" (parkedResumeLayout doc (cap "readerChild"))
  assert "captured readerChild layout matches the miniature"
    (readerLayout == [(0, 1, 0), (0, 1, 0), (0, 0, 0)])
  workLayout <- right "captured $wprog layout" (parkedResumeLayout doc (cap "$wprog"))
  assert "captured $wprog layout matches the miniature"
    (workLayout == [(1, 0, 0), (1, 1, 0), (1, 1, 0), (0, 1, 0), (0, 1, 0), (1, 0, 0)])
  case lowerParkedInputMethods doc bareReq (bareAlt (cap "readerChild")) of
    Left got -> assert "unplaced lowering refuses"
      (got == "parked binding placement is not a unique request row")
    Right _ -> fail "unplaced lowering unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: captured parked AST survey and layout passed"
