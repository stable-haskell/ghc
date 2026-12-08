-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived MVar-sequencing spine facts and refusal controls.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRefCaseLower (lowerRefCaseMethods, caseSpineScopes, requestSpineScopes)
import ModuleRequest
import ModuleSchedSeq
import ModuleRuntimeMVar
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleSchedSeqCheck [captured-scheduling-Main.jstg.json]"
  sites <- right "scheduling spine sites" (schedSeqSites miniDoc miniIdentity)
  assert "five spine sites" (length sites == 5)
  assert "incoming lanes are REF,REF,VOID,REF,VOID"
    (map schedIncomingR sites == [1, 1, 0, 1, 0])
  assert "first suspension saves both MVars"
    (map schedSaved sites == [[printedIdent, doneIdent], [doneIdent], [doneIdent], [], []])
  layout <- right "scheduling spine layout" (schedSeqLayout miniDoc miniIdentity)
  assert "layout carries multi-save physical lanes"
    (layout == [(1, 2, 0), (1, 1, 0), (0, 1, 0), (1, 0, 0), (0, 0, 0)])
  refs <- right "scheduling spine refs" (schedSeqRefs miniDoc miniIdentity)
  assert "refs are exactly the print call and unit worker globals"
    (refs == [printIdentity, stdoutIdentity, unitIdentity])
  tailV <- right "scheduling spine tail" (schedSeqTail miniDoc miniIdentity)
  assert "spine closes by void return" (tailV == TailCon)
  assert "shape gate admits the miniature" (schedSeqShape miniDoc miniIdentity)
  refuses "two alternatives refuse"
    "scheduling spine allows only single-alternative cases and one sat let"
    (miniDocWithBody twoAltBody)
  refuses "tick scrutinee refuses"
    "scheduling scrutinee is outside the admitted vocabulary"
    (miniDocWithBody tickBody)
  refuses "putMVar# arity refuses"
    "putMVar# takes one MVar#, the unit worker and the void token"
    (miniDocWithBody badPutBody)
  refuses "unknown primop refuses"
    "scheduling primop is outside the admitted set"
    (miniDocWithBody badPrimBody)
  refuses "fork# of a non-sat local refuses"
    "scheduling fork# action is not a sat binder of this spine"
    (miniDocWithBody forkBody)
  refuses "unproven MVar constructor refuses"
    "scheduling MVar lacks a unique single-MVar# source layout"
    (miniDoc { astConstructors = filter (/= mvarConstructor) (astConstructors miniDoc) })
  refuses "MVar tycon tag drift refuses"
    "scheduling MVar tag disagrees with the unique source MVar tycon"
    (miniDoc { astTycons = [ AstTycon mvarTyconIdent [(mvarConIdent, 2)]
                           , AstTycon soloTyconIdent [(soloConIdent, 1)] ] })
  refuses "Solo# unboxed layout drift refuses"
    "scheduling MkSolo# lacks a unique source unboxed layout"
    (miniDoc { astConstructors = filter (\(AstConstructor c _ _ _ _) -> c /= soloConIdent)
                                 (astConstructors miniDoc) })
  refuses "call to an undeclared target refuses"
    "scheduling call target lacks a unique lifted external function declaration"
    (miniDoc { astExternals = filter ((/= printIdent) . externalId) (astExternals miniDoc) })
  assert "newMVar# builder emits the allocation window and returns RETURN"
    (mvarAllocOps 5 ==
      [ FNew "ghcjvm.rts.MVar", FDup
      , FInvokeSpecial "ghcjvm.rts.MVar" "<init>" "()V"
      , FStoreRef 5
      , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
      , FLoadRef 5, FArrayStore
      , FLdcInt 2, FIReturn
      ])
  assert "takeMVar# installs ContinueResume and converts CONTINUE to RETURN"
    (mvarTakeOps [FLoadRef 7] ==
      [ FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLoadRef 7
      , FCheckCast "ghcjvm.rts.MVar", FLoadRef 1
      , FInvokeVirtual "ghcjvm.rts.MVar" "take" "(Lghcjvm/rts/Fiber;)I"
      , FDup, FIfEq "mvar_take_parked", FIReturn
      , FLabel "mvar_take_parked", FPop, FLdcInt 2, FIReturn
      ])
  assert "putMVar# installs MVarPutResume and converts CONTINUE to RETURN"
    (mvarPutOps [FLoadRef 3] [FLoadRef 4] ==
      [ FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.MVarPutResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
      , FLoadRef 3, FArrayStore
      , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 1
      , FLoadRef 4, FArrayStore
      , FLoadRef 3
      , FCheckCast "ghcjvm.rts.MVar", FLoadRef 1
      , FInvokeVirtual "ghcjvm.rts.MVar" "put" "(Lghcjvm/rts/Fiber;)I"
      , FDup, FIfEq "mvar_put_parked", FIReturn
      , FLabel "mvar_put_parked", FPop, FLdcInt 2, FIReturn
      ])
  assert "BLOCK returns unchanged with no post-fiber access"
    (let takeCode = mvarTakeOps [FLoadRef 7]
         (before, after) = break (== FLabel "mvar_take_parked") takeCode
     in after == [FLabel "mvar_take_parked", FPop, FLdcInt 2, FIReturn]
        && FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;" `elem` takeCode
        && drop (length before - 3) before == [FDup, FIfEq "mvar_take_parked", FIReturn])
  assert "fork# builder spawns on the current fiber and returns RETURN"
    (forkOps [FLoadRef 6] 8 ==
      [ FLoadRef 1, FLoadRef 6
      , FInvokeStatic "ghcjvm.rts.ForkOps" "fork"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"
      , FStoreRef 8
      , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
      , FLoadRef 8, FArrayStore
      , FLdcInt 2, FIReturn
      ])
  assert "MVar enter stages the local and ENTERs instead of casting inline"
    (mvarEnterOps [FLoadRef 9] ==
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
      , FLoadRef 9, FArrayStore, FLdcInt 1, FIReturn
      ])
  assert "MVar projection reads the entered return value through Con$R1"
    (mvarProjectOps 10 ==
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
      , FArrayLoad
      , FCheckCast "ghcjvm.rts.Con$R1"
      , FGetField "ghcjvm.rts.Con$R1" "r0" "Ljava/lang/Object;"
      , FStoreRef 10
      ])
  assert "admission proposal names the seven runtime triples"
    (proposedAdmissions ==
      [ ("ghcjvm.rts.MVar", "<init>", "()V")
      , ("ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I")
      , ("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I")
      , ("ghcjvm.rts.ForkOps", "fork", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")
      , ("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
      , ("ghcjvm.rts.Con$R1", "r0", "Ljava/lang/Object;")
      ])
  methods <- right "lower synthetic spine" (lowerRefCaseMethods miniDoc miniReq miniAlt)
  assert "lowers to entry plus five resumes"
    (map fmName methods == ["b0", "b1", "b2", "b3", "b4", "b5"])
  let codeOf name = case [fmCode m | m <- methods, fmName m == name] of
        [c] -> c
        _ -> []
      -- The restore prefix ends where the continuation starts pushing
      -- its own frame roots: everything before the first pushR is the
      -- resume's own doing (discard, result binds, saved pops).
      restoreOf = takeWhile (/= pushRInvoke)
      pushRInvoke = FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
      popRInvoke = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      bankPat =
        [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt 0, FArrayLoad
        ]
      bankStores c =
        [ s | i <- [0 .. length c - 5], take 4 (drop i c) == bankPat
            , FStoreRef s <- case drop (i + 4) c of (op : _) -> [op]; [] -> [] ]
      projPos c proj =
        [ i | i <- [0 .. length c - length proj], take (length proj) (drop i c) == proj ]
      popStores c =
        [ s | (op, FStoreRef s) <- zip c (drop 1 c ++ [FLabel "end"])
            , op == popRInvoke ]
      popPos c =
        [ i | (i, op) <- zip [0 ..] c, op == popRInvoke
            , i + 1 < length c
            , case drop (i + 1) c of (FStoreRef _ : _) -> True; _ -> False ]
      arrayStores c = length [() | FArrayStore <- c]
      -- Slots follow the dense bank order: formals printed=2 done=3
      -- void=4, then case binders ds1=5 ipv1=6 wildE=7 mvar#=8 s2=9
      -- mvar#1=10 s2a=11. Resume b(N+1) serves site N: the first
      -- enter resume is b2 (site 1), the second enter resume is b4
      -- (site 3); the putMVar# resumes b3/b5 bind no VOID lanes.
      b1r = restoreOf (codeOf "b1")
      b2r = restoreOf (codeOf "b2")
      b4r = restoreOf (codeOf "b4")
  assert "b1 binds no dead lanes and restores exactly the two saved refs"
    (bankStores b1r == [] && popStores b1r == [3, 2])
  assert "b1 publishes nothing over the incoming bank"
    (arrayStores b1r == 0)
  assert "b2 projects the entered MVar before restoring the saved ref"
    (projPos b2r (mvarProjectOps 8) /= [] && popStores b2r == [3])
  assert "b2 orders the projection before the saved pop into distinct slots"
    (case (projPos b2r (mvarProjectOps 8), popPos b2r) of
      ([p], q : _) -> p < q
      _ -> False)
  assert "b4 projects the entered MVar with no saved pops"
    (projPos b4r (mvarProjectOps 10) /= [] && popStores b4r == [])
  assert "thunk MVar operand ENTERs on the entry side, never casts inline"
    (let full = codeOf "b1"
         enterSeq =
           [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
           , FLoadRef 2, FArrayStore, FLdcInt 1, FIReturn ]
     in any (== enterSeq) [take (length enterSeq) (drop i full) | i <- [0 .. length full]]
        && FCheckCast "ghcjvm.rts.Con$R1" `notElem` full)
  assert "resume side still projects the entered value through Con$R1"
    (FCheckCast "ghcjvm.rts.Con$R1" `elem` b2r)
  scopes <- right "scheduling spine scopes" (caseSpineScopes miniDoc miniIdentity)
  assert "scopes cover the five flat resumes"
    (length scopes == 5)
  assert "scope payload vectors match the placed saved lanes"
    (map (length . smsSavedLocals) scopes == [2, 1, 1, 0, 0])
  assert "scope counts match their vectors and placed infos"
    (all (\scope -> smsSavedR scope == length (smsSavedLocals scope)
      && miSavedR (smsInfo scope) == smsSavedR scope
      && miSavedW (smsInfo scope) == 0
      && smsOwner scope == miniIdentity) scopes)
  assert "first scope pops the saved refs in reverse source order"
    (case scopes of first:_ -> smsSavedLocals first == [3, 2]; [] -> False)
  assert "first scope binds no dead lanes"
    (case scopes of first:_ -> null (smsIncoming first); [] -> False)
  assert "scopes refuse outside the sequencing family"
    (case caseSpineScopes miniDoc printIdentity of
      Left _ -> True
      Right _ -> False)
  requested <- right "requested spine scopes" (requestSpineScopes miniDoc [miniIdentity, printIdentity])
  assert "request fans out over bindings with absence as empty"
    (requested == scopes)
  assert "request over absence alone yields no scopes"
    (requestSpineScopes miniDoc [printIdentity] == Right [])
  satSites <- right "sat spine sites" (schedSeqSites (miniDocWithBody (satMiniBody (voidBinder "void" 7))) miniIdentity)
  assert "sat spine has print, sat and put sites"
    (length satSites == 3)
  assert "middle site is the sat action at a renamed ordinal"
    (case indexSite satSites 1 of
      Just site -> case schedScrut site of ScrutLetSat{} -> True; _ -> False
      Nothing -> False)
  satLayout <- right "sat spine layout" (schedSeqLayout (miniDocWithBody (satMiniBody (voidBinder "void" 7))) miniIdentity)
  assert "sat layout flattens the action above its sub-spine"
    (satLayout == [(1, 1, 0), (1, 1, 0), (0, 0, 0), (0, 0, 0)])
  satTail <- right "sat spine tail" (schedSeqTail (miniDocWithBody (satMiniBody (voidBinder "void" 7))) miniIdentity)
  assert "sat spine closes by void return" (satTail == TailCon)
  refuses "renamed sat formal refuses"
    "scheduling sat closure takes exactly one VOID formal"
    (miniDocWithBody (satMiniBody (voidBinder "voidx" 7)))
  refuses "lifted sat formal refuses"
    "scheduling sat closure takes exactly one VOID formal"
    (miniDocWithBody (satMiniBody (liftedBinder "void" 7)))
  refuses "ordinal-free sat formal refuses"
    "scheduling sat closure takes exactly one VOID formal"
    (miniDocWithBody (satMiniBody
      (AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing Nothing) [] Nothing)))
  putStrLn "ModuleSchedSeqCheck: scheduling spine facts, refusals and emission windows passed"
  where
    refuses label expected doc = case schedSeqSites doc miniIdentity of
      Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
      Right _ -> fail (label ++ ": unexpectedly admitted")

-- | The admitted production capture: the installed scheduling
-- @Main.jstg.json@ proves the exact @child1@\/@main1@ shapes the
-- synthetic miniature mirrors.
checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured scheduling JSON" (parseJson raw)
  doc <- right "captured scheduling JSTG" (readAstDoc value)
  let child = LM.Identity "binding" "main" "Main" "child1" "v" Nothing Nothing
      mainI = LM.Identity "binding" "main" "Main" "main" "v" Nothing Nothing
      main1 = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
  childSites <- right "captured child1 sites" (schedSeqSites doc child)
  assert "captured child1 has five sites"
    (length childSites == 5)
  childLayout <- right "captured child1 layout" (schedSeqLayout doc child)
  assert "captured child1 layout matches the miniature"
    (childLayout == [(1, 2, 0), (1, 1, 0), (0, 1, 0), (1, 0, 0), (0, 0, 0)])
  childTail <- right "captured child1 tail" (schedSeqTail doc child)
  assert "captured child1 closes by void return" (childTail == TailCon)
  childRefs <- right "captured child1 refs" (schedSeqRefs doc child)
  assert "captured child1 refs cover the print call and worker globals"
    (length childRefs == 5
      && all (`elem` childRefs)
        [ hPutStrIdentity, stdoutFdIdentity, child2Identity
        , trueIdentity, unitIdentity
        ])
  mainSites <- right "captured main1 sites" (schedSeqSites doc main1)
  assert "captured main1 has eight parent sites"
    (length mainSites == 8)
  assert "captured main1 binds its fork action by sat let"
    (any isSat mainSites)
  mainTail <- right "captured main1 tail" (schedSeqTail doc main1)
  assert "captured main1 closes by tail call" (isCall mainTail)
  assert "captured wrappers stay outside the spine family"
    (not (schedSeqShape doc mainI))
  putStrLn "ModuleSchedSeqCheck: captured scheduling AST spine and liveness passed"
  where
    isSat site = case schedScrut site of ScrutLetSat{} -> True; _ -> False
    isCall t = case t of TailCall{} -> True; _ -> False
    hPutStrIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text"
      "hPutStr2" "v" Nothing Nothing
    stdoutFdIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD"
      "stdout" "v" Nothing Nothing
    child2Identity = LM.Identity "binding" "main" "Main" "child2" "v" Nothing Nothing

unit, modul :: String
unit = "schedsynth"
modul = "SchedMini"

miniIdentity :: LM.Identity
miniIdentity = LM.Identity "binding" unit modul "child1" "v" Nothing Nothing

miniIdent :: AstIdent
miniIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "child1" Nothing Nothing

printIdent, stdoutIdent :: AstIdent
printIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "SchedMini.IO")
  "v" "printLine" Nothing Nothing
stdoutIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "SchedMini.IO")
  "v" "stdout" Nothing Nothing

printIdentity, stdoutIdentity :: LM.Identity
printIdentity = LM.Identity "binding" "ghc-internal" "SchedMini.IO" "printLine" "v" Nothing Nothing
stdoutIdentity = LM.Identity "binding" "ghc-internal" "SchedMini.IO" "stdout" "v" Nothing Nothing

mvarTyconIdent, mvarConIdent, soloTyconIdent, soloConIdent, unitConIdent, unitTupleIdent :: AstIdent
mvarTyconIdent = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.MVar")
  "t" "MVar" Nothing Nothing
mvarConIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.MVar")
  "d" "MVar" Nothing Nothing
soloTyconIdent = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Solo#" Nothing Nothing
soloConIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
unitConIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
unitTyconIdent :: AstIdent
unitTyconIdent = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Unit#" Nothing Nothing
unitTupleIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

unitIdentity :: LM.Identity
unitIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing

mvarConstructor :: AstConstructor
mvarConstructor = AstConstructor mvarConIdent mvarTyconIdent 1 1 (FieldReps [AstRep "unlifted"])

printedIdent, doneIdent, voidFormalIdent :: AstIdent
printedIdent = AstIdent BindingEntity Nothing Nothing "v" "printed" Nothing (Just 0)
doneIdent = AstIdent BindingEntity Nothing Nothing "v" "done" Nothing (Just 0)
voidFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

voidTok :: AstIdent
voidTok = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

lifted, unlifted :: AstRep
lifted = AstRep "lifted"
unlifted = AstRep "unlifted"

liftedBinder, unliftedBinder, voidBinder :: String -> Integer -> AstBinder
liftedBinder name ord = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [lifted] Nothing
unliftedBinder name ord = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [unlifted] Nothing
voidBinder name ord = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [] Nothing

printCall :: AstExpr
printCall = AstApp printIdent [AstVar stdoutIdent, AstVar voidTok]

putCall :: AstIdent -> AstExpr
putCall mvar = AstOp (PrimOp "putMVar#")
  [AstVar mvar, AstVar unitTupleIdent, AstVar voidTok] [] Nothing

enterBody :: AstIdent -> String -> AstExpr -> AstExpr
enterBody entered field cont = AstCase (AstApp entered []) (liftedBinder "wildE" 9)
  (AlgAlt mvarTyconIdent) [AstAlt (DataAlt mvarConIdent) [unliftedBinder field 0] cont]

putBody :: AstIdent -> String -> AstExpr -> AstExpr
putBody mvar binder cont = AstCase (putCall mvar) (voidBinder binder 0)
  (MultiAlt 0) [AstAlt (DataAlt unitConIdent) [] cont]

printBody :: AstBinder -> AstBinder -> AstExpr -> AstExpr
printBody binder field cont = AstCase printCall binder
  (MultiAlt 1) [AstAlt (DataAlt soloConIdent) [field] cont]

miniBody :: AstExpr
miniBody = printBody (liftedBinder "ds1" 0) (liftedBinder "ipv1" 0)
  (enterBody printedIdent "mvar#" (putBody (AstIdent BindingEntity Nothing Nothing "v" "mvar#" Nothing (Just 0)) "s2"
    (enterBody doneIdent "mvar#1" (putBody (AstIdent BindingEntity Nothing Nothing "v" "mvar#1" Nothing (Just 0)) "s2a"
      (AstCon soloConIdent [AstVar unitTupleIdent] [[]])))))

twoAltBody, tickBody, badPutBody, badPrimBody, forkBody :: AstExpr
twoAltBody = AstCase printCall (liftedBinder "ds1" 0)
  (MultiAlt 1) [ AstAlt (DataAlt soloConIdent) [liftedBinder "ipv1" 0] miniTail
               , AstAlt (DataAlt soloConIdent) [liftedBinder "ipv2" 0] miniTail ]
  where miniTail = AstCon soloConIdent [AstVar unitTupleIdent] [[]]
tickBody = AstCase (AstTick "tick" printCall) (liftedBinder "ds1" 0)
  (MultiAlt 1) [AstAlt (DataAlt soloConIdent) [liftedBinder "ipv1" 0] miniBody]
badPutBody = AstCase (AstOp (PrimOp "putMVar#") [AstVar voidTok] [] Nothing) (voidBinder "s2" 0)
  (MultiAlt 0) [AstAlt (DataAlt unitConIdent) [] (AstCon soloConIdent [AstVar unitTupleIdent] [[]])]
badPrimBody = AstCase (AstOp (PrimOp "zapMVar#") [AstVar voidTok] [] Nothing) (voidBinder "s2" 0)
  (MultiAlt 0) [AstAlt (DataAlt unitConIdent) [] (AstCon soloConIdent [AstVar unitTupleIdent] [[]])]
forkBody = AstCase (AstOp (PrimOp "fork#")
  [AstVar (AstIdent BindingEntity Nothing Nothing "v" "action" Nothing (Just 0)), AstVar voidTok] [unlifted] Nothing)
  (unliftedBinder "ds3" 0)
  (MultiAlt 1) [AstAlt (DataAlt soloConIdent) [unliftedBinder "tid" 0]
    (AstCon soloConIdent [AstVar unitTupleIdent] [[]])]

satTailCon :: AstExpr
satTailCon = AstCon soloConIdent [AstVar unitTupleIdent] [[]]

satSubBody :: AstExpr
satSubBody = putBody doneIdent "s9" satTailCon

satBindWith :: AstBinder -> AstBind
satBindWith formal = AstBind (liftedBinder "act" 1)
  (AstClosure "reentrant" "dont-care" [doneIdent] [formal] satSubBody (Just [lifted]) Nothing)

satMiniBody :: AstBinder -> AstExpr
satMiniBody formal = printBody (liftedBinder "ds1" 0) (liftedBinder "ipv1" 0)
  (AstLet False [satBindWith formal] (putBody doneIdent "s8" satTailCon))

miniRhs :: AstExpr -> AstRhs
miniRhs body = AstClosure "reentrant" "dont-care" [] miniFormals body (Just [lifted]) Nothing
  where miniFormals = [ AstBinder printedIdent [lifted] Nothing
                      , AstBinder doneIdent [lifted] Nothing
                      , AstBinder voidFormalIdent [] Nothing ]

baseDoc :: AstDoc
baseDoc = AstDoc "2.2-draft" unit modul [] []
  [ mvarConstructor
  , AstConstructor soloConIdent soloTyconIdent 1 1 (UnboxedLayout "tuple")
  , AstConstructor unitConIdent unitTyconIdent 1 0 (UnboxedLayout "tuple")
  ]
  [ AstTycon mvarTyconIdent [(mvarConIdent, 1)]
  , AstTycon soloTyconIdent [(soloConIdent, 1)]
  , AstTycon unitTyconIdent [(unitConIdent, 1)]
  ]
  [ AstExternal printIdent 2 "function" "other" (Just [lifted]) Nothing
  , AstExternal stdoutIdent 0 "thunk" "other" (Just [lifted]) Nothing
  , AstExternal unitTupleIdent 0 "constructor" "con-worker" (Just [lifted]) Nothing
  ]

miniDoc :: AstDoc
miniDoc = miniDocWithBody miniBody

trueIdentity :: LM.Identity
trueIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

miniReq :: ModuleRequest
miniReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "schedsynth"
  , mrSrcHash = "schedsynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics =
      [ LM.StaticEntry printIdentity "closure"
      , LM.StaticEntry stdoutIdentity "caf"
      , LM.StaticEntry unitIdentity "static"
      ]
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = []
  , mrInventory = []
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }

miniAlt :: RefBodyAlt
miniAlt = RefCaseBodyAlt
  { rbaIdent = miniIdentity
  , rbaLabel = 0
  , rbaKind = Function
  , rbaArity = 3
  , rbaInfoIndex = 0
  , rbaRefs = [printIdentity, stdoutIdentity, unitIdentity]
  , rbaCaptures = []
  , rbaArgSpells = ["lifted", "lifted", "void"]
  , rbaResultReps = ["lifted"]
  , rbaResumes =
      [ CaseResume 1 1 2
      , CaseResume 2 1 1
      , CaseResume 3 0 1
      , CaseResume 4 1 0
      , CaseResume 5 0 0
      ]
  }

miniDocWithBody :: AstExpr -> AstDoc
miniDocWithBody body = baseDoc
  { astItems = [AstBindGroup False [AstBind (AstBinder miniIdent [lifted] (Just True)) (miniRhs body)]] }

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

externalId :: AstExternal -> AstIdent
externalId (AstExternal ident _ _ _ _ _) = ident

-- Note [INV-QUAL-004 Strict totality]
-- 'indexSite' is the total replacement for the partial ('!!') at the
-- bank-store, pop-position and sat-middle-site gates above: identical
-- on in-range indices, fail-closed ('Nothing'/'[]') outside instead
-- of crashing.
indexSite :: [a] -> Int -> Maybe a
indexSite xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing
