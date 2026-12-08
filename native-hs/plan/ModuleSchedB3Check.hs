-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused emitted-method regression for the scheduling-spine b3
-- resume: prologue order (reserve, resultBinds, enterAlias, discard,
-- pops, cont) and the bounded REF scratch staging of the @putMVar#@
-- unit closure before the exact transfer window. The VOID b3 resume
-- cannot cover the incoming result-bind path, so the non-VOID b2
-- (MVar-enter) resume pins the reserve/incoming/discard/pops/cont
-- order and its incoming info lane alongside it. Reserve-first and
-- the maxLocals cap are checked against the actual lowered methods;
-- the transfer window itself is structurally compared against the
-- admitted 'mvarPutOps' shape (consistency, not an independent
-- oracle), never reimplemented. No installed JVM qualification.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleRefCaseLower (lowerRefCaseMethods)
import ModuleRequest
import ModuleSchedSeq
import ModuleRuntimeMVar

main :: IO ()
main = do
  methods <- right "lower synthetic spine" (lowerRefCaseMethods miniDoc miniReq miniAlt)
  assert "lowers to entry plus five resumes"
    (map fmName methods == ["b0", "b1", "b2", "b3", "b4", "b5"])
  sites <- right "spine sites" (schedSeqSites miniDoc miniIdentity)
  let putSites = [i | (i, s) <- zip [0 :: Int ..] sites, isPut s]
  assert "miniature suspends on putMVar# twice" (putSites == [2, 4])
  -- b3 serves the first put site (index 2): VOID incoming, one saved ref.
  assert "b3 serves the first put site"
    (case indexSite sites 2 of
      Just s -> schedIncomingR s == 0 && schedSaved s == [doneIdent]
      _ -> False)
  -- b2 serves the MVar-enter site (index 1): non-VOID incoming, so its
  -- prologue exercises the incoming result-bind path b3 cannot cover.
  assert "b2 serves a non-VOID incoming site"
    (case indexSite sites 1 of
      Just s -> schedIncomingR s == 1 && not (null (schedSaved s))
      _ -> False)
  b3 <- right "b3 method" (lookupMethod methods "b3")
  b2 <- right "b2 method" (lookupMethod methods "b2")
  checkB3Prologue b3
  checkB2IncomingPrologue b2
  checkPutWindowIntoB3 b2 b3
  putStrLn "ModuleSchedB3Check: b3 prologue order and scratch-staged transfer window passed"
  where
    isPut s = case schedScrut s of ScrutPrimop "putMVar#" _ _ -> True; _ -> False

lookupMethod :: [FinishedMethod] -> String -> Either String FinishedMethod
lookupMethod methods name = case [m | m <- methods, fmName m == name] of
  [m] -> Right m
  _ -> Left ("emitted method " ++ name ++ " is not unique")

-- | b3 prologue order: reserve, resultBinds, enterAlias, discard, pops,
-- cont. b3 binds no result (VOID put) and aliases nothing, so the
-- observable order is reserve < discard < saved pops < continuation.
-- The continuation opens with the bank clear (no saved pushes for the
-- entered site), so pops must precede the clear.
checkB3Prologue :: FinishedMethod -> IO ()
checkB3Prologue b3 = do
  let code = fmCode b3
  reserve <- right "b3 reserve" (findOp isReserve code)
  clear <- right "b3 continuation bank clear" (findOp isClear code)
  -- Reserve window opens the method: label, two limit loads, then the
  -- reserve invoke itself.
  assert "b3 reserve is first after the label" (reserve <= 4)
  -- Discard is popR immediately followed by FPop; saved pops are popR
  -- immediately followed by FStoreRef. b3 (VOID put, one saved ref)
  -- carries exactly one of each.
  case discards code of
    [discard] -> do
      assert "b3 reserve precedes the discard" (reserve < discard)
      case popStores code of
        [pop] -> do
          assert "b3 discard precedes the saved pops" (discard < pop)
          assert "b3 pops precede the continuation" (pop < clear)
        _ -> fail "b3 prologue needs exactly one saved pop after the discard"
    _ -> fail "b3 prologue needs exactly one info discard"
  where
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z") = True
    isReserve _ = False
    isClear (FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V") = True
    isClear _ = False
    popRInvoke = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
    nextIs code i want = case drop (i + 1) code of
      (op : _) -> want op
      _ -> False
    discards code = [i | (i, op) <- zip [0 :: Int ..] code, op == popRInvoke
                       , nextIs code i (== FPop)]
    popStores code = [i | (i, op) <- zip [0 :: Int ..] code, op == popRInvoke
                        , nextIs code i isStoreRef]
    isStoreRef (FStoreRef _) = True
    isStoreRef _ = False
    findOp want code = case [i | (i, op) <- zip [0 :: Int ..] code, want op] of
      (i : _) -> Right i
      _ -> Left "b3 prologue shape disagrees with the ordered reserve/discard/pops/cont contract"

-- | Non-VOID incoming regression over the meaningful mini resume b2
-- (the MVar-enter site, incoming 1): the b3 VOID prologue above
-- cannot observe the incoming result-bind path, so b2 pins it here.
-- Reserve opens the method, the incoming @f.r[0]@ projection
-- (@Con$R1@ checkcast window) binds before the info discard, the
-- discard precedes the saved pops, and the pops precede the
-- continuation bank clear. The projection and the pops are both
-- non-empty, and the placed info carries the incoming REF lane.
checkB2IncomingPrologue :: FinishedMethod -> IO ()
checkB2IncomingPrologue b2 = do
  let code = fmCode b2
  reserve <- right "b2 reserve" (findOp isReserve code)
  project <- right "b2 incoming projection" (findOp isProject code)
  clear <- right "b2 continuation bank clear" (findOp isClear code)
  assert "b2 reserve is first after the label" (reserve <= 4)
  assert "b2 reserve precedes the incoming projection" (reserve < project)
  case discards code of
    [discard] -> do
      assert "b2 incoming projection precedes the discard" (project < discard)
      case popStores code of
        (pop : _) -> do
          assert "b2 discard precedes the saved pops" (discard < pop)
          assert "b2 pops precede the continuation" (pop < clear)
        _ -> fail "b2 prologue needs at least one saved pop after the discard"
    _ -> fail "b2 prologue needs exactly one info discard"
  case fmInfos b2 of
    [info] -> assert "b2 info carries the incoming REF lane" (miIncomingR info == 1)
    _ -> fail "b2 method carries exactly one resume info"
  where
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z") = True
    isReserve _ = False
    isClear (FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V") = True
    isClear _ = False
    isProject (FCheckCast "ghcjvm.rts.Con$R1") = True
    isProject _ = False
    popRInvoke = FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
    nextIs code i want = case drop (i + 1) code of
      (op : _) -> want op
      _ -> False
    discards code = [i | (i, op) <- zip [0 :: Int ..] code, op == popRInvoke
                       , nextIs code i (== FPop)]
    popStores code = [i | (i, op) <- zip [0 :: Int ..] code, op == popRInvoke
                        , nextIs code i isStoreRef]
    isStoreRef (FStoreRef _) = True
    isStoreRef _ = False
    findOp want code = case [i | (i, op) <- zip [0 :: Int ..] code, want op] of
      (i : _) -> Right i
      _ -> Left "b2 prologue shape disagrees with the ordered reserve/incoming/discard/pops/cont contract"

-- | The transfer window suspending to b3: the putMVar# unit closure is
-- staged into one bounded REF scratch local before the exact
-- 'mvarPutOps' window, the window itself matches 'mvarPutOps' exactly
-- over the scratch load, reserve precedes the staging, and the scratch
-- stays under the method maxLocals cap.
checkPutWindowIntoB3 :: FinishedMethod -> FinishedMethod -> IO ()
checkPutWindowIntoB3 b2 b3 = do
  let code = fmCode b2
      cap = fmMaxLocals b2
      scratch = cap - 2
  assert "b2 scratch stays under the maxLocals cap" (scratch >= 2 && scratch + 1 <= cap)
  window <- right "b2 exact put window over scratch"
    (findWindow code scratch)
  stage <- right "b2 unit scratch staging" (findStaging code scratch)
  reserve <- right "b2 reserve" (findOp isReserve code)
  assert "b2 reserve precedes the scratch staging" (reserve < stage)
  assert "b2 staging precedes the exact window" (stage < window)
  assert "b3 admits the suspended resume" (fmMaxLocals b3 >= 2)
  where
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z") = True
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z") = True
    isReserve _ = False
    -- The MVar receiver local for the first put site is slot 8
    -- (formals printed=2 done=3 void=4, binders ds1=5 ipv1=6 wildE=7
    -- mvar#=8); the oracle window pins the shape regardless.
    windowFor s = mvarPutOps [FLoadRef 8] [FLoadRef s]
    findWindow code s =
      let window = windowFor s
      in case [i | i <- [0 .. length code - length window]
                 , take (length window) (drop i code) == window] of
        [i] -> Right i
        _ -> Left "putMVar# transfer window disagrees with the exact mvarPutOps shape over scratch"
    -- Staging is the module-statics unit load stored to scratch: the
    -- statics-table load, one index load, the array load, then the
    -- scratch store. The owner string is the derived module owner, so
    -- match the table shape structurally, not the owner spelling.
    findStaging code s =
      case [i | i <- [0 .. length code - 5]
              , case drop i code of
                  (o0 : o1 : o2 : o3 : o4 : _) ->
                    isStaticsLoad o0 o1 && isIndexLoad o2
                      && o3 == FArrayLoad && o4 == FStoreRef s
                  _ -> False] of
        (i : _) -> Right i
        _ -> Left "putMVar# unit closure lacks bounded REF scratch staging before the window"
    isStaticsLoad (FLoadRef 0) (FGetField _ "statics" "[Ljava/lang/Object;") = True
    isStaticsLoad _ _ = False
    isIndexLoad (FLdcInt _) = True
    isIndexLoad _ = False
    findOp want code = case [i | (i, op) <- zip [0 :: Int ..] code, want op] of
      (i : _) -> Right i
      _ -> Left "reserve precedes the scratch staging: no reserve found"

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
miniDoc = baseDoc
  { astItems = [AstBindGroup False [AstBind (AstBinder miniIdent [lifted] (Just True)) (miniRhs miniBody)]] }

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

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

-- Note [INV-QUAL-004 Strict totality]
-- 'indexSite' is the total replacement for the partial ('!!') at the
-- site-index and scratch-staging gates above: identical on in-range
-- indices, fail-closed ('Nothing') outside instead of crashing.
indexSite :: [a] -> Int -> Maybe a
indexSite xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing
