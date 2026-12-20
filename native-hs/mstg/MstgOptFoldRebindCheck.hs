-- SPDX-License-Identifier: Apache-2.0
-- | @MstgOptFoldRebindCheck@: INV-QUAL-007 triad for the peephole
-- case-fold rebind gate. Regression: live-binder string-literal
-- and allocation cases, and tick/charge-wrapped numeric cases,
-- folded to lazy lets whose thunk reps production cannot lower
-- (@uninferrable result reps@, or no tick/charge word-arg row).
-- Wrapped live cases now keep their case (no tick or charge
-- moved); dead wrapped folds are unchanged.
-- Positive: numeric\/constructor live folds and dead-binder
-- string folds still fire and evaluate identically. Negative:
-- live-binder string\/allocation and wrapped-numeric cases stay byte-identical.
module Main (main) where
import MstgAst
import MstgEval (EvalValue (..), evalModule)
import MstgLint (LintError (..), lintModule)
import MstgOpt (defaultOptEnv, passPeephole, runMstgPipeline)
import System.Exit (exitFailure, exitSuccess)
type Check = IO Bool
runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok
g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "FoldRebind") "v" name Nothing Nothing
l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord
intR, liftedR, addrR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"
addrR = MstgRep "addr"
liftedB, intB, addrB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing
intB name ord = MstgBinder (l name ord) [intR] Nothing
addrB name ord = MstgBinder (l name ord) [addrR] Nothing
litExpr :: Integer -> MstgExpr
litExpr n = MLit (NumberLit "int" (show n))
pairC, pairT, addrC, addrT :: MstgIdent
pairC = MstgIdent (Just "test") (Just "FoldRebind") "d" "Pair" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "FoldRebind") "t" "PairT" Nothing Nothing
addrC = MstgIdent (Just "test") (Just "FoldRebind") "d" "AddrBox" Nothing Nothing
addrT = MstgIdent (Just "test") (Just "FoldRebind") "t" "AddrBoxT" Nothing Nothing
entry :: String -> MstgExpr -> MstgBind
entry name body =
  MstgBind (MstgBinder (g name) [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [] body Nothing Nothing)
strLiveBody, strDeadBody, numLiveBody, allocLiveBody, conLiveBody :: MstgExpr
tickLiveBody, chargeLiveBody, tickDeadBody :: MstgExpr
strLiveBody =
  MCase (MLit (StringLit "00ff")) (addrB "guts" 0) (MPrimAlt addrR)
    [MstgAlt MDefaultAlt [] (MCon addrC [MVarArg (l "guts" 0)])]
strDeadBody =
  MCase (MLit (StringLit "00ff")) (addrB "dguts" 2) (MPrimAlt addrR)
    [MstgAlt MDefaultAlt [] (litExpr 7)]
numLiveBody =
  MCase (MLit (NumberLit "int" "5")) (intB "nv" 1) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MVar (l "nv" 1))]
allocLiveBody =
  MCase (MAllocCon PublishConRef pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")])
    (liftedB "av" 3) (MAlgAlt pairT)
    [MstgAlt (MDataAlt pairC) [liftedB "aa" 4, liftedB "ab" 5] (MVar (l "av" 3))]
conLiveBody =
  MCase (MCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")])
    (liftedB "cv" 6) (MAlgAlt pairT)
    [MstgAlt (MDataAlt pairC) [liftedB "ca" 7, liftedB "cb" 8] (MVar (l "cv" 6))]
tickLiveBody =
  MCase (MTick "prof" (litExpr 5)) (intB "tv" 10) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MVar (l "tv" 10))]
chargeLiveBody =
  MCase (MChargeBytes 8 (litExpr 5)) (intB "hv" 11) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MVar (l "hv" 11))]
tickDeadBody =
  MCase (MTick "prof" (litExpr 5)) (intB "dv" 12) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (litExpr 9)]
corpus :: MstgModule
corpus =
  MstgModule "test" "FoldRebind" "jvm25" "3.0" [] []
    [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon addrC addrT 1 1 (FieldReps [addrR])
    ]
    [MstgTyCon pairT [(pairC, 1)], MstgTyCon addrT [(addrC, 1)]]
    []
    [ MBindGroup False [entry "strLive" strLiveBody]
    , MBindGroup False [entry "strDead" strDeadBody]
    , MBindGroup False [entry "numLive" numLiveBody]
    , MBindGroup False [entry "allocLive" allocLiveBody]
    , MBindGroup False [entry "conLive" conLiveBody]
    , MBindGroup False [entry "tickLive" tickLiveBody]
    , MBindGroup False [entry "chargeLive" chargeLiveBody]
    , MBindGroup False [entry "tickDead" tickDeadBody]
    ]
peep :: MstgModule -> Either [LintError] MstgModule
peep = runMstgPipeline (defaultOptEnv jvm25Profile) [passPeephole]
entryBody :: MstgModule -> String -> Maybe MstgExpr
entryBody mm name = go (mstgItems mm)
  where
    go [] = Nothing
    go (MBindGroup _ binds : rest) = case [rhsBody rhs | MstgBind binder rhs <- binds, binderIdent binder == g name] of
      (found : _) -> found
      [] -> go rest
    go (_ : rest) = go rest
    rhsBody (MClosure _ _ _ _ body _ _) = Just body
    rhsBody _ = Nothing
regressionStrLive :: Check
regressionStrLive = runCheck "regression-string-live-case-kept" ok
  where
    ok = case peep corpus of
      Right mm -> entryBody mm "strLive" == Just strLiveBody
      Left _ -> False
regressionAllocLive :: Check
regressionAllocLive = runCheck "regression-alloc-live-case-kept" ok
  where
    ok = case peep corpus of
      Right mm -> entryBody mm "allocLive" == Just allocLiveBody
      Left _ -> False
positiveNumLive :: Check
positiveNumLive = runCheck "positive-number-live-folds-and-evals" ok
  where
    want = MLet False [MstgBind (intB "nv" 1) (MThunk (MLit (NumberLit "int" "5")))] (MVar (l "nv" 1))
    ok = case peep corpus of
      Right mm -> entryBody mm "numLive" == Just want
        && evalModule corpus (g "numLive") [] == Right (VInt 5)
        && evalModule mm (g "numLive") [] == Right (VInt 5)
      Left _ -> False
positiveConLive :: Check
positiveConLive = runCheck "positive-con-live-folds" ok
  where
    want = MLet False
      [MstgBind (liftedB "cv" 6) (MThunk (MCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")]))]
      (MVar (l "cv" 6))
    ok = case peep corpus of
      Right mm -> entryBody mm "conLive" == Just want
      Left _ -> False
positiveStrDead :: Check
positiveStrDead = runCheck "positive-string-dead-folds" ok
  where
    ok = case peep corpus of
      Right mm -> entryBody mm "strDead" == Just (litExpr 7)
      Left _ -> False
negativeKept :: String -> MstgExpr -> String -> Check
negativeKept label body name = runCheck ("negative-" ++ label ++ "-kept-identical") ok
  where
    ok = case peep corpus of
      Right mm -> entryBody mm name == Just body
      Left _ -> False
positiveTickDead :: Check
positiveTickDead = runCheck "positive-tick-dead-folds" ok
  where
    ok = case peep corpus of
      Right mm -> entryBody mm "tickDead" == Just (litExpr 9)
      Left _ -> False
regressionWrappedEval :: Check
regressionWrappedEval = runCheck "regression-wrapped-live-evals-identical" ok
  where
    ok = case peep corpus of
      Right mm -> all (\nm -> evalModule corpus (g nm) [] == Right (VInt 5)
        && evalModule mm (g nm) [] == Right (VInt 5)) ["tickLive", "chargeLive"]
      Left _ -> False
positiveLint :: Check
positiveLint = runCheck "positive-lint-clean-in-out" ok
  where
    ok = lintModule corpus == Right ()
      && case peep corpus of
           Right mm -> lintModule mm == Right ()
           Left _ -> False
main :: IO ()
main = do
  results <- sequence
    [ regressionStrLive
    , regressionAllocLive
    , positiveNumLive
    , positiveConLive
    , positiveStrDead
    , positiveTickDead
    , regressionWrappedEval
    , negativeKept "string-live" strLiveBody "strLive"
    , negativeKept "alloc-live" allocLiveBody "allocLive"
    , negativeKept "tick-live" tickLiveBody "tickLive"
    , negativeKept "charge-live" chargeLiveBody "chargeLive"
    , positiveLint
    ]
  if and results then exitSuccess else exitFailure
