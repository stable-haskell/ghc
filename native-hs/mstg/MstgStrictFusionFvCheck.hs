-- SPDX-License-Identifier: Apache-2.0
-- | Strict-fusion closure free-variable triad (INV-QUAL-007).
--
-- Binding-removing strict-fusion rules ('fuseJoinSingle', 'fuseR1',
-- 'enclosingCaseCollapse', 'strictConProjBind', 'fuseR2') must never
-- strand a nested closure's declared capture list: GHC-built 'rhsFree'
-- lists are exact, so removing a binder that any surviving closure
-- still declares fails '@-dmstg-lint@' with @closure free variable out
-- of scope@ (the @suite35@ 'strict-fusion' failures named join binders
-- such as @$w$j3@, @$j8@, @exit@). Every rule therefore refuses when
-- the removed binder is captured anywhere its rewrite would strand
-- ('closureFreeIdentsExpr'); the input is returned unchanged.
--
-- * regression: a single-use join whose unique call sits under a
--   nested closure (the exact suite35 signature). Pre-fix this fails
--   the @strict-fusion@ pipeline lint; post-fix the pipeline succeeds
--   lint-clean with the group refused.
-- * positives (@+@): same-scope join inlining, R1+R3 cascade,
--   enclosing-case collapse, and constructor projection still fire on
--   valid shapes with identical evaluator outcomes.
-- * negatives (@-@): each new capture-list gate refuses with the input
--   unchanged (join\/R1\/R5 under a closure, R2 with an outside-branch
--   capture, same-ident shadow), and corrupt IR is pipeline-refused.
module Main (main) where

import MstgAst
import MstgEval (evalModuleNF)
import MstgLint (lintErrors)
import MstgOpt (defaultOptEnv, passStrictFusion, runMstgPipeline)
import MstgOptGeneral (strictFusion)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

g :: String -> MstgIdent
g name = MstgIdent (Just "fv") (Just "FV") "v" name Nothing Nothing

liftedR :: MstgRep
liftedR = MstgRep "lifted"

pairC :: MstgIdent
pairC = MstgIdent (Just "fv") (Just "FV") "d" "Pair" Nothing Nothing

pairT :: MstgIdent
pairT = MstgIdent (Just "fv") (Just "FV") "t" "PairT" Nothing Nothing

dataCons :: [MstgDataCon]
dataCons = [MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])]

tyCons :: [MstgTyCon]
tyCons = [MstgTyCon pairT [(pairC, 1)]]

entry :: MstgIdent
entry = g "wEntry"

wStep :: MstgIdent
wStep = g "wStep"

numArg :: Integer -> MstgArg
numArg n = MLitArg (NumberLit "int" (show n))

loc :: String -> Integer -> MstgBinder
loc base ord = MstgBinder (localIdent base ord) [liftedR] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "fv" name "jvm25" "3.0" [] [] dataCons tyCons [] [MBindGroup False [b] | b <- binds]

topThunk :: MstgIdent -> MstgExpr -> MstgBind
topThunk ident body = MstgBind (MstgBinder ident [liftedR] (Just False)) (MThunk body)

-- | Two-argument pair builder: @wStep x y = Pair x y@ (top-level, so
-- nested closures may call and capture it).
stepB :: MstgBind
stepB =
  MstgBind
    (MstgBinder wStep [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [loc "x" 1, loc "y" 2]
      (MCon pairC [MVarArg (localIdent "x" 1), MVarArg (localIdent "y" 2)]) Nothing Nothing)

litThunk :: Integer -> MstgRhs
litThunk n = MThunk (MLit (NumberLit "int" (show n)))

-- Regression: single-use join @j@ whose unique call sits under the
-- nested closure @g@ (which declares @j@ free). Pre-fix, inlining
-- strands @g@'s capture list (@closure free variable out of scope@,
-- the suite35 signature); post-fix the group is refused.
regJoin :: MstgModule
regJoin = mkModule "RegJoinUnderClosure" [stepB, eB]
  where
    t = loc "t" 11
    j = loc "j" 12
    p = loc "p" 13
    f = loc "f" 14
    q = loc "q" 15
    eB =
      topThunk entry
        (MLet False [MstgBind t (litThunk 1)]
          (MLetNoEscape False
            [MstgBind j (MClosure "reentrant" "current" [binderIdent t] [p] (MVar (binderIdent t)) Nothing Nothing)]
            (MLet False
              [MstgBind f (MClosure "reentrant" "current" [binderIdent j] [q]
                (MApp (binderIdent j) [MVarArg (binderIdent q)]) Nothing Nothing)]
              (MApp (binderIdent f) [MVarArg (binderIdent t)]))))

-- Positive P1: same-scope join inlining still fires. @j@ is called
-- once at the enclosing scope, so the splice strands nothing.
posJoin :: MstgModule
posJoin = mkModule "PosJoinSameScope" [stepB, eB]
  where
    t = loc "t" 21
    j = loc "j" 22
    p = loc "p" 23
    eB =
      topThunk entry
        (MLet False [MstgBind t (litThunk 1)]
          (MLetNoEscape False
            [MstgBind j (MClosure "reentrant" "current" [binderIdent t, wStep] [p]
              (MApp wStep [MVarArg (binderIdent p), MVarArg (binderIdent t)]) Nothing Nothing)]
            (MApp (binderIdent j) [MVarArg (binderIdent t)])))

-- Positive P2: R1 producer inline cascades into R3 case-of-known-value.
posR1 :: MstgModule
posR1 = mkModule "PosR1Cascade" [stepB, eB]
  where
    c = loc "c" 31
    s = loc "s" 32
    a = loc "a" 33
    b = loc "b" 34
    eB =
      topThunk entry
        (MLet False [MstgBind c (MThunk (MCon pairC [numArg 1, numArg 2]))]
          (MCase (MVar (binderIdent c)) s (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))]))

-- Positive P3: enclosing-case collapse still fires on the
-- let-then-case spine.
posR6 :: MstgModule
posR6 = mkModule "PosR6Collapse" [stepB, eB]
  where
    t = loc "t" 41
    s = loc "s" 42
    a = loc "a" 43
    b = loc "b" 44
    eB =
      topThunk entry
        (MLet False [MstgBind t (MThunk (MApp wStep [numArg 1, numArg 2]))]
          (MCase (MVar (binderIdent t)) s (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))]))

-- Positive P4: constructor projection still fires on a manifest cell.
posR5 :: MstgModule
posR5 = mkModule "PosR5Project" [stepB, eB]
  where
    p = loc "p" 51
    s = loc "s" 52
    a = loc "a" 53
    b = loc "b" 54
    eB =
      topThunk entry
        (MLet False [MstgBind p (MConRhs "current" pairC [numArg 1, numArg 2] Nothing)]
          (MCase (MVar (binderIdent p)) s (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))]))

-- Negative N2: R1 refuses when the scrutinee use sits under a closure
-- that captures the binder.
negR1 :: MstgModule
negR1 = mkModule "NegR1UnderClosure" [stepB, eB]
  where
    p = loc "p" 61
    f = loc "f" 62
    q = loc "q" 63
    s = loc "s" 64
    a = loc "a" 65
    b = loc "b" 66
    eB =
      topThunk entry
        (MLet False [MstgBind p (MThunk (MCon pairC [numArg 1, numArg 2]))]
          (MLet False
            [MstgBind f (MClosure "reentrant" "current" [binderIdent p] [q]
              (MCase (MVar (binderIdent p)) s (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))]) Nothing Nothing)]
            (MApp (binderIdent f) [numArg 0])))

-- Negative N3: R5 refuses when the scrutiny sits under a closure that
-- captures the cell binder.
negR5 :: MstgModule
negR5 = mkModule "NegR5UnderClosure" [stepB, eB]
  where
    p = loc "p" 71
    f = loc "f" 72
    q = loc "q" 73
    s = loc "s" 74
    a = loc "a" 75
    b = loc "b" 76
    eB =
      topThunk entry
        (MLet False [MstgBind p (MConRhs "current" pairC [numArg 1, numArg 2] Nothing)]
          (MLet False
            [MstgBind f (MClosure "reentrant" "current" [binderIdent p] [q]
              (MCase (MVar (binderIdent p)) s (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))]) Nothing Nothing)]
            (MApp (binderIdent f) [numArg 0])))

-- Negative N4: R2 refuses when a nested closure outside the consuming
-- branch captures the sunk binder. The capture here is behind a
-- same-identity shadow (the inner @t@ rebinds the sunk @t@), so the
-- occurrence count stays single-use; only the capture-list gate sees
-- the strand.
negR2 :: MstgModule
negR2 = mkModule "NegR2OutsideCapture" [stepB, eB]
  where
    o = loc "o" 81
    t = loc "t" 82
    s = loc "s" 83
    a = loc "a" 84
    b = loc "b" 85
    d = loc "d" 86
    h = loc "h" 87
    q = loc "q" 88
    inner = loc "t" 82
    eB =
      topThunk entry
        (MLet False [MstgBind o (MThunk (MApp wStep [numArg 1, numArg 2]))]
          (MLet False [MstgBind t (litThunk 7)]
            (MCase (MVar (binderIdent o)) s (MAlgAlt pairT)
              [ MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent t))
              , MstgAlt MDefaultAlt [d]
                  (MLet False
                    [MstgBind h (MClosure "reentrant" "current" [binderIdent t] [q]
                      (MLet False [MstgBind inner (litThunk 2)] (MVar (binderIdent inner))) Nothing Nothing)]
                    (MApp (binderIdent h) [numArg 0]))
              ])))

-- Malformed M1: data-alt binder arity disagrees with the constructor;
-- the pipeline input lint must refuse it.
corruptArity :: MstgModule
corruptArity = mkModule "CorruptArity" [eB]
  where
    s = loc "s" 91
    a = loc "a" 92
    eB =
      topThunk entry
        (MCase (MCon pairC [numArg 1, numArg 2]) s (MAlgAlt pairT)
          [MstgAlt (MDataAlt pairC) [a] (MVar (binderIdent a))])

-- | Count of 'MLetNoEscape' nodes (join groups) in a module.
countLne :: MstgModule -> Int
countLne mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr rhs | MstgAlt _ _ rhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest _ = 0
    here e = case e of
      MLetNoEscape _ _ _ -> 1
      _ -> 0

-- | Count of 'MLet' nodes (thunk allocations) in a module.
countMLet :: MstgModule -> Int
countMLet mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + sum [countExpr rhs | MstgAlt _ _ rhs <- alts]
        rest (MLet _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MLetNoEscape _ binds body) =
          sum [countRhs rhs | MstgBind _ rhs <- binds] + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest _ = 0
    here e = case e of
      MLet _ _ _ -> 1
      _ -> 0

evalOutcome :: MstgModule -> String
evalOutcome mm = show (evalModuleNF mm entry [])

main :: IO ()
main = do
  let fusedReg = strictFusion regJoin
      pipeReg = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] regJoin
      fusedP1 = strictFusion posJoin
      fusedP2 = strictFusion posR1
      fusedP3 = strictFusion posR6
      fusedP4 = strictFusion posR5
      negatives = [negR1, negR5, negR2]
      fusedNegs = map strictFusion negatives
      positives = [posJoin, posR1, posR6, posR5]
      fusedPos = [fusedP1, fusedP2, fusedP3, fusedP4]
      positivesLintOk =
        all (null . lintErrors) positives && all (null . lintErrors) fusedPos
      negativesLintOk =
        all (null . lintErrors) negatives && all (null . lintErrors) fusedNegs
      regOk =
        null (lintErrors regJoin)
          && null (lintErrors fusedReg)
          && fusedReg == regJoin
          && evalOutcome fusedReg == evalOutcome regJoin
      pipeRegOk = case pipeReg of
        Left _ -> False
        Right piped -> null (lintErrors piped) && evalOutcome piped == evalOutcome regJoin
      posJoinOk =
        countLne posJoin == 1
          && countLne fusedP1 == 0
          && fusedP1 /= posJoin
          && evalOutcome fusedP1 == evalOutcome posJoin
      posR1Ok =
        countMLet posR1 == 1
          && countMLet fusedP2 == 0
          && fusedP2 /= posR1
          && evalOutcome fusedP2 == evalOutcome posR1
      posR6Ok =
        countMLet posR6 == 1
          && countMLet fusedP3 == 0
          && fusedP3 /= posR6
          && evalOutcome fusedP3 == evalOutcome posR6
      posR5Ok =
        countMLet posR5 == 1
          && countMLet fusedP4 == 1
          && fusedP4 /= posR5
          && evalOutcome fusedP4 == evalOutcome posR5
      refusedOk = all (uncurry (==)) (zip negatives fusedNegs)
      corruptOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] corruptArity
      corruptRefused = case corruptOut of
        Left _ -> True
        Right _ -> False
      allOk =
        positivesLintOk
          && negativesLintOk
          && regOk
          && pipeRegOk
          && posJoinOk
          && posR1Ok
          && posR6Ok
          && posR5Ok
          && refusedOk
          && corruptRefused
  putStrLn ("fvcheck: regJoin refused=" ++ show (fusedReg == regJoin)
    ++ " eval=" ++ evalOutcome fusedReg)
  putStrLn ("fvcheck: pipeline reg=" ++ case pipeReg of
    Left errs -> "LEFT " ++ take 160 (concatMap show errs)
    Right _ -> "RIGHT lint-clean")
  putStrLn ("fvcheck: posJoin lne " ++ show (countLne posJoin) ++ "->" ++ show (countLne fusedP1)
    ++ " eval=" ++ evalOutcome fusedP1)
  putStrLn ("fvcheck: posR1 mlet " ++ show (countMLet posR1) ++ "->" ++ show (countMLet fusedP2)
    ++ " eval=" ++ evalOutcome fusedP2)
  putStrLn ("fvcheck: posR6 mlet " ++ show (countMLet posR6) ++ "->" ++ show (countMLet fusedP3)
    ++ " eval=" ++ evalOutcome fusedP3)
  putStrLn ("fvcheck: posR5 mlet " ++ show (countMLet posR5) ++ "->" ++ show (countMLet fusedP4)
    ++ " eval=" ++ evalOutcome fusedP4)
  putStrLn ("fvcheck: negatives refused=" ++ show (length [() | (n, f) <- zip negatives fusedNegs, n == f])
    ++ "/" ++ show (length negatives))
  putStrLn ("fvcheck: positives lint=" ++ show positivesLintOk ++ " negatives lint=" ++ show negativesLintOk)
  putStrLn ("fvcheck: corrupt pipeline=" ++ (if corruptRefused then "refused" else "ACCEPTED"))
  if allOk
    then do
      putStrLn "fvcheck: PASS"
      exitSuccess
    else do
      hPutStrLn stderr "fvcheck: FAIL"
      exitFailure
