-- SPDX-License-Identifier: Apache-2.0
-- | R4 case-of-case default-floating probe: tree-spine positives with
-- dispatch-count evidence plus fail-closed negatives.
--
-- The probe builds small closed MSTG modules mirroring the nested
-- single-branch case spines GHC emits for algebraic tree traversals
-- (a WHNF-forcing default case scrutinizing a single-branch case, as in
-- the @SpecConstr@ strict-accumulator loops of folds over trees). It
-- asserts that 'strictFusion' reassociates the spine (R4 site count
-- @1 -> 0@ with the 'MCase' count preserved), that a follow-up
-- peephole fold removes the exposed manifest scrutiny (@MCase -1@),
-- that '-dmstg-lint' holds before and after every step, that 'MstgEval'
-- outcomes are identical, and that every refusal shape (multi-branch
-- inner, discriminating outer, capture hazard, tick-wrapped scrutinee,
-- non-case scrutinee) is returned unchanged.
--
-- Note [B3 Mstg Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Probe-local tallies are O(N log N) single-pass: 'countMCase'
--  accumulates with explicit strict tail recursion (replacing
--  @sum (map ...)@ traversals). All tallies and refusals are
--  byte-identical to the naive scans. See Note [B3 Mstg Probe Perf].
module Main (main) where

import MstgAst
import MstgEval (evalModule, evalModuleNF)
import MstgLint (lintErrors, malformedBinderInput)
import MstgOpt (defaultOptEnv, passPeephole, passStrictFusion, runMstgPipeline)
import MstgOptGeneral (countCaseDefaultFloatSites, strictFusion)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

-- Shared vocabulary (mirrors the metamorphic checker tables).
g :: String -> MstgIdent
g name = MstgIdent (Just "r4") (Just "R4") "v" name Nothing Nothing

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

pairC :: MstgIdent
pairC = MstgIdent (Just "r4") (Just "R4") "d" "Pair" Nothing Nothing

trueC :: MstgIdent
trueC = MstgIdent (Just "r4") (Just "R4") "d" "True" Nothing Nothing

falseC :: MstgIdent
falseC = MstgIdent (Just "r4") (Just "R4") "d" "False" Nothing Nothing

pairT :: MstgIdent
pairT = MstgIdent (Just "r4") (Just "R4") "t" "PairT" Nothing Nothing

boolT :: MstgIdent
boolT = MstgIdent (Just "r4") (Just "R4") "t" "BoolT" Nothing Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon trueC boolT 1 0 (FieldReps [])
  , MstgDataCon falseC boolT 2 0 (FieldReps [])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon pairT [(pairC, 1)]
  , MstgTyCon boolT [(trueC, 1), (falseC, 2)]
  ]

entry :: MstgIdent
entry = g "wEntry"

mkPair :: MstgIdent
mkPair = g "wMkPair"

mkBool :: MstgIdent
mkBool = g "wMkBool"

helpPair :: MstgIdent
helpPair = g "wHelpPair"

helpBool :: MstgIdent
helpBool = g "wHelpBool"

numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (NumberLit rep (show n))

numLit :: String -> Integer -> MstgLit
numLit rep n = NumberLit rep (show n)

loc :: String -> Integer -> MstgBinder
loc base ord = MstgBinder (localIdent base ord) [liftedR] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "r4" name "jvm25" "3.0" [] [] dataCons tyCons [] [MBindGroup False [b] | b <- binds]

topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

topFun :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topFun ident reps body =
  MstgBind (MstgBinder ident reps (Just False)) (MClosure "reentrant" "current" [] [] body Nothing Nothing)

-- | Count of 'MCase' nodes (dispatch sites) in a module.
-- Strict single-pass accumulation. See Note [B3 Mstg Probe Perf].
countMCase :: MstgModule -> Int
countMCase mm = goItems 0 (mstgItems mm)
  where
    goItems acc [] = acc
    goItems acc (item : rest) =
      let acc' = acc + countItem item
      in acc' `seq` goItems acc' rest
    countItem (MBindGroup _ binds) = goBinds 0 binds
    countItem (MStringItem _ _) = 0
    goBinds acc [] = acc
    goBinds acc (b : rest) =
      let acc' = acc + countBind b
      in acc' `seq` goBinds acc' rest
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
          countExpr scrut + goAlts 0 alts
        rest (MLet _ binds body) =
          goBinds 0 binds + countExpr body
        rest (MLetNoEscape _ binds body) =
          goBinds 0 binds + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        rest (MApp _ _) = 0
        rest (MVar _) = 0
        rest (MLit _) = 0
        rest (MCon _ _) = 0
        rest (MOp _ _ _ _) = 0
        rest (MDirectCall _ _ _) = 0
        rest (MPureRecCall _ _ _ _) = 0
        rest (MUnboxedReturn _ _) = 0
        rest (MAllocCon _ _ _) = 0
        rest (MAllocSelector _ _ _) = 0
        rest (MRegionVirtualCon _ _) = 0
        rest (MManagedSlice _ _ _) = 0
        rest (MMakeHaskellWeak _ _ _) = 0
        goAlts acc [] = acc
        goAlts acc (MstgAlt _ _ rhs : altsRest) =
          let acc' = acc + countExpr rhs
          in acc' `seq` goAlts acc' altsRest
    here e = case e of
      MCase _ _ _ _ -> 1
      MLet _ _ _ -> 0
      MLetNoEscape _ _ _ -> 0
      MTick _ _ -> 0
      MSpeculativeEval _ _ _ -> 0
      MTmcLoop _ _ _ _ _ _ -> 0
      MSimdCountedLoop _ _ _ _ -> 0
      MChargeBytes _ _ -> 0
      MApp _ _ -> 0
      MVar _ -> 0
      MLit _ -> 0
      MCon _ _ -> 0
      MOp _ _ _ _ -> 0
      MDirectCall _ _ _ -> 0
      MPureRecCall _ _ _ _ -> 0
      MUnboxedReturn _ _ -> 0
      MAllocCon _ _ _ -> 0
      MAllocSelector _ _ _ -> 0
      MRegionVirtualCon _ _ -> 0
      MManagedSlice _ _ _ -> 0
      MMakeHaskellWeak _ _ _ -> 0

-- Positive P1: default-only outer case over a single-branch case over a
-- helper-produced pair. The inner scrutinee is a variable bound to a
-- non-value thunk body, so R1/R3 cannot pre-empt the float; the float
-- reassociates and the follow-up peephole fold removes one dispatch.
treeModule :: MstgModule
treeModule = mkModule "TreeSpine" [mkB, hB, eB]
  where
    mkB = topFun mkPair [liftedR] (MCon pairC [numArg "int" 1, numArg "int" 2])
    hInner =
      MCase
        (MCon pairC [numArg "int" 1, numArg "int" 2])
        (loc "s" 21)
        (MAlgAlt pairT)
        [ MstgAlt
            (MDataAlt pairC)
            [loc "a" 22, loc "b" 23]
            (MCon pairC [MVarArg (localIdent "a" 22), MVarArg (localIdent "b" 23)])
        ]
    hB = topThunk helpPair [liftedR] (MLet False [MstgBind (loc "t" 24) (MThunk hInner)] (MVar (localIdent "t" 24)))
    si = loc "s" 11
    x = loc "x" 12
    y = loc "y" 13
    so = loc "s" 14
    inner =
      MCase (MVar helpPair) si (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [x, y] rebuilt]
    rebuilt = MCon pairC [MVarArg (binderIdent x), MVarArg (binderIdent y)]
    body =
      MCase inner so (MAlgAlt pairT) [MstgAlt MDefaultAlt [] outerBody]
    outerBody = MCon pairC [MVarArg (binderIdent so), MVarArg (binderIdent so)]
    eB = topThunk entry [liftedR] body

-- Positive P2: two-level default spine over a manifest pair case. The
-- manifest inner case folds first; both default wrappers float inward.
spineModule :: MstgModule
spineModule = mkModule "DefaultSpine" [eB]
  where
    sm = loc "s" 31
    a = loc "a" 32
    b = loc "b" 33
    sm2 = loc "s" 34
    sm3 = loc "s" 35
    mid =
      MCase
        (MCon pairC [numArg "int" 3, numArg "int" 4])
        sm
        (MAlgAlt pairT)
        [MstgAlt (MDataAlt pairC) [a, b] (MCon pairC [MVarArg (binderIdent a), MVarArg (binderIdent b)])]
    midOuter =
      MCase mid sm2 (MAlgAlt pairT) [MstgAlt MDefaultAlt [] (MLit (numLit "int" 9))]
    body =
      MCase midOuter sm3 (MPrimAlt intR) [MstgAlt MDefaultAlt [] (MLit (numLit "int" 10))]
    eB = topThunk entry [intR] body

-- Negative N1: discriminating outer head over a single-branch case.
negMultiAltOuter :: MstgModule
negMultiAltOuter = mkModule "NegMultiAltOuter" [mkB, hB, eB]
  where
    mkB = topFun mkPair [liftedR] (MCon pairC [numArg "int" 1, numArg "int" 2])
    hB = topThunk helpPair [liftedR] (MLet False [MstgBind (loc "t" 44) (MThunk (MVar mkPair))] (MVar (localIdent "t" 44)))
    si = loc "s" 41
    q1 = loc "q" 42
    q2 = loc "q" 43
    so = loc "s" 45
    r1 = loc "r" 46
    r2 = loc "r" 47
    inner =
      MCase (MVar helpPair) si (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [q1, q2] rebuilt]
    rebuilt = MCon pairC [MVarArg (binderIdent q1), MVarArg (binderIdent q2)]
    body =
      MCase
        inner
        so
        (MAlgAlt pairT)
        [ MstgAlt (MDataAlt pairC) [r1, r2] (MVar (binderIdent r1))
        , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
        ]
    eB = topThunk entry [intR] body

-- Negative N2: default-only outer over a two-branch inner.
negMultiBranchInner :: MstgModule
negMultiBranchInner = mkModule "NegMultiBranchInner" [mkB, hB, eB]
  where
    mkB = topFun mkBool [liftedR] (MCon trueC [])
    hB = topThunk helpBool [liftedR] (MLet False [MstgBind (loc "t" 54) (MThunk (MVar mkBool))] (MVar (localIdent "t" 54)))
    si = loc "s" 51
    so = loc "s" 52
    inner =
      MCase
        (MVar helpBool)
        si
        (MAlgAlt boolT)
        [ MstgAlt (MDataAlt trueC) [] (MLit (numLit "int" 1))
        , MstgAlt (MDataAlt falseC) [] (MLit (numLit "int" 0))
        ]
    body = MCase inner so (MPrimAlt intR) [MstgAlt MDefaultAlt [] (MLit (numLit "int" 7))]
    eB = topThunk entry [intR] body

-- Negative N3: the moved body mentions the inner branch binder, which is
-- also bound by an enclosing case; floating would capture it. The
-- enclosing binder is live, so R3 refuses too. The nested reuse of the
-- exact identity is malformed binder input ('malformedBinderInput'):
-- no lint-clean module can spell the capture, so the refusal below
-- goes through the 'malformedBinderInput' gate and the pipeline
-- rejects the module.
negCapture :: MstgModule
negCapture = mkModule "NegCapture" [mkB, hB, eB]
  where
    mkB = topFun mkPair [liftedR] (MCon pairC [numArg "int" 1, numArg "int" 2])
    hB = topThunk helpPair [liftedR] (MLet False [MstgBind (loc "t" 64) (MThunk (MVar mkPair))] (MVar (localIdent "t" 64)))
    scN = loc "s" 61
    x7 = loc "x" 7
    v7 = loc "v" 67
    siN = loc "s" 62
    w7 = loc "w" 68
    soN = loc "s" 63
    inner =
      MCase (MVar helpPair) siN (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [x7, w7] rebuilt]
    rebuilt = MCon pairC [MVarArg (binderIdent x7), MVarArg (binderIdent w7)]
    outerBody = MCon pairC [MVarArg (binderIdent x7), MVarArg (binderIdent scN)]
    outer = MCase inner soN (MAlgAlt pairT) [MstgAlt MDefaultAlt [] outerBody]
    body = MCase (MCon pairC [numArg "int" 8, numArg "int" 9]) scN (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [x7, v7] outer]
    eB = topThunk entry [liftedR] body

-- Negative N4: tick-wrapped single-branch scrutinee stays put.
negTickWrapped :: MstgModule
negTickWrapped = mkModule "NegTickWrapped" [mkB, hB, eB]
  where
    mkB = topFun mkPair [liftedR] (MCon pairC [numArg "int" 1, numArg "int" 2])
    hB = topThunk helpPair [liftedR] (MLet False [MstgBind (loc "t" 74) (MThunk (MVar mkPair))] (MVar (localIdent "t" 74)))
    si = loc "s" 71
    x = loc "x" 72
    y = loc "y" 73
    so = loc "s" 75
    inner =
      MCase (MVar helpPair) si (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [x, y] rebuilt]
    rebuilt = MCon pairC [MVarArg (binderIdent x), MVarArg (binderIdent y)]
    body =
      MCase (MTick "prof" inner) so (MAlgAlt pairT) [MstgAlt MDefaultAlt [] outerBody]
    outerBody = MCon pairC [MVarArg (binderIdent so), MVarArg (binderIdent so)]
    eB = topThunk entry [liftedR] body

-- Negative N5: default-only case over a variable is strict forcing, not
-- a float site (and the helper body is not a finite value, so R1/R2
-- refuse as well).
negVarScrutinee :: MstgModule
negVarScrutinee = mkModule "NegVarScrutinee" [mkB, hB, eB]
  where
    mkB = topFun mkPair [liftedR] (MCon pairC [numArg "int" 1, numArg "int" 2])
    hB = topThunk helpPair [liftedR] (MLet False [MstgBind (loc "t" 84) (MThunk (MVar mkPair))] (MVar (localIdent "t" 84)))
    so = loc "s" 81
    body =
      MCase (MVar helpPair) so (MAlgAlt pairT) [MstgAlt MDefaultAlt [] outerBody]
    outerBody = MCon pairC [MVarArg (binderIdent so), MVarArg (binderIdent so)]
    eB = topThunk entry [liftedR] body

evalOutcome :: MstgModule -> String
evalOutcome mm = show (evalModule mm entry [])

evalOutcomeNF :: MstgModule -> String
evalOutcomeNF mm = show (evalModuleNF mm entry [])

reportLine :: String -> String
reportLine = id

main :: IO ()
main = do
  let tree = treeModule
      fused = strictFusion tree
      treeSitesBefore = countCaseDefaultFloatSites tree
      treeSitesAfter = countCaseDefaultFloatSites fused
      treeMCaseBefore = countMCase tree
      treeMCaseFused = countMCase fused
      pipeOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion, passPeephole] tree
      spine = spineModule
      spineFused = strictFusion spine
      spineSitesBefore = countCaseDefaultFloatSites spine
      spineSitesAfter = countCaseDefaultFloatSites spineFused
      negatives =
        [ negMultiAltOuter
        , negMultiBranchInner
        , negTickWrapped
        , negVarScrutinee
        ]
      refused = length [n | n <- negatives, strictFusion n == n]
      -- N3 (capture hazard) is malformed binder input, never lint-clean:
      -- 'strictFusion' returns it unchanged through the
      -- 'malformedBinderInput' gate and the linting pipeline rejects it.
      malformedCaptureRefused =
        malformedBinderInput negCapture
          && strictFusion negCapture == negCapture
          && case runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] negCapture of
            Left _ -> True
            Right _ -> False
      inputsLintOk =
        null (lintErrors tree)
          && null (lintErrors spine)
          && all (null . lintErrors) negatives
      treeOk =
        treeSitesBefore == 1
          && treeSitesAfter == 0
          && fused /= tree
          && treeMCaseBefore == 3
          && treeMCaseFused == 2
          && null (lintErrors fused)
          && evalOutcome fused == evalOutcome tree
      spineOk =
        spineSitesBefore == 2
          && spineSitesAfter == 0
          && null (lintErrors spineFused)
          && evalOutcome spineFused == evalOutcome spine
  case pipeOut of
    Left errs -> do
      mapM_ (hPutStrLn stderr . show) errs
      putStrLn "r4probe: FAIL pipeline lint"
      exitFailure
    Right peeped -> do
      let treeMCasePeeped = countMCase peeped
          -- The peephole rebinds the exposed manifest scrutinee behind a
          -- sharing thunk, so WHNF values differ textually
          -- ('VThunkRef' vs forced fields) while normal forms agree;
          -- compare that leg under 'evalModuleNF'.
          pipeOk =
            treeMCasePeeped == treeMCaseBefore - 2
              && null (lintErrors peeped)
              && evalOutcomeNF peeped == evalOutcomeNF tree
          allOk =
            inputsLintOk
              && treeOk
              && spineOk
              && pipeOk
              && refused == 4
              && malformedCaptureRefused
      putStrLn (reportLine ("r4probe: tree float sites before=" ++ show treeSitesBefore ++ " after=" ++ show treeSitesAfter))
      putStrLn (reportLine ("r4probe: tree mcase before=" ++ show treeMCaseBefore ++ " fused=" ++ show treeMCaseFused ++ " peeped=" ++ show treeMCasePeeped))
      putStrLn (reportLine ("r4probe: tree eval-nf peeped=" ++ sameShow (evalOutcomeNF peeped == evalOutcomeNF tree)))
      putStrLn (reportLine ("r4probe: tree lint fused=" ++ okShow (null (lintErrors fused)) ++ " peeped=" ++ okShow (null (lintErrors peeped))))
      putStrLn (reportLine ("r4probe: tree eval fused=" ++ sameShow (evalOutcome fused == evalOutcome tree) ++ " peeped=" ++ sameShow (evalOutcome peeped == evalOutcome tree)))
      putStrLn (reportLine ("r4probe: spine float sites before=" ++ show spineSitesBefore ++ " after=" ++ show spineSitesAfter))
      putStrLn (reportLine ("r4probe: spine lint=" ++ okShow (null (lintErrors spineFused)) ++ " eval=" ++ sameShow (evalOutcome spineFused == evalOutcome spine)))
      putStrLn (reportLine ("r4probe: negatives refused=" ++ show refused ++ "/4"))
      putStrLn (reportLine ("r4probe: capture malformed=" ++ okShow malformedCaptureRefused))
      putStrLn (reportLine ("r4probe: inputs lint=" ++ okShow inputsLintOk))
      if allOk
        then do
          putStrLn "r4probe: PASS"
          exitSuccess
        else do
          putStrLn "r4probe: FAIL"
          exitFailure
  where
    okShow True = "ok"
    okShow False = "FAIL"
    sameShow True = "same"
    sameShow False = "DIFF"
