-- SPDX-License-Identifier: Apache-2.0
-- | R5 strict constructor projection probe: single-site known-tag
-- positives with dispatch-count evidence plus fail-closed negatives.
--
-- The probe builds small closed MSTG modules mirroring the single-use
-- manifest-cell scrutiny GHC emits for strict pair/tree projections (a
-- local constructor cell consumed once by a @case@ at its known tag,
-- as in the @SpecConstr@-specialized strict argument paths of folds
-- over pairs). It asserts that 'strictConProjectionElim' projects the
-- surviving fields into direct bindings and drops dead fields (R5 site
-- count @1 -> 0@ with the 'MCase' gone and only live 'MLet's left),
-- that 'strictFusion' agrees with the standalone sweep on positives,
-- that lint cleanliness holds before and after every step, that 'MstgEval'
-- weak-head-normal and normal forms are identical, and that every
-- refusal shape (multi-use, non-matching or multi-head scrutiny, live
-- case binder, function-position field, capture hazard, tick-carrying
-- cell, join-point group) is returned unchanged by the standalone
-- sweep while 'strictFusion' stays lint-clean and evaluator-identical
-- on the same inputs.
--
-- Note [B3 Mstg Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Probe-local tallies are O(N log N) single-pass: 'countMCase'
--  accumulates with the total strict tail-recursive 'foldStrict'
--  (replacing @sum (map ...)@ traversals). All tallies and refusals
--  are byte-identical to the naive scans. See Note [B3 Mstg Probe Perf].
--
-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  Every accumulation in this module is an explicit total, strict,
--  tail-recursive loop, never a partial 'foldl': 'foldStrict' threads
--  a bang-pattern accumulator over a pattern-matched list, giving
--  results identical to the old 'Data.List.foldl'' on every input.
module Main (main) where

import MstgAst
import MstgEval (evalModule, evalModuleNF)
import MstgLint (lintErrors)
import MstgOptGeneral (countStrictConProjSites, strictConProjectionElim, strictFusion)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

-- | Total strict left fold with a strict accumulator. See
-- Note [INV-QUAL-004 Total strict folds].
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

-- Shared vocabulary (mirrors the metamorphic checker tables).
g :: String -> MstgIdent
g name = MstgIdent (Just "r5") (Just "R5") "v" name Nothing Nothing

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

pairC :: MstgIdent
pairC = MstgIdent (Just "r5") (Just "R5") "d" "Pair" Nothing Nothing

nilC :: MstgIdent
nilC = MstgIdent (Just "r5") (Just "R5") "d" "Nil" Nothing Nothing

consC :: MstgIdent
consC = MstgIdent (Just "r5") (Just "R5") "d" "Cons" Nothing Nothing

pairT :: MstgIdent
pairT = MstgIdent (Just "r5") (Just "R5") "t" "PairT" Nothing Nothing

listT :: MstgIdent
listT = MstgIdent (Just "r5") (Just "R5") "t" "ListT" Nothing Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon nilC listT 1 0 (FieldReps [])
  , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon pairT [(pairC, 1)]
  , MstgTyCon listT [(nilC, 1), (consC, 2)]
  ]

entry :: MstgIdent
entry = g "wEntry"

numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (NumberLit rep (show n))

loc :: String -> Integer -> MstgBinder
loc base ord = MstgBinder (localIdent base ord) [liftedR] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "r5" name "jvm25" "3.0" [] [] dataCons tyCons [] [MBindGroup False [b] | b <- binds]

topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

-- | Count of 'MCase' nodes (dispatch sites) in a module.
-- Strict single-pass accumulation. See Note [B3 Mstg Probe Perf].
countMCase :: MstgModule -> Int
countMCase mm = foldStrict addItem 0 (mstgItems mm)
  where
    addItem acc item = acc + countItem item
    countItem (MBindGroup _ binds) = foldStrict addBind 0 binds
    countItem (MStringItem _ _) = 0
    addBind acc (MstgBind _ rhs) = acc + countRhs rhs
    countRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countExpr body
      MThunk body -> countExpr body
      MSingleEntry body -> countExpr body
      MSelector _ _ _ -> 0
      MConRhs _ _ _ _ -> 0
    countExpr e = here e + rest e
      where
        rest (MCase scrut _ _ alts) =
          countExpr scrut + foldStrict addAlt 0 alts
        rest (MLet _ binds body) =
          foldStrict addBindRhs 0 binds + countExpr body
        rest (MLetNoEscape _ binds body) =
          foldStrict addBindRhs 0 binds + countExpr body
        rest (MTick _ body) = countExpr body
        rest (MSpeculativeEval _ fast fallback) = countExpr fast + countExpr fallback
        rest (MTmcLoop _ _ nil _ _ _) = countExpr nil
        rest (MSimdCountedLoop _ _ _ body) = countExpr body
        rest (MChargeBytes _ body) = countExpr body
        -- INV-QUAL-004: every leaf 'MstgExpr' constructor is named, so
        -- a new variant fails the build (-Wincomplete-uni-patterns)
        -- instead of silently scoring 0 here.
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
        addAlt acc (MstgAlt _ _ rhs) = acc + countExpr rhs
        addBindRhs acc (MstgBind _ rhs2) = acc + countRhs rhs2
    -- INV-QUAL-004: every 'MstgExpr' constructor is named, so a new
    -- variant fails the build (-Wincomplete-uni-patterns) instead of
    -- silently scoring 0 here.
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

-- Positive P1: pair projection with a dead second field and a dead
-- default. The projection binds only the live field; the cell and the
-- dispatch vanish.
pairDeadField :: MstgModule
pairDeadField = mkModule "PairDeadField" [eB]
  where
    p = loc "p" 11
    s = loc "s" 12
    x = loc "x" 13
    y = loc "y" 14
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent x), numArg "int" 10] [intR] Nothing
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [ MstgAlt (MDataAlt pairC) [x, y] leaf
            , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
            ]
        )
    eB = topThunk entry [intR] body

-- Positive P2: pair projection with both fields live and no default.
-- The projection nests two single-binding lets; the cell and the
-- dispatch vanish.
pairBothLive :: MstgModule
pairBothLive = mkModule "PairBothLive" [eB]
  where
    p = loc "p" 21
    s = loc "s" 22
    x = loc "x" 23
    y = loc "y" 24
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent x), MVarArg (binderIdent y)] [intR] Nothing
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 3, numArg "int" 4] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [x, y] leaf]
        )
    eB = topThunk entry [intR] body

-- Positive P3: nested projection chain. The inner cell forwards both
-- outer fields as variable arguments, so the inner projection
-- exercises the variable-field path while the outer projection binds
-- both of its surviving fields.
nestedChain :: MstgModule
nestedChain = mkModule "NestedChain" [eB]
  where
    p = loc "p" 31
    s1 = loc "s" 32
    x = loc "x" 33
    y = loc "y" 34
    q = loc "q" 35
    s2 = loc "s" 36
    u = loc "u" 37
    v = loc "v" 38
    innerLeaf =
      MOp (MPrimOp "+#") [MVarArg (binderIdent u), MVarArg (binderIdent v)] [intR] Nothing
    inner =
      MLet
        False
        [MstgBind q (MConRhs "reentrant" pairC [MVarArg (binderIdent x), MVarArg (binderIdent y)] Nothing)]
        ( MCase
            (MVar (binderIdent q))
            s2
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [u, v] innerLeaf]
        )
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s1
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [x, y] inner]
        )
    eB = topThunk entry [intR] body

-- Negative N1: the cell is used twice (nested thunk scrutiny plus the
-- outer scrutiny), so the single-use count refuses. The inner thunk
-- binding is dead but lint-clean (dead lets are peephole territory).
negMultiUse :: MstgModule
negMultiUse = mkModule "NegMultiUse" [eB]
  where
    p = loc "p" 41
    s1 = loc "s" 42
    x1 = loc "x" 43
    y1 = loc "y" 44
    t = loc "t" 45
    s2 = loc "s" 46
    x2 = loc "x" 47
    y2 = loc "y" 48
    leaf1 = MOp (MPrimOp "+#") [MVarArg (binderIdent x1), numArg "int" 1] [intR] Nothing
    leaf2 = MOp (MPrimOp "+#") [MVarArg (binderIdent x2), numArg "int" 2] [intR] Nothing
    inner =
      MCase
        (MVar (binderIdent p))
        s1
        (MAlgAlt pairT)
        [ MstgAlt (MDataAlt pairC) [x1, y1] leaf1
        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
        ]
    outer =
      MCase
        (MVar (binderIdent p))
        s2
        (MAlgAlt pairT)
        [ MstgAlt (MDataAlt pairC) [x2, y2] leaf2
        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
        ]
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        (MLet False [MstgBind t (MThunk inner)] outer)
    eB = topThunk entry [intR] body

-- Negative N2a: the single head does not match the cell constructor.
negWrongHead :: MstgModule
negWrongHead = mkModule "NegWrongHead" [eB]
  where
    p = loc "p" 51
    s = loc "s" 52
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" consC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] (MLit (NumberLit "int" "0"))
            , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
            ]
        )
    eB = topThunk entry [intR] body

-- Negative N2b: two data heads scrutinize the cell (multi-head case).
negTwoHeads :: MstgModule
negTwoHeads = mkModule "NegTwoHeads" [eB]
  where
    p = loc "p" 61
    s = loc "s" 62
    x = loc "x" 63
    xs = loc "xs" 64
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent x), numArg "int" 1] [intR] Nothing
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" consC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt listT)
            [ MstgAlt (MDataAlt consC) [x, xs] leaf
            , MstgAlt (MDataAlt nilC) [] (MLit (NumberLit "int" "0"))
            ]
        )
    eB = topThunk entry [intR] body

-- Negative N3: the case binder is live in the taken branch.
negLiveBinder :: MstgModule
negLiveBinder = mkModule "NegLiveBinder" [eB]
  where
    p = loc "p" 71
    s = loc "s" 72
    x = loc "x" 73
    y = loc "y" 74
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [x, y] (MVar (binderIdent s))]
        )
    eB = topThunk entry [liftedR] body

-- Negative N4: a branch binder occurs in function position in the
-- taken branch (applying it would change a value-application
-- evaluator refusal into a thunk-application refusal).
negFunPosition :: MstgModule
negFunPosition = mkModule "NegFunPosition" [eB]
  where
    p = loc "p" 81
    s = loc "s" 82
    f = loc "f" 83
    y = loc "y" 84
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [f, y] (MApp (binderIdent f) [numArg "int" 1])]
        )
    eB = topThunk entry [intR] body

-- Negative N5: the cell field variable is rebound by the branch
-- binder itself (same identity), so moving the field reference inward
-- would capture it.
negCapture :: MstgModule
negCapture = mkModule "NegCapture" [eB]
  where
    q = MstgBinder (localIdent "q" 91) [liftedR] Nothing
    p = loc "p" 92
    s = loc "s" 93
    y = loc "y" 94
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent q), numArg "int" 1] [intR] Nothing
    inner =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [MVarArg (binderIdent q), numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [MstgAlt (MDataAlt pairC) [q, y] leaf]
        )
    body = MLet False [MstgBind q (MThunk (MLit (NumberLit "int" "7")))] inner
    eB = topThunk entry [intR] body

-- Negative N6: the cell carries profiling ticks, so eliminating it
-- would shift attribution.
negTickedCell :: MstgModule
negTickedCell = mkModule "NegTickedCell" [eB]
  where
    p = loc "p" 101
    s = loc "s" 102
    x = loc "x" 103
    y = loc "y" 104
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent x), numArg "int" 10] [intR] Nothing
    body =
      MLet
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] (Just ["prof"]))]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [ MstgAlt (MDataAlt pairC) [x, y] leaf
            , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
            ]
        )
    eB = topThunk entry [intR] body

-- Negative N7: the cell lives in a join-point group, which the
-- projection never touches.
negJoinPoint :: MstgModule
negJoinPoint = mkModule "NegJoinPoint" [eB]
  where
    p = loc "p" 111
    s = loc "s" 112
    x = loc "x" 113
    y = loc "y" 114
    leaf = MOp (MPrimOp "+#") [MVarArg (binderIdent x), numArg "int" 10] [intR] Nothing
    body =
      MLetNoEscape
        False
        [MstgBind p (MConRhs "reentrant" pairC [numArg "int" 1, numArg "int" 2] Nothing)]
        ( MCase
            (MVar (binderIdent p))
            s
            (MAlgAlt pairT)
            [ MstgAlt (MDataAlt pairC) [x, y] leaf
            , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
            ]
        )
    eB = topThunk entry [intR] body

evalOutcome :: MstgModule -> String
evalOutcome mm = show (evalModule mm entry [])

evalOutcomeNF :: MstgModule -> String
evalOutcomeNF mm = show (evalModuleNF mm entry [])

usageText :: String
usageText = "usage: mstg-r5-probe-check [--help]"

main :: IO ()
main = do
  args <- getArgs
  case args of
    (_ : _) | args /= ["--help"] -> do
      hPutStrLn stderr ("r5probe: unknown arguments (see --help): " ++ unwords (take 4 args))
      exitFailure
    ["--help"] -> putStrLn usageText
    _ -> runProbe

runProbe :: IO ()
runProbe = do
  let positives =
        [ ("P1", pairDeadField, 1, "Right (VInt 11)")
        , ("P2", pairBothLive, 1, "Right (VInt 7)")
        , ("P3", nestedChain, 2, "Right (VInt 3)")
        ]
      negatives =
        [ negMultiUse
        , negWrongHead
        , negTwoHeads
        , negLiveBinder
        , negFunPosition
        , negCapture
        , negTickedCell
        , negJoinPoint
        ]
      checkPositive (tag, m, sites, want) =
        let proj = strictConProjectionElim m
            fused = strictFusion m
            proj2 = strictConProjectionElim proj
         in ["FAIL " ++ tag ++ ": sites before=" ++ show (countStrictConProjSites m) | countStrictConProjSites m /= sites]
              ++ ["FAIL " ++ tag ++ ": site not eliminated" | countStrictConProjSites proj /= 0]
              ++ ["FAIL " ++ tag ++ ": dispatch remains" | countMCase proj /= countMCase m - sites]
              ++ ["FAIL " ++ tag ++ ": fusion disagrees" | fused /= proj]
              ++ ["FAIL " ++ tag ++ ": not converged" | proj2 /= proj]
              ++ ["FAIL " ++ tag ++ ": lint" | not (null (lintErrors m) && null (lintErrors proj) && null (lintErrors fused))]
              ++ ["FAIL " ++ tag ++ ": eval" | evalOutcome m /= want || evalOutcome proj /= want || evalOutcome fused /= want]
              ++ ["FAIL " ++ tag ++ ": eval-nf" | evalOutcomeNF m /= evalOutcomeNF proj || evalOutcomeNF m /= evalOutcomeNF fused]
      posFails = concatMap checkPositive positives
      negRefused = length [n | n <- negatives, strictConProjectionElim n == n]
      negFails =
        ["FAIL negatives: inputs lint" | not (all (null . lintErrors) negatives)]
          ++ ["FAIL negatives: refused=" ++ show negRefused ++ "/8" | negRefused /= 8]
          ++ concatMap checkFusedNeg (zip [1 :: Int ..] negatives)
      checkFusedNeg (k, n) =
        let fused = strictFusion n
         in ["FAIL N" ++ show k ++ ": fused lint" | not (null (lintErrors fused))]
              ++ ["FAIL N" ++ show k ++ ": fused eval-nf" | evalOutcomeNF fused /= evalOutcomeNF n]
      failures = posFails ++ negFails
  mapM_ putStrLn [("r5probe: " ++ tag ++ " sites=" ++ show (countStrictConProjSites m) ++ " mcase=" ++ show (countMCase m)) | (tag, m, _, _) <- positives]
  putStrLn ("r5probe: negatives refused=" ++ show negRefused ++ "/8")
  case failures of
    [] -> do
      putStrLn "r5probe: PASS"
      exitSuccess
    _ -> do
      mapM_ putStrLn (take 20 failures)
      putStrLn ("r5probe: FAIL (" ++ show (length failures) ++ " failures)")
      exitFailure
