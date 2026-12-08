-- SPDX-License-Identifier: Apache-2.0
-- | R3 known unboxed-return elimination probe: pair\/triple positives
-- with dispatch-count evidence, an R1-then-R3 thunk-producer cascade,
-- a seeded 8-member literal\/shape family with parity, six
-- fail-closed negatives, and a malformed-IR pipeline refusal.
--
-- The probe builds small closed MSTG modules mirroring the
-- @case (# .. #) of@ spines the worker-tier pass produces when it
-- rewrites manifest unboxed-layout constructors
-- (@MstgOpt.workerTier@: @MCon@ to @MUnboxedReturn@) and the shapes
-- 'strictFusion' R1 substitution exposes when a nullary unboxed
-- producer is consumed once by a strict case scrutinee. Each such
-- site otherwise keeps one case dispatch per evaluation on every
-- backend; the R3 'MUnboxedReturn' leg folds it exactly like the
-- existing 'MCon' leg. It asserts that 'strictFusion' folds every
-- positive site (R3 site count @-> 0@ with the 'MCase' count
-- decremented and the 'MLet' count reduced on the cascade), that
-- '-dmstg-lint' holds before and after every step, that 'MstgEval'
-- outcomes are identical, and that every refusal shape is returned
-- unchanged.
--
-- Note [B3 Mstg Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Probe-local tallies are O(N log N) single-pass: 'countMLet' and
--  'countMCase' accumulate with explicit strict tail recursion
--  (replacing @sum (map ...)@ traversals) and the seed-distinct tally counts distinct
--  outcomes via a strict 'Set' (replacing the quadratic @foldr@\/@elem@
--  nub). All tallies and refusals are byte-identical to the naive
--  scans. See Note [B3 Mstg Probe Perf].
module Main (main) where

import qualified Data.Set as Set
import MstgAst
import MstgEval (evalModuleNF)
import MstgLint (lintErrors, malformedBinderInput)
import MstgOpt (defaultOptEnv, passStrictFusion, runMstgPipeline)
import MstgOptGeneral (countCaseKnownSites, strictFusion)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

-- Shared vocabulary (mirrors the metamorphic checker tables).
g :: String -> MstgIdent
g name = MstgIdent (Just "r7") (Just "R7") "v" name Nothing Nothing

intR :: MstgRep
intR = MstgRep "int"

liftedR :: MstgRep
liftedR = MstgRep "lifted"

tupC2 :: MstgIdent
tupC2 = MstgIdent (Just "r7") (Just "R7") "d" "Tup2" Nothing Nothing

tupT2 :: MstgIdent
tupT2 = MstgIdent (Just "r7") (Just "R7") "t" "Tup2T" Nothing Nothing

tupC3 :: MstgIdent
tupC3 = MstgIdent (Just "r7") (Just "R7") "d" "Tup3" Nothing Nothing

tupT3 :: MstgIdent
tupT3 = MstgIdent (Just "r7") (Just "R7") "t" "Tup3T" Nothing Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon tupC2 tupT2 1 2 (UnboxedLayout "tuple")
  , MstgDataCon tupC3 tupT3 1 3 (UnboxedLayout "triple")
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon tupT2 [(tupC2, 1)]
  , MstgTyCon tupT3 [(tupC3, 1)]
  ]

entry :: MstgIdent
entry = g "wEntry"

numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (NumberLit rep (show n))

loc :: String -> Integer -> MstgBinder
loc base ord = MstgBinder (localIdent base ord) [liftedR] Nothing

iloc :: String -> Integer -> MstgBinder
iloc base ord = MstgBinder (localIdent base ord) [intR] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "r7" name "jvm25" "3.0" [] [] dataCons tyCons [] [MBindGroup False [b] | b <- binds]

topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

deadDefault :: MstgAlt
deadDefault = MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))

-- Positive P1: manifest unboxed pair scrutinized at its known tag.
-- Folds to the field primop; one dispatch disappears.
pairModule :: MstgModule
pairModule = mkModule "PairUnboxed" [eB]
  where
    s = loc "s" 12
    a = iloc "a" 13
    b = iloc "b" 14
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4])
        s
        (MAlgAlt tupT2)
        [ MstgAlt (MDataAlt tupC2) [a, b] (MOp (MPrimOp "+#") [MVarArg (binderIdent a), MVarArg (binderIdent b)] [intR] Nothing)
        , deadDefault
        ]
    eB = topThunk entry [intR] body

-- Positive P2: two-level nested unboxed chain; both levels fold and
-- both dispatches disappear.
chainModule :: MstgModule
chainModule = mkModule "ChainUnboxed" [eB]
  where
    s1 = loc "s1" 21
    s2 = loc "s2" 22
    a = iloc "a" 23
    b = iloc "b" 24
    c = iloc "c" 25
    d = iloc "d" 26
    inner =
      MCase
        (MUnboxedReturn tupC2 [MVarArg (binderIdent a), numArg "int" 10])
        s2
        (MAlgAlt tupT2)
        [ MstgAlt (MDataAlt tupC2) [c, d] (MOp (MPrimOp "+#") [MVarArg (binderIdent c), MVarArg (binderIdent d)] [intR] Nothing)
        , deadDefault
        ]
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 1, numArg "int" 2])
        s1
        (MAlgAlt tupT2)
        [MstgAlt (MDataAlt tupC2) [a, b] inner]
    eB = topThunk entry [intR] body

-- Positive P3: R1-then-R3 cascade. A single-use thunk producing a
-- manifest unboxed pair is consumed once by a strict case
-- scrutinee: R1 substitutes the producer, R3 folds the exposed
-- manifest scrutiny. One thunk plus one dispatch disappear.
cascadeModule :: MstgModule
cascadeModule = mkModule "CascadeUnboxed" [eB]
  where
    t = loc "t" 31
    s = loc "s" 32
    a = iloc "a" 33
    b = iloc "b" 34
    body =
      MLet
        False
        [MstgBind t (MThunk (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4]))]
        (MCase (MVar (binderIdent t)) s (MAlgAlt tupT2) [MstgAlt (MDataAlt tupC2) [a, b] (MOp (MPrimOp "+#") [MVarArg (binderIdent a), MVarArg (binderIdent b)] [intR] Nothing)])
    eB = topThunk entry [intR] body

-- Seeded family P4: pair\/triple shapes, three primops, dead default
-- on even seeds. Seed literals keep all eight outcomes distinct.
seedModule :: Integer -> MstgModule
seedModule seed = mkModule ("Seed" ++ show seed) [eB]
  where
    s = loc "s" 41
    a = iloc "a" 42
    b = iloc "b" 43
    c = iloc "c" 44
    op = case seed `mod` 3 of
      0 -> "+#"
      1 -> "-#"
      _ -> "*#"
    x = numArg "int" (10 * seed + 1)
    y = numArg "int" (10 * seed + 2)
    z = numArg "int" (10 * seed + 3)
    tAB = loc "tAB" 45
    (scrut, con, tycon, binders, rhs)
      | even seed =
          ( MUnboxedReturn tupC2 [x, y]
          , tupC2
          , tupT2
          , [a, b]
          , MOp (MPrimOp op) [MVarArg (binderIdent a), MVarArg (binderIdent b)] [intR] Nothing
          )
      | otherwise =
          ( MUnboxedReturn tupC3 [x, y, z]
          , tupC3
          , tupT3
          , [a, b, c]
          , MLet
              False
              [MstgBind tAB (MThunk (MOp (MPrimOp op) [MVarArg (binderIdent a), MVarArg (binderIdent b)] [intR] Nothing))]
              (MOp (MPrimOp "+#") [MVarArg (binderIdent tAB), MVarArg (binderIdent c)] [intR] Nothing)
          )
    body = MCase scrut s (MAlgAlt tycon) (MstgAlt (MDataAlt con) binders rhs : [deadDefault | even seed])
    eB = topThunk entry [intR] body

-- Negative N1: live case binder. The taken branch mentions the
-- scrutinee binder, so the scrutiny must stay.
negLiveBinder :: MstgModule
negLiveBinder = mkModule "NegLiveBinder" [eB]
  where
    s = loc "s" 51
    a = iloc "a" 52
    b = iloc "b" 53
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4])
        s
        (MAlgAlt tupT2)
        [MstgAlt (MDataAlt tupC2) [a, b] (MVar (binderIdent s))]
    eB = topThunk entry [liftedR] body

-- Negative N2: non-matching data head. The tag differs, so only the
-- dead default could fire; the rule stays out.
negNonMatching :: MstgModule
negNonMatching = mkModule "NegNonMatching" [eB]
  where
    s = loc "s" 61
    a = iloc "a" 62
    b = iloc "b" 63
    c = iloc "c" 64
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4])
        s
        (MAlgAlt tupT2)
        [ MstgAlt (MDataAlt tupC3) [a, b, c] (MLit (NumberLit "int" "1"))
        , deadDefault
        ]
    eB = topThunk entry [intR] body

-- Negative N3: second data head. A second constructor head after the
-- match refuses conservatively, mirroring the 'MCon' leg.
negSecondHead :: MstgModule
negSecondHead = mkModule "NegSecondHead" [eB]
  where
    s = loc "s" 71
    a = iloc "a" 72
    b = iloc "b" 73
    c = iloc "c" 74
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4])
        s
        (MAlgAlt tupT2)
        [ MstgAlt (MDataAlt tupC2) [a, b] (MOp (MPrimOp "+#") [MVarArg (binderIdent a), MVarArg (binderIdent b)] [intR] Nothing)
        , MstgAlt (MDataAlt tupC3) [a, b, c] (MLit (NumberLit "int" "0"))
        ]
    eB = topThunk entry [intR] body

-- Negative N4: binder-count mismatch. One branch binder against two
-- scrutinee fields refuses; unboxed layouts skip the lint arity
-- check, so the input is lint-clean and the pass must preserve it.
negArityMismatch :: MstgModule
negArityMismatch = mkModule "NegArityMismatch" [eB]
  where
    s = loc "s" 81
    a = iloc "a" 82
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 3, numArg "int" 4])
        s
        (MAlgAlt tupT2)
        [MstgAlt (MDataAlt tupC2) [a] (MVar (binderIdent a))]
    eB = topThunk entry [intR] body

-- Negative N5: capture hazard. A scrutinee field variable is rebound
-- inside the taken branch, so substitution would change meanings.
-- The rebinding reuses the closure parameter's exact identity, which
-- 'MstgLint' documents as malformed binder input ('malformedBinderInput'):
-- no lint-clean module can spell the capture, so the refusal below
-- goes through the 'malformedBinderInput' gate and the pipeline
-- rejects the module.
negCapture :: MstgModule
negCapture = mkModule "NegCapture" [capB, eB]
  where
    x = iloc "x" 91
    s = loc "s" 92
    a = iloc "a" 93
    b = iloc "b" 94
    capBody =
      MCase
        (MUnboxedReturn tupC2 [MVarArg (binderIdent x), numArg "int" 5])
        s
        (MAlgAlt tupT2)
        [ MstgAlt
            (MDataAlt tupC2)
            [a, b]
            (MLet False [MstgBind x (MThunk (MLit (NumberLit "int" "6")))] (MOp (MPrimOp "+#") [MVarArg (binderIdent a), MVarArg (binderIdent x)] [intR] Nothing))
        ]
    capB =
      MstgBind
        (MstgBinder (g "wCap") [intR] (Just False))
        (MClosure "reentrant" "current" [] [x] capBody Nothing Nothing)
    eB = topThunk entry [intR] (MLit (NumberLit "int" "0"))

-- Negative N6: literal callee. A branch binder replaced by a literal
-- is applied in function position, so substitution would mint an
-- ill-typed callee.
negLitCallee :: MstgModule
negLitCallee = mkModule "NegLitCallee" [eB]
  where
    s = loc "s" 101
    a = iloc "a" 102
    b = iloc "b" 103
    body =
      MCase
        (MUnboxedReturn tupC2 [numArg "int" 1, numArg "int" 2])
        s
        (MAlgAlt tupT2)
        [MstgAlt (MDataAlt tupC2) [a, b] (MApp (binderIdent a) [MVarArg (binderIdent b)])]
    eB = topThunk entry [liftedR] body

-- Malformed M1: unknown constructor in an unboxed scrutinee; the
-- pipeline input lint must refuse it.
corruptUnknown :: MstgModule
corruptUnknown = mkModule "CorruptUnknown" [eB]
  where
    badC = MstgIdent (Just "r7") (Just "R7") "d" "Nope" Nothing Nothing
    s = loc "s" 111
    a = iloc "a" 112
    body =
      MCase
        (MUnboxedReturn badC [numArg "int" 1])
        s
        (MAlgAlt tupT2)
        [MstgAlt (MDataAlt badC) [a] (MVar (binderIdent a))]
    eB = topThunk entry [intR] body

-- | Count of 'MLet' nodes (thunk allocations) in a module.
-- Strict single-pass accumulation. See Note [B3 Mstg Probe Perf].
countMLet :: MstgModule -> Int
countMLet mm = goItems 0 (mstgItems mm)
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
    -- INV-QUAL-004: every 'MstgExpr' constructor is named, so a new
    -- variant fails the build (-Wincomplete-uni-patterns) instead of
    -- silently scoring 0 here.
    here e = case e of
      MLet _ _ _ -> 1
      MCase _ _ _ _ -> 0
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

-- Normal-form outcomes: compare fully-forced values so field-thunk
-- allocation order cannot leak into the comparison. Unforced bottom
-- payloads are never evaluated here: the negatives stay structural
-- plus lint-only.
evalOutcome :: MstgModule -> String
evalOutcome mm = show (evalModuleNF mm entry [])

main :: IO ()
main = do
  let pair = pairModule
      fusedPair = strictFusion pair
      pairSitesBefore = countCaseKnownSites pair
      pairSitesAfter = countCaseKnownSites fusedPair
      pairMCaseBefore = countMCase pair
      pairMCaseAfter = countMCase fusedPair
      pipeOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] pair
      chain = chainModule
      fusedChain = strictFusion chain
      chainSitesBefore = countCaseKnownSites chain
      chainSitesAfter = countCaseKnownSites fusedChain
      chainMCaseBefore = countMCase chain
      chainMCaseAfter = countMCase fusedChain
      casc = cascadeModule
      fusedCasc = strictFusion casc
      cascSitesBefore = countCaseKnownSites casc
      cascSitesAfter = countCaseKnownSites fusedCasc
      cascMLetBefore = countMLet casc
      cascMLetAfter = countMLet fusedCasc
      cascMCaseBefore = countMCase casc
      cascMCaseAfter = countMCase fusedCasc
      seeds = [0 .. 7]
      seedMods = map seedModule seeds
      seedFused = map strictFusion seedMods
      seedSitesBefore = map countCaseKnownSites seedMods
      seedSitesAfter = map countCaseKnownSites seedFused
      seedOutBefore = map evalOutcome seedMods
      seedOutAfter = map evalOutcome seedFused
      seedFolded = length [() | (b, a) <- zip seedSitesBefore seedSitesAfter, b > 0 && a == 0]
      seedDistinct = Set.size (Set.fromList seedOutBefore)
      negatives =
        [ negLiveBinder
        , negNonMatching
        , negSecondHead
        , negArityMismatch
        , negLitCallee
        ]
      refused = length [n | n <- negatives, strictFusion n == n && countCaseKnownSites n == 0]
      -- N5 (capture hazard) is malformed binder input, never lint-clean:
      -- 'strictFusion' returns it unchanged through the
      -- 'malformedBinderInput' gate and the linting pipeline rejects it.
      malformedCaptureRefused =
        malformedBinderInput negCapture
          && strictFusion negCapture == negCapture
          && countCaseKnownSites negCapture == 0
          && case runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] negCapture of
            Left _ -> True
            Right _ -> False
      negativesLintOk = all (null . lintErrors) negatives
      positivesLintOk =
        null (lintErrors pair)
          && null (lintErrors fusedPair)
          && null (lintErrors chain)
          && null (lintErrors fusedChain)
          && null (lintErrors casc)
          && null (lintErrors fusedCasc)
          && all (null . lintErrors) seedMods
          && all (null . lintErrors) seedFused
      pairOk =
        pairSitesBefore == 1
          && pairSitesAfter == 0
          && fusedPair /= pair
          && pairMCaseBefore == 1
          && pairMCaseAfter == 0
          && evalOutcome fusedPair == evalOutcome pair
      chainOk =
        chainSitesBefore == 2
          && chainSitesAfter == 0
          && chainMCaseBefore == 2
          && chainMCaseAfter == 0
          && null (lintErrors fusedChain)
          && evalOutcome fusedChain == evalOutcome chain
      cascOk =
        cascSitesBefore == 0
          && cascSitesAfter == 0
          && cascMLetBefore == 1
          && cascMLetAfter == 0
          && cascMCaseBefore == 1
          && cascMCaseAfter == 0
          && evalOutcome fusedCasc == evalOutcome casc
      seedsOk =
        seedFolded == length seeds
          && seedOutAfter == seedOutBefore
          && seedDistinct == length seeds
      corruptOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] corruptUnknown
      corruptRefused = case corruptOut of
        Left _ -> True
        Right _ -> False
  case pipeOut of
    Left errs -> do
      mapM_ (hPutStrLn stderr . show) errs
      putStrLn "r3uprobe: FAIL pipeline lint"
      exitFailure
    Right piped -> do
      let pipeOk =
            countCaseKnownSites piped == 0
              && null (lintErrors piped)
              && evalOutcome piped == evalOutcome pair
          allOk =
            positivesLintOk
              && negativesLintOk
              && pairOk
              && chainOk
              && cascOk
              && seedsOk
              && pipeOk
              && refused == 5
              && malformedCaptureRefused
              && corruptRefused
      putStrLn ("r3uprobe: pair sites before=" ++ show pairSitesBefore ++ " after=" ++ show pairSitesAfter ++ " mcase before=" ++ show pairMCaseBefore ++ " after=" ++ show pairMCaseAfter)
      putStrLn ("r3uprobe: pair eval fused=" ++ sameShow (evalOutcome fusedPair == evalOutcome pair) ++ " piped=" ++ sameShow (evalOutcome piped == evalOutcome pair))
      putStrLn ("r3uprobe: chain sites before=" ++ show chainSitesBefore ++ " after=" ++ show chainSitesAfter ++ " mcase before=" ++ show chainMCaseBefore ++ " after=" ++ show chainMCaseAfter)
      putStrLn ("r3uprobe: cascade mlet before=" ++ show cascMLetBefore ++ " after=" ++ show cascMLetAfter ++ " mcase before=" ++ show cascMCaseBefore ++ " after=" ++ show cascMCaseAfter)
      putStrLn ("r3uprobe: seeds folded=" ++ show seedFolded ++ "/8 distinct=" ++ show seedDistinct ++ " eval=" ++ sameShow (seedOutAfter == seedOutBefore))
      putStrLn ("r3uprobe: negatives refused=" ++ show refused ++ "/5 lint=" ++ okShow negativesLintOk)
      putStrLn ("r3uprobe: capture malformed=" ++ okShow malformedCaptureRefused)
      putStrLn ("r3uprobe: positives lint=" ++ okShow positivesLintOk)
      putStrLn ("r3uprobe: corrupt pipeline=" ++ (if corruptRefused then "refused" else "ACCEPTED"))
      if allOk
        then do
          putStrLn "r3uprobe: PASS"
          exitSuccess
        else do
          putStrLn "r3uprobe: FAIL"
          exitFailure
  where
    okShow True = "ok"
    okShow False = "FAIL"
    sameShow True = "same"
    sameShow False = "DIFF"
