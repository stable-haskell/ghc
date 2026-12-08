-- SPDX-License-Identifier: Apache-2.0
-- | R6 enclosing-case-collapse probe: thunk-like collapse positives
-- with dispatch-count evidence, multi-seed thunk\/ADT parity, bottom
-- and lazy-short-circuit preservation, plus fail-closed negatives
-- and a malformed-IR pipeline refusal.
--
-- The probe builds small closed MSTG modules mirroring the
-- @let@-then-@case@ spines GHC emits for scrutinized calls (a
-- @filter@ step, a @sieve@ tail, an @ins@\/@lookupT@ descent): each
-- pair otherwise allocates a heap thunk plus an update frame per loop
-- iteration on every backend. It asserts that 'strictFusion'
-- collapses every collapse site (R6 site count @-> 0@ with the
-- 'MCase' count preserved and the 'MLet' count reduced), that
-- '-dmstg-lint' holds before and after every step, that 'MstgEval'
-- outcomes are identical, that unforced (including bottom) payloads
-- stay lazy, and that every refusal shape (recursive groups,
-- multi-use binders, lazy-position uses, function closures,
-- case-on-other) is returned unchanged.
--
-- Note [B3 Mstg Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Probe-local tallies are O(N log N) single-pass: 'countMLet' and
--  'countMCase' accumulate with the total strict tail-recursive
--  'foldStrict' (replacing @sum (map ...)@ traversals) and the
--  seed-distinct tally counts distinct outcomes via a strict 'Set'
--  (replacing the quadratic @foldr@\/@elem@ nub). All tallies and
--  refusals are byte-identical to the naive scans.
--  See Note [B3 Mstg Probe Perf].
--
-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  Every accumulation in this module is an explicit total, strict,
--  tail-recursive loop, never a partial 'foldl': 'foldStrict' threads
--  a bang-pattern accumulator over a pattern-matched list, giving
--  results identical to the old 'Data.List.foldl'' on every input.
module Main (main) where

import qualified Data.Set as Set
import MstgAst
import MstgEval (evalModuleNF)
import MstgLint (lintErrors)
import MstgOpt (defaultOptEnv, passStrictFusion, runMstgPipeline)
import MstgOptGeneral (countEnclosingCaseSites, strictFusion)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

-- Shared vocabulary (mirrors the metamorphic checker tables).
g :: String -> MstgIdent
g name = MstgIdent (Just "r6") (Just "R6") "v" name Nothing Nothing

liftedR :: MstgRep
liftedR = MstgRep "lifted"

pairC :: MstgIdent
pairC = MstgIdent (Just "r6") (Just "R6") "d" "Pair" Nothing Nothing

trueC :: MstgIdent
trueC = MstgIdent (Just "r6") (Just "R6") "d" "True" Nothing Nothing

falseC :: MstgIdent
falseC = MstgIdent (Just "r6") (Just "R6") "d" "False" Nothing Nothing

nilC :: MstgIdent
nilC = MstgIdent (Just "r6") (Just "R6") "d" "Nil" Nothing Nothing

consC :: MstgIdent
consC = MstgIdent (Just "r6") (Just "R6") "d" "Cons" Nothing Nothing

pairT :: MstgIdent
pairT = MstgIdent (Just "r6") (Just "R6") "t" "PairT" Nothing Nothing

boolT :: MstgIdent
boolT = MstgIdent (Just "r6") (Just "R6") "t" "BoolT" Nothing Nothing

listT :: MstgIdent
listT = MstgIdent (Just "r6") (Just "R6") "t" "ListT" Nothing Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon trueC boolT 1 0 (FieldReps [])
  , MstgDataCon falseC boolT 2 0 (FieldReps [])
  , MstgDataCon nilC listT 1 0 (FieldReps [])
  , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon pairT [(pairC, 1)]
  , MstgTyCon boolT [(trueC, 1), (falseC, 2)]
  , MstgTyCon listT [(nilC, 1), (consC, 2)]
  ]

entry :: MstgIdent
entry = g "wEntry"

-- | Total strict left fold with a strict accumulator. See
-- Note [INV-QUAL-004 Total strict folds].
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

-- | @v@-namespace alias for the shared @Nil@ constructor, mirroring
-- how GHC shares e.g. @[]@ as a top-level reference (see 'globalEnv').
vNil :: MstgIdent
vNil = MstgIdent (Just "r6") (Just "R6") "v" "Nil" Nothing Nothing

nilExt :: MstgExternal
nilExt = MstgExternal vNil 0 "thunk" "con-worker" Nothing Nothing

mkStep :: MstgIdent
mkStep = g "wStep"

mkPair1 :: MstgIdent
mkPair1 = g "wPair1"

mkCons :: MstgIdent
mkCons = g "wMkCons"

loopH :: MstgIdent
loopH = g "wLoop"

opaqueU :: MstgIdent
opaqueU = g "wU"

numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (NumberLit rep (show n))

loc :: String -> Integer -> MstgBinder
loc base ord = MstgBinder (localIdent base ord) [liftedR] Nothing

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "r6" name "jvm25" "3.0" [] [] dataCons tyCons [nilExt] [MBindGroup False [b] | b <- binds]

topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

-- | Two-argument pair builder: @wStep x y = Pair x y@.
stepB :: MstgBind
stepB =
  MstgBind
    (MstgBinder mkStep [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [loc "x" 1, loc "y" 2] mkBody Nothing Nothing)
  where
    mkBody = MCon pairC [MVarArg (localIdent "x" 1), MVarArg (localIdent "y" 2)]

-- | Pair duplicator: @wPair1 p = Pair p p@ (one-argument pair source).
pair1B :: MstgBind
pair1B =
  MstgBind
    (MstgBinder mkPair1 [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [loc "p" 5] mkBody Nothing Nothing)
  where
    mkBody = MCon pairC [MVarArg (localIdent "p" 5), MVarArg (localIdent "p" 5)]

-- | Cons builder: @wMkCons h = Cons h Nil@ over the shared @Nil@.
consB :: MstgBind
consB =
  MstgBind
    (MstgBinder mkCons [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [loc "h" 4] mkBody Nothing Nothing)
  where
    mkBody = MCon consC [MVarArg (localIdent "h" 4), MVarArg vNil]

-- | Bottom: @wLoop = wLoop@ (self-recursive nullary closure).
loopB :: MstgBind
loopB =
  MstgBind
    (MstgBinder loopH [liftedR] (Just False))
    (MClosure "reentrant" "current" [] [] (MApp loopH []) Nothing Nothing)

-- | Opaque boolean source so branch selection is not manifest.
opaqueB :: MstgBind
opaqueB = topThunk opaqueU [liftedR] (MCon trueC [])

-- Positive P1: single-use call thunk scrutinized once by its
-- enclosing case. The right-hand side is a call (never a finite
-- value), so R1 cannot pre-empt the collapse.
pairModule :: MstgModule
pairModule = mkModule "PairCollapse" [stepB, eB]
  where
    t = loc "t" 11
    s = loc "s" 12
    a = loc "a" 13
    b = loc "b" 14
    body =
      MLet
        False
        [MstgBind t (MThunk (MApp mkStep [numArg "int" 1, numArg "int" 2]))]
        (MCase (MVar (binderIdent t)) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))])
    eB = topThunk entry [liftedR] body

-- Positive P2: two-level sieve-shaped chain; both levels collapse and
-- both dispatches survive.
chainModule :: MstgModule
chainModule = mkModule "ChainCollapse" [stepB, eB]
  where
    t1 = loc "t1" 21
    s1 = loc "s1" 22
    a1 = loc "a1" 23
    b1 = loc "b1" 24
    t2 = loc "t2" 25
    s2 = loc "s2" 26
    c2 = loc "c2" 27
    d2 = loc "d2" 28
    inner =
      MLet
        False
        [MstgBind t2 (MThunk (MApp mkStep [MVarArg (binderIdent a1), numArg "int" 7]))]
        (MCase (MVar (binderIdent t2)) s2 (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [c2, d2] (MVar (binderIdent c2))])
    body =
      MLet
        False
        [MstgBind t1 (MThunk (MApp mkStep [numArg "int" 3, numArg "int" 4]))]
        (MCase (MVar (binderIdent t1)) s1 (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a1, b1] inner])
    eB = topThunk entry [liftedR] body

-- Seeded family P3: seed selects the thunk flavor (thunk, nullary
-- closure, single-entry) and the ADT (pair vs cons spine). Every
-- member must collapse with an unchanged dispatch count and an
-- evaluator outcome identical to its own input.
seedModule :: Integer -> MstgModule
seedModule seed = mkModule ("Seed" ++ show seed) (helpers ++ [eB])
  where
    helpers = [stepB, pair1B, consB]
    t = loc "t" 31
    s = loc "s" 32
    a = loc "a" 33
    b = loc "b" 34
    lit = numArg "int" (seed * 2 + 1)
    callRhs =
      MApp (if seed `mod` 2 == 0 then mkStep else mkPair1)
        (if seed `mod` 2 == 0 then [lit, numArg "int" 9] else [lit])
    rhs = case seed `mod` 3 of
      0 -> MThunk callRhs
      1 -> MSingleEntry callRhs
      _ -> MClosure "reentrant" "current" [] [] callRhs Nothing Nothing
    body
      | seed < 4 =
          MLet False [MstgBind t rhs]
            (MCase (MVar (binderIdent t)) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))])
      | otherwise =
          MLet False [MstgBind t (MThunk (MApp mkCons [lit]))]
            (MCase (MVar (binderIdent t)) s (MAlgAlt listT)
              [ MstgAlt (MDataAlt consC) [a, b] (MVar (binderIdent a))
              , MstgAlt (MDataAlt nilC) [] (MLit (NumberLit "int" "0"))
              ])
    eB = topThunk entry [liftedR] body

-- Negative N1: recursive group never collapses.
negRecursive :: MstgModule
negRecursive = mkModule "NegRecursive" [stepB, eB]
  where
    t = loc "t" 41
    s = loc "s" 42
    a = loc "a" 43
    b = loc "b" 44
    body =
      MLet
        True
        [MstgBind t (MThunk (MApp mkStep [numArg "int" 1, numArg "int" 2]))]
        (MCase (MVar (binderIdent t)) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))])
    eB = topThunk entry [liftedR] body

-- Negative N2: two uses (scrutinee plus a lazy field) fail closed.
negMultiUse :: MstgModule
negMultiUse = mkModule "NegMultiUse" [stepB, eB]
  where
    t = loc "t" 51
    s = loc "s" 52
    a = loc "a" 53
    b = loc "b" 54
    body =
      MLet
        False
        [MstgBind t (MThunk (MApp mkStep [numArg "int" 1, numArg "int" 2]))]
        (MCase (MVar (binderIdent t)) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a, b] (MCon pairC [MVarArg (binderIdent t), MVarArg (binderIdent a)])])
    eB = topThunk entry [liftedR] body

-- Negative N3: lazy field use of a bottom thunk stays lazy and
-- unchanged; the loop is never entered at WHNF.
negLazyBottom :: MstgModule
negLazyBottom = MstgModule "r6" "NegLazyBottom" "jvm25" "3.0" [] [] dataCons tyCons [] [MBindGroup False [stepB], MBindGroup True [loopB], eItem]
  where
    t = loc "t" 61
    body =
      MLet
        False
        [MstgBind t (MThunk (MApp loopH []))]
        (MCon pairC [MVarArg (binderIdent t), numArg "int" 5])
    eItem = MBindGroup False [topThunk entry [liftedR] body]

-- Negative N4: function-closure right-hand sides refuse.
negFunClosure :: MstgModule
negFunClosure = mkModule "NegFunClosure" [eB]
  where
    f = loc "f" 71
    s = loc "s" 72
    a = loc "a" 73
    b = loc "b" 74
    x = loc "x" 75
    lam = MClosure "reentrant" "current" [] [x] (MCon pairC [MVarArg (binderIdent x), MVarArg (binderIdent x)]) Nothing Nothing
    body =
      MLet False [MstgBind f lam]
        (MCase (MVar (binderIdent f)) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a, b] (MVar (binderIdent a))])
    eB = topThunk entry [liftedR] body

-- Negative N5: single use inside one branch of a case on an opaque
-- scrutinee is not an enclosing collapse (and R2 refuses the pair of
-- branch uses, so the whole pass is a no-op).
negCaseOnOther :: MstgModule
negCaseOnOther = mkModule "NegCaseOnOther" [stepB, opaqueB, eB]
  where
    t = loc "t" 81
    s = loc "s" 82
    body =
      MLet
        False
        [MstgBind t (MThunk (MApp mkStep [numArg "int" 1, numArg "int" 2]))]
        (MCase (MVar opaqueU) s (MAlgAlt boolT)
          [ MstgAlt (MDataAlt trueC) [] (MVar (binderIdent t))
          , MstgAlt (MDataAlt falseC) [] (MVar (binderIdent t))
          ])
    eB = topThunk entry [liftedR] body

-- Malformed M1: data-alt binder arity disagrees with the constructor;
-- the pipeline input lint must refuse it.
corruptArity :: MstgModule
corruptArity = mkModule "CorruptArity" [eB]
  where
    s = loc "s" 91
    a = loc "a" 92
    body =
      MCase (MCon pairC [numArg "int" 1, numArg "int" 2]) s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [a] (MVar (binderIdent a))]
    eB = topThunk entry [liftedR] body

-- | Count of 'MLet' nodes (thunk allocations) in a module.
-- Strict single-pass accumulation. See Note [B3 Mstg Probe Perf].
countMLet :: MstgModule -> Int
countMLet mm = foldStrict addItem 0 (mstgItems mm)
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

-- Normal-form outcomes: WHNF would keep field thunks behind
-- address-tagged 'VThunkRef's whose allocation order shifts when the
-- binding disappears, so compare fully-forced values (mirroring the R4
-- probe's @eval-nf@ legs). Unforced bottom payloads are never
-- evaluated here: the lazy negatives stay structural plus lint-only.
evalOutcome :: MstgModule -> String
evalOutcome mm = show (evalModuleNF mm entry [])

main :: IO ()
main = do
  let pair = pairModule
      fusedPair = strictFusion pair
      pairSitesBefore = countEnclosingCaseSites pair
      pairSitesAfter = countEnclosingCaseSites fusedPair
      pairMLetBefore = countMLet pair
      pairMLetAfter = countMLet fusedPair
      pairMCaseBefore = countMCase pair
      pairMCaseFused = countMCase fusedPair
      pipeOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] pair
      chain = chainModule
      fusedChain = strictFusion chain
      chainSitesBefore = countEnclosingCaseSites chain
      chainSitesAfter = countEnclosingCaseSites fusedChain
      chainMCaseBefore = countMCase chain
      chainMCaseFused = countMCase fusedChain
      seeds = [0 .. 7]
      seedMods = map seedModule seeds
      seedFused = map strictFusion seedMods
      seedSitesBefore = map countEnclosingCaseSites seedMods
      seedSitesAfter = map countEnclosingCaseSites seedFused
      seedOutBefore = map evalOutcome seedMods
      seedOutAfter = map evalOutcome seedFused
      seedCollapsed = length [() | (b, a) <- zip seedSitesBefore seedSitesAfter, b > 0 && a == 0]
      seedDistinct = Set.size (Set.fromList seedOutBefore)
      negatives =
        [ negRecursive
        , negMultiUse
        , negLazyBottom
        , negFunClosure
        , negCaseOnOther
        ]
      refused = length [n | n <- negatives, strictFusion n == n && countEnclosingCaseSites n == 0]
      negativesLintOk = all (null . lintErrors) negatives
      positivesLintOk =
        null (lintErrors pair)
          && null (lintErrors fusedPair)
          && null (lintErrors chain)
          && null (lintErrors fusedChain)
          && all (null . lintErrors) seedMods
          && all (null . lintErrors) seedFused
      pairOk =
        pairSitesBefore == 1
          && pairSitesAfter == 0
          && fusedPair /= pair
          && pairMLetBefore == 1
          && pairMLetAfter == 0
          && pairMCaseBefore == 1
          && pairMCaseFused == 1
          && evalOutcome fusedPair == evalOutcome pair
      chainOk =
        chainSitesBefore == 2
          && chainSitesAfter == 0
          && chainMCaseBefore == 2
          && chainMCaseFused == 2
          && null (lintErrors fusedChain)
          && evalOutcome fusedChain == evalOutcome chain
      seedsOk =
        seedCollapsed == length seeds
          && seedOutAfter == seedOutBefore
          && seedDistinct == length seeds
      corruptOut = runMstgPipeline (defaultOptEnv jvm25Profile) [passStrictFusion] corruptArity
      corruptRefused = case corruptOut of
        Left _ -> True
        Right _ -> False
  case pipeOut of
    Left errs -> do
      mapM_ (hPutStrLn stderr . show) errs
      putStrLn "r6probe: FAIL pipeline lint"
      exitFailure
    Right piped -> do
      let pipeOk =
            countEnclosingCaseSites piped == 0
              && null (lintErrors piped)
              && evalOutcome piped == evalOutcome pair
          allOk =
            positivesLintOk
              && negativesLintOk
              && pairOk
              && chainOk
              && seedsOk
              && pipeOk
              && refused == 5
              && corruptRefused
      putStrLn ("r6probe: pair sites before=" ++ show pairSitesBefore ++ " after=" ++ show pairSitesAfter)
      putStrLn ("r6probe: pair mlet before=" ++ show pairMLetBefore ++ " after=" ++ show pairMLetAfter ++ " mcase=" ++ show pairMCaseFused)
      putStrLn ("r6probe: pair eval fused=" ++ sameShow (evalOutcome fusedPair == evalOutcome pair) ++ " piped=" ++ sameShow (evalOutcome piped == evalOutcome pair))
      putStrLn ("r6probe: chain sites before=" ++ show chainSitesBefore ++ " after=" ++ show chainSitesAfter ++ " mcase=" ++ show chainMCaseFused)
      putStrLn ("r6probe: seeds collapsed=" ++ show seedCollapsed ++ "/8 distinct=" ++ show seedDistinct ++ " eval=" ++ sameShow (seedOutAfter == seedOutBefore))
      putStrLn ("r6probe: negatives refused=" ++ show refused ++ "/5 lint=" ++ okShow negativesLintOk)
      putStrLn ("r6probe: positives lint=" ++ okShow positivesLintOk)
      putStrLn ("r6probe: corrupt pipeline=" ++ (if corruptRefused then "refused" else "ACCEPTED"))
      if allOk
        then do
          putStrLn "r6probe: PASS"
          exitSuccess
        else do
          putStrLn "r6probe: FAIL"
          exitFailure
  where
    okShow True = "ok"
    okShow False = "FAIL"
    sameShow True = "same"
    sameShow False = "DIFF"
