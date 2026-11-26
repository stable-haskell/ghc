-- SPDX-License-Identifier: Apache-2.0
-- | Metamorphic @MSTG 3.0@ pass-commutation property fuzzer and pass
-- bisector (@INV-QUAL-003@, @INV-QUAL-004@, @INV-QUAL-007@).
--
-- A deterministic seeded generator produces @600@ well-typed,
-- @-dmstg-lint@-clean 'MstgModule' programs exercising let-bindings,
-- recursive and mutually-recursive functions, shared-diamond and
-- unused-bottom thunks, single- and multi-constructor ADTs, @CaseE@
-- scrutinies, unboxed @Int#@\/@Word#@ arithmetic and primops,
-- multi-argument saturated calls (the representable @PAP@ shape: one
-- closure shared across several saturated application sites, plus a
-- higher-order local-sharing template), and strict\/lazy demand mixes.
--
-- The metamorphic oracle evaluates every program with 'MstgEval'
-- before and after each of the six 'MstgOptGeneral' passes and demands
-- exact outcome equality (values and exceptions alike; the evaluator's
-- own bounded fuel classifies divergence as @FuelExhausted@, so the
-- oracle never hangs), @-dmstg-lint@ cleanliness after every pass, and
-- pass idempotence. 'bisectFailingPass' isolates the minimal failing
-- pass on any seeded counterexample.
--
-- Note [Metamorphic MSTG Pass-Commutation Fuzzing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The deterministic generator ('Seed', 'Gen') builds @600@ 'MstgModule'
-- programs over one shared table set (single-constructor 'PairT',
-- multi-constructor 'ListT'\/'BoolT', unboxed-layout 'Tup2T') covering
-- thirteen template families: arithmetic diamonds, countdown recursion,
-- even\/odd mutual recursion, diamonds with unused bottoms, pair
-- construction\/scrutiny, list spines, multi-argument shared callees,
-- strict\/lazy demand mixes, selector projections, accumulator loops,
-- unboxed-tuple returns, forced bottoms, and higher-order local sharing
-- (the representable PAP shape: MSTG has no partial-application node,
-- so a closure shared across saturated sites is the property under
-- test). Fresh locals come from the seed stream, so every module is
-- 'MstgLint'-clean by construction; the oracle re-checks that fact.
--
-- The metamorphic oracle ('checkCommutation') runs 'MstgLint' before
-- optimization, classifies 'MstgEval' outcomes ('EvalOutcome': value,
-- exception text, or fuel exhaustion from the evaluator's own bounded
-- fuel, so diverging loops terminate as 'OutcomeFuel'), then runs every
-- 'MstgOptGeneral' pass in isolation and in cumulative pipeline order,
-- demanding lint cleanliness after every pass, exact outcome equality,
-- and pass idempotence. 'bisectFailingPass' returns the earliest failing
-- pass: a lone-pass isolant when the pass alone reproduces the failure,
-- otherwise the cumulative step that first diverges.
--
-- The mandatory triad lives in one suite: regression (shared-diamond
-- force counts, unused-bottom silence, forced-bottom and fuel-exhaustion
-- preservation, GRIN termination on self- and mutually recursive
-- modules), positive (@600@ seeded programs commuting across all six
-- passes, plus terminating recursion on the repaired cycle-cut path),
-- negative (an injected semantics-breaking pass caught by
-- 'bisectFailingPass', unknown-tainted recursion refused by the GRIN
-- pass with identical code, plus ill-formed modules refused by
-- 'MstgLint').
-- The suite depends only on the existing @mstg-ir@ modules and
-- @base@\/@containers@.
module Main (main) where

import Data.List (isInfixOf)
import qualified Data.Set as Set
import MstgAst
import MstgEval (EvalError (..), EvalValue (..), evalModule, evalModuleCount)
import MstgLint (LintError (..), lintErrors)
import MstgOptGeneral
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hSetBuffering, stdout)

-- Deterministic seeds and the generator monad.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Deterministic 64-bit seed; successive draws come from 'seedNext'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
newtype Seed = Seed Integer

-- | One full-period LCG step modulo @2^64@ (Knuth MMIX constants).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
seedNext :: Seed -> (Integer, Seed)
seedNext (Seed s) = (v, Seed v)
  where
    v = (s * 6364136223846793005 + 1442695040888963407) `mod` 18446744073709551616

-- | Minimal deterministic generator monad over 'Seed'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
newtype Gen a = Gen (Seed -> (a, Seed))

-- | Run a generator against a concrete seed.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
runGen :: Gen a -> Seed -> (a, Seed)
runGen (Gen run) = run

instance Functor Gen where
  fmap f (Gen run) = Gen (\s0 -> case run s0 of (a, s1) -> (f a, s1))

instance Applicative Gen where
  pure x = Gen (\s -> (x, s))
  Gen runF <*> Gen runX =
    Gen (\s0 -> case runF s0 of (f, s1) -> case runX s1 of (x, s2) -> (f x, s2))

instance Monad Gen where
  Gen run >>= k = Gen (\s0 -> case run s0 of (a, s1) -> runGen (k a) s1)

-- | Uniform draw from @[0, bound)@; every caller passes a positive
-- bound, so the remainder is always defined.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genBelow :: Integer -> Gen Integer
genBelow bound = Gen (\s -> case seedNext s of (v, s2) -> (v `mod` bound, s2))

-- Shared vocabulary: identities, representations, tables, builders.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Global @v@-namespace identity in the fuzzer unit.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
g :: String -> MstgIdent
g name = MstgIdent (Just "fuzz") (Just "Fuzz") "v" name Nothing Nothing

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

pairC, nilC, consC, falseC, trueC, tupC :: MstgIdent
pairC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "Pair" Nothing Nothing
nilC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "Cons" Nothing Nothing
falseC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "False" Nothing Nothing
trueC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "True" Nothing Nothing
tupC = MstgIdent (Just "fuzz") (Just "Fuzz") "d" "Tup2" Nothing Nothing

pairT, listT, boolT, tupT :: MstgIdent
pairT = MstgIdent (Just "fuzz") (Just "Fuzz") "t" "PairT" Nothing Nothing
listT = MstgIdent (Just "fuzz") (Just "Fuzz") "t" "ListT" Nothing Nothing
boolT = MstgIdent (Just "fuzz") (Just "Fuzz") "t" "BoolT" Nothing Nothing
tupT = MstgIdent (Just "fuzz") (Just "Fuzz") "t" "Tup2T" Nothing Nothing

-- | Shared constructor tables: single-constructor 'PairT',
-- multi-constructor 'ListT'\/'BoolT', unboxed-layout 'Tup2T'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
fuzzDataCons :: [MstgDataCon]
fuzzDataCons =
  [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon nilC listT 1 0 (FieldReps [])
  , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon falseC boolT 1 0 (FieldReps [])
  , MstgDataCon trueC boolT 2 0 (FieldReps [])
  , MstgDataCon tupC tupT 1 2 (UnboxedLayout "tuple")
  ]

-- | Shared tycon tables matching 'fuzzDataCons'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
fuzzTyCons :: [MstgTyCon]
fuzzTyCons =
  [ MstgTyCon pairT [(pairC, 1)]
  , MstgTyCon listT [(nilC, 1), (consC, 2)]
  , MstgTyCon boolT [(falseC, 1), (trueC, 2)]
  , MstgTyCon tupT [(tupC, 1)]
  ]

-- | Every generated module evaluates this top-level entry applied to no
-- arguments. See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
fuzzEntry :: MstgIdent
fuzzEntry = g "wFuzzMain"

-- | Canonical decimal literal (@"0"@ or a nonzero leading digit, so
-- 'MstgLint' accepts every spelling we emit).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
numLit :: String -> Integer -> MstgLit
numLit rep n = NumberLit rep (show n)

-- | Literal argument.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (numLit rep n)

-- | Exact @v@-namespace globals free in a top-level closure body. Local
-- binders captured by nested closures stay out (they are not in top-level
-- scope); constructor identities stay out by the @v@-namespace filter.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
freeTop :: [MstgBinder] -> MstgExpr -> [MstgIdent]
freeTop params body =
  Set.toList
    (Set.filter isValueGlobal (freeVarsExprSet body `Set.difference` Set.fromList (map binderIdent params)))
  where
    isValueGlobal ident = miNamespace ident == "v" && not (isLocalIdent ident)

-- | Exact @v@-namespace free variables of a nested closure body: locals
-- (in scope at the definition site by construction) plus global value
-- references. See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
freeNested :: [MstgBinder] -> MstgExpr -> [MstgIdent]
freeNested params body =
  Set.toList
    (Set.filter isValueRef (freeVarsExprSet body `Set.difference` Set.fromList (map binderIdent params)))
  where
    isValueRef ident = miNamespace ident == "v" && (isLocalIdent ident || miModule ident /= Nothing)

-- | Top-level function\/thunk binding with an exact free list.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
topClosure :: MstgIdent -> [MstgRep] -> [MstgBinder] -> MstgExpr -> MstgBind
topClosure ident reps params body =
  MstgBind
    (MstgBinder ident reps (Just False))
    (MClosure "reentrant" "current" (freeTop params body) params body Nothing Nothing)

-- | Top-level thunk binding.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

-- | Nested closure right-hand side with an exact free list.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
nestClosure :: [MstgBinder] -> MstgExpr -> MstgRhs
nestClosure params body =
  MClosure "reentrant" "current" (freeNested params body) params body Nothing Nothing

-- | Module envelope shared by every generated program.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
fuzzModule :: String -> [MstgItem] -> MstgModule
fuzzModule name items =
  MstgModule "fuzz" name "jvm25" "3.0" [] [] fuzzDataCons fuzzTyCons [] items

-- Seeded choices and fresh binders.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Small natural @[0, 9]@.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genSmall :: Gen Integer
genSmall = genBelow 10

-- | Countdown step @[1, 2]@ (divides every generated bound).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genStep :: Gen Integer
genStep = do
  n <- genBelow 2
  return (n + 1)

-- | Loop multiplier @[2, 5]@.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genMult :: Gen Integer
genMult = do
  n <- genBelow 4
  return (n + 2)

-- | Arithmetic primop name.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genArithOp :: Gen String
genArithOp = do
  i <- genBelow 3
  return (if i == 0 then "+#" else if i == 1 then "-#" else "*#")

-- | Comparison primop name.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genCmpOp :: Gen String
genCmpOp = do
  i <- genBelow 6
  return
    ( if i == 0
        then "==#"
        else
          if i == 1
            then "/=#"
            else
              if i == 2
                then "<#"
                else if i == 3 then "<=#" else if i == 4 then ">#" else ">=#"
    )

-- | Representation name: @int@ or @word@ (the evaluator treats both as
-- integers; the spelling exercises the @Word#@ lane through lint, the
-- worker analysis, and code shape).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genRepName :: Gen String
genRepName = do
  i <- genBelow 2
  return (if i == 0 then "int" else "word")

-- | Fresh local binder; the seed stream doubles as the uniqueness supply.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
freshB :: String -> MstgRep -> Gen MstgBinder
freshB base rep = Gen (\s -> case seedNext s of (v, s2) -> (MstgBinder (localIdent base v) [rep] Nothing, s2))

-- Template family F1: arithmetic diamond over shared lets.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF1 :: Gen MstgModule
genF1 = do
  repName <- genRepName
  op1 <- genArithOp
  op2 <- genArithOp
  a <- genSmall
  b <- genSmall
  x <- freshB "x" (MstgRep repName)
  let rep = MstgRep repName
      prod = MOp (MPrimOp op1) [numArg repName (a + 1), numArg repName (b + 2)] [rep] Nothing
      sumBody =
        MOp (MPrimOp op2) [MVarArg (binderIdent x), MVarArg (binderIdent x)] [rep] Nothing
  wrap <- genBelow 3
  let prodWrapped =
        if wrap == 0
          then prod
          else if wrap == 1 then MTick "prof" prod else MChargeBytes 7 prod
      body = MLet False [MstgBind x (MThunk prodWrapped)] sumBody
  return (fuzzModule "F1" [MBindGroup False [topThunk fuzzEntry [rep] body]])

-- Template family F2: countdown recursion to a literal base case.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF2 :: Gen MstgModule
genF2 = do
  repName <- genRepName
  step <- genStep
  mult <- genMult
  base <- genSmall
  nB <- freshB "n" (MstgRep repName)
  sB <- freshB "s" (MstgRep repName)
  dB <- freshB "d" (MstgRep repName)
  n1B <- freshB "n1" (MstgRep repName)
  useD <- genBelow 2
  let rep = MstgRep repName
      bound = step * mult
      fIdent = g "wCount"
      decBody =
        MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg repName step] [rep] Nothing
      loopBody =
        MCase
          (MVar (binderIdent nB))
          sB
          (MPrimAlt rep)
          [ MstgAlt (MLitAlt (numLit repName 0)) [] (MLit (numLit repName base))
          , MstgAlt
              MDefaultAlt
              (if useD == 0 then [] else [dB])
              (MLet False [MstgBind n1B (MThunk decBody)] (MApp fIdent [MVarArg (binderIdent n1B)]))
          ]
      fBind = topClosure fIdent [rep] [nB] loopBody
      mainBody = MApp fIdent [numArg repName bound]
  return (fuzzModule "F2" [MBindGroup False [fBind], MBindGroup False [topThunk fuzzEntry [rep] mainBody]])

-- Template family F3: even\/odd mutual recursion over 'BoolT'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF3 :: Gen MstgModule
genF3 = do
  mult <- genMult
  nE <- freshB "n" intR
  sE <- freshB "s" intR
  n1E <- freshB "n1" intR
  nO <- freshB "n" intR
  sO <- freshB "s" intR
  n1O <- freshB "n1" intR
  sM <- freshB "s" liftedR
  useDefault <- genBelow 2
  let bound = 2 * mult + 1
      evenIdent = g "wEven"
      oddIdent = g "wOdd"
      mkBody other resCon nB sB n1B =
        MCase
          (MVar (binderIdent nB))
          sB
          (MPrimAlt intR)
          [ MstgAlt (MLitAlt (numLit "int" 0)) [] (MCon resCon [])
          , MstgAlt
              MDefaultAlt
              []
              ( MLet
                  False
                  [ MstgBind
                      n1B
                      (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg "int" 1] [intR] Nothing))
                  ]
                  (MApp other [MVarArg (binderIdent n1B)])
              )
          ]
      evenBind = topClosure evenIdent [liftedR] [nE] (mkBody oddIdent trueC nE sE n1E)
      oddBind = topClosure oddIdent [liftedR] [nO] (mkBody evenIdent falseC nO sO n1O)
      mainAlts =
        if useDefault == 0
          then
            [ MstgAlt (MDataAlt trueC) [] (MLit (numLit "int" 1))
            , MstgAlt (MDataAlt falseC) [] (MLit (numLit "int" 0))
            ]
          else
            [ MstgAlt (MDataAlt trueC) [] (MLit (numLit "int" 1))
            , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
            ]
      mainBody = MCase (MApp evenIdent [numArg "int" bound]) sM (MAlgAlt boolT) mainAlts
  return
    ( fuzzModule
        "F3"
        [ MBindGroup True [evenBind, oddBind]
        , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
        ]
    )

-- Template family F4: shared diamond beside unused bottoms (a
-- self-blackhole and an unused failing primcall stay silent).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF4 :: Gen MstgModule
genF4 = do
  repName <- genRepName
  op <- genArithOp
  a <- genSmall
  b <- genSmall
  x <- freshB "x" (MstgRep repName)
  let rep = MstgRep repName
      prod = MOp (MPrimOp op) [numArg repName (a + 1), numArg repName (b + 2)] [rep] Nothing
      body =
        MLet
          False
          [MstgBind x (MThunk prod)]
          (MOp (MPrimOp "+#") [MVarArg (binderIdent x), MVarArg (binderIdent x)] [rep] Nothing)
      blackIdent = g "wUnusedBlack"
      primIdent = g "wUnusedPrim"
  return
    ( fuzzModule
        "F4"
        [ MBindGroup True [MstgBind (MstgBinder blackIdent [liftedR] (Just False)) (MThunk (MVar blackIdent))]
        , MBindGroup
            False
            [ MstgBind
                (MstgBinder primIdent [intR] (Just False))
                (MThunk (MOp (MPrimCall "wUnusedPrim" "fuzz") [] [intR] Nothing))
            ]
        , MBindGroup False [topThunk fuzzEntry [rep] body]
        ]
    )

-- Template family F5: pair construction scrutinized by a case (with a
-- comparison-nested variant).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF5 :: Gen MstgModule
genF5 = do
  l1 <- genSmall
  l2 <- genSmall
  op <- genArithOp
  cmp <- genCmpOp
  aB <- freshB "a" liftedR
  bB <- freshB "b" liftedR
  sB <- freshB "s" liftedR
  xB <- freshB "x" liftedR
  yB <- freshB "y" liftedR
  sC <- freshB "s" intR
  nest <- genBelow 2
  let mkIdent = g "wMkPair"
      mkBind =
        topClosure
          mkIdent
          [liftedR]
          [aB, bB]
          (MCon pairC [MVarArg (binderIdent aB), MVarArg (binderIdent bB)])
      scrut = MApp mkIdent [numArg "int" (l1 + 1), numArg "int" (l2 + 2)]
      leaf =
        MOp (MPrimOp op) [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing
      branch =
        if nest == 0
          then leaf
          else
            MCase
              (MOp (MPrimOp cmp) [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing)
              sC
              (MPrimAlt intR)
              [ MstgAlt (MLitAlt (numLit "int" 1)) [] leaf
              , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
              ]
      mainBody = MCase scrut sB (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [xB, yB] branch]
  return (fuzzModule "F5" [MBindGroup False [mkBind], MBindGroup False [topThunk fuzzEntry [intR] mainBody]])

-- Template family F6: two-cell list spine with nested scrutiny.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF6 :: Gen MstgModule
genF6 = do
  h1 <- genSmall
  h2 <- genSmall
  op <- genArithOp
  c1B <- freshB "c1" liftedR
  c2B <- freshB "c2" liftedR
  sB <- freshB "s" liftedR
  s2B <- freshB "s" liftedR
  xB <- freshB "x" liftedR
  xsB <- freshB "xs" liftedR
  yB <- freshB "y" liftedR
  ysB <- freshB "ys" liftedR
  useDefault <- genBelow 2
  let nilIdent = g "wNil"
      nilBind = MstgBind (MstgBinder nilIdent [liftedR] (Just False)) (MConRhs "singleton" nilC [] Nothing)
      innerCase =
        MCase
          (MVar (binderIdent xsB))
          s2B
          (MAlgAlt listT)
          [ MstgAlt (MDataAlt nilC) [] (MVar (binderIdent xB))
          , MstgAlt
              (MDataAlt consC)
              [yB, ysB]
              ( MOp
                  (MPrimOp op)
                  [MVarArg (binderIdent xB), MVarArg (binderIdent yB)]
                  [intR]
                  Nothing
              )
          ]
      outerAlts =
        if useDefault == 0
          then
            [ MstgAlt (MDataAlt nilC) [] (MLit (numLit "int" 0))
            , MstgAlt (MDataAlt consC) [xB, xsB] innerCase
            ]
          else
            [ MstgAlt (MDataAlt consC) [xB, xsB] innerCase
            , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
            ]
      body =
        MLet
          False
          [MstgBind c1B (MConRhs "singleton" consC [numArg "int" (h1 + 1), MVarArg nilIdent] Nothing)]
          ( MLet
              False
              [MstgBind c2B (MConRhs "singleton" consC [numArg "int" (h2 + 2), MVarArg (binderIdent c1B)] Nothing)]
              (MCase (MVar (binderIdent c2B)) sB (MAlgAlt listT) outerAlts)
          )
  return
    (fuzzModule "F6" [MBindGroup False [nilBind], MBindGroup False [topThunk fuzzEntry [intR] body]])

-- Template family F7: three-argument callee shared across two saturated
-- sites (the representable PAP shape).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF7 :: Gen MstgModule
genF7 = do
  l1 <- genSmall
  l2 <- genSmall
  l3 <- genSmall
  l4 <- genSmall
  l5 <- genSmall
  l6 <- genSmall
  op1 <- genArithOp
  op2 <- genArithOp
  aB <- freshB "a" intR
  bB <- freshB "b" intR
  cB <- freshB "c" intR
  s1B <- freshB "s1" intR
  r1B <- freshB "r1" intR
  r2B <- freshB "r2" intR
  let addIdent = g "wAdd3"
      addBind =
        topClosure
          addIdent
          [intR]
          [aB, bB, cB]
          ( MLet
              False
              [ MstgBind
                  s1B
                  (MThunk (MOp (MPrimOp op1) [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing))
              ]
              (MOp (MPrimOp op2) [MVarArg (binderIdent s1B), MVarArg (binderIdent cB)] [intR] Nothing)
          )
      mainBody =
        MLet
          False
          [ MstgBind
              r1B
              (MThunk (MApp addIdent [numArg "int" (l1 + 1), numArg "int" (l2 + 2), numArg "int" (l3 + 3)]))
          ]
          ( MLet
              False
              [ MstgBind
                  r2B
                  (MThunk (MApp addIdent [numArg "int" (l4 + 1), numArg "int" (l5 + 2), numArg "int" (l6 + 3)]))
              ]
              (MOp (MPrimOp "+#") [MVarArg (binderIdent r1B), MVarArg (binderIdent r2B)] [intR] Nothing)
          )
  return (fuzzModule "F7" [MBindGroup False [addBind], MBindGroup False [topThunk fuzzEntry [intR] mainBody]])

-- Template family F8: one strict and one lazy parameter mixed in the
-- same producer, with the demand swapped by seed.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF8 :: Gen MstgModule
genF8 = do
  a <- genSmall
  b <- genSmall
  c <- genSmall
  op <- genArithOp
  m1B <- freshB "m1" liftedR
  m2B <- freshB "m2" liftedR
  pB <- freshB "p" liftedR
  lB <- freshB "l" liftedR
  cB <- freshB "c" liftedR
  xB <- freshB "x" liftedR
  yB <- freshB "y" liftedR
  sM <- freshB "s" liftedR
  x2B <- freshB "x" liftedR
  y2B <- freshB "y" liftedR
  qB <- freshB "q" liftedR
  swap <- genBelow 2
  let mkIdent = g "wMkSl"
      mkBind =
        topClosure
          mkIdent
          [liftedR]
          [m1B, m2B]
          (MCon pairC [MVarArg (binderIdent m1B), MVarArg (binderIdent m2B)])
      fIdent = g "wStrictLazy"
      thisBranch =
        if swap == 0
          then MCon pairC [MVarArg (binderIdent lB), MVarArg (binderIdent lB)]
          else MCon pairC [MVarArg (binderIdent xB), MVarArg (binderIdent yB)]
      -- The default alternative binds no variables, so it must not
      -- reference the @MDataAlt@ field binders (that shape failed
      -- 'MstgLint' with an unbound variable); the lazy parameter is in
      -- scope on every path and keeps the seeded demand mix on the
      -- live data branch.
      otherBranch = MCon pairC [MVarArg (binderIdent lB), MVarArg (binderIdent lB)]
      fBind =
        topClosure
          fIdent
          [liftedR]
          [pB, lB]
          ( MCase
              (MVar (binderIdent pB))
              cB
              (MAlgAlt pairT)
              [ MstgAlt (MDataAlt pairC) [xB, yB] thisBranch
              , MstgAlt MDefaultAlt [] otherBranch
              ]
          )
      mainBody =
        MLet
          False
          [MstgBind qB (MThunk (MApp mkIdent [numArg "int" (a + 1), numArg "int" (b + 2)]))]
          ( MCase
              (MApp fIdent [MVarArg (binderIdent qB), numArg "int" (c + 3)])
              sM
              (MAlgAlt pairT)
              [ MstgAlt
                  (MDataAlt pairC)
                  [x2B, y2B]
                  (MOp (MPrimOp op) [MVarArg (binderIdent x2B), MVarArg (binderIdent y2B)] [intR] Nothing)
              ]
          )
  return
    ( fuzzModule
        "F8"
        [ MBindGroup False [mkBind]
        , MBindGroup False [fBind]
        , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
        ]
    )

-- Template family F9: selector projections ('MSelector' and
-- 'MAllocSelector').
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF9 :: Gen MstgModule
genF9 = do
  h1 <- genSmall
  h2 <- genSmall
  op <- genArithOp
  useAlloc <- genBelow 2
  tB <- freshB "t" intR
  let pIdent = g "wSelPair"
      pBind =
        MstgBind
          (MstgBinder pIdent [liftedR] (Just False))
          (MConRhs "singleton" pairC [numArg "int" (h1 + 1), numArg "int" (h2 + 2)] Nothing)
      s0Bind =
        MstgBind (MstgBinder (g "wSel0") [intR] (Just False)) (MSelector 0 pairC (MVarArg pIdent))
      s1Bind =
        MstgBind (MstgBinder (g "wSel1") [intR] (Just False)) (MSelector 1 pairC (MVarArg pIdent))
      mainBody =
        if useAlloc == 0
          then MOp (MPrimOp op) [MVarArg (g "wSel0"), MVarArg (g "wSel1")] [intR] Nothing
          else
            MLet
              False
              [MstgBind tB (MThunk (MAllocSelector 0 pairC (MVarArg pIdent)))]
              (MOp (MPrimOp op) [MVarArg (binderIdent tB), MVarArg (g "wSel1")] [intR] Nothing)
  return
    ( fuzzModule
        "F9"
        [ MBindGroup False [pBind]
        , MBindGroup False [s0Bind]
        , MBindGroup False [s1Bind]
        , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
        ]
    )

-- Template family F10: accumulator loop (multi-argument recursion with
-- an accumulator sink).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF10 :: Gen MstgModule
genF10 = do
  step <- genStep
  mult <- genMult
  acc0 <- genSmall
  accB <- freshB "acc" intR
  nB <- freshB "n" intR
  sB <- freshB "s" intR
  acc1B <- freshB "acc1" intR
  n1B <- freshB "n1" intR
  let bound = step * mult
      loopIdent = g "wLoopAcc"
      loopBind =
        topClosure
          loopIdent
          [intR]
          [accB, nB]
          ( MCase
              (MVar (binderIdent nB))
              sB
              (MPrimAlt intR)
              [ MstgAlt (MLitAlt (numLit "int" 0)) [] (MVar (binderIdent accB))
              , MstgAlt
                  MDefaultAlt
                  []
                  ( MLet
                      False
                      [ MstgBind
                          acc1B
                          (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent accB), numArg "int" 1] [intR] Nothing))
                      ]
                      ( MLet
                          False
                          [ MstgBind
                              n1B
                              ( MThunk
                                  ( MOp
                                      (MPrimOp "-#")
                                      [MVarArg (binderIdent nB), numArg "int" step]
                                      [intR]
                                      Nothing
                                  )
                              )
                          ]
                          (MApp loopIdent [MVarArg (binderIdent acc1B), MVarArg (binderIdent n1B)])
                      )
                  )
              ]
          )
      mainBody = MApp loopIdent [numArg "int" acc0, numArg "int" bound]
  return (fuzzModule "F10" [MBindGroup False [loopBind], MBindGroup False [topThunk fuzzEntry [intR] mainBody]])

-- Template family F11: unboxed-tuple return scrutinized by a case.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF11 :: Gen MstgModule
genF11 = do
  k <- genSmall
  op <- genArithOp
  xB <- freshB "x" intR
  yB <- freshB "y" intR
  sB <- freshB "s" liftedR
  aB <- freshB "a" intR
  bB <- freshB "b" intR
  let fIdent = g "wUnboxed"
      fBind =
        topClosure
          fIdent
          [liftedR]
          [xB]
          ( MLet
              False
              [ MstgBind
                  yB
                  (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), numArg "int" 1] [intR] Nothing))
              ]
              (MUnboxedReturn tupC [MVarArg (binderIdent xB), MVarArg (binderIdent yB)])
          )
      mainBody =
        MCase
          (MApp fIdent [numArg "int" (k + 1)])
          sB
          (MAlgAlt tupT)
          [ MstgAlt
              (MDataAlt tupC)
              [aB, bB]
              (MOp (MPrimOp op) [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)
          ]
  return (fuzzModule "F11" [MBindGroup False [fBind], MBindGroup False [topThunk fuzzEntry [intR] mainBody]])

-- Template family F12: forced bottoms (blackhole or failing primcall
-- under a strict consumer).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF12 :: Gen MstgModule
genF12 = do
  which <- genBelow 2
  sB <- freshB "s" liftedR
  bB <- freshB "b" liftedR
  xB <- freshB "x" liftedR
  yB <- freshB "y" liftedR
  let blackIdent = g "wBlack"
      badIdent = g "wBadPrim"
      blackBind =
        MstgBind (MstgBinder blackIdent [liftedR] (Just False)) (MThunk (MVar blackIdent))
      badBind =
        MstgBind
          (MstgBinder badIdent [intR] (Just False))
          (MThunk (MOp (MPrimCall "wBadPrim" "fuzz") [] [intR] Nothing))
      mainBody =
        if which == 0
          then
            MLet
              True
              [MstgBind bB (MThunk (MVar (binderIdent bB)))]
              ( MCase
                  (MVar (binderIdent bB))
                  sB
                  MPolyAlt
                  [ MstgAlt (MDataAlt pairC) [xB, yB] (MLit (numLit "int" 1))
                  , MstgAlt MDefaultAlt [] (MLit (numLit "int" 2))
                  ]
              )
          else MOp (MPrimOp "+#") [MVarArg badIdent, numArg "int" 1] [intR] Nothing
  return
    ( fuzzModule
        "F12"
        [ MBindGroup True [blackBind]
        , MBindGroup False [badBind]
        , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
        ]
    )

-- Template family F13: higher-order local sharing (a two-parameter
-- closure shared across saturated sites and passed to an applier).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genF13 :: Gen MstgModule
genF13 = do
  l1 <- genSmall
  l2 <- genSmall
  l3 <- genSmall
  l4 <- genSmall
  op <- genArithOp
  gB <- freshB "gg" liftedR
  xB <- freshB "x" intR
  yB <- freshB "y" intR
  aB <- freshB "a" intR
  bB <- freshB "b" intR
  fB <- freshB "f" liftedR
  r1B <- freshB "r1" intR
  r2B <- freshB "r2" intR
  let appIdent = g "wApp"
      appBind =
        topClosure
          appIdent
          [intR]
          [gB, xB, yB]
          (MApp (binderIdent gB) [MVarArg (binderIdent xB), MVarArg (binderIdent yB)])
      mainBody =
        MLet
          False
          [ MstgBind
              fB
              (nestClosure [aB, bB] (MOp (MPrimOp op) [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing))
          ]
          ( MLet
              False
              [ MstgBind
                  r1B
                  (MThunk (MApp appIdent [MVarArg (binderIdent fB), numArg "int" (l1 + 1), numArg "int" (l2 + 2)]))
              ]
              ( MLet
                  False
                  [ MstgBind
                      r2B
                      (MThunk (MApp appIdent [MVarArg (binderIdent fB), numArg "int" (l3 + 3), numArg "int" (l4 + 4)]))
                  ]
                  (MOp (MPrimOp "+#") [MVarArg (binderIdent r1B), MVarArg (binderIdent r2B)] [intR] Nothing)
              )
          )
  return (fuzzModule "F13" [MBindGroup False [appBind], MBindGroup False [topThunk fuzzEntry [intR] mainBody]])

-- | Thirteen-family dispatcher.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genAnyModule :: Gen MstgModule
genAnyModule = do
  fam <- genBelow 13
  if fam == 0
    then genF1
    else
      if fam == 1
        then genF2
        else
          if fam == 2
            then genF3
            else
              if fam == 3
                then genF4
                else
                  if fam == 4
                    then genF5
                    else
                      if fam == 5
                        then genF6
                        else
                          if fam == 6
                            then genF7
                            else
                              if fam == 7
                                then genF8
                                else
                                  if fam == 8
                                    then genF9
                                    else
                                      if fam == 9
                                        then genF10
                                        else
                                          if fam == 10
                                            then genF11
                                            else if fam == 11 then genF12 else genF13

-- | Deterministic program for seed @n@: the same seed always builds the
-- same module. See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
genModule :: Integer -> MstgModule
genModule n = case runGen genAnyModule (Seed (n + 1)) of (mm, _s) -> mm

-- Pass table under test.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | One named endomorphic pass under test.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
data OptPass = OptPass String (MstgModule -> MstgModule)

-- | Display name of a pass.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
optPassName :: OptPass -> String
optPassName (OptPass name _run) = name

-- | Apply a pass.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
optPassRun :: OptPass -> MstgModule -> MstgModule
optPassRun (OptPass _name run) = run

-- | All six 'MstgOptGeneral' passes: the four general semantic passes
-- plus the Wave 41 @iso-w41-05@ and @iso-w41-06@ passes with their gates
-- enabled.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
allPasses :: [OptPass]
allPasses =
  [ OptPass "lambdaLift" lambdaLift
  , OptPass "contify" contify
  , OptPass "strictFusion" strictFusion
  , OptPass "generalWorkerTier" (generalWorkerTier jvm25Profile)
  , OptPass "grinEvalDevirt" (grinEvalDevirt True)
  , OptPass "demandProducerClone" (demandProducerClone True)
  ]

-- Metamorphic oracle.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Classified evaluator outcome: a value, an exception message, or fuel
-- exhaustion (the evaluator's own bounded fuel, so divergence terminates
-- as 'OutcomeFuel' instead of hanging).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
data EvalOutcome
  = OutcomeValue EvalValue
  | OutcomeError String
  | OutcomeFuel
  deriving (Eq, Show)

-- | Classify a raw evaluator result, mapping the fuel-exhaustion message
-- to 'OutcomeFuel'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
classifyOutcome :: Either EvalError EvalValue -> EvalOutcome
classifyOutcome result = case result of
  Right val -> OutcomeValue val
  Left (EvalError msg) ->
    if "fuel exhausted" `isInfixOf` msg then OutcomeFuel else OutcomeError msg

-- | Commutation verdict for one module.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
data CommuteVerdict
  = CommuteOK
  | CommuteFail String
  deriving (Eq, Show)

-- | Full metamorphic oracle: lint-clean input, then every pass in
-- isolation plus the cumulative pipeline, each with lint cleanliness,
-- exact outcome equality, and idempotence.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
checkCommutation :: [OptPass] -> MstgModule -> CommuteVerdict
checkCommutation passes mm = case lintErrors mm of
  [] -> checkSteps passes mm (classifyOutcome (evalModule mm fuzzEntry []))
  firstErr : _more -> CommuteFail ("input lint: " ++ lintScope firstErr ++ ": " ++ lintMessage firstErr)

-- | Isolation sweep then cumulative pipeline sweep.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
checkSteps :: [OptPass] -> MstgModule -> EvalOutcome -> CommuteVerdict
checkSteps passes mm ref = case checkSingles passes mm ref of
  CommuteFail msg -> CommuteFail msg
  CommuteOK -> checkCumulative passes mm ref

-- | Every pass alone on the original module.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
checkSingles :: [OptPass] -> MstgModule -> EvalOutcome -> CommuteVerdict
checkSingles passes mm ref = go passes
  where
    go [] = CommuteOK
    go (pass : rest) = case checkSingle pass mm ref of
      CommuteFail msg -> CommuteFail msg
      CommuteOK -> go rest

-- | One pass alone: lint-clean output, exact outcome, idempotent.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
checkSingle :: OptPass -> MstgModule -> EvalOutcome -> CommuteVerdict
checkSingle pass mm ref = case lintErrors mm1 of
  firstErr : _more -> CommuteFail (optPassName pass ++ " lint: " ++ lintScope firstErr)
  [] ->
    if classifyOutcome (evalModule mm1 fuzzEntry []) /= ref
      then CommuteFail (optPassName pass ++ " eval mismatch")
      else
        if optPassRun pass mm1 /= mm1
          then CommuteFail (optPassName pass ++ " not idempotent")
          else CommuteOK
  where
    mm1 = optPassRun pass mm

-- | Cumulative pipeline: thread the module through every pass in order,
-- checking lint and outcome at each step.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
checkCumulative :: [OptPass] -> MstgModule -> EvalOutcome -> CommuteVerdict
checkCumulative passes mm ref = go passes mm
  where
    go [] _cur = CommuteOK
    go (pass : rest) cur = case lintErrors next of
      firstErr : _more -> CommuteFail ("pipeline " ++ optPassName pass ++ " lint: " ++ lintScope firstErr)
      [] ->
        if classifyOutcome (evalModule next fuzzEntry []) /= ref
          then CommuteFail ("pipeline " ++ optPassName pass ++ " eval mismatch")
          else go rest next
      where
        next = optPassRun pass cur

-- Deterministic pass bisector.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Isolate the minimal failing pass for a counterexample: first check
-- every pass alone on the original module (a lone-pass isolant), then
-- walk the cumulative pipeline and return the first step that diverges.
-- Returns 'Nothing' when the module commutes cleanly or when the input
-- itself is ill-formed (no pass is to blame).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
bisectFailingPass :: [OptPass] -> MstgModule -> Maybe (String, MstgModule)
bisectFailingPass passes mm = case lintErrors mm of
  _firstErr : _more -> Nothing
  [] -> case findSingle passes mm ref of
    Just found -> Just found
    Nothing -> findCumulative passes mm ref
  where
    ref = classifyOutcome (evalModule mm fuzzEntry [])

-- | First pass whose lone output breaks lint or the outcome.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
findSingle :: [OptPass] -> MstgModule -> EvalOutcome -> Maybe (String, MstgModule)
findSingle passes mm ref = go passes
  where
    go [] = Nothing
    go (pass : rest) =
      if passBreaksAlone pass mm ref
        then Just (optPassName pass, optPassRun pass mm)
        else go rest

-- | True when one pass alone on the module breaks lint or the outcome.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
passBreaksAlone :: OptPass -> MstgModule -> EvalOutcome -> Bool
passBreaksAlone pass mm ref = case lintErrors mm1 of
  [] -> classifyOutcome (evalModule mm1 fuzzEntry []) /= ref
  _firstErr : _more -> True
  where
    mm1 = optPassRun pass mm

-- | First cumulative pipeline step that breaks lint or the outcome.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
findCumulative :: [OptPass] -> MstgModule -> EvalOutcome -> Maybe (String, MstgModule)
findCumulative passes mm ref = go passes mm
  where
    go [] _cur = Nothing
    go (pass : rest) cur = case lintErrors next of
      _firstErr : _more -> Just (optPassName pass, next)
      [] ->
        if classifyOutcome (evalModule next fuzzEntry []) /= ref
          then Just (optPassName pass, next)
          else go rest next
      where
        next = optPassRun pass cur

-- Injected buggy pass for the negative leg: zeroes every numeric
-- literal, observably changing arithmetic outcomes while staying
-- lint-clean. See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Semantics-breaking test pass: every number literal becomes @0@.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyZeroLits :: MstgModule -> MstgModule
buggyZeroLits (MstgModule unit name target ver header advisory dcs tcs exts items) =
  MstgModule unit name target ver header advisory dcs tcs exts (map buggyItem items)

-- | Map the bug over one top-level item.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyItem :: MstgItem -> MstgItem
buggyItem item = case item of
  MBindGroup rec binds -> MBindGroup rec (map buggyBind binds)
  MStringItem binder bytes -> MStringItem binder bytes

-- | Map the bug over one binding.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyBind :: MstgBind -> MstgBind
buggyBind (MstgBind binder rhs) = MstgBind binder (buggyRhs rhs)

-- | Map the bug over one right-hand side.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyRhs :: MstgRhs -> MstgRhs
buggyRhs rhs = case rhs of
  MClosure upd ccs free args body tr dd -> MClosure upd ccs free args (buggyExpr body) tr dd
  MConRhs tag con args ticks -> MConRhs tag con (map buggyArg args) ticks
  MThunk body -> MThunk (buggyExpr body)
  MSingleEntry body -> MSingleEntry (buggyExpr body)
  MSelector field con scrut -> MSelector field con (buggyArg scrut)

-- | Map the bug over one alternative head.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyAltCon :: MstgAltCon -> MstgAltCon
buggyAltCon con = case con of
  MDefaultAlt -> MDefaultAlt
  MDataAlt ident -> MDataAlt ident
  MLitAlt lit -> MLitAlt (buggyLit lit)

-- | Map the bug over one alternative.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyAlt :: MstgAlt -> MstgAlt
buggyAlt (MstgAlt con binders body) = MstgAlt (buggyAltCon con) binders (buggyExpr body)

-- | Map the bug over one argument.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyArg :: MstgArg -> MstgArg
buggyArg arg = case arg of
  MVarArg ident -> MVarArg ident
  MLitArg lit -> MLitArg (buggyLit lit)

-- | Map the bug over one literal: numbers become @0@, others stay.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyLit :: MstgLit -> MstgLit
buggyLit lit = case lit of
  NumberLit typ _text -> NumberLit typ "0"
  CharLit text -> CharLit text
  StringLit bytes -> StringLit bytes
  NullAddrLit -> NullAddrLit
  FloatBits bits -> FloatBits bits
  DoubleBits bits -> DoubleBits bits
  RubbishLit reps -> RubbishLit reps
  LabelLit name what -> LabelLit name what

-- | Map the bug over one expression (total over all 21 constructors).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyExpr :: MstgExpr -> MstgExpr
buggyExpr expr = case expr of
  MApp fun args -> MApp fun (map buggyArg args)
  MVar ident -> MVar ident
  MLit lit -> MLit (buggyLit lit)
  MCon con args -> MCon con (map buggyArg args)
  MOp op args reps tycon -> MOp (buggyOp op) (map buggyArg args) reps tycon
  MCase scrut binder altType alts -> MCase (buggyExpr scrut) binder altType (map buggyAlt alts)
  MLet rec binds body -> MLet rec (map buggyBind binds) (buggyExpr body)
  MLetNoEscape rec binds body -> MLetNoEscape rec (map buggyBind binds) (buggyExpr body)
  MTick tick body -> MTick tick (buggyExpr body)
  MDirectCall fun args reps -> MDirectCall fun (map buggyArg args) reps
  MPureRecCall fun args depth reps -> MPureRecCall fun (map buggyArg args) depth reps
  MUnboxedReturn con args -> MUnboxedReturn con (map buggyArg args)
  MAllocCon mode con args -> MAllocCon mode con (map buggyArg args)
  MAllocSelector field con scrut -> MAllocSelector field con (buggyArg scrut)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (buggyExpr fast) (buggyExpr fallback)
  MRegionVirtualCon con args -> MRegionVirtualCon con (map buggyArg args)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole (buggyArg input) (buggyExpr nil) cons elemFn tailFn
  MManagedSlice owner off len -> MManagedSlice (buggyArg owner) (buggyArg off) (buggyArg len)
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx (buggyArg bound) (buggyExpr body)
  MMakeHaskellWeak key val fin -> MMakeHaskellWeak (buggyArg key) (buggyArg val) (buggyMaybe fin)
  MChargeBytes n body -> MChargeBytes n (buggyExpr body)

-- | Map the bug over one optional argument.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyMaybe :: Maybe MstgArg -> Maybe MstgArg
buggyMaybe val = case val of
  Nothing -> Nothing
  Just arg -> Just (buggyArg arg)

-- | Map the bug over one operation (no literals inside; identity).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyOp :: MstgOp -> MstgOp
buggyOp op = case op of
  MPrimOp name -> MPrimOp name
  MPrimCall label unit -> MPrimCall label unit
  MForeignDynamic conv label -> MForeignDynamic conv label
  MForeignStatic conv label lib safe -> MForeignStatic conv label lib safe

-- | The injected buggy pass for the negative leg.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
buggyPass :: OptPass
buggyPass = OptPass "buggyZeroLits" buggyZeroLits

-- Harness.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | One named check printing @PASS@\/@FAIL@ and contributing to the
-- process exit code.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
runCheck :: String -> Bool -> IO Bool
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- | All six pass outputs for a module.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
allPassOutputs :: MstgModule -> [MstgModule]
allPassOutputs mm = map (\pass -> optPassRun pass mm) allPasses

-- | Count passing results.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
countTrue :: [Bool] -> Int
countTrue [] = 0
countTrue (ok : rest) = (if ok then 1 else 0) + countTrue rest

-- Regression leg: bottom and sharing preservation.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Shared diamond: @10 *# 20@ forced twice through one binding (one
-- memoized computation).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
diamondModule :: MstgModule
diamondModule = fuzzModule "RDiamond" [MBindGroup False [topThunk fuzzEntry [intR] body]]
  where
    xB = MstgBinder (localIdent "x" 1) [intR] Nothing
    body =
      MLet
        False
        [MstgBind xB (MThunk (MOp (MPrimOp "*#") [numArg "int" 10, numArg "int" 20] [intR] Nothing))]
        (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent xB)] [intR] Nothing)

-- | Regression: the diamond computes with exactly one force before and
-- after every pass (sharing preserved, never duplicated).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
regDiamond :: IO Bool
regDiamond =
  let want = Right (VInt 400, 1)
      outs = allPassOutputs diamondModule
  in runCheck
      "regression diamond sharing: one force before/after all passes"
      ( evalModuleCount diamondModule fuzzEntry [] == want
          && all (\m -> evalModuleCount m fuzzEntry [] == want) outs
      )

-- | Unused bottoms: a self-blackhole and a failing primcall never
-- forced by the entry.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
unusedBottomModule :: MstgModule
unusedBottomModule =
  fuzzModule
    "RUnused"
    [ MBindGroup True [MstgBind (MstgBinder blackIdent [liftedR] (Just False)) (MThunk (MVar blackIdent))]
    , MBindGroup
        False
        [ MstgBind
            (MstgBinder primIdent [intR] (Just False))
            (MThunk (MOp (MPrimCall "wUnusedPrim" "fuzz") [] [intR] Nothing))
        ]
    , MBindGroup
        False
        [topThunk fuzzEntry [intR] (MOp (MPrimOp "+#") [numArg "int" 3, numArg "int" 4] [intR] Nothing)]
    ]
  where
    blackIdent = g "wUnusedBlack"
    primIdent = g "wUnusedPrim"

-- | Regression: unused bottoms stay silent across all passes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
regUnused :: IO Bool
regUnused =
  let want = Right (VInt 7)
      outs = allPassOutputs unusedBottomModule
  in runCheck
      "regression unused bottoms stay silent across all passes"
      ( lintErrors unusedBottomModule == []
          && evalModule unusedBottomModule fuzzEntry [] == want
          && all (\m -> lintErrors m == [] && evalModule m fuzzEntry [] == want) outs
      )

-- | Forced blackhole under a strict case consumer.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
forcedBottomModule :: MstgModule
forcedBottomModule =
  fuzzModule
    "RBottom"
    [ MBindGroup True [MstgBind (MstgBinder blackIdent [liftedR] (Just False)) (MThunk (MVar blackIdent))]
    , MBindGroup False [topThunk fuzzEntry [intR] body]
    ]
  where
    blackIdent = g "wBlack"
    bB = MstgBinder (localIdent "b" 2) [liftedR] Nothing
    sB = MstgBinder (localIdent "s" 8) [liftedR] Nothing
    xB = MstgBinder (localIdent "x" 9) [liftedR] Nothing
    yB = MstgBinder (localIdent "y" 10) [liftedR] Nothing
    body =
      MLet
        True
        [MstgBind bB (MThunk (MVar (binderIdent bB)))]
        ( MCase
            (MVar (binderIdent bB))
            sB
            MPolyAlt
            [ MstgAlt (MDataAlt pairC) [xB, yB] (MLit (numLit "int" 1))
            , MstgAlt MDefaultAlt [] (MLit (numLit "int" 2))
            ]
        )

-- | True for exception outcomes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
isOutcomeError :: EvalOutcome -> Bool
isOutcomeError outcome = case outcome of
  OutcomeValue _val -> False
  OutcomeError _msg -> True
  OutcomeFuel -> False

-- | Regression: the forced bottom raises the identical exception before
-- and after every pass.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
regBottom :: IO Bool
regBottom =
  let ref = classifyOutcome (evalModule forcedBottomModule fuzzEntry [])
      outs = allPassOutputs forcedBottomModule
  in runCheck
      "regression forced bottom preserved exactly across all passes"
      ( isOutcomeError ref
          && lintErrors forcedBottomModule == []
          && all (\m -> lintErrors m == [] && classifyOutcome (evalModule m fuzzEntry []) == ref) outs
      )

-- | Diverging loop classifed by bounded fuel (never hangs).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
fuelModule :: MstgModule
fuelModule =
  fuzzModule
    "RFuel"
    [ MBindGroup False [topClosure loopIdent [intR] [nB] loopBody]
    , MBindGroup False [topThunk fuzzEntry [intR] (MApp loopIdent [numArg "int" 0])]
    ]
  where
    loopIdent = g "wLoop"
    nB = MstgBinder (localIdent "n" 3) [intR] Nothing
    loopBody = MApp loopIdent [MVarArg (binderIdent nB)]

-- | True for fuel-exhaustion outcomes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
isOutcomeFuel :: EvalOutcome -> Bool
isOutcomeFuel outcome = case outcome of
  OutcomeValue _val -> False
  OutcomeError _msg -> False
  OutcomeFuel -> True

-- | Regression: divergence stays divergence across all passes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
regFuel :: IO Bool
regFuel =
  let ref = classifyOutcome (evalModule fuelModule fuzzEntry [])
      outs = allPassOutputs fuelModule
  in runCheck
      "regression fuel exhaustion preserved across all passes"
      ( isOutcomeFuel ref
          && lintErrors fuelModule == []
          && all (\m -> lintErrors m == [] && classifyOutcome (evalModule m fuzzEntry []) == ref) outs
      )

-- Self-recursive loop through the Wave-41 GRIN pass: the exact WO-Q3A
-- hang reproducer ('grinValExpr' unfolded callee bodies without a
-- cycle cut, so 'grinEvalDevirt True' never returned on this module).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
grinSelfRecModule :: MstgModule
grinSelfRecModule = fuelModule

-- | Mutually recursive even\/odd pair through the GRIN pass (the same
-- unbounded-unfolding defect hung on mutual recursion as well).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
grinMutualModule :: MstgModule
grinMutualModule =
  fuzzModule
    "RGrinMutual"
    [ MBindGroup True [evenBind, oddBind]
    , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
    ]
  where
    evenIdent = g "wGrinEven"
    oddIdent = g "wGrinOdd"
    mkBody other resCon nB sB n1B =
      MCase
        (MVar (binderIdent nB))
        sB
        (MPrimAlt intR)
        [ MstgAlt (MLitAlt (numLit "int" 0)) [] (MCon resCon [])
        , MstgAlt
            MDefaultAlt
            []
            ( MLet
                False
                [MstgBind n1B (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg "int" 1] [intR] Nothing))]
                (MApp other [MVarArg (binderIdent n1B)])
            )
        ]
    nE = MstgBinder (localIdent "nE" 21) [intR] Nothing
    sE = MstgBinder (localIdent "sE" 22) [intR] Nothing
    n1E = MstgBinder (localIdent "n1E" 23) [intR] Nothing
    nO = MstgBinder (localIdent "nO" 24) [intR] Nothing
    sO = MstgBinder (localIdent "sO" 25) [intR] Nothing
    n1O = MstgBinder (localIdent "n1O" 26) [intR] Nothing
    sM = MstgBinder (localIdent "sM" 27) [liftedR] Nothing
    evenBind = topClosure evenIdent [liftedR] [nE] (mkBody oddIdent trueC nE sE n1E)
    oddBind = topClosure oddIdent [liftedR] [nO] (mkBody evenIdent falseC nO sO n1O)
    mainBody =
      MCase
        (MApp evenIdent [numArg "int" 5])
        sM
        (MAlgAlt boolT)
        [ MstgAlt (MDataAlt trueC) [] (MLit (numLit "int" 1))
        , MstgAlt (MDataAlt falseC) [] (MLit (numLit "int" 0))
        ]

-- | Terminating countdown recursion (deterministic F2 shape): the valid
-- general input exercising the repaired cycle-cut path end to end.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
grinCountModule :: MstgModule
grinCountModule =
  fuzzModule
    "RGrinCount"
    [ MBindGroup False [fBind]
    , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
    ]
  where
    fIdent = g "wGrinCount"
    nB = MstgBinder (localIdent "nC" 31) [intR] Nothing
    sB = MstgBinder (localIdent "sC" 32) [intR] Nothing
    n1B = MstgBinder (localIdent "n1C" 33) [intR] Nothing
    loopBody =
      MCase
        (MVar (binderIdent nB))
        sB
        (MPrimAlt intR)
        [ MstgAlt (MLitAlt (numLit "int" 0)) [] (MLit (numLit "int" 7))
        , MstgAlt
            MDefaultAlt
            []
            ( MLet
                False
                [MstgBind n1B (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg "int" 2] [intR] Nothing))]
                (MApp fIdent [MVarArg (binderIdent n1B)])
            )
        ]
    fBind = topClosure fIdent [intR] [nB] loopBody
    mainBody = MApp fIdent [numArg "int" 6]

-- | Unknown-tainted recursion: the base case is a primop result (the
-- open-world top), so the GRIN pass must record no fact and leave the
-- code identical (fail closed on the repaired path).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
grinUnknownModule :: MstgModule
grinUnknownModule =
  fuzzModule
    "NGrinUnknown"
    [ MBindGroup False [topClosure recIdent [intR] [nB] recBody]
    , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
    ]
  where
    recIdent = g "wRecUnknown"
    nB = MstgBinder (localIdent "nU" 41) [intR] Nothing
    sB = MstgBinder (localIdent "sU" 42) [intR] Nothing
    n1B = MstgBinder (localIdent "n1U" 43) [intR] Nothing
    sM = MstgBinder (localIdent "sM" 44) [intR] Nothing
    recBody =
      MCase
        (MVar (binderIdent nB))
        sB
        (MPrimAlt intR)
        [ MstgAlt
            (MLitAlt (numLit "int" 0))
            []
            (MOp (MPrimOp "+#") [MVarArg (binderIdent nB), numArg "int" 1] [intR] Nothing)
        , MstgAlt
            MDefaultAlt
            []
            ( MLet
                False
                [MstgBind n1B (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg "int" 1] [intR] Nothing))]
                (MApp recIdent [MVarArg (binderIdent n1B)])
            )
        ]
    mainBody =
      MCase
        (MApp recIdent [numArg "int" 3])
        sM
        (MPrimAlt intR)
        [ MstgAlt (MLitAlt (numLit "int" 1)) [] (MLit (numLit "int" 1))
        , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
        ]

-- | Demand-mix shape with the repaired default branch (deterministic
-- F8 @swap == 0@ shape): the live data alternative re-wraps the lazy
-- parameter while the binder-less default alternative references only
-- in-scope parameters. The mirrored shape failed 'MstgLint' with an
-- unbound variable on 21 of the 600 seeds before the generator fix.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
grinDemandModule :: MstgModule
grinDemandModule =
  fuzzModule
    "RGrinDemand"
    [ MBindGroup False [mkBind]
    , MBindGroup False [fBind]
    , MBindGroup False [topThunk fuzzEntry [intR] mainBody]
    ]
  where
    mkIdent = g "wMkSlD"
    m1B = MstgBinder (localIdent "m1D" 51) [liftedR] Nothing
    m2B = MstgBinder (localIdent "m2D" 52) [liftedR] Nothing
    mkBind =
      topClosure
        mkIdent
        [liftedR]
        [m1B, m2B]
        (MCon pairC [MVarArg (binderIdent m1B), MVarArg (binderIdent m2B)])
    fIdent = g "wStrictLazyD"
    pB = MstgBinder (localIdent "pD" 53) [liftedR] Nothing
    lB = MstgBinder (localIdent "lD" 54) [liftedR] Nothing
    cB = MstgBinder (localIdent "cD" 55) [liftedR] Nothing
    xB = MstgBinder (localIdent "xD" 56) [liftedR] Nothing
    yB = MstgBinder (localIdent "yD" 57) [liftedR] Nothing
    fBind =
      topClosure
        fIdent
        [liftedR]
        [pB, lB]
        ( MCase
            (MVar (binderIdent pB))
            cB
            (MAlgAlt pairT)
            [ MstgAlt
                (MDataAlt pairC)
                [xB, yB]
                (MCon pairC [MVarArg (binderIdent lB), MVarArg (binderIdent lB)])
            , MstgAlt
                MDefaultAlt
                []
                (MCon pairC [MVarArg (binderIdent lB), MVarArg (binderIdent lB)])
            ]
        )
    sM = MstgBinder (localIdent "sD" 58) [liftedR] Nothing
    x2B = MstgBinder (localIdent "x2D" 59) [liftedR] Nothing
    y2B = MstgBinder (localIdent "y2D" 60) [liftedR] Nothing
    qB = MstgBinder (localIdent "qD" 61) [liftedR] Nothing
    mainBody =
      MLet
        False
        [MstgBind qB (MThunk (MApp mkIdent [numArg "int" 1, numArg "int" 2]))]
        ( MCase
            (MApp fIdent [MVarArg (binderIdent qB), numArg "int" 3])
            sM
            (MAlgAlt pairT)
            [ MstgAlt
                (MDataAlt pairC)
                [x2B, y2B]
                (MOp (MPrimOp "+#") [MVarArg (binderIdent x2B), MVarArg (binderIdent y2B)] [intR] Nothing)
            ]
        )

-- | Regression: the GRIN pass terminates on self- and mutually
-- recursive modules with lint cleanliness, identical outcomes, no new
-- advisory facts, and idempotence (hung before the cycle-cut fix).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
regGrinRecursion :: IO Bool
regGrinRecursion = do
  let selfOut = grinEvalDevirt True grinSelfRecModule
      selfRef = classifyOutcome (evalModule grinSelfRecModule fuzzEntry [])
      mutualOut = grinEvalDevirt True grinMutualModule
      mutualRef = classifyOutcome (evalModule grinMutualModule fuzzEntry [])
  r1 <-
    runCheck
      "regression grin terminates on self-recursion with identical outcome"
      ( isOutcomeFuel selfRef
          && lintErrors grinSelfRecModule == []
          && lintErrors selfOut == []
          && classifyOutcome (evalModule selfOut fuzzEntry []) == selfRef
          && mstgAdvisory selfOut == mstgAdvisory grinSelfRecModule
          && grinEvalDevirt True selfOut == selfOut
      )
  r2 <-
    runCheck
      "regression grin terminates on mutual recursion with identical outcome"
      ( mutualRef == OutcomeValue (VInt 0)
          && lintErrors grinMutualModule == []
          && lintErrors mutualOut == []
          && classifyOutcome (evalModule mutualOut fuzzEntry []) == mutualRef
          && mstgAdvisory mutualOut == mstgAdvisory grinMutualModule
          && grinEvalDevirt True mutualOut == mutualOut
      )
  return (r1 && r2)

-- | Positive (+): terminating recursion and the repaired demand-mix
-- default branch commute across all six passes on the repaired paths.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
posGrinRecursion :: IO Bool
posGrinRecursion = do
  r1 <-
    runCheck
      "positive (+) terminating recursion commutes across all passes"
      ( lintErrors grinCountModule == []
          && evalModule grinCountModule fuzzEntry [] == Right (VInt 7)
          && checkCommutation allPasses grinCountModule == CommuteOK
      )
  r2 <-
    runCheck
      "positive (+) repaired demand-mix default commutes across all passes"
      ( lintErrors grinDemandModule == []
          && evalModule grinDemandModule fuzzEntry [] == Right (VInt 6)
          && checkCommutation allPasses grinDemandModule == CommuteOK
      )
  return (r1 && r2)

-- | Negative (-): unknown-tainted recursion records no GRIN fact and
-- keeps the code identical (fail closed), with an identical outcome.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
negGrinUnknown :: IO Bool
negGrinUnknown =
  let out = grinEvalDevirt True grinUnknownModule
      ref = classifyOutcome (evalModule grinUnknownModule fuzzEntry [])
  in runCheck
      "negative (-) unknown-tainted recursion refused with identical code"
      ( ref == OutcomeValue (VInt 1)
          && lintErrors grinUnknownModule == []
          && lintErrors out == []
          && mstgAdvisory out == mstgAdvisory grinUnknownModule
          && mstgItems out == mstgItems grinUnknownModule
          && classifyOutcome (evalModule out fuzzEntry []) == ref
      )

-- Positive leg: the seeded corpus across all passes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | Corpus size: @600@ deterministic seeded programs.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
corpusSize :: Integer
corpusSize = 600

-- | Positive leg: every seeded program commutes across all six passes.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
runPositive :: IO Bool
runPositive = go 0 0
  where
    go k bad
      | k >= corpusSize = do
          putStrLn
            ( "positive (+) seeded commutation: "
                ++ show (corpusSize - bad)
                ++ "/"
                ++ show corpusSize
                ++ " passed"
            )
          return (bad == 0)
      | otherwise = do
          progress k
          case checkCommutation allPasses (genModule k) of
            CommuteOK -> go (k + 1) bad
            CommuteFail msg -> do
              putStrLn ("FAIL seed " ++ show k ++ ": " ++ msg)
              go (k + 1) (bad + 1)
    progress k =
      if k `mod` 100 == 0 then putStrLn ("... checking seed " ++ show k) else return ()

-- Negative leg: injected bug plus ill-formed inputs.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].

-- | First seed whose outcome the injected bug observably changes
-- (value to a different value).
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
findBuggySeed :: Integer -> Maybe (Integer, MstgModule)
findBuggySeed limit = go 0
  where
    go k
      | k >= limit = Nothing
      | otherwise =
          let mm = genModule k
              ref = classifyOutcome (evalModule mm fuzzEntry [])
              bad = classifyOutcome (evalModule (buggyZeroLits mm) fuzzEntry [])
          in case (ref, bad) of
            (OutcomeValue v, OutcomeValue w) -> if v /= w then Just (k, mm) else go (k + 1)
            _otherwise -> go (k + 1)

-- | Negative: the injected buggy pass breaks commutation and
-- 'bisectFailingPass' isolates it by name.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
negBuggy :: IO Bool
negBuggy = case findBuggySeed corpusSize of
  Nothing -> runCheck "negative (-) injected buggy pass caught by bisector" False
  Just (k, mm) ->
    let lone = [buggyPass]
        comm = checkCommutation lone mm
        bis = bisectFailingPass lone mm
    in case (comm, bis) of
      (CommuteFail _msg, Just (name, _out)) ->
        runCheck
          ("negative (-) injected buggy pass caught as " ++ name ++ " on seed " ++ show k)
          (name == "buggyZeroLits")
      _otherwise -> runCheck "negative (-) injected buggy pass caught by bisector" False

-- | True for modules 'MstgLint' refuses.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
hasLint :: MstgModule -> Bool
hasLint mm = case lintErrors mm of
  [] -> False
  _firstErr : _more -> True

-- | Unbound local variable.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
unboundModule :: MstgModule
unboundModule =
  fuzzModule "NUnbound" [MBindGroup False [topThunk fuzzEntry [intR] (MVar (localIdent "nope" 999))]]

-- | Duplicate top-level binder in one group.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
dupeModule :: MstgModule
dupeModule =
  fuzzModule
    "NDupe"
    [ MBindGroup
        True
        [ topThunk (g "wDupe") [intR] (MLit (numLit "int" 1))
        , topThunk (g "wDupe") [intR] (MLit (numLit "int" 2))
        ]
    ]

-- | Constructor applied to the wrong number of fields.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
arityModule :: MstgModule
arityModule =
  fuzzModule
    "NArity"
    [ MBindGroup
        False
        [ MstgBind
            (MstgBinder (g "wArity") [liftedR] (Just False))
            (MConRhs "singleton" pairC [numArg "int" 1] Nothing)
        ]
    , MBindGroup False [topThunk fuzzEntry [liftedR] (MVar (g "wArity"))]
    ]

-- | Noncanonical number literal spelling.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
spellingModule :: MstgModule
spellingModule =
  fuzzModule "NSpelling" [MBindGroup False [topThunk fuzzEntry [intR] (MLit (NumberLit "int" "007"))]]

-- | Case alternative binders disagreeing with constructor field reps.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
repModule :: MstgModule
repModule = fuzzModule "NRep" [MBindGroup False [topThunk fuzzEntry [intR] body]]
  where
    xB = MstgBinder (localIdent "x" 5) [intR] Nothing
    yB = MstgBinder (localIdent "y" 6) [intR] Nothing
    sB = MstgBinder (localIdent "s" 7) [liftedR] Nothing
    body =
      MCase
        (MCon pairC [numArg "int" 1, numArg "int" 2])
        sB
        (MAlgAlt pairT)
        [MstgAlt (MDataAlt pairC) [xB, yB] (MVar (binderIdent xB))]

-- | Empty binding group.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
emptyModule :: MstgModule
emptyModule = fuzzModule "NEmpty" [MBindGroup False []]

-- | Recursive-call node violating the @1 <= maxDepth <= 64@ bound.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
depthModule :: MstgModule
depthModule =
  fuzzModule "NDepth" [MBindGroup False [topThunk fuzzEntry [intR] (MPureRecCall fuzzEntry [] 0 [])]]

-- | Negative: every ill-formed module is refused by 'MstgLint'.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
negIllFormed :: IO Bool
negIllFormed = do
  r1 <- runCheck "negative (-) unbound variable refused" (hasLint unboundModule)
  r2 <- runCheck "negative (-) duplicate top binder refused" (hasLint dupeModule)
  r3 <- runCheck "negative (-) constructor arity mismatch refused" (hasLint arityModule)
  r4 <- runCheck "negative (-) noncanonical literal refused" (hasLint spellingModule)
  r5 <- runCheck "negative (-) alt binder rep mismatch refused" (hasLint repModule)
  r6 <- runCheck "negative (-) empty binding group refused" (hasLint emptyModule)
  r7 <- runCheck "negative (-) recursive-call depth bound refused" (hasLint depthModule)
  return (and [r1, r2, r3, r4, r5, r6, r7])

-- | Negative: the bisector refuses ill-formed input instead of blaming
-- a pass.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
negBisectDirty :: IO Bool
negBisectDirty =
  runCheck
    "negative (-) bisector refuses ill-formed input"
    (bisectFailingPass allPasses unboundModule == Nothing)

-- Main: the mandatory triad in one suite.
-- See Note [Metamorphic MSTG Pass-Commutation Fuzzing].
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  putStrLn "mstg metamorphic fuzz: 600 seeded programs, 6 passes, triad suite"
  rDia <- regDiamond
  rUnused <- regUnused
  rBottom <- regBottom
  rFuel <- regFuel
  rGrinRec <- regGrinRecursion
  rGrinPos <- posGrinRecursion
  rGrinNeg <- negGrinUnknown
  rPos <- runPositive
  rBuggy <- negBuggy
  rIll <- negIllFormed
  rDirty <- negBisectDirty
  let results = [rDia, rUnused, rBottom, rFuel, rGrinRec, rGrinPos, rGrinNeg, rPos, rBuggy, rIll, rDirty]
  putStrLn ("fuzz checks: " ++ show (countTrue results) ++ "/" ++ show (length results) ++ " passed")
  if and results then exitSuccess else exitFailure
