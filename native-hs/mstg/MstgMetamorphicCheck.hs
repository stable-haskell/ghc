-- SPDX-License-Identifier: Apache-2.0
-- | Metamorphic @MSTG 3.0@ optimizer check: @-dmstg-lint@ cleanliness
-- plus 'MstgEval' semantics equivalence across every 'MstgOptGeneral'
-- pass, over @400@ deterministically seeded programs, with corrupt,
-- cyclic and truncated negative mutations refused fail-closed.
--
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
--
-- The suite depends only on the existing @mstg-ir@ modules and
-- @base@\/@containers@.
module Main (main) where

import qualified Data.Set as Set
import MstgAst
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgLint (lintErrors)
import MstgOptGeneral
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)

-- Note [Mmc Metamorphic Lint and Equivalence Fuzzing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A deterministic seeded generator ('Seed', 'Gen') builds @400@ lint-clean
-- 'MstgModule' programs (ten template families times forty seeds) over
-- one shared table set (single-constructor 'PairT', multi-constructor
-- 'ListT'\/'BoolT'): arithmetic diamonds, nested capturing closures,
-- multi-way case trees, countdown recursion, even\/odd mutual recursion,
-- shared-thunk demand mixes, constructor scrutinee pipelines, shared
-- multi-argument callees, manifest-constructor scrutiny,
-- manifest-literal scrutiny, and single-site known-tag constructor
-- projection (seed-selected 'M3' single-head and 'M9' cell-binding
-- variants whose manifest cells are scrutinized once with dead fields
-- dropped). Fresh locals come from the seed stream,
-- top-level binders are unit\/module-qualified globals, every
-- nonrecursive group holds exactly one binding, and literal spellings are
-- canonical, so every module is 'MstgLint'-clean by construction; the
-- oracle re-checks that.
--
-- The metamorphic oracle ('checkProgram') lints the input once, snapshots
-- the 'MstgEval' outcome, then runs each of the six 'MstgOptGeneral' pass
-- bodies in isolation ('lambdaLift', 'contify', 'strictFusion' with R1
-- producer inline, R2 accumulator sinking, R3 case-of-known-value
-- elimination, R4 case-of-case default floating, and R5 strict
-- constructor projection, 'generalWorkerTier'
-- at the @jvm25@ profile, 'grinEvalDevirt' and 'demandProducerClone' at
-- their default flags), demanding lint cleanliness after every pass and
-- exact outcome equality ('eval before == eval after'). The evaluator's
-- own bounded fuel classifies divergence as a value ('Left'), so the
-- oracle never hangs. 'countCaseKnownSites' reports the R3 elimination
-- sites, 'countCaseDefaultFloatSites' the R4 floating sites, and
-- 'countStrictConProjSites' the R5 projection sites present
-- across the seeded inputs, proving all three tightenings are exercised.
--
-- Negative mutations ('negatives') are corrupt (unknown constructor,
-- noncanonical literal, out-of-range selector, illegal recursion depth,
-- case alternative arity mismatch), cyclic (a forced self-referential
-- blackhole), duplicated (a repeated top-level binder, an unbound
-- variable reference), ill-typed (a matching literal alternative that
-- binds variables, which 'MstgEval' refuses), or truncated (a valid
-- module evaluated at a missing entry) inputs. Each must fail closed: a
-- nonempty 'lintErrors' list or an evaluator 'Left', never a crash or a
-- hang.

-- Deterministic seeds and the generator monad.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].

-- | Deterministic 64-bit seed; successive draws come from 'seedNext'.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
newtype Seed = Seed Integer

-- | One full-period LCG step modulo @2^64@ (Knuth MMIX constants).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
seedNext :: Seed -> (Integer, Seed)
seedNext (Seed s) = (v, Seed v)
  where
    v = (s * 6364136223846793005 + 1442695040888963407) `mod` 18446744073709551616

-- | Minimal deterministic generator monad over 'Seed'.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
newtype Gen a = Gen (Seed -> (a, Seed))

-- | Run a generator against a concrete seed.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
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

-- | Uniform draw from @[0, bound)@; every caller passes a positive bound.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genBelow :: Integer -> Gen Integer
genBelow bound = Gen (\s -> case seedNext s of (v, s2) -> (v `mod` bound, s2))

-- Shared vocabulary: identities, representations, tables, builders.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].

-- | Global @v@-namespace identity in the checker unit.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
g :: String -> MstgIdent
g name = MstgIdent (Just "mmc") (Just "Mmc") "v" name Nothing Nothing

intR :: MstgRep
intR = MstgRep "int"

liftedR :: MstgRep
liftedR = MstgRep "lifted"

pairC, nilC, consC, falseC, trueC :: MstgIdent
pairC = MstgIdent (Just "mmc") (Just "Mmc") "d" "Pair" Nothing Nothing
nilC = MstgIdent (Just "mmc") (Just "Mmc") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just "mmc") (Just "Mmc") "d" "Cons" Nothing Nothing
falseC = MstgIdent (Just "mmc") (Just "Mmc") "d" "False" Nothing Nothing
trueC = MstgIdent (Just "mmc") (Just "Mmc") "d" "True" Nothing Nothing

pairT, listT, boolT :: MstgIdent
pairT = MstgIdent (Just "mmc") (Just "Mmc") "t" "PairT" Nothing Nothing
listT = MstgIdent (Just "mmc") (Just "Mmc") "t" "ListT" Nothing Nothing
boolT = MstgIdent (Just "mmc") (Just "Mmc") "t" "BoolT" Nothing Nothing

-- | Shared constructor tables.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
mmcDataCons :: [MstgDataCon]
mmcDataCons =
  [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon nilC listT 1 0 (FieldReps [])
  , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
  , MstgDataCon falseC boolT 1 0 (FieldReps [])
  , MstgDataCon trueC boolT 2 0 (FieldReps [])
  ]

-- | Shared tycon tables matching 'mmcDataCons'.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
mmcTyCons :: [MstgTyCon]
mmcTyCons =
  [ MstgTyCon pairT [(pairC, 1)]
  , MstgTyCon listT [(nilC, 1), (consC, 2)]
  , MstgTyCon boolT [(falseC, 1), (trueC, 2)]
  ]

-- | Every generated module evaluates this top-level entry applied to no
-- arguments. See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
mmcEntry :: MstgIdent
mmcEntry = g "wMmcMain"

-- | Canonical decimal literal argument.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
numArg :: String -> Integer -> MstgArg
numArg rep n = MLitArg (NumberLit rep (show n))

-- | Canonical decimal literal.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
numLit :: String -> Integer -> MstgLit
numLit rep n = NumberLit rep (show n)

-- | Exact @v@-namespace globals free in a top-level closure body.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
freeTop :: [MstgBinder] -> MstgExpr -> [MstgIdent]
freeTop params body =
  Set.toList
    (Set.filter isValueGlobal (freeVarsExprSet body `Set.difference` Set.fromList (map binderIdent params)))
  where
    isValueGlobal ident = miNamespace ident == "v" && not (isLocalIdent ident)

-- | Exact @v@-namespace free variables of a nested closure body.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
freeNested :: [MstgBinder] -> MstgExpr -> [MstgIdent]
freeNested params body =
  Set.toList
    (Set.filter isValueRef (freeVarsExprSet body `Set.difference` Set.fromList (map binderIdent params)))
  where
    isValueRef ident = miNamespace ident == "v" && (isLocalIdent ident || miModule ident /= Nothing)

-- | Top-level function binding with an exact free list.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
topClosure :: MstgIdent -> [MstgRep] -> [MstgBinder] -> MstgExpr -> MstgBind
topClosure ident reps params body =
  MstgBind
    (MstgBinder ident reps (Just False))
    (MClosure "reentrant" "current" (freeTop params body) params body Nothing Nothing)

-- | Top-level thunk binding.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
topThunk :: MstgIdent -> [MstgRep] -> MstgExpr -> MstgBind
topThunk ident reps body = MstgBind (MstgBinder ident reps (Just False)) (MThunk body)

-- | Nested closure right-hand side with an exact free list.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
nestClosure :: [MstgBinder] -> MstgExpr -> MstgRhs
nestClosure params body =
  MClosure "reentrant" "current" (freeNested params body) params body Nothing Nothing

-- | Module envelope shared by every generated program.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
mmcModule :: String -> [MstgItem] -> MstgModule
mmcModule name items =
  MstgModule "mmc" name "jvm25" "3.0" [] [] mmcDataCons mmcTyCons [] items

-- Seeded choices and fresh binders.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].

-- | Small natural @[0, 9]@.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genSmall :: Gen Integer
genSmall = genBelow 10

-- | Countdown step @[1, 3]@.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genStep :: Gen Integer
genStep = do
  n <- genBelow 3
  return (n + 1)

-- | Loop bound multiplier @[2, 4]@.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genMult :: Gen Integer
genMult = do
  n <- genBelow 3
  return (n + 2)

-- | Arithmetic primop name.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genArithOp :: Gen String
genArithOp = do
  i <- genBelow 3
  return (if i == 0 then "+#" else if i == 1 then "-#" else "*#")

-- | Comparison primop name.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genCmpOp :: Gen String
genCmpOp = do
  i <- genBelow 4
  return (if i == 0 then "==#" else if i == 1 then "<#" else if i == 2 then ">#" else "/=#")

-- | Representation name: @int@ or @word@ (the evaluator treats both as
-- integers; the spelling exercises the @Word#@ lane through lint and the
-- worker analysis).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genRepName :: Gen String
genRepName = do
  i <- genBelow 2
  return (if i == 0 then "int" else "word")

-- | Case alternatives over a 'PairT' scrutinee with a closed default body.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genPairAlts :: MstgBinder -> MstgBinder -> MstgExpr -> MstgExpr -> Gen [MstgAlt]
genPairAlts xB yB branch defBody = do
  useDefault <- genBelow 2
  return
    ( if useDefault == 0
        then [MstgAlt (MDataAlt pairC) [xB, yB] branch]
        else [MstgAlt (MDataAlt pairC) [xB, yB] branch, MstgAlt MDefaultAlt [] defBody]
    )

-- | Fresh local binder; the seed stream doubles as the uniqueness supply.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
freshB :: String -> MstgRep -> Gen MstgBinder
freshB base rep = Gen (\s -> case seedNext s of (v, s2) -> (MstgBinder (localIdent base v) [rep] Nothing, s2))

-- Template family M1: arithmetic diamond over a shared let.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM1 :: Gen MstgModule
genM1 = do
  repName <- genRepName
  op1 <- genArithOp
  op2 <- genArithOp
  a <- genSmall
  b <- genSmall
  x <- freshB "x" (MstgRep repName)
  let rep = MstgRep repName
      prod = MOp (MPrimOp op1) [numArg repName (a + 1), numArg repName (b + 2)] [rep] Nothing
      leaf = MOp (MPrimOp op2) [MVarArg (binderIdent x), MVarArg (binderIdent x)] [rep] Nothing
  wrap <- genBelow 3
  let prodWrapped =
        if wrap == 0
          then prod
          else if wrap == 1 then MTick "prof" prod else MChargeBytes 7 prod
      body = MLet False [MstgBind x (MThunk prodWrapped)] leaf
  return (mmcModule "M1" [MBindGroup False [topThunk mmcEntry [rep] body]])

-- Template family M2: nested capturing closure applied at saturated sites.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM2 :: Gen MstgModule
genM2 = do
  repName <- genRepName
  op <- genArithOp
  k <- genSmall
  p <- freshB "p" (MstgRep repName)
  q <- freshB "q" (MstgRep repName)
  inner <- freshB "w" liftedR
  let rep = MstgRep repName
      addIdent = g "wMmcAdd"
      innerBody = MOp (MPrimOp op) [MVarArg (binderIdent p), MVarArg (binderIdent q)] [rep] Nothing
      outerBody =
        MLet
          False
          [MstgBind inner (nestClosure [q] innerBody)]
          (MApp (binderIdent inner) [numArg repName (k + 1)])
      addBind = topClosure addIdent [rep] [p] outerBody
      mainBody = MApp addIdent [numArg repName (k + 2)]
  return (mmcModule "M2" [MBindGroup False [addBind], MBindGroup False [topThunk mmcEntry [rep] mainBody]])

-- Template family M3: two-cell list spine with nested scrutiny. The
-- default-first ordering variant holds a single matching head over the
-- outer cell, so it is additionally an R5 'strictConProjBind' site.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM3 :: Gen MstgModule
genM3 = do
  h1 <- genSmall
  h2 <- genSmall
  op <- genArithOp
  c1 <- freshB "c1" liftedR
  c2 <- freshB "c2" liftedR
  s1 <- freshB "s" liftedR
  s2 <- freshB "s" liftedR
  x <- freshB "x" liftedR
  xs <- freshB "xs" liftedR
  y <- freshB "y" liftedR
  ys <- freshB "ys" liftedR
  useDefault <- genBelow 2
  let nilIdent = g "wMmcNil"
      nilBind = MstgBind (MstgBinder nilIdent [liftedR] (Just False)) (MConRhs "singleton" nilC [] Nothing)
      innerCase =
        MCase
          (MVar (binderIdent xs))
          s2
          (MAlgAlt listT)
          [ MstgAlt (MDataAlt nilC) [] (MVar (binderIdent x))
          , MstgAlt
              (MDataAlt consC)
              [y, ys]
              (MOp (MPrimOp op) [MVarArg (binderIdent x), MVarArg (binderIdent y)] [intR] Nothing)
          ]
      outerAlts =
        if useDefault == 0
          then
            [ MstgAlt (MDataAlt nilC) [] (MLit (numLit "int" 0))
            , MstgAlt (MDataAlt consC) [x, xs] innerCase
            ]
          else
            [ MstgAlt (MDataAlt consC) [x, xs] innerCase
            , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
            ]
      spine =
        MLet
          False
          [MstgBind c1 (MConRhs "reentrant" consC [numArg "int" (h1 + 1), MVarArg nilIdent] Nothing)]
          ( MLet
              False
              [MstgBind c2 (MConRhs "reentrant" consC [numArg "int" (h2 + 2), MVarArg (binderIdent c1)] Nothing)]
              (MCase (MVar (binderIdent c2)) s1 (MAlgAlt listT) outerAlts)
          )
  return (mmcModule "M3" [MBindGroup False [nilBind], MBindGroup False [topThunk mmcEntry [intR] spine]])

-- Template family M4: two-argument accumulator countdown recursion.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM4 :: Gen MstgModule
genM4 = do
  repName <- genRepName
  step <- genStep
  mult <- genMult
  nB <- freshB "n" (MstgRep repName)
  aB <- freshB "a" (MstgRep repName)
  sB <- freshB "s" (MstgRep repName)
  n1B <- freshB "n1" (MstgRep repName)
  a1B <- freshB "a1" (MstgRep repName)
  let rep = MstgRep repName
      bound = step * mult
      fIdent = g "wMmcAcc"
      decN = MOp (MPrimOp "-#") [MVarArg (binderIdent nB), numArg repName step] [rep] Nothing
      incA = MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent nB)] [rep] Nothing
      loopBody =
        MCase
          (MVar (binderIdent nB))
          sB
          (MPrimAlt rep)
          [ MstgAlt (MLitAlt (numLit repName 0)) [] (MVar (binderIdent aB))
          , MstgAlt
              MDefaultAlt
              []
              ( MLet
                  False
                  [MstgBind n1B (MThunk decN)]
                  (MLet False [MstgBind a1B (MThunk incA)] (MApp fIdent [MVarArg (binderIdent n1B), MVarArg (binderIdent a1B)]))
              )
          ]
      fBind = topClosure fIdent [rep] [nB, aB] loopBody
      mainBody = MApp fIdent [numArg repName bound, numArg repName 0]
  return (mmcModule "M4" [MBindGroup False [fBind], MBindGroup False [topThunk mmcEntry [rep] mainBody]])

-- Template family M5: even\/odd mutual recursion over 'BoolT'.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM5 :: Gen MstgModule
genM5 = do
  mult <- genMult
  nE <- freshB "n" intR
  sE <- freshB "s" intR
  n1E <- freshB "n1" intR
  nO <- freshB "n" intR
  sO <- freshB "s" intR
  n1O <- freshB "n1" intR
  sM <- freshB "s" liftedR
  let bound = 2 * mult
      evenIdent = g "wMmcEven"
      oddIdent = g "wMmcOdd"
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
      evenBind = topClosure evenIdent [liftedR] [nE] (mkBody oddIdent trueC nE sE n1E)
      oddBind = topClosure oddIdent [liftedR] [nO] (mkBody evenIdent falseC nO sO n1O)
      mainBody =
        MCase
          (MApp evenIdent [numArg "int" bound])
          sM
          (MAlgAlt boolT)
          [ MstgAlt (MDataAlt trueC) [] (MLit (numLit "int" 1))
          , MstgAlt (MDataAlt falseC) [] (MLit (numLit "int" 0))
          ]
  return
    ( mmcModule
        "M5"
        [ MBindGroup True [evenBind, oddBind]
        , MBindGroup False [topThunk mmcEntry [intR] mainBody]
        ]
    )

-- Template family M6: shared-thunk demand mix under a strict case.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM6 :: Gen MstgModule
genM6 = do
  repName <- genRepName
  op <- genArithOp
  a <- genSmall
  b <- genSmall
  t <- freshB "t" (MstgRep repName)
  s <- freshB "s" (MstgRep repName)
  let rep = MstgRep repName
      prod = MOp (MPrimOp op) [numArg repName (a + 3), numArg repName (b + 4)] [rep] Nothing
      body =
        MLet
          False
          [MstgBind t (MThunk prod)]
          ( MCase
              (MVar (binderIdent t))
              s
              (MPrimAlt rep)
              [ MstgAlt (MLitAlt (numLit repName 0)) [] (MVar (binderIdent t))
              , MstgAlt MDefaultAlt [] (MOp (MPrimOp "+#") [MVarArg (binderIdent t), MVarArg (binderIdent s)] [rep] Nothing)
              ]
          )
  return (mmcModule "M6" [MBindGroup False [topThunk mmcEntry [rep] body]])

-- Template family M7: pair construction scrutinized by a comparison case.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM7 :: Gen MstgModule
genM7 = do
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
  let mkIdent = g "wMmcPair"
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
        MCase
          (MOp (MPrimOp cmp) [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing)
          sC
          (MPrimAlt intR)
          [ MstgAlt (MLitAlt (numLit "int" 1)) [] leaf
          , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
          ]
  alts <- genPairAlts xB yB branch (MLit (numLit "int" 0))
  let mainBody = MCase scrut sB (MAlgAlt pairT) alts
  return (mmcModule "M7" [MBindGroup False [mkBind], MBindGroup False [topThunk mmcEntry [intR] mainBody]])

-- Template family M8: shared multi-argument callee at saturated sites.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM8 :: Gen MstgModule
genM8 = do
  repName <- genRepName
  a <- genSmall
  b <- genSmall
  c <- genSmall
  d <- genSmall
  p <- freshB "p" (MstgRep repName)
  q <- freshB "q" (MstgRep repName)
  ls <- freshB "l" (MstgRep repName)
  rs <- freshB "r" (MstgRep repName)
  let rep = MstgRep repName
      fIdent = g "wMmcMulAdd"
      fBind =
        topClosure
          fIdent
          [rep]
          [p, q]
          ( MOp
              (MPrimOp "+#")
              [ MVarArg (binderIdent p), MVarArg (binderIdent q) ]
              [rep]
              Nothing
          )
      leftCall = MApp fIdent [numArg repName (a + 1), numArg repName (b + 1)]
      rightCall = MApp fIdent [numArg repName (c + 2), numArg repName (d + 2)]
      combined =
        MLet
          False
          [MstgBind ls (MThunk leftCall)]
          (MLet False [MstgBind rs (MThunk rightCall)] (MOp (MPrimOp "+#") [MVarArg (binderIdent ls), MVarArg (binderIdent rs)] [rep] Nothing))
  return (mmcModule "M8" [MBindGroup False [fBind], MBindGroup False [topThunk mmcEntry [rep] combined]])

-- Template family M9: case over a manifest constructor scrutinee
-- (exercises strict-fusion R3 'caseKnownValue'). A manifest 'PairT'
-- application is scrutinized with the unique matching data head plus an
-- optional dead default; seed-selected variants thread the producer
-- through a single-use thunk (R1+R3 cascade), wrap the constructor
-- case in a default-only outer case (an R4 'caseDefaultFloat' site
-- whose moved body carries its own manifest literal R3 site), or bind
-- the cell in a single-use non-recursive let scrutinized once at its
-- known tag (an R5 'strictConProjBind' site whose dead field is
-- dropped), so every variant keeps at least one firing R3 or R5 site
-- with a dead case binder.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM9 :: Gen MstgModule
genM9 = do
  op <- genArithOp
  a <- genSmall
  b <- genSmall
  x <- freshB "x" liftedR
  y <- freshB "y" liftedR
  s <- freshB "s" liftedR
  t <- freshB "t" liftedR
  s2 <- freshB "s" intR
  pCell <- freshB "p" liftedR
  let leaf = MOp (MPrimOp op) [MVarArg (binderIdent x), MVarArg (binderIdent y)] [intR] Nothing
  outerAlts <- genPairAlts x y leaf (MLit (numLit "int" 0))
  let scrut = MCon pairC [numArg "int" (a + 1), numArg "int" (b + 2)]
      direct = MCase scrut s (MAlgAlt pairT) outerAlts
      -- Closed manifest literal case riding as the moved body of the
      -- R4 nesting variant: mentions no branch binders, so the float
      -- capture gate passes and the body is itself an R3 site.
      -- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
      closedLeaf =
        MOp (MPrimOp op) [numArg "int" (a + 1), numArg "int" (b + 2)] [intR] Nothing
      outerFloatBody =
        MCase
          (MLit (numLit "int" (a + 1)))
          s2
          (MPrimAlt intR)
          [ MstgAlt (MLitAlt (numLit "int" (a + 1))) [] closedLeaf
          , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
          ]
      -- R4 nesting variant: a default-only outer case over the
      -- single-branch manifest constructor case. The inner branch
      -- rebuilds the scrutinized pair from its fields (an R3 site that
      -- survives floating), so the variant contributes one R4 site and
      -- two R3 sites.
      -- See Note [Case-of-Case Default Floating].
      floatNest =
        MCase
          (MCase scrut s (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [x, y] rebuilt])
          t
          (MAlgAlt pairT)
          [MstgAlt MDefaultAlt [] outerFloatBody]
      rebuilt = MCon pairC [MVarArg (binderIdent x), MVarArg (binderIdent y)]
      -- R5 cell variant: the manifest pair lives in a single-use
      -- non-recursive cell binding scrutinized once at its known tag.
      -- The taken branch consumes only the first field, so the
      -- projection must drop the second field; the dead default is
      -- dropped with the dispatch. The leaf forces the surviving
      -- field, so weak-head-normal forms agree exactly.
      -- See Note [Strict Constructor Field Projection].
      projLeaf = MOp (MPrimOp op) [MVarArg (binderIdent x), numArg "int" (a + 1)] [intR] Nothing
      projAlts =
        [ MstgAlt (MDataAlt pairC) [x, y] projLeaf
        , MstgAlt MDefaultAlt [] (MLit (numLit "int" 0))
        ]
      projBody =
        MLet
          False
          [MstgBind pCell (MConRhs "reentrant" pairC [numArg "int" (a + 1), numArg "int" (b + 2)] Nothing)]
          (MCase (MVar (binderIdent pCell)) s (MAlgAlt pairT) projAlts)
  variant <- genBelow 4
  let body
        | variant == 0 = direct
        | variant == 1 =
            MLet
              False
              [MstgBind t (MThunk scrut)]
              (MCase (MVar (binderIdent t)) s (MAlgAlt pairT) outerAlts)
        | variant == 2 = floatNest
        | otherwise = projBody
  return (mmcModule "M9" [MBindGroup False [topThunk mmcEntry [intR] body]])

-- Template family M10: case over a manifest literal scrutinee
-- (exercises strict-fusion R3 'matchLitAlt'). A canonical literal is
-- scrutinized with the unique matching binderless head plus an
-- optional dead default; seed-selected variants thread the literal
-- through a single-use thunk (R1+R3 cascade) or place the dead
-- default first in source order. Every variant keeps at least one
-- firing R3 site with a dead case binder.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genM10 :: Gen MstgModule
genM10 = do
  repName <- genRepName
  op <- genArithOp
  n <- genSmall
  k <- genSmall
  s <- freshB "s" (MstgRep repName)
  t <- freshB "t" (MstgRep repName)
  let rep = MstgRep repName
      litN = numLit repName (n + 1)
      leaf = MOp (MPrimOp op) [numArg repName (n + 1), numArg repName (k + 2)] [rep] Nothing
      match = MstgAlt (MLitAlt litN) [] leaf
      defAlt = MstgAlt MDefaultAlt [] (MLit (numLit repName 0))
  useDefault <- genBelow 2
  variant <- genBelow 3
  let altsOrdered = if useDefault == 0 then [match] else [match, defAlt]
      body
        | variant == 0 = MCase (MLit litN) s (MPrimAlt rep) altsOrdered
        | variant == 1 =
            MLet
              False
              [MstgBind t (MThunk (MLit litN))]
              (MCase (MVar (binderIdent t)) s (MPrimAlt rep) altsOrdered)
        | otherwise = MCase (MLit litN) s (MPrimAlt rep) [defAlt, match]
  return (mmcModule "M10" [MBindGroup False [topThunk mmcEntry [rep] body]])

-- Program dispatcher: seed @i@ exercises family @(i mod 10)@, so @400@
-- consecutive seeds cover each of the ten families forty times.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
genProgram :: Integer -> Gen MstgModule
genProgram i = case i `mod` 10 of
  0 -> genM1
  1 -> genM2
  2 -> genM3
  3 -> genM4
  4 -> genM5
  5 -> genM6
  6 -> genM7
  7 -> genM8
  8 -> genM9
  _ -> genM10

-- Passes under test: every 'MstgOptGeneral' body, the gated pair at its
-- default flag.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
mmcPasses :: [(String, MstgModule -> MstgModule)]
mmcPasses =
  [ ("lambda-lift", lambdaLift)
  , ("contify", contify)
  , ("strict-fusion", strictFusion)
  , ("general-worker-tier", generalWorkerTier jvm25Profile)
  , ("grin-eval-devirt", grinEvalDevirt moGrinEvalDevirt)
  , ("demand-producer-clone", demandProducerClone moDemandProducerClone)
  ]

-- Metamorphic oracle: lint the input once, snapshot the evaluator outcome,
-- then demand lint cleanliness and outcome equality after every pass.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
checkProgram :: MstgModule -> [String]
checkProgram mm = case lintErrors mm of
  (_ : _) -> ["input module fails -dmstg-lint"]
  [] -> concatMap (checkPass before) mmcPasses
  where
    before = evalModule mm mmcEntry []
    checkPass pre (name, f) =
      let mm2 = f mm
       in case lintErrors mm2 of
            (_ : _) -> ["pass " ++ name ++ ": -dmstg-lint fails after"]
            [] ->
              if evalModule mm2 mmcEntry [] == pre
                then []
                else ["pass " ++ name ++ ": eval mismatch (before " ++ showOutcome pre ++ ")"]

-- | Render an evaluator outcome for failure reports.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
showOutcome :: Either EvalError EvalValue -> String
showOutcome (Left (EvalError msg)) = "Left " ++ take 80 msg
showOutcome (Right val) = "Right " ++ take 80 (show val)

-- Negative mutations: each must fail closed (nonempty 'lintErrors' or an
-- evaluator 'Left'), never crash or hang.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
negatives :: [(String, MstgModule, Bool)]
negatives =
  [ ("unknown-constructor", corruptCon, False)
  , ("duplicate-top-binder", dupeBinder, False)
  , ("unbound-variable", unboundVar, False)
  , ("noncanonical-literal", badLiteral, False)
  , ("selector-out-of-range", badSelector, False)
  , ("rec-depth-zero", badDepth, False)
  , ("case-alt-arity-mismatch", badCaseArity, False)
  , ("case-lit-alt-binds", badLitBinds, True)
  , ("forced-blackhole", blackhole, True)
  , ("truncated-missing-entry", truncated, True)
  ]
  where
    corruptCon =
      mmcModule "N1" [MBindGroup False [topThunk mmcEntry [intR] (MCon ghostC [])]]
    ghostC = MstgIdent (Just "mmc") (Just "Mmc") "d" "Ghost" Nothing Nothing
    dupeBinder =
      mmcModule
        "N2"
        [ MBindGroup False [topThunk mmcEntry [intR] (MLit (numLit "int" 1))]
        , MBindGroup False [topThunk mmcEntry [intR] (MLit (numLit "int" 2))]
        ]
    unboundVar =
      mmcModule "N3" [MBindGroup False [topThunk mmcEntry [intR] (MVar (localIdent "ghost" 999))]]
    badLiteral =
      mmcModule "N4" [MBindGroup False [topThunk mmcEntry [intR] (MLit (NumberLit "int" "007"))]]
    badSelector =
      mmcModule "N5" [MBindGroup False [MstgBind (MstgBinder mmcEntry [intR] (Just False)) (MSelector 7 pairC (MLitArg (numLit "int" 1)))]]
    badDepth =
      mmcModule "N6" [MBindGroup False [topThunk mmcEntry [intR] (MPureRecCall (g "wMmcSelf") [] 0 [intR])]]
    -- A known-constructor scrutiny whose data head binds one variable
    -- against two fields: the arity gate in 'matchDataAlt' refuses it,
    -- and '-dmstg-lint' rejects the module first (fail closed).
    badCaseArity =
      let sN = MstgBinder (localIdent "s" 9100) [liftedR] Nothing
          xN = MstgBinder (localIdent "x" 9101) [liftedR] Nothing
       in mmcModule
            "N9"
            [ MBindGroup
                False
                [ topThunk
                    mmcEntry
                    [intR]
                    ( MCase
                        (MCon pairC [numArg "int" 1, numArg "int" 2])
                        sN
                        (MAlgAlt pairT)
                        [MstgAlt (MDataAlt pairC) [xN] (MVar (binderIdent xN))]
                    )
                ]
            ]
    -- A known-literal scrutiny whose matching head binds a variable:
    -- lint-clean, but 'MstgEval' throws ("literal alternative binds no
    -- variables") and 'matchLitAlt' refuses it (fail closed).
    badLitBinds =
      let sN = MstgBinder (localIdent "s" 9200) [intR] Nothing
          bN = MstgBinder (localIdent "b" 9201) [intR] Nothing
       in mmcModule
            "N10"
            [ MBindGroup
                False
                [ topThunk
                    mmcEntry
                    [intR]
                    ( MCase
                        (MLit (numLit "int" 5))
                        sN
                        (MPrimAlt intR)
                        [MstgAlt (MLitAlt (numLit "int" 5)) [bN] (MVar (binderIdent bN))]
                    )
                ]
            ]
    loopB = MstgBinder (localIdent "wLoop" 1) [liftedR] Nothing
    blackhole =
      mmcModule
        "N7"
        [ MBindGroup
            False
            [ topThunk
                mmcEntry
                [liftedR]
                (MLet True [MstgBind loopB (MThunk (MVar (binderIdent loopB)))] (MVar (binderIdent loopB)))
            ]
        ]
    truncated =
      mmcModule "N8" [MBindGroup False [topThunk (g "wMmcOther") [intR] (MLit (numLit "int" 1))]]

-- | Check one negative: fail-closed means lint errors or evaluator refusal.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
checkNegative :: (String, MstgModule, Bool) -> [String]
checkNegative (name, mm, evalNeg)
  | not (null (lintErrors mm)) = []
  | evalNeg = case evalModule mm mmcEntry [] of
      Left _ -> []
      Right val -> ["negative " ++ name ++ ": evaluated to " ++ take 60 (show val)]
  | otherwise = ["negative " ++ name ++ ": passed -dmstg-lint and is not an eval negative"]

-- | Number of seeded programs (ten families times forty seeds).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
numPrograms :: Integer
numPrograms = 400

-- | Seed base; family @(base + i) mod 8@ keeps dispatch stable.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
seedBase :: Integer
seedBase = 20261127

-- | Run seed @i@ through the oracle, tagging failures with the seed.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
checkSeed :: Integer -> [String]
checkSeed i =
  let (mm, _) = runGen (genProgram i) (Seed (seedBase + i))
   in map (\msg -> "seed " ++ show i ++ ": " ++ msg) (checkProgram mm)

-- | Usage text for the 'Main' driver entry point.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
usageText :: String
usageText = "usage: mstg-mmc-check [--help]"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    (_ : _) | args /= ["--help"] -> do
      hPutStrLn stderr ("mmc: unknown arguments (see --help): " ++ unwords (take 4 args))
      exitFailure
    ["--help"] -> putStrLn usageText
    _ -> runSuite

-- | Total R3 elimination sites across the seeded inputs, proving the
-- tightening is exercised (not merely present).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
totalCaseKnownSites :: Int
totalCaseKnownSites =
  sum
    [ countCaseKnownSites mm
    | i <- [0 .. numPrograms - 1]
    , let (mm, _) = runGen (genProgram i) (Seed (seedBase + i))
    ]

-- | Total R4 floating sites across the seeded inputs, proving the
-- case-of-case reassociation is exercised (not merely present).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
-- See Note [Case-of-Case Default Floating].
totalCaseDefaultFloatSites :: Int
totalCaseDefaultFloatSites =
  sum
    [ countCaseDefaultFloatSites mm
    | i <- [0 .. numPrograms - 1]
    , let (mm, _) = runGen (genProgram i) (Seed (seedBase + i))
    ]

-- | Total R5 projection sites across the seeded inputs, proving the
-- strict constructor projection is exercised (not merely present).
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
-- See Note [Strict Constructor Field Projection].
totalStrictConProjSites :: Int
totalStrictConProjSites =
  sum
    [ countStrictConProjSites mm
    | i <- [0 .. numPrograms - 1]
    , let (mm, _) = runGen (genProgram i) (Seed (seedBase + i))
    ]

-- | Run the full metamorphic suite: seeded positives plus negatives.
-- See Note [Mmc Metamorphic Lint and Equivalence Fuzzing].
runSuite :: IO ()
runSuite = do
  let progFails = concatMap checkSeed [0 .. numPrograms - 1]
      negFails = concatMap checkNegative negatives
      failures = progFails ++ negFails
  putStrLn ("mmc: " ++ show numPrograms ++ " programs x " ++ show (length mmcPasses) ++ " passes, " ++ show (length negatives) ++ " negatives")
  putStrLn ("mmc: case-known sites: " ++ show totalCaseKnownSites)
  putStrLn ("mmc: case-default-float sites: " ++ show totalCaseDefaultFloatSites)
  putStrLn ("mmc: strict-con-proj sites: " ++ show totalStrictConProjSites)
  case failures of
    [] -> do
      putStrLn "mmc: PASS (lint before/after every pass, eval equivalence, negatives fail closed)"
      exitSuccess
    _ -> do
      mapM_ putStrLn (take 20 failures)
      putStrLn ("mmc: FAIL (" ++ show (length failures) ++ " failures)")
      exitFailure
