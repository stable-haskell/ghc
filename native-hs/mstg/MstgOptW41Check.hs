-- SPDX-License-Identifier: Apache-2.0
-- | @MstgOptW41Check@: focused acceptance suite for Wave 41
-- @iso-w41-05@ (summary-guided GRIN @eval@ devirtualization) and
-- @iso-w41-06@ (split @f$cpr@ \/ @f$strictFields@ producer cloning) in
-- 'MstgOptGeneral'.
--
-- Every group follows the mandatory @INV-QUAL-007@ @+@ \/ @-@ \/
-- regression triad in the same suite:
--
-- * regression leg: non-termination\/exception-order safety (a
--   strictly-demanded-field clone must refuse to reorder @loop@
--   before @error@) and call-by-need sharing preservation (a shared
--   thunk is evaluated at most once with devirtualization active).
-- * positive (@+@) leg: valid 1\/2\/3-target GRIN devirtualization,
--   valid @f$cpr@ outer-box unboxing, and valid @f$strictFields@
--   strict-across-all-arms cloning — each @-dmstg-lint@ clean and
--   'MstgEval'-identical.
-- * negative (@-@) leg: @> 3@ targets, @UNKNOWN_EXTERNAL@ boundaries,
--   partial-arm demand, and intervening @catch#@\/@IO@ effects are all
--   deterministically refused (no rewrite, identical IR).
module Main (main) where

import Data.List (isInfixOf, sort)
import MstgAst
import MstgEval (EvalValue (..), evalModule, evalModuleCount)
import MstgLint (LintError (..), lintModule)
import MstgOptGeneral
import System.Exit (exitFailure, exitSuccess)

-- Harness.
--
-- Each check prints @PASS@\/@FAIL@ with its name and contributes to the
-- process exit code, mirroring the 'MstgCheck' convention.

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- Fixture vocabulary (mirrors 'MstgCheck', self-contained).

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "W41") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

pairC, pairT :: MstgIdent
pairC = MstgIdent (Just "test") (Just "W41") "d" "Pair" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "W41") "t" "PairT" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])]
  , [MstgTyCon pairT [(pairC, 1)]]
  )

fixtureModule :: String -> [MstgItem] -> MstgModule
fixtureModule name items =
  MstgModule "test" name "jvm25" "2.2-draft" [] [] datacons tycons [] items
  where
    (datacons, tycons) = fixtureTables

closure0 :: MstgIdent -> MstgExpr -> MstgBind
closure0 ident body =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MClosure "reentrant" "current" [] [] body Nothing Nothing)

litInt :: Integer -> MstgArg
litInt n = MLitArg (NumberLit "int" (show n))

casePair :: MstgExpr -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr -> MstgExpr
casePair scrut scrutB aB bB rhs =
  MCase scrut scrutB (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [aB, bB] rhs]

isClean :: MstgModule -> Bool
isClean mm = lintModule mm == Right ()

topIdentsOf :: MstgModule -> [MstgIdent]
topIdentsOf mm =
  [binderIdent binder | MBindGroup _ binds <- mstgItems mm, MstgBind binder _ <- binds]

sibOf :: MstgIdent -> String -> MstgIdent
sibOf fun suffix =
  MstgIdent (miUnit fun) (miModule fun) (miNamespace fun) (miName fun ++ suffix) (miParent fun) Nothing

-- | Top-level group shapes @(recursive, binder identities)@ in order.
groupShapes :: MstgModule -> [(Bool, [MstgIdent])]
groupShapes mm =
  [ (rec, [binderIdent binder | MstgBind binder _ <- binds])
  | MBindGroup rec binds <- mstgItems mm
  ]

-- | Every nonrecursive group holds exactly one binding (the
-- 'MstgLint.lintGroup' contract clones must not violate).
nonrecSingletonOk :: MstgModule -> Bool
nonrecSingletonOk mm = all ok (groupShapes mm)
  where
    ok (False, binds) = length binds == 1
    ok (True, _) = True

grinTexts :: MstgModule -> [String]
grinTexts mm = [text | (key, text) <- mstgAdvisory mm, key == "grin-eval-devirt"]

cloneTexts :: MstgModule -> [String]
cloneTexts mm = [text | (key, text) <- mstgAdvisory mm, key == "producer-clone"]

bindBodyOf :: MstgModule -> MstgIdent -> Maybe MstgExpr
bindBodyOf mm ident = goItems (mstgItems mm)
  where
    goItems [] = Nothing
    goItems (MBindGroup _ binds : rest) = case goBinds binds of
      Nothing -> goItems rest
      found -> found
    goItems (MStringItem _ _ : rest) = goItems rest
    goBinds [] = Nothing
    goBinds (MstgBind binder rhs : rest)
      | binderIdent binder == ident = case rhs of
          MClosure _ _ _ _ body _ _ -> Just body
          MThunk body -> Just body
          MSingleEntry body -> Just body
          _ -> Nothing
      | otherwise = goBinds rest

-- | Every @MApp@ callee in direct @MCase@ scrutinee position.
scrutCallees :: MstgModule -> [MstgIdent]
scrutCallees mm = concatMap goItem (mstgItems mm)
  where
    goItem (MBindGroup _ binds) = concatMap (\(MstgBind _ rhs) -> goRhs rhs) binds
    goItem (MStringItem _ _) = []
    goRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> goExpr body
      MThunk body -> goExpr body
      MSingleEntry body -> goExpr body
      _ -> []
    goExpr expr = case expr of
      MCase (MApp fun _) _ _ alts -> fun : concatMap (\(MstgAlt _ _ rhs) -> goExpr rhs) alts
      MCase scrut _ _ alts -> goExpr scrut ++ concatMap (\(MstgAlt _ _ rhs) -> goExpr rhs) alts
      MLet _ binds body -> concatMap (\(MstgBind _ rhs) -> goRhs rhs) binds ++ goExpr body
      MLetNoEscape _ binds body -> concatMap (\(MstgBind _ rhs) -> goRhs rhs) binds ++ goExpr body
      MTick _ body -> goExpr body
      MChargeBytes _ body -> goExpr body
      MSpeculativeEval _ fast fallback -> goExpr fast ++ goExpr fallback
      MTmcLoop _ _ nil _ _ _ -> goExpr nil
      MSimdCountedLoop _ _ _ body -> goExpr body
      _ -> []

-- | Count @MCase@ nodes in an expression.
countCases :: MstgExpr -> Int
countCases expr = case expr of
  MCase scrut _ _ alts ->
    1 + countCases scrut + sum [countCases rhs | MstgAlt _ _ rhs <- alts]
  MLet _ binds body ->
    sum [countCasesRhs rhs | MstgBind _ rhs <- binds] + countCases body
  MLetNoEscape _ binds body ->
    sum [countCasesRhs rhs | MstgBind _ rhs <- binds] + countCases body
  MTick _ body -> countCases body
  MChargeBytes _ body -> countCases body
  MSpeculativeEval _ fast fallback -> countCases fast + countCases fallback
  MTmcLoop _ _ nil _ _ _ -> countCases nil
  MSimdCountedLoop _ _ _ body -> countCases body
  _ -> 0
  where
    countCasesRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> countCases body
      MThunk body -> countCases body
      MSingleEntry body -> countCases body
      _ -> 0

-- Shared producer: @mkpair x y = (x, y)@ with lifted fields.

mkpairIdent :: MstgIdent
mkpairIdent = g "mkpair"

mkpairBind :: MstgBind
mkpairBind =
  MstgBind
    (MstgBinder mkpairIdent [liftedR] (Just False))
    ( MClosure "reentrant" "current" [] [liftedB "x" 0, liftedB "y" 1]
        (MCon pairC [MVarArg (l "x" 0), MVarArg (l "y" 1)])
        Nothing
        Nothing
    )

mkpairCaller :: MstgExpr -> MstgBind
mkpairCaller armRhs =
  closure0 (g "usePair") (MCase scrut scrutB (MAlgAlt pairT) [MstgAlt (MDataAlt pairC) [aB, bB] armRhs])
  where
    scrut = MApp mkpairIdent [litInt 1, litInt 2]
    scrutB = liftedB "s" 0
    aB = liftedB "a" 1
    bB = liftedB "b" 2

mkpairModule :: String -> (MstgBinder -> MstgBinder -> MstgExpr) -> MstgModule
mkpairModule name arm =
  fixtureModule name [MBindGroup False [mkpairBind], MBindGroup False [mkpairCaller (arm (liftedB "a" 1) (liftedB "b" 2))]]

strictArm :: MstgBinder -> MstgBinder -> MstgExpr
strictArm aB bB =
  MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing

-- Regression R1: ordering safety.
--
-- @f _ = (loop, err)@ forced only through @b@. A field-strict clone
-- must refuse: forcing @a@ first would turn a catchable @error@ into
-- divergence. The self-blackhole @loop@ fails fast (no fuel burn)
-- while still ordering before @error@, so a broken pass that forces
-- @a@ first is caught by the changed exception.

loopIdent, errIdent, fOrdIdent, useOrdIdent :: MstgIdent
loopIdent = g "w41loop"
errIdent = g "w41err"
fOrdIdent = g "w41ordf"
useOrdIdent = g "w41ordmain"

ordModule :: MstgModule
ordModule =
  fixtureModule
    "W41Ord"
    [ MBindGroup
        True
        [ MstgBind (MstgBinder loopIdent [liftedR] (Just False)) (MThunk (MVar loopIdent))
        , MstgBind
            (MstgBinder errIdent [intR] (Just False))
            (MThunk (MOp (MPrimCall "w41err" "test") [] [intR] Nothing))
        , MstgBind
            (MstgBinder fOrdIdent [liftedR] (Just False))
            ( MClosure "reentrant" "current" [] [intB "u" 0]
                (MCon pairC [MVarArg loopIdent, MVarArg errIdent])
                Nothing
                Nothing
            )
        , closure0
            useOrdIdent
            ( MCase (MApp fOrdIdent [litInt 0]) (liftedB "s" 1) (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [liftedB "a" 2, liftedB "b" 3] (MVar (l "b" 3))]
            )
        ]
    ]

-- Regression R2: sharing preservation (diamond, one force).

diamondModule :: MstgModule
diamondModule = fixtureModule "W41Diamond" [MBindGroup False [bind]]
  where
    xB = intB "x" 0
    bind =
      closure0 (g "w41diamond")
        ( MLet False [MstgBind xB (MThunk (MOp (MPrimOp "*#") [litInt 10, litInt 20] [intR] Nothing))]
            (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent xB)] [intR] Nothing)
        )

-- Positive P1/P2/P3/N1: thunk-alias chains.

t1Ident, t2Ident, t3Ident, t4Ident :: MstgIdent
t1Ident = g "w41t1"
t2Ident = g "w41t2"
t3Ident = g "w41t3"
t4Ident = g "w41t4"

-- Force counts below follow 'MstgEval.forceAddr': forcing a global
-- thunk bumps the counter (the nullary entry itself is evaluated
-- directly, uncounted). So P1 forces @t1@ once (1), P2 forces the
-- alias @u2@ and then @t1@ (2), and P3 forces @w3@ and then the
-- selected @t1@ (2); the t-fields are literals, never thunks.
conThunk :: MstgIdent -> Integer -> Integer -> MstgBind
conThunk ident x y =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MThunk (MCon pairC [litInt x, litInt y]))

aliasThunk :: MstgIdent -> MstgIdent -> MstgBind
aliasThunk ident target =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MThunk (MVar target))

p1Module :: MstgModule
p1Module =
  fixtureModule
    "W41P1"
    [ MBindGroup False [conThunk t1Ident 1 2]
    , MBindGroup False [closure0 (g "w41p1") (casePair (MVar t1Ident) (liftedB "s" 0) (liftedB "a" 1) (liftedB "b" 2) (strictArm (liftedB "a" 1) (liftedB "b" 2)))]
    ]

p1Entry :: MstgIdent
p1Entry = g "w41p1"

-- Positive P2: two known thunk targets (@u2@ aliasing @t1@).

u2Ident :: MstgIdent
u2Ident = g "w41u2"

p2Module :: MstgModule
p2Module =
  fixtureModule
    "W41P2"
    [ MBindGroup False [conThunk t1Ident 1 2]
    , MBindGroup False [aliasThunk u2Ident t1Ident]
    , MBindGroup False [closure0 (g "w41p2") (casePair (MVar u2Ident) (liftedB "s" 0) (liftedB "a" 1) (liftedB "b" 2) (strictArm (liftedB "a" 1) (liftedB "b" 2)))]
    ]

p2Entry :: MstgIdent
p2Entry = g "w41p2"

-- Positive P3: three known thunk targets (case alias over two thunks).

w3Ident :: MstgIdent
w3Ident = g "w41w3"

p3Module :: MstgModule
p3Module =
  fixtureModule
    "W41P3"
    [ MBindGroup False [conThunk t1Ident 1 2]
    , MBindGroup False [conThunk t2Ident 3 4]
    , MBindGroup
        False
        [ MstgBind
            (MstgBinder w3Ident [liftedR] (Just False))
            ( MThunk
                -- Distinct identity, not @"s" 0@: the entry case below
                -- declares @s@0@ lifted, and 'MstgLint' rep-drift is
                -- module-wide by identity, so reusing @s@0@ with @int@
                -- reps here made the whole module malformed (and the
                -- GRIN pass bail unchanged) before any fact was emitted.
                ( MCase (MLit (NumberLit "int" "5")) (intB "w41w3s" 0) (MPrimAlt intR)
                    [ MstgAlt (MLitAlt (NumberLit "int" "5")) [] (MVar t1Ident)
                    , MstgAlt MDefaultAlt [] (MVar t2Ident)
                    ]
                )
            )
        ]
    , MBindGroup False [closure0 (g "w41p3") (casePair (MVar w3Ident) (liftedB "s" 0) (liftedB "a" 1) (liftedB "b" 2) (strictArm (liftedB "a" 1) (liftedB "b" 2)))]
    ]

p3Entry :: MstgIdent
p3Entry = g "w41p3"

-- Negative N1: four known thunk targets (over the bound).

u4Ident :: MstgIdent
u4Ident = g "w41u4"

n1Module :: MstgModule
n1Module =
  fixtureModule
    "W41N1"
    [ MBindGroup False [conThunk t1Ident 1 2]
    , MBindGroup False [conThunk t2Ident 3 4]
    , MBindGroup False [conThunk t3Ident 5 6]
    , MBindGroup False [conThunk t4Ident 7 8]
    , MBindGroup
        False
        [ MstgBind
            (MstgBinder u4Ident [liftedR] (Just False))
            ( MThunk
                -- Distinct identity, not @"s" 0@ (see 'p3Module'):
                -- @s@0@ is declared lifted at the entry case, so an
                -- @int@ declaration here is module-wide rep drift and
                -- the fixture is lint-refused before evaluation.
                ( MCase (MLit (NumberLit "int" "0")) (intB "w41u4s" 0) (MPrimAlt intR)
                    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar t1Ident)
                    , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar t2Ident)
                    , MstgAlt (MLitAlt (NumberLit "int" "2")) [] (MVar t3Ident)
                    , MstgAlt MDefaultAlt [] (MVar t4Ident)
                    ]
                )
            )
        ]
    , MBindGroup False [closure0 (g "w41n1") (casePair (MVar u4Ident) (liftedB "s" 0) (liftedB "a" 1) (liftedB "b" 2) (strictArm (liftedB "a" 1) (liftedB "b" 2)))]
    ]

n1Entry :: MstgIdent
n1Entry = g "w41n1"

-- Negative N2: @UNKNOWN_EXTERNAL@ boundary (primop-fed scrutinee).

n2Module :: MstgModule
n2Module =
  fixtureModule
    "W41N2"
    [ MBindGroup False [MstgBind (MstgBinder (g "w41n") [intR] (Just False)) (MThunk (MOp (MPrimOp "+#") [litInt 1, litInt 2] [intR] Nothing))]
    , MBindGroup
        False
        [ closure0 (g "w41n2")
            ( MCase (MVar (g "w41n")) (intB "s" 0) (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "100"))
                , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "200"))
                ]
            )
        ]
    ]

n2Entry :: MstgIdent
n2Entry = g "w41n2"

-- Negative N6: exported open-world parameter.

n6Module :: MstgModule
n6Module =
  fixtureModule
    "W41N6"
    [ MBindGroup
        False
        [ MstgBind
            (MstgBinder (g "w41app") [liftedR] (Just True))
            ( MClosure "reentrant" "current" [] [liftedB "p" 0]
                (casePair (MVar (l "p" 0)) (liftedB "s" 1) (liftedB "a" 2) (liftedB "b" 3) (strictArm (liftedB "a" 2) (liftedB "b" 3)))
                Nothing
                Nothing
            )
        ]
    ]

n6Entry :: MstgIdent
n6Entry = g "w41app"

-- Positive P5: @f$strictFields@ (producer with let-bound thunk fields).

mk3Ident :: MstgIdent
mk3Ident = g "w41mk3"

mk3Bind :: MstgBind
mk3Bind =
  MstgBind
    (MstgBinder mk3Ident [liftedR] (Just False))
    ( MClosure "reentrant" "current" [] [intB "u" 0]
        ( MLet
            False
            [MstgBind (intB "p" 1) (MThunk (MOp (MPrimOp "*#") [litInt 10, litInt 20] [intR] Nothing))]
            ( MLet
                False
                [MstgBind (intB "q" 2) (MThunk (MOp (MPrimOp "+#") [litInt 1, litInt 2] [intR] Nothing))]
                (MCon pairC [MVarArg (l "p" 1), MVarArg (l "q" 2)])
            )
        )
        Nothing
        Nothing
    )

p5Module :: MstgModule
p5Module =
  fixtureModule
    "W41P5"
    [ MBindGroup False [mk3Bind]
    , MBindGroup
        False
        [ closure0 (g "w41p5")
            ( MCase (MApp mk3Ident [litInt 7]) (liftedB "s" 0) (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [liftedB "a" 1, liftedB "b" 2] (strictArm (liftedB "a" 1) (liftedB "b" 2))]
            )
        ]
    ]

p5Entry :: MstgIdent
p5Entry = g "w41p5"

-- Negative N3: partial-arm demand (one arm returns a constant).

n3Module :: MstgModule
n3Module =
  fixtureModule
    "W41N3"
    [ MBindGroup False [mkpairBind]
    , MBindGroup
        False
        [ MstgBind
            (MstgBinder (g "w41n3") [liftedR] (Just False))
            ( MClosure "reentrant" "current" [] [intB "c" 0]
                ( MCase (MApp mkpairIdent [litInt 1, litInt 2]) (liftedB "s" 1) (MAlgAlt pairT)
                    [ MstgAlt (MDataAlt pairC) [liftedB "a" 2, liftedB "b" 3]
                        ( MCase (MVar (l "c" 0)) (intB "t" 4) (MPrimAlt intR)
                            [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "0"))
                            , MstgAlt MDefaultAlt [] (MVar (l "b" 3))
                            ]
                        )
                    ]
                )
                Nothing
                Nothing
            )
        ]
    ]

n3Entry :: MstgIdent
n3Entry = g "w41n3"

-- Negative N4: intervening effect boundary (primcall scrutinee forces
-- between the case and the field demand).

n4Module :: MstgModule
n4Module =
  fixtureModule
    "W41N4"
    [ MBindGroup False [mkpairBind]
    , MBindGroup
        False
        [ closure0 (g "w41n4")
            ( MCase (MApp mkpairIdent [litInt 1, litInt 2]) (liftedB "s" 0) (MAlgAlt pairT)
                [ MstgAlt (MDataAlt pairC) [liftedB "a" 1, liftedB "b" 2]
                    ( MCase
                        (MOp (MPrimCall "w41blow" "test") [] [intR] Nothing)
                        (liftedB "t" 3)
                        MPolyAlt
                        [MstgAlt MDefaultAlt [] (strictArm (liftedB "a" 1) (liftedB "b" 2))]
                    )
                ]
            )
        ]
    ]

n4Entry :: MstgIdent
n4Entry = g "w41n4"

-- Negative N5: over-budget producer (generated nested lets).

n5Module :: MstgModule
n5Module =
  fixtureModule
    "W41N5"
    [ MBindGroup False [bigBind]
    , MBindGroup
        False
        [ closure0 (g "w41n5")
            ( MCase (MApp (g "w41big") [litInt 1, litInt 2]) (liftedB "s" 0) (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [liftedB "a" 1, liftedB "b" 2] (strictArm (liftedB "a" 1) (liftedB "b" 2))]
            )
        ]
    ]
  where
    bigBind =
      MstgBind
        (MstgBinder (g "w41big") [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [intB "u" 0, intB "v" 1] (nestedLets 0) Nothing Nothing)
    nestedLets :: Int -> MstgExpr
    nestedLets i
      | i >= 120 = MCon pairC [MVarArg (l "w41x0" 0), litInt 1]
      | otherwise =
          MLet False [MstgBind (intB ("w41x" ++ show i) (fromIntegral i)) (MThunk (MLit (NumberLit "int" "0")))] (nestedLets (i + 1))

n5Entry :: MstgIdent
n5Entry = g "w41n5"

-- Regression R3 (demand81): three producers cloned in one module.
--
-- The real @rb-tree-map@ capture gained three @$cpr@ siblings; the
-- pass emitted them as one @MBindGroup False [s1, s2, s3]@, which
-- 'MstgLint' refuses ("nonrecursive group must have exactly one
-- binding"). Each entry arm is lazy (returns the second field), so
-- every site deterministically takes the @$cpr@ path. Single-producer
-- modules above could not expose this: one sibling satisfies the
-- singleton rule by accident.

multiAIdent, multiBIdent, multiCIdent :: MstgIdent
multiAIdent = g "w41multiA"
multiBIdent = g "w41multiB"
multiCIdent = g "w41multiC"

multiProdBind :: MstgIdent -> MstgBind
multiProdBind ident =
  MstgBind
    (MstgBinder ident [liftedR] (Just False))
    ( MClosure "reentrant" "current" [] [liftedB "x" 0, liftedB "y" 1]
        (MCon pairC [MVarArg (l "x" 0), MVarArg (l "y" 1)])
        Nothing
        Nothing
    )

multiEntryBind :: MstgBind
multiEntryBind =
  closure0 (g "w41multi")
    ( MCase (MApp multiAIdent [litInt 1, litInt 2]) (liftedB "ms0" 0) (MAlgAlt pairT)
        [ MstgAlt (MDataAlt pairC) [liftedB "ma" 1, liftedB "mb" 2]
            ( MCase (MApp multiBIdent [litInt 10, litInt 20]) (liftedB "ms1" 3) (MAlgAlt pairT)
                [ MstgAlt (MDataAlt pairC) [liftedB "mc" 4, liftedB "md" 5]
                    ( MCase (MApp multiCIdent [litInt 100, litInt 200]) (liftedB "ms2" 6) (MAlgAlt pairT)
                        [MstgAlt (MDataAlt pairC) [liftedB "me" 7, liftedB "mf" 8] (MVar (l "mf" 8))]
                    )
                ]
            )
        ]
    )

multiModule :: MstgModule
multiModule =
  fixtureModule
    "W41Multi"
    [ MBindGroup False [multiProdBind multiAIdent]
    , MBindGroup False [multiProdBind multiBIdent]
    , MBindGroup False [multiProdBind multiCIdent]
    , MBindGroup False [multiEntryBind]
    ]

multiEntry :: MstgIdent
multiEntry = g "w41multi"

-- Negative for R3: the @$cpr@ name is already taken by a different
-- body, so no sibling may be built or reused and the site must keep
-- calling the original producer.
takenModule :: MstgModule
takenModule =
  fixtureModule
    "W41Taken"
    [ MBindGroup False [multiProdBind multiAIdent]
    , MBindGroup
        False
        [ MstgBind
            (MstgBinder (sibOf multiAIdent "$cpr") [liftedR] (Just False))
            ( MClosure "reentrant" "current" [] [liftedB "x" 0, liftedB "y" 1]
                (MCon pairC [litInt 9, litInt 9])
                Nothing
                Nothing
            )
        ]
    , MBindGroup
        False
        [ closure0
            (g "w41taken")
            ( MCase (MApp multiAIdent [litInt 1, litInt 2]) (liftedB "ts" 0) (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [liftedB "ta" 1, liftedB "tb" 2] (MVar (l "tb" 2))]
            )
        ]
    ]

takenEntry :: MstgIdent
takenEntry = g "w41taken"

-- Negative oracle guard: a hand-made multi-binding nonrecursive
-- group must stay lint-refused (the fix must not weaken lint or
-- re-mark groups recursive).
badGroupModule :: MstgModule
badGroupModule =
  fixtureModule
    "W41BadGroup"
    [MBindGroup False [multiProdBind multiAIdent, multiProdBind multiBIdent]]

-- Main: the triad.

main :: IO ()
main = do
  results <- sequence (gatingChecks ++ regressionChecks ++ positiveChecks ++ negativeChecks ++ demandGroupChecks ++ loopScopeChecks)
  putStrLn ("w41 checks: " ++ show (length [ok | ok <- results, ok]) ++ "/" ++ show (length results) ++ " passed")
  if and results then exitSuccess else exitFailure

gatingChecks :: [Check]
gatingChecks =
  [ runCheck "gating flags default False until A/B proven" (not moGrinEvalDevirt && not moDemandProducerClone)
  , runCheck "gating grin False is identity" (grinEvalDevirt False p1Module == p1Module)
  , runCheck "gating clone False is identity" (demandProducerClone False (mkpairModule "W41G3" strictArm) == mkpairModule "W41G3" strictArm)
  ]

regressionChecks :: [Check]
regressionChecks =
  [ runCheck "regression ordering: f$strictFields refuses loop-before-error" (not (sibOf fOrdIdent "$strictFields" `elem` topIdentsOf ordOut))
  , runCheck "regression ordering: f$cpr still unboxes the outer box" (sibOf fOrdIdent "$cpr" `elem` topIdentsOf ordOut)
  , runCheck "regression ordering: eval identical primcall failure, not loop" (evalModule ordOut useOrdIdent [] == evalModule ordModule useOrdIdent [] && isLeftOrder (evalModule ordOut useOrdIdent []))
  , runCheck "regression ordering: lint clean before/after" (isClean ordModule && isClean ordOut)
  , runCheck "regression sharing: diamond forces exactly once" (evalModuleCount diamondModule (g "w41diamond") [] == Right (VInt 400, 1))
  , runCheck "regression sharing: grin preserves sharing and records no fact" (evalModuleCount grinDiamond (g "w41diamond") [] == Right (VInt 400, 1) && null (grinTexts grinDiamond))
  , runCheck "regression sharing: lint clean before/after" (isClean diamondModule && isClean grinDiamond)
  ]
  where
    ordOut = demandProducerClone True ordModule
    grinDiamond = grinEvalDevirt True diamondModule
    isLeftOrder result = case result of
      Left _ -> True
      Right _ -> False

positiveChecks :: [Check]
positiveChecks =
  [ runCheck "positive (+) valid 1-target devirt emits guarded decision" (length facts1 == 1 && all hasFallback facts1 && any ("w41t1" `isInfixOf`) facts1)
  , runCheck "positive (+) 1-target eval and force count identical" (evalModuleCount p1Out p1Entry [] == Right (VInt 3, 1) && evalModuleCount p1Out p1Entry [] == evalModuleCount p1Module p1Entry [])
  , runCheck "positive (+) 1-target lint clean before/after" (isClean p1Module && isClean p1Out)
  , runCheck "positive (+) 1-target re-application converges" (grinEvalDevirt True p1Out == p1Out)
  , runCheck "positive (+) valid 2-target devirt names both thunks" (length facts2 == 1 && any ("w41u2" `isInfixOf`) facts2 && any ("w41t1" `isInfixOf`) facts2)
  , runCheck "positive (+) 2-target eval and force count identical" (evalModuleCount p2Out p2Entry [] == Right (VInt 3, 2) && evalModuleCount p2Out p2Entry [] == evalModuleCount p2Module p2Entry [])
  , runCheck "positive (+) 2-target lint clean before/after" (isClean p2Module && isClean p2Out)
  , runCheck "positive (+) valid 3-target devirt within total-4 budget" (length facts3 == 1 && any ("w41w3" `isInfixOf`) facts3 && any ("fallback=else" `isInfixOf`) facts3)
  , runCheck "positive (+) 3-target eval and force count identical" (evalModuleCount p3Out p3Entry [] == Right (VInt 3, 2) && evalModuleCount p3Out p3Entry [] == evalModuleCount p3Module p3Entry [])
  , runCheck "positive (+) 3-target lint clean before/after" (isClean p3Module && isClean p3Out)
  , runCheck "positive (+) valid f$cpr sibling created and site rewritten" (sibOf mkpairIdent "$cpr" `elem` topIdentsOf p4Out && sibOf mkpairIdent "$cpr" `elem` scrutCallees p4Out)
  , runCheck "positive (+) f$cpr keeps fields lazy: body identical, no strict sibling" (bindBodyOf p4Out (sibOf mkpairIdent "$cpr") == bindBodyOf p4Module mkpairIdent && not (sibOf mkpairIdent "$strictFields" `elem` topIdentsOf p4Out))
  , runCheck "positive (+) f$cpr eval identical and lint clean" (evalModule p4Out (g "usePair") [] == Right (VInt 2) && evalModule p4Out (g "usePair") [] == evalModule p4Module (g "usePair") [] && isClean p4Module && isClean p4Out)
  , runCheck "positive (+) valid f$strictFields sibling created and site rewritten" (sibOf mk3Ident "$strictFields" `elem` topIdentsOf p5Out && sibOf mk3Ident "$strictFields" `elem` scrutCallees p5Out)
  , runCheck "positive (+) f$strictFields wraps demanded fields in forcing cases" (sibCases == origCases + 2)
  , runCheck "positive (+) f$strictFields eval and force count identical" (evalModuleCount p5Out p5Entry [] == Right (VInt 203, 2) && evalModuleCount p5Out p5Entry [] == evalModuleCount p5Module p5Entry [])
  , runCheck "positive (+) f$strictFields advisory kind recorded" (any ("kind=strictFields" `isInfixOf`) (cloneTexts p5Out))
  , runCheck "positive (+) f$strictFields lint clean before/after" (isClean p5Module && isClean p5Out)
  , runCheck "positive (+) clone re-application converges" (demandProducerClone True p5Out == p5Out)
  ]
  where
    p1Out = grinEvalDevirt True p1Module
    facts1 = grinTexts p1Out
    p2Out = grinEvalDevirt True p2Module
    facts2 = grinTexts p2Out
    p3Out = grinEvalDevirt True p3Module
    facts3 = grinTexts p3Out
    p4Module = mkpairModule "W41P4" lazyArm
    p4Out = demandProducerClone True p4Module
    lazyArm _ bB = MVar (binderIdent bB)
    p5Out = demandProducerClone True p5Module
    sibCases = case bindBodyOf p5Out (sibOf mk3Ident "$strictFields") of
      Just body -> countCases body
      Nothing -> -1
    origCases = case bindBodyOf p5Module mk3Ident of
      Just body -> countCases body
      Nothing -> -2
    hasFallback text = "thunk=" `isInfixOf` text && "fallback=else" `isInfixOf` text

negativeChecks :: [Check]
negativeChecks =
  [ runCheck "negative (-) 4-target over-bound site refused, identical IR" (null (grinTexts n1Out) && n1Out == n1Module)
  , runCheck "negative (-) 4-target eval and lint unchanged" (evalModule n1Out n1Entry [] == Right (VInt 3) && isClean n1Module && isClean n1Out)
  , runCheck "negative (-) UNKNOWN_EXTERNAL primop boundary refused, identical IR" (null (grinTexts n2Out) && n2Out == n2Module)
  , runCheck "negative (-) UNKNOWN_EXTERNAL eval and lint unchanged" (evalModule n2Out n2Entry [] == Right (VInt 200) && isClean n2Module && isClean n2Out)
  , runCheck "negative (-) exported open-world param refused, identical IR" (null (grinTexts n6Out) && n6Out == n6Module)
  , runCheck "negative (-) exported eval and lint unchanged" (evalModule n6Out n6Entry [VCon pairC [VInt 1, VInt 2]] == Right (VInt 3) && isClean n6Module && isClean n6Out)
  , runCheck "negative (-) partial-arm demand refuses strictFields, keeps f$cpr" (not (sibOf mkpairIdent "$strictFields" `elem` topIdentsOf n3Out) && sibOf mkpairIdent "$cpr" `elem` topIdentsOf n3Out)
  , runCheck "negative (-) partial-arm eval identical on both branches" (evalModule n3Out n3Entry [VInt 1] == Right (VInt 0) && evalModule n3Out n3Entry [VInt 5] == Right (VInt 2) && evalModule n3Out n3Entry [VInt 1] == evalModule n3Module n3Entry [VInt 1] && evalModule n3Out n3Entry [VInt 5] == evalModule n3Module n3Entry [VInt 5] && isClean n3Module && isClean n3Out)
  , runCheck "negative (-) intervening primcall boundary refuses strictFields, keeps f$cpr" (not (sibOf mkpairIdent "$strictFields" `elem` topIdentsOf n4Out) && sibOf mkpairIdent "$cpr" `elem` topIdentsOf n4Out)
  , runCheck "negative (-) intervening boundary eval identical failure and lint clean" (evalModule n4Out n4Entry [] == evalModule n4Module n4Entry [] && isLeftN4 (evalModule n4Out n4Entry []) && isClean n4Module && isClean n4Out)
  , runCheck "negative (-) over-budget producer refused, identical IR" (n5Out == n5Module && null (cloneTexts n5Out))
  , runCheck "negative (-) over-budget eval identical and lint clean" (evalModuleCount n5Out n5Entry [] == Right (VInt 1, 1) && evalModuleCount n5Out n5Entry [] == evalModuleCount n5Module n5Entry [] && isClean n5Module && isClean n5Out)
  ]
  where
    n1Out = grinEvalDevirt True n1Module
    n2Out = grinEvalDevirt True n2Module
    n6Out = grinEvalDevirt True n6Module
    n3Out = demandProducerClone True n3Module
    n4Out = demandProducerClone True n4Module
    n5Out = demandProducerClone True n5Module
    isLeftN4 result = case result of
      Left _ -> True
      Right _ -> False

-- Demand81 triad: sibling emission must keep every nonrecursive
-- group a singleton (rb-tree-map: three @$cpr@ siblings broke lint).
demandGroupChecks :: [Check]
demandGroupChecks =
  [ runCheck "regression demand81: three-sibling output lint clean (fails before fix)" (isClean multiModule && isClean multiOut)
  , runCheck "regression demand81: every nonrecursive group is a singleton" (nonrecSingletonOk multiOut)
  , runCheck "regression demand81: siblings are trailing singleton nonrecursive groups" (all isSibSingleton trailing && sort (concatMap snd trailing) == sort multiSibs)
  , runCheck "positive (+) demand81: all three $cpr sites rewritten, no strictFields" (all (`elem` scrutCallees multiOut) multiSibs && not (any (`elem` topIdentsOf multiOut) multiStrictSibs))
  , runCheck "positive (+) demand81: $cpr bodies identical to producers" (all (\sib -> bindBodyOf multiOut sib == bindBodyOf multiModule (origOf sib)) multiSibs)
  , runCheck "positive (+) demand81: consumer order preserved, siblings appended" (take origTopCount (topIdentsOf multiOut) == topIdentsOf multiModule && sort (drop origTopCount (topIdentsOf multiOut)) == sort multiSibs)
  , runCheck "positive (+) demand81: eval identical" (evalModule multiOut multiEntry [] == Right (VInt 200) && evalModule multiOut multiEntry [] == evalModule multiModule multiEntry [])
  , runCheck "positive (+) demand81: clone re-application converges" (demandProducerClone True multiOut == multiOut)
  , runCheck "negative (-) demand81: taken $cpr name refuses sibling, site unchanged" (multiAIdent `elem` scrutCallees takenOut && length [i | i <- topIdentsOf takenOut, i == sibOf multiAIdent "$cpr"] == 1)
  , runCheck "negative (-) demand81: taken-name eval and lint unchanged" (evalModule takenOut takenEntry [] == Right (VInt 2) && evalModule takenOut takenEntry [] == evalModule takenModule takenEntry [] && isClean takenModule && isClean takenOut)
  , runCheck "negative (-) demand81: hand-made multi-binding nonrecursive group still lint-refused" (either (any (\e -> "nonrecursive group" `isInfixOf` lintMessage e)) (const False) (lintModule badGroupModule))
  ]
  where
    multiOut = demandProducerClone True multiModule
    multiSibs = map (\i -> sibOf i "$cpr") [multiAIdent, multiBIdent, multiCIdent]
    multiStrictSibs = map (\i -> sibOf i "$strictFields") [multiAIdent, multiBIdent, multiCIdent]
    origOf sib = case [i | i <- [multiAIdent, multiBIdent, multiCIdent], sibOf i "$cpr" == sib] of
      (orig : _) -> orig
      [] -> multiAIdent
    trailing = drop (length (groupShapes multiModule)) (groupShapes multiOut)
    origTopCount = length (topIdentsOf multiModule)
    isSibSingleton (False, [sib]) = sib `elem` multiSibs
    isSibSingleton _ = False
    takenOut = demandProducerClone True takenModule

-- Note [Loop binders across spliced alternatives]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A nullary join used in both alternatives duplicates its body. Backends
-- key locals by identity even across disjoint alternatives. Check the
-- actual copies, including a nested binder and its use, since checking
-- only the free variables cannot distinguish accidental reuse.
loopScopeChecks :: [Check]
loopScopeChecks =
  [ runCheck "regression: copied SIMD indices and case binders are distinct"
      (case copies simd of
         Just (MSimdCountedLoop _ a _ _, MSimdCountedLoop _ b _ _) ->
           binderIdent a /= binderIdent b && distinctCopies simd
         _ -> False)
  , runCheck "regression: copied TMC holes are distinct"
      (case copies tmc of
         Just (MTmcLoop a _ _ _ _ _, MTmcLoop b _ _ _ _ _) ->
           binderIdent a /= binderIdent b
         _ -> False)
  , runCheck "positive (+) each copied loop refers to its own index and result"
      (case copies simd of
         Just (a, b) -> localUses a && localUses b
         Nothing -> False)
  , runCheck "negative (-) a non-tail jump inside a loop prevents splicing"
      (case entryBody (rewrite simd (MSimdCountedLoop 4 idx (litInt 2) jump)) of
         Just (MLetNoEscape False [_] _) -> True
         _ -> False)
  ]
  where
    idx = intB "idx" 10
    tmp = intB "tmp" 11
    join = liftedB "done" 12
    jump = MApp (binderIdent join) []
    simd = MSimdCountedLoop 4 idx (litInt 3)
      (MCase (MVar (binderIdent idx)) tmp (MPrimAlt intR)
        [MstgAlt MDefaultAlt [] (MVar (binderIdent tmp))])
    tmc = MTmcLoop (liftedB "hole" 13) (MVarArg (g "input"))
      (MVar (g "empty")) pairC (g "element") (g "next")
    rewrite rhs cont = inlineNullaryJoins (fixtureModule "W41"
      [MBindGroup False [closure0 (g "loops")
        (MLetNoEscape False
          [MstgBind join (MClosure "jumped-to" "current" [] [] rhs Nothing Nothing)]
          cont)]])
    entryBody mm = case mstgItems mm of
      [MBindGroup _ [MstgBind _ (MClosure _ _ _ _ body _ _)]] -> Just body
      _ -> Nothing
    copies rhs =
      let branches = MCase (MLit (NumberLit "int" "0")) (intB "tag" 14) (MPrimAlt intR)
            [ MstgAlt MDefaultAlt [] jump
            , MstgAlt (MLitAlt (NumberLit "int" "1")) [] jump ]
       in case entryBody (rewrite rhs branches) of
            Just (MCase _ _ _ [MstgAlt _ _ a, MstgAlt _ _ b]) -> Just (a, b)
            _ -> Nothing
    distinctCopies rhs = case copies rhs of
      Just ( MSimdCountedLoop _ _ _ (MCase _ a _ _)
           , MSimdCountedLoop _ _ _ (MCase _ b _ _)) -> binderIdent a /= binderIdent b
      _ -> False
    localUses (MSimdCountedLoop _ i _ (MCase (MVar v) b _
        [MstgAlt _ [] (MVar result)])) = v == binderIdent i && result == binderIdent b
    localUses _ = False
