-- SPDX-License-Identifier: Apache-2.0
-- | @PerfMstgOptB3Check@: focused acceptance suite for the P0
-- multibackend core\/MSTG optimizer slice (B3).
--
-- B3 repairs four general-purpose gaps in the shared @Mstg2Mstg@ passes
-- ('MstgOpt', 'MstgOptGeneral') that feed CLR, LLVM, and WasmGC equally:
--
-- * dead pure-let elimination used to fire only on singleton
--   non-recursive groups; recursive groups (single or mutually
--   recursive) and 'MLetNoEscape' join groups kept dead bindings.
--   The peephole now prunes the live slice of any group to a
--   free-variable fixpoint.
-- * case-of-known-constructor did not fire on 'MUnboxedReturn'
--   scrutinees, so worker-tier outputs kept a case the target had
--   already paid to unbox. The peephole now folds them by the same
--   shape-only rule as 'MCon'.
-- * unboxed comparison folding stopped at @==#@\/@<#@; the @\/=#@,
--   @<=#@, @>#@, and @>=#@ spellings over two decimal literals now
--   fold by the same literal-only rule (mirroring 'MstgEval').
-- * the TMC and lambda-lift group folds accumulated with @acc ++ [x]@
--   (quadratic in the group size); they now cons onto a reverse
--   accumulator and reverse once (linear, order-identical).
--
-- Every rule is keyed strictly on AST shape, free variables, and
-- literal spellings: no binder, module, primop-arity-table, benchmark,
-- or workload name appears in any trigger position (INV-QUAL-006),
-- and no new pass, flag, or environment field was added.
--
-- Every group follows the mandatory @INV-QUAL-007@ @+@ \/ @-@ \/
-- regression triad in this suite:
--
-- * regression legs: each B3 rewrite pinned structurally on the
--   isolated pass (multi/recursive/join dead-let pruning, unboxed
--   known-con folding, ordered-comparison folding, wide-group
--   order preservation). The six behavior legs fail on the pre-fix
--   pass; the builder-order leg passes on both trees as the
--   order-preservation pin for the linear-accumulator refactor.
-- * positive (@+@) legs: 'MstgLint' stays 100% green before and after
--   every pass of 'defaultPipeline' plus the full pipeline on all
--   four backend profiles (@jvm25@, @clr10@, @llvm-phaseB@, @wasmgc@),
--   'MstgEval' values are identical per pass and end to end, IR node
--   and heap-cell counts strictly shrink on the combined corpus, and
--   the full pipeline is idempotent.
-- * negative (@-@) legs: live bindings (plain, recursive-singleton,
--   and mutually recursive), non-literal primop operands, and
--   unknown-constructor cases without a default are all refused
--   deterministically (peephole output identical to its input).
module Main (main) where

import Data.Either (isRight)
import MstgAst
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgLint (LintError (..), lintModule)
import MstgOpt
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
g name = MstgIdent (Just "test") (Just "B3") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

topInt :: MstgIdent -> MstgBinder
topInt ident = MstgBinder ident [intR] (Just False)

litInt :: Integer -> MstgArg
litInt n = MLitArg (NumberLit "int" (show n))

litExpr :: Integer -> MstgExpr
litExpr n = MLit (NumberLit "int" (show n))

pairC, pairT, conU, tyU :: MstgIdent
pairC = MstgIdent (Just "test") (Just "B3") "d" "Pair" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "B3") "t" "PairT" Nothing Nothing
conU = MstgIdent (Just "test") (Just "B3") "d" "UPair" Nothing Nothing
tyU = MstgIdent (Just "test") (Just "B3") "t" "UPairT" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon conU tyU 1 2 (UnboxedLayout "tuple")
    ]
  , [MstgTyCon pairT [(pairC, 1)], MstgTyCon tyU [(conU, 1)]]
  )

fixtureModule :: String -> String -> [MstgItem] -> MstgModule
fixtureModule target name items =
  MstgModule "test" name target "3.0" [] [] datacons tycons [] items
  where
    (datacons, tycons) = fixtureTables

-- | Nullary top-level entry evaluating its body.
entry0 :: MstgIdent -> MstgExpr -> MstgBind
entry0 ident body =
  MstgBind (topInt ident) (MClosure "reentrant" "current" [] [] body Nothing Nothing)

-- Backend profiles covered equally (CLR + LLVM + WasmGC + JVM).
targets :: [String]
targets = ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]

-- Dead-let corpus (one singleton group per top-level entry, per lint).
--
-- * @dm@: multi dead around one live binding (B3 regression).
-- * @ch@: live singleton chain (negative: kept).
-- * @rd@: dead self-recursive singleton (B3 regression).
-- * @rl@: live recursive singleton (negative: kept).
-- * @mp@: live mutually recursive pair (negative: kept).
-- * @md@: dead mutually recursive pair (B3 regression).
-- * @dj@: dead join-point group (B3 regression).
-- * @nl@: live binding under a non-literal primop (negative: kept).

modLets :: String -> MstgModule
modLets target =
  fixtureModule target "b3-lets"
    [ MBindGroup False [entry0 (g "dm") dmBody]
    , MBindGroup False [entry0 (g "ch") chBody]
    , MBindGroup False [entry0 (g "rd") rdBody]
    , MBindGroup False [entry0 (g "rl") rlBody]
    , MBindGroup False [entry0 (g "mp") mpBody]
    , MBindGroup False [entry0 (g "md") mdBody]
    , MBindGroup False [entry0 (g "dj") djBody]
    , MBindGroup False [entry0 (g "nl") nlBody]
    ]
  where
    dmBody =
      MLet True
        [ MstgBind (intB "dma" 1) (MThunk (litExpr 1))
        , MstgBind (intB "dmb" 2) (MThunk (MVar (l "dma" 1)))
        , MstgBind (intB "dmc" 3) (MThunk (litExpr 7))
        ]
        (MVar (l "dmc" 3))
    chBody = MLet False [MstgBind (intB "cha" 4) (MThunk (litExpr 1))] (MVar (l "cha" 4))
    rdBody = MLet True [MstgBind (intB "rdd" 5) (MThunk (MVar (l "rdd" 5)))] (litExpr 9)
    rlBody = MLet True [MstgBind (intB "rlc" 6) (MThunk (litExpr 5))] (MVar (l "rlc" 6))
    mpBody =
      MLet True
        [ MstgBind (intB "mpp" 7) (MThunk (MVar (l "mpq" 8)))
        , MstgBind (intB "mpq" 8) (MThunk (litExpr 3))
        ]
        (MVar (l "mpp" 7))
    mdBody =
      MLet True
        [ MstgBind (intB "mdp" 9) (MThunk (MVar (l "mdq" 10)))
        , MstgBind (intB "mdq" 10) (MThunk (MVar (l "mdp" 9)))
        ]
        (litExpr 0)
    djBody =
      MLetNoEscape False
        [MstgBind (liftedB "djj" 11) (MClosure "jumped-to" "current" [] [] (litExpr 0) Nothing Nothing)]
        (litExpr 8)
    nlBody =
      MLet False [MstgBind (intB "nlq" 12) (MThunk (litExpr 5))]
        (MOp (MPrimOp "+#") [MVarArg (l "nlq" 12), litInt 1] [intR] Nothing)

-- Ordered-comparison corpus: @r1@..@r4@ fold (B3 regression) while
-- every binding stays live through the combining adds, which refuse to
-- fold (negative: non-literal operands refuse).
modPrim :: String -> MstgModule
modPrim target =
  fixtureModule target "b3-prim"
    [MBindGroup False [entry0 (g "po") poBody]]
  where
    poBody =
      MLet True
        [ MstgBind (intB "por1" 20) (MThunk (MOp (MPrimOp ">#") [litInt 5, litInt 3] [intR] Nothing))
        , MstgBind (intB "por2" 21) (MThunk (MOp (MPrimOp "<=#") [litInt 2, litInt 9] [intR] Nothing))
        , MstgBind (intB "por3" 22) (MThunk (MOp (MPrimOp "/=#") [litInt 4, litInt 4] [intR] Nothing))
        , MstgBind (intB "por4" 23) (MThunk (MOp (MPrimOp ">=#") [litInt 7, litInt 7] [intR] Nothing))
        , MstgBind (intB "pos1" 25)
            (MThunk (MOp (MPrimOp "+#") [MVarArg (l "por1" 20), MVarArg (l "por2" 21)] [intR] Nothing))
        , MstgBind (intB "pos2" 26)
            (MThunk (MOp (MPrimOp "+#") [MVarArg (l "por3" 22), MVarArg (l "por4" 23)] [intR] Nothing))
        , MstgBind (intB "pos3" 27)
            (MThunk (MOp (MPrimOp "+#") [MVarArg (l "pos1" 25), MVarArg (l "pos2" 26)] [intR] Nothing))
        ]
        (MVar (l "pos3" 27))

-- Known-constructor corpus: @kb@ folds a boxed cell, @ku@ folds an
-- unboxed cell (B3 regression), @uu@ over an unknown constructor with
-- no default refuses (negative), @dc@ drops a dead constructor cell.
modKnown :: String -> MstgModule
modKnown target =
  fixtureModule target "b3-known"
    [ MBindGroup False [entry0 (g "kb") kbBody]
    , MBindGroup False [entry0 (g "ku") kuBody]
    , MBindGroup False [entry0 (g "uu") uuBody]
    , MBindGroup False [entry0 (g "dc") dcBody]
    ]
  where
    kbBody =
      MCase (MCon pairC [litInt 1, litInt 2]) (liftedB "kbs" 30) (MAlgAlt pairT)
        [MstgAlt (MDataAlt pairC) [liftedB "kba" 31, liftedB "kbb" 32]
          (MOp (MPrimOp "+#") [MVarArg (l "kba" 31), MVarArg (l "kbb" 32)] [intR] Nothing)]
    kuBody =
      MCase (MUnboxedReturn conU [litInt 10, litInt 20]) (liftedB "kus" 33) (MAlgAlt tyU)
        [MstgAlt (MDataAlt conU) [intB "kua" 34, intB "kub" 35]
          (MOp (MPrimOp "+#") [MVarArg (l "kua" 34), MVarArg (l "kub" 35)] [intR] Nothing)]
    uuBody =
      MCase (MUnboxedReturn conU [litInt 1, litInt 2]) (liftedB "uus" 36) (MAlgAlt tyU)
        [MstgAlt (MDataAlt pairC) [liftedB "uua" 37, liftedB "uub" 38] (litExpr 0)]
    dcBody =
      MLet False [MstgBind (liftedB "dcd" 39) (MThunk (MCon pairC [litInt 4, litInt 5]))] (litExpr 9)

-- Wide builder-order corpus: 64 plain top-level thunks with no TMC or
-- liftable shape. Both linear-accumulator passes must return it
-- bit-identically (order preservation at width).
modWide :: String -> MstgModule
modWide target =
  fixtureModule target "b3-wide" [MBindGroup False [wideBind i] | i <- [0 .. 63]]
  where
    wideBind :: Int -> MstgBind
    wideBind i =
      MstgBind (topInt (wideIdent i)) (MThunk (MLit (NumberLit "int" (show i))))
    wideIdent :: Int -> MstgIdent
    wideIdent i = MstgIdent (Just "test") (Just "B3") "v" ("w" ++ show i) Nothing Nothing

-- Combined shrinkage corpus: dead groups, foldable comparisons, and
-- known-constructor cases across entries.
modShrink :: String -> MstgModule
modShrink target =
  fixtureModule target "b3-shrink"
    [ MBindGroup False [entry0 (g "ss") ssBody]
    , MBindGroup False [entry0 (g "sp") spBody]
    , MBindGroup False [entry0 (g "sk") skBody]
    , MBindGroup False [entry0 (g "su") suBody]
    ]
  where
    ssBody =
      MLet True
        [ MstgBind (intB "ssa" 40) (MThunk (litExpr 1))
        , MstgBind (intB "ssb" 41) (MThunk (MVar (l "ssa" 40)))
        , MstgBind (liftedB "ssd" 42) (MThunk (MCon pairC [litInt 4, litInt 5]))
        ]
        (litExpr 7)
    spBody =
      MLet True
        [ MstgBind (intB "sp1" 43) (MThunk (MOp (MPrimOp ">#") [litInt 9, litInt 2] [intR] Nothing))
        , MstgBind (intB "sp2" 44) (MThunk (MOp (MPrimOp "<=#") [litInt 3, litInt 8] [intR] Nothing))
        ]
        (MOp (MPrimOp "+#") [MVarArg (l "sp1" 43), MVarArg (l "sp2" 44)] [intR] Nothing)
    skBody =
      MCase (MCon pairC [litInt 6, litInt 7]) (liftedB "sks" 45) (MAlgAlt pairT)
        [MstgAlt (MDataAlt pairC) [liftedB "ska" 46, liftedB "skb" 47]
          (MOp (MPrimOp "*#") [MVarArg (l "ska" 46), MVarArg (l "skb" 47)] [intR] Nothing)]
    suBody =
      MCase (MUnboxedReturn conU [litInt 3, litInt 4]) (liftedB "sus" 48) (MAlgAlt tyU)
        [MstgAlt (MDataAlt conU) [intB "sua" 49, intB "sub" 50]
          (MOp (MPrimOp "*#") [MVarArg (l "sua" 49), MVarArg (l "sub" 50)] [intR] Nothing)]

allCorpus :: String -> [MstgModule]
allCorpus target = [modLets target, modPrim target, modKnown target, modWide target, modShrink target]

-- Pipeline helpers.

applyPass :: MstgToDo -> MstgModule -> Either [LintError] MstgModule
applyPass pass mm =
  runMstgPipeline (defaultOptEnv (targetProfileFor (mstgTarget mm))) [pass] mm

applyFull :: MstgModule -> Either [LintError] MstgModule
applyFull mm =
  runMstgPipeline (defaultOptEnv (targetProfileFor (mstgTarget mm))) defaultPipeline mm

isClean :: MstgModule -> Bool
isClean mm = lintModule mm == Right ()

evalEntry :: MstgModule -> MstgIdent -> Either String EvalValue
evalEntry mm ident = case evalModule mm ident [] of
  Left (EvalError msg) -> Left msg
  Right val -> Right val

-- Top-level entry body (unwrapping a nullary closure or thunk).
entryBody :: MstgModule -> MstgIdent -> Maybe MstgExpr
entryBody mm ident = goItems (mstgItems mm)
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

-- A thunk holding exactly the given integer literal.
isThunkLit :: Integer -> MstgRhs -> Bool
isThunkLit n (MThunk (MLit (NumberLit "int" text))) = text == show n
isThunkLit _ _ = False

-- IR size metrics (total, no wildcards: every constructor is counted).
countNodes :: MstgModule -> Int
countNodes mm = sum (map countItem (mstgItems mm))
  where
    countItem (MBindGroup _ binds) = sum (map countBind binds)
    countItem (MStringItem _ _) = 0
    countBind (MstgBind _ rhs) = countRhs rhs
    countRhs (MClosure _ _ _ _ body _ _) = 1 + countExpr body
    countRhs (MConRhs _ _ args _) = 1 + length args
    countRhs (MThunk body) = 1 + countExpr body
    countRhs (MSingleEntry body) = 1 + countExpr body
    countRhs (MSelector _ _ _) = 1
    countExpr (MApp _ args) = 1 + length args
    countExpr (MVar _) = 1
    countExpr (MLit _) = 1
    countExpr (MCon _ args) = 1 + length args
    countExpr (MOp _ args _ _) = 1 + length args
    countExpr (MCase scrut _ _ alts) =
      1 + countExpr scrut + sum [countExpr rhs | MstgAlt _ _ rhs <- alts]
    countExpr (MLet _ binds body) =
      1 + sum (map countBind binds) + countExpr body
    countExpr (MLetNoEscape _ binds body) =
      1 + sum (map countBind binds) + countExpr body
    countExpr (MTick _ body) = 1 + countExpr body
    countExpr (MDirectCall _ args _) = 1 + length args
    countExpr (MPureRecCall _ args _ _) = 1 + length args
    countExpr (MUnboxedReturn _ args) = 1 + length args
    countExpr (MAllocCon _ _ args) = 1 + length args
    countExpr (MAllocSelector _ _ _) = 1
    countExpr (MSpeculativeEval _ fast fallback) = 1 + countExpr fast + countExpr fallback
    countExpr (MRegionVirtualCon _ args) = 1 + length args
    countExpr (MTmcLoop _ _ nil _ _ _) = 1 + countExpr nil
    countExpr (MManagedSlice _ _ _) = 1
    countExpr (MSimdCountedLoop _ _ _ body) = 1 + countExpr body
    countExpr (MMakeHaskellWeak _ _ _) = 1
    countExpr (MChargeBytes _ body) = 1 + countExpr body

-- Heap-allocated constructor cells ('MCon' at @-O0@, 'MConRhs',
-- 'MAllocCon'). 'MUnboxedReturn' and 'MRegionVirtualCon' allocate no
-- heap cell on any backend.
countHeap :: MstgModule -> Int
countHeap mm = sum (map heapItem (mstgItems mm))
  where
    heapItem (MBindGroup _ binds) = sum (map heapBind binds)
    heapItem (MStringItem _ _) = 0
    heapBind (MstgBind _ rhs) = heapRhs rhs
    heapRhs (MClosure _ _ _ _ body _ _) = heapExpr body
    heapRhs (MConRhs _ _ _ _) = 1
    heapRhs (MThunk body) = heapExpr body
    heapRhs (MSingleEntry body) = heapExpr body
    heapRhs (MSelector _ _ _) = 0
    heapExpr (MApp _ _) = 0
    heapExpr (MVar _) = 0
    heapExpr (MLit _) = 0
    heapExpr (MCon _ _) = 1
    heapExpr (MOp _ _ _ _) = 0
    heapExpr (MCase scrut _ _ alts) =
      heapExpr scrut + sum [heapExpr rhs | MstgAlt _ _ rhs <- alts]
    heapExpr (MLet _ binds body) =
      sum (map heapBind binds) + heapExpr body
    heapExpr (MLetNoEscape _ binds body) =
      sum (map heapBind binds) + heapExpr body
    heapExpr (MTick _ body) = heapExpr body
    heapExpr (MDirectCall _ _ _) = 0
    heapExpr (MPureRecCall _ _ _ _) = 0
    heapExpr (MUnboxedReturn _ _) = 0
    heapExpr (MAllocCon _ _ _) = 1
    heapExpr (MAllocSelector _ _ _) = 0
    heapExpr (MSpeculativeEval _ fast fallback) = heapExpr fast + heapExpr fallback
    heapExpr (MRegionVirtualCon _ _) = 0
    heapExpr (MTmcLoop _ _ nil _ _ _) = heapExpr nil
    heapExpr (MManagedSlice _ _ _) = 0
    heapExpr (MSimdCountedLoop _ _ _ body) = heapExpr body
    heapExpr (MMakeHaskellWeak _ _ _) = 0
    heapExpr (MChargeBytes _ body) = heapExpr body

-- Regression legs (each fails on the pre-fix pass).

regressionMultiDead :: Check
regressionMultiDead = runCheck "regression-multi-dead-eliminated" ok
  where
    ok = case applyPass passPeephole (modLets "jvm25") of
      Left _ -> False
      Right mm -> case entryBody mm (g "dm") of
        Just (MLet _ [MstgBind binder _] _) -> binderIdent binder == l "dmc" 3
        _ -> False

regressionRecDead :: Check
regressionRecDead = runCheck "regression-rec-dead-eliminated" ok
  where
    ok = case applyPass passPeephole (modLets "jvm25") of
      Left _ -> False
      Right mm -> entryBody mm (g "rd") == Just (litExpr 9)

regressionMutualDead :: Check
regressionMutualDead = runCheck "regression-mutual-dead-eliminated" ok
  where
    ok = case applyPass passPeephole (modLets "jvm25") of
      Left _ -> False
      Right mm -> entryBody mm (g "md") == Just (litExpr 0)

regressionDeadJoin :: Check
regressionDeadJoin = runCheck "regression-dead-join-eliminated" ok
  where
    ok = case applyPass passPeephole (modLets "jvm25") of
      Left _ -> False
      Right mm -> entryBody mm (g "dj") == Just (litExpr 8)

regressionUnboxedKnown :: Check
regressionUnboxedKnown = runCheck "regression-unboxed-known-con-folds" ok
  where
    ok = case applyPass passPeephole (modKnown "jvm25") of
      Left _ -> False
      Right mm -> entryBody mm (g "ku") == Just (litExpr 30)

regressionComparisons :: Check
regressionComparisons = runCheck "regression-ordered-comparison-folds" ok
  where
    ok = case applyPass passPeephole (modPrim "jvm25") of
      Left _ -> False
      Right mm -> checkPo mm
    checkPo mm = case entryBody mm (g "po") of
      Just (MLet _ binds _) ->
        length binds == 7
          && isThunkLit 1 (bindRhs mm "por1" 20)
          && isThunkLit 1 (bindRhs mm "por2" 21)
          && isThunkLit 0 (bindRhs mm "por3" 22)
          && isThunkLit 1 (bindRhs mm "por4" 23)
          && isPrimop (bindRhs mm "pos1" 25)
          && isPrimop (bindRhs mm "pos2" 26)
          && isPrimop (bindRhs mm "pos3" 27)
      _ -> False
    bindRhs mm name ord = case entryBody mm (g "po") of
      Just (MLet _ binds _) ->
        case [rhs | MstgBind binder rhs <- binds, binderIdent binder == l name ord] of
          (rhs : _) -> rhs
          [] -> MThunk (litExpr (-1))
      _ -> MThunk (litExpr (-1))
    isPrimop (MThunk (MOp _ _ _ _)) = True
    isPrimop _ = False

regressionBuilderOrder :: Check
regressionBuilderOrder = runCheck "regression-builder-order-preserved" ok
  where
    wide = modWide "jvm25"
    ok = applyPass passTmc wide == Right wide && applyPass passLambdaLift wide == Right wide

-- Negative legs (peephole must refuse on the named entry: its body is
-- identical before and after, even though sibling entries in the same
-- module do optimize).
negativeKept :: String -> MstgModule -> MstgIdent -> Check
negativeKept name corpus ident = runCheck ("negative-" ++ name ++ "-kept") ok
  where
    ok = case (entryBody corpus ident, applyPass passPeephole corpus) of
      (Just before, Right mm) -> entryBody mm ident == Just before
      _ -> False

-- Positive legs.

-- | 'MstgLint' green on the input, after every pass, and after the
-- full pipeline, for every corpus module on one backend profile.
positiveLintGreen :: String -> Check
positiveLintGreen target = do
  let corpus = allCorpus target
      inputOk = all isClean corpus
      perPassOk = all (\mm -> all (isRight . (`applyPass` mm)) defaultPipeline) corpus
      fullOk = all (\mm -> case applyFull mm of { Left _ -> False; Right m2 -> isClean m2 }) corpus
  putStrLn
    ( "info lint-green "
        ++ target
        ++ " inputs="
        ++ show (length corpus)
        ++ " passes="
        ++ show (length defaultPipeline)
    )
  runCheck ("positive-lint-green-" ++ target) (inputOk && perPassOk && fullOk)

-- | Every evaluable entry keeps its value across every pass and the
-- full pipeline, on every backend profile.
positiveEvalIdentical :: Check
positiveEvalIdentical = runCheck "positive-eval-identical" (and results)
  where
    entries =
      [ (modLets, g "dm", VInt 7)
      , (modLets, g "ch", VInt 1)
      , (modLets, g "rd", VInt 9)
      , (modLets, g "rl", VInt 5)
      , (modLets, g "mp", VInt 3)
      , (modLets, g "md", VInt 0)
      , (modLets, g "dj", VInt 8)
      , (modLets, g "nl", VInt 6)
      , (modPrim, g "po", VInt 3)
      , (modKnown, g "kb", VInt 3)
      , (modKnown, g "ku", VInt 30)
      , (modKnown, g "dc", VInt 9)
      , (modShrink, g "ss", VInt 7)
      , (modShrink, g "sp", VInt 2)
      , (modShrink, g "sk", VInt 42)
      , (modShrink, g "su", VInt 12)
      ]
    results =
      [ checkOne target entry
      | target <- targets
      , entry <- entries
      ]
    checkOne target (mkMod, ident, want) =
      let mm = mkMod target
       in case (evalEntry mm ident, mapM (`applyPass` mm) defaultPipeline, applyFull mm) of
            (Right got0, Right optimizeds, Right full)
              | got0 == want ->
                  all (\opt -> evalEntry opt ident == Right want) (optimizeds ++ [full])
            _ -> False

-- | Real IR shrinkage on the combined corpus through the full pipeline.
positiveShrinkage :: Check
positiveShrinkage = do
  let before = modShrink "jvm25"
      nodesBefore = countNodes before
      heapBefore = countHeap before
  case applyFull before of
    Left _ -> runCheck "positive-node-shrinkage" False
    Right after -> do
      let nodesAfter = countNodes after
          heapAfter = countHeap after
      putStrLn ("info nodes before=" ++ show nodesBefore ++ " after=" ++ show nodesAfter)
      putStrLn ("info heap before=" ++ show heapBefore ++ " after=" ++ show heapAfter)
      okNodes <- runCheck "positive-node-shrinkage" (nodesAfter < nodesBefore)
      okHeap <- runCheck "positive-alloc-shrinkage" (heapAfter < heapBefore)
      return (okNodes && okHeap)

positiveIdempotent :: Check
positiveIdempotent = runCheck "positive-idempotent-full" (and results)
  where
    results =
      [ case applyFull mm of
          Left _ -> False
          Right once -> applyFull once == Right once
      | target <- targets
      , mm <- allCorpus target
      ]

main :: IO ()
main = do
  results <-
    sequence
      [ regressionMultiDead
      , regressionRecDead
      , regressionMutualDead
      , regressionDeadJoin
      , regressionUnboxedKnown
      , regressionComparisons
      , regressionBuilderOrder
      , negativeKept "live-chain" (modLets "jvm25") (g "ch")
      , negativeKept "rec-live" (modLets "jvm25") (g "rl")
      , negativeKept "mutual-live" (modLets "jvm25") (g "mp")
      , negativeKept "nonliteral-primop" (modLets "jvm25") (g "nl")
      , negativeKept "unboxed-unknown-con" (modKnown "jvm25") (g "uu")
      , positiveLintGreen "jvm25"
      , positiveLintGreen "clr10"
      , positiveLintGreen "llvm-phaseB"
      , positiveLintGreen "wasmgc"
      , positiveEvalIdentical
      , positiveShrinkage
      , positiveIdempotent
      ]
  if and results then exitSuccess else exitFailure

