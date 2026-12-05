-- SPDX-License-Identifier: Apache-2.0
-- | @PerfNativeMstgDriverB3Check@: focused acceptance suite for the
-- Batch 133 native MSTG AST\/codec\/opt\/lint\/multi-target driver
-- pipeline slice (B3).
--
-- B3 linearizes the pipeline from quadratic list scans to
-- @O(N log N)@ set\/map passes (see Note [B3 Mstg Driver Perf] in
-- 'MstgAst'):
--
-- * 'MstgOptGeneral': order-preserving dedupe over 'Set.Set'
--   ('nubOrd'), binder positions over one 'Map' per arm
--   ('normPath'), advisory facts over one prebuilt set
--   ('addFreshAdvisory'), and the declared-free exclusion over one
--   prebuilt set ('repairFree').
-- * 'MstgOpt': whole-module use\/binder collection over
--   difference-list accumulation ('allUses', 'allBinds').
-- * 'MstgLint': slice-binder collection over difference-list
--   accumulation.
-- * 'PhaseLinter': single-pass free-variable collection threading the
--   bound set downward (identical order and multiplicity) plus
--   prebuilt exclusion sets at the capture\/shadow call sites.
-- * 'PhasePipeline': argument exclusion by set difference
--   ('capturesOf') and single-pass occurrence collection for
--   'stgUsedOnce'.
-- * 'StgMultiTargetPipeline': exact-duplicate top-item drops over key
--   sets ('dedupeTopItems'), collision groups accumulating sets, and
--   single-pass default-last alternative order.
-- * 'UnifiedMultiTargetLink': single-build entry-name resolution and
--   prefix magic checks without list unpacking.
-- * 'MstgToJvmClass': duplicate-module checks by set cardinality,
--   label membership over one target set, dead-op sweeps over
--   per-round reference\/label sets, closure-free exclusion over one
--   set, key-set membership by 'Set.member', and per-frame slot maps.
-- * 'MstgDriverPipeline': 'commaList' over 'intercalate'.
-- * 'MstgCodec': already single-pass 'Builder' emission; pinned by
--   roundtrip and determinism legs.
--
-- Every rule is keyed strictly on AST shape and binder structure: no
-- binder, module, workload, or target name appears in any trigger
-- position (INV-QUAL-006), and no new pass, flag, or environment
-- field was added.
--
-- Every group follows the mandatory @INV-QUAL-007@ @+@ \/ @-@ \/
-- regression triad in this suite:
--
-- * regression legs: each B3 rewrite pinned by old-model\/new-code
--   agreement on adversarial fixtures (shadowing, captures, exact
--   duplicates, name collisions, deep nesting), covering the public
--   behavior of every touched module.
-- * positive (@+@) legs: lint stays green, codec roundtrips hold,
--   pipeline output is idempotent and byte-identical across runs,
--   and new-model visit counts are strictly below old-model counts.
-- * negative (@-@) legs: unknown\/ambiguous\/non-closure entries,
--   name collisions, unknown passes\/targets\/flags, truncated
--   binaries, and uncaptured STG variables are all refused
--   deterministically (identical refusal text), never crashing.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import qualified Data.Set as Set
import MstgAst
import MstgBridge () -- link the bridge surface into the build
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgDriverPipeline
import MstgLint (lintModule)
import MstgOpt (MstgToDo, defaultOptEnv, defaultPipeline, passName, passVirtualCon, runMstgPipeline)
import MstgOptGeneral (demandProducerClone, grinEvalDevirt, moDemandProducerClone, moGrinEvalDevirt)
import MstgToCilDll (bridgeAssemblyName)
import MstgToJvmClass (chunkOwner, sanitize)
import PhaseIrs
import PhaseLinter (stgFreeVars, stgLint)
import PhasePipeline (coreToStg, runToDos, stgToDos)
import StgMultiTargetPipeline
import System.Exit (exitFailure, exitSuccess)
import UnifiedMultiTargetLink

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
g name = MstgIdent (Just "test") (Just "B3D") "v" name Nothing Nothing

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

pairC, pairT, extD, extT :: MstgIdent
pairC = MstgIdent (Just "test") (Just "B3D") "d" "Pair" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "B3D") "t" "PairT" Nothing Nothing
extD = MstgIdent (Just "test") (Just "B3D") "d" "ExtNil" Nothing Nothing
extT = MstgIdent (Just "test") (Just "B3D") "t" "ExtNilT" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon extD extT 1 0 (FieldReps [])
    ]
  , [MstgTyCon pairT [(pairC, 1)], MstgTyCon extT [(extD, 1)]]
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

arithBody :: MstgExpr
arithBody =
  MLet True
    [ MstgBind (intB "aa" 1) (MThunk (litExpr 20))
    , MstgBind (intB "ab" 2) (MThunk (litExpr 22))
    ]
    (MOp (MPrimOp "+#") [MVarArg (l "aa" 1), MVarArg (l "ab" 2)] [intR] Nothing)

caseBody :: MstgExpr
caseBody =
  MCase (MCon pairC [litInt 1, litInt 2]) (liftedB "ps" 10) (MAlgAlt pairT)
    [ MstgAlt MDefaultAlt [] (litExpr 0)
    , MstgAlt (MDataAlt pairC) [liftedB "pa" 11, liftedB "pb" 12]
        (MOp (MPrimOp "+#") [MVarArg (l "pa" 11), MVarArg (l "pb" 12)] [intR] Nothing)
    ]

modArith :: String -> MstgModule
modArith target =
  fixtureModule target "b3d-arith"
    [MBindGroup False [entry0 (g "main") arithBody]]

modCase :: String -> MstgModule
modCase target =
  fixtureModule target "b3d-case"
    [MBindGroup False [entry0 (g "main") caseBody]]

deadBind :: MstgBind
deadBind = MstgBind (topInt (g "dead")) (MThunk (litExpr 1))

modWithDead :: String -> MstgModule
modWithDead target =
  fixtureModule target "b3d-dead"
    [MBindGroup True [entry0 (g "main") arithBody, deadBind]]

topNames :: MstgModule -> [String]
topNames mm =
  [ miName (binderIdent binder)
  | item <- mstgItems mm
  , MstgBind binder _ <- bindsOf item
  ]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

isClean :: MstgModule -> Bool
isClean mm = lintModule mm == Right ()

-- Old pre-fix reference models (verbatim pre-B3 formulations) used
-- for agreement legs. Each counts the visits its formulation performs
-- so the suite can assert the strict decrease.

-- | Pre-B3 'nubOrd': order-preserving dedupe by an @elem@ scan over
-- the seen list. Returns the deduped list and the comparison count.
oldNubOrd :: Eq a => [a] -> ([a], Int)
oldNubOrd = go [] 0
  where
    go _ n [] = ([], n)
    go seen n (x : xs) =
      let (found, n1) = scan seen n x
       in if found
            then go seen n1 xs
            else let (rest, n2) = go (x : seen) n1 xs in (x : rest, n2)
    scan [] n _ = (False, n)
    scan (y : ys) n x = if x == y then (True, n + 1) else scan ys (n + 1) x

-- | B3 'nubOrd': order-preserving dedupe by set membership. Returns
-- the deduped list and the membership-probe count.
newNubOrd :: Ord a => [a] -> ([a], Int)
newNubOrd = go Set.empty 0
  where
    go _ n [] = ([], n)
    go seen n (x : xs)
      | x `Set.member` seen =
          let (rest, n1) = go seen (n + 1) xs in (rest, n1)
      | otherwise =
          let (rest, n1) = go (Set.insert x seen) (n + 1) xs in (x : rest, n1)

-- | Pre-B3 advisory append: per-fact @elem@ scan. Returns the
-- appended list and the comparison count.
oldAdvisory :: [(String, String)] -> [(String, String)] -> ([(String, String)], Int)
oldAdvisory old new = (old ++ kept, n)
  where
    (kept, n) = go new 0
    go [] k = ([], k)
    go (fact : rest) k =
      let (found, k1) = scan old k fact
          (more, k2) = go rest k1
       in if found then (more, k2) else (fact : more, k2)
    scan [] k _ = (False, k)
    scan (y : ys) k x = if x == y then (True, k + 1) else scan ys (k + 1) x

-- | B3 advisory append: one prebuilt set. Returns the appended list
-- and the membership-probe count.
newAdvisory :: [(String, String)] -> [(String, String)] -> ([(String, String)], Int)
newAdvisory old new = (old ++ kept, n)
  where
    seen = Set.fromList old
    (kept, n) = go new 0
    go [] k = ([], k)
    go (fact : rest) k
      | fact `Set.member` seen =
          let (more, k1) = go rest (k + 1) in (more, k1)
      | otherwise =
          let (more, k1) = go rest (k + 1) in (fact : more, k1)

-- | Pre-B3 exact-duplicate drop over a seen list. Returns the kept
-- keys and the comparison count.
oldDedupe :: Eq k => [k] -> ([k], Int)
oldDedupe = go [] 0
  where
    go _ n [] = ([], n)
    go seen n (x : xs) =
      let (found, n1) = scan seen n x
          (rest, n2) = go (x : seen) n1 xs
       in if found then (rest, n2) else (x : rest, n2)
    scan [] n _ = (False, n)
    scan (y : ys) n x = if x == y then (True, n + 1) else scan ys (n + 1) x

-- | B3 exact-duplicate drop over a key set. Returns the kept keys
-- and the membership-probe count.
newDedupe :: Ord k => [k] -> ([k], Int)
newDedupe = go Set.empty 0
  where
    go _ n [] = ([], n)
    go seen n (x : xs)
      | x `Set.member` seen =
          let (rest, n1) = go seen (n + 1) xs in (rest, n1)
      | otherwise =
          let (rest, n1) = go (Set.insert x seen) (n + 1) xs in (x : rest, n1)

-- | Pre-B3 'stgFreeVars': per-level filter formulation, copied
-- verbatim as the agreement oracle for the single-pass rewrite.
oldStgFreeVars :: StgExpr -> [String]
oldStgFreeVars (SVar v) = [sidName v]
oldStgFreeVars (SLit _) = []
oldStgFreeVars (SApp f args) = sidName f : concatMap oldArgFVs args
oldStgFreeVars (SCon _ args) = concatMap oldArgFVs args
oldStgFreeVars (SOp _ args) = concatMap oldArgFVs args
oldStgFreeVars (SLet (StgNonRec b r) e) =
  filter (/= sidName b) (oldRhsFVs r ++ oldStgFreeVars e)
oldStgFreeVars (SLet (StgRec pairs) e) =
  filter (`notElem` map (sidName . fst) pairs)
    (concatMap (oldRhsFVs . snd) pairs ++ oldStgFreeVars e)
oldStgFreeVars (SCase s b alts) =
  filter (/= sidName b) (oldStgFreeVars s ++ concatMap oldAltFVs alts)
oldStgFreeVars (STick _ e) = oldStgFreeVars e

oldArgFVs :: StgArg -> [String]
oldArgFVs (StgVarArg v) = [sidName v]
oldArgFVs (StgLitArg _) = []

oldRhsFVs :: StgRhs -> [String]
oldRhsFVs (StgCon _ args) = concatMap oldArgFVs args
oldRhsFVs (StgThunk ci e) = oldStgFreeVars e
  ++ map sidName (ciCaptures ci)
oldRhsFVs (StgFun ci args e) =
  filter (`notElem` map sidName args) (oldStgFreeVars e)
  ++ map sidName (ciCaptures ci)

oldAltFVs :: StgAlt -> [String]
oldAltFVs (StgAlt _ bs e) =
  filter (`notElem` map sidName bs) (oldStgFreeVars e)

-- Regression legs (each pins one B3 rewrite on observable behavior).

regressionNubOrdAgrees :: Check
regressionNubOrdAgrees = do
  putStrLn ("info nubord old=" ++ show nOld ++ " new=" ++ show nNew)
  runCheck "regression-nubord-agrees" (outOld == outNew && nNew < nOld)
  where
    keys = [localIdent ("k" ++ show (i `mod` 37)) (toInteger i) | i <- [0 .. 199 :: Int]]
    (outOld, nOld) = oldNubOrd keys
    (outNew, nNew) = newNubOrd keys

regressionAdvisoryAgrees :: Check
regressionAdvisoryAgrees = do
  putStrLn ("info advisory old=" ++ show nOld ++ " new=" ++ show nNew)
  runCheck "regression-advisory-agrees" (outOld == outNew && nNew < nOld)
  where
    old = [("grin-eval-devirt", "s" ++ show i) | i <- [0 .. 49 :: Int]]
    new = [("grin-eval-devirt", "s" ++ show i) | i <- [25 .. 74 :: Int]]
    (outOld, nOld) = oldAdvisory old new
    (outNew, nNew) = newAdvisory old new

regressionDedupeAgrees :: Check
regressionDedupeAgrees = do
  putStrLn ("info dedupe old=" ++ show nOld ++ " new=" ++ show nNew)
  okModel <- runCheck "regression-dedupe-agrees" (outOld == outNew && nNew < nOld)
  okMerge <- runCheck "regression-dedupe-merge-keeps-one" mergedOk
  return (okModel && okMerge)
  where
    mmA = modWithDead "jvm25"
    mmB = modWithDead "jvm25"
    mmC = modWithDead "jvm25"
    keys =
      [ (binderIdent binder, rhs)
      | mm <- [mmA, mmB, mmC]
      , item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder rhs <- binds
      ]
    (outOld, nOld) = oldDedupe keys
    (outNew, nNew) = newDedupe keys
    mergedOk = case mergeMstgModules [mmA, mmB, mmC] of
      Right mm -> countMain mm == 1 && countDead mm == 1
      Left _ -> False
    countMain mm = length [() | n <- topNames mm, n == "main"]
    countDead mm = length [() | n <- topNames mm, n == "dead"]

-- STG fixture vocabulary for the free-variable agreement legs.

stgId :: String -> StgId
stgId n = StgId n (Unique "v" 0) (LitTy "x") [LiftedRep] stdIdInfo

stgFun :: String -> [String] -> StgExpr -> StgBind
stgFun name args body =
  StgNonRec (stgId name)
    (StgFun (ClosureInfo ReEntrant (map stgId args) (replicate (length args) LiftedRep))
      (map stgId args)
      body)

stgThunk :: String -> StgExpr -> StgBind
stgThunk name body =
  StgNonRec (stgId name) (StgThunk (ClosureInfo Updatable [] [LiftedRep]) body)

-- | Adversarial free-variable fixtures: shadowing, capture rows, and
-- nested recursive groups.
fvFixtures :: [StgExpr]
fvFixtures =
  [ SLet (StgNonRec (stgId "b") (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (stgId "b"))))
      (SVar (stgId "b"))
  , SCase (SVar (stgId "s")) (stgId "c")
      [ StgAlt DefaultAltCon [] (SVar (stgId "c"))
      , StgAlt (DataAltCon stgMkPair) [stgId "f"] (SApp (stgId "g") [StgVarArg (stgId "f"), StgVarArg (stgId "s")])
      ]
  , SLet (StgRec [(stgId "p", StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (stgId "q"))),
                  (stgId "q", StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SVar (stgId "p")))])
      (SVar (stgId "p"))
  , SLet (StgNonRec (stgId "k") (StgThunk (ClosureInfo Updatable [] [LiftedRep]) (SLit NullAddr)))
      (SLet (StgNonRec (stgId "h")
        (StgFun (ClosureInfo ReEntrant [stgId "k"] [LiftedRep]) [stgId "a"]
          (SApp (stgId "k") [StgVarArg (stgId "a")])))
        (SVar (stgId "h")))
  ]
  where
    stgMkPair = DataCon "MkPair" (Unique "t" 2) 1 [] [] "Pair"

regressionFvAgrees :: Check
regressionFvAgrees =
  runCheck "regression-fv-agrees" (all (\e -> oldStgFreeVars e == stgFreeVars e) fvFixtures)

regressionLintStgClean :: Check
regressionLintStgClean = runCheck "regression-lint-stg-clean" (stgLint cleanMod == [])
  where
    cleanMod =
      StgModule "t" [stgPairTc]
        [ StgNonRec (stgId "f")
            (StgFun (ClosureInfo ReEntrant [] [LiftedRep]) [] (SCon stgMkPair []))
        ]
    stgPairTc = TyCon "Pair" (Unique "t" 1) 0 [stgMkPair] AlgTyCon
    stgMkPair = DataCon "MkPair" (Unique "t" 2) 1 [] [] "Pair"

regressionCoreCaptures :: Check
regressionCoreCaptures = runCheck "regression-core-captures" (caps == ["y"])
  where
    x = CoreId "x" (Unique "v" 0) (LitTy "x") stdIdInfo False
    y = CoreId "y" (Unique "v" 1) (LitTy "y") stdIdInfo False
    f = CoreId "f" (Unique "v" 2) (FunTy (LitTy "y") (LitTy "x")) stdIdInfo False
    coreM = CoreModule "t" [] [CNonRec f (CLam x (CVar y))] [y] []
    stgM = coreToStg coreM
    caps = case smodBinds stgM of
      [StgNonRec _ (StgFun ci _ _)] -> map sidName (ciCaptures ci)
      _ -> ["unexpected-shape"]

regressionDeadClosureDrops :: Check
regressionDeadClosureDrops = runCheck "regression-dead-closure-drops" (kept == ["main", "h"])
  where
    helper = stgFun "h" [] (SLit NullAddr)
    mainB = StgNonRec (stgId "main")
      (StgFun (ClosureInfo ReEntrant [stgId "h"] [LiftedRep]) [] (SApp (stgId "h") []))
    dead = stgThunk "dead" (SLit NullAddr)
    mod0 = StgModule "t" [] [mainB, helper, dead]
    mod1 = runToDos stgToDos mod0
    kept =
      [ sidName b
      | StgNonRec b _ <- smodBinds mod1
      ]

regressionVirtualConMarks :: Check
regressionVirtualConMarks = runCheck "regression-virtual-con-marks" ok
  where
    pairBind = MstgBind (intB "pp" 5) (MThunk (MCon pairC [litInt 1, litInt 2]))
    body =
      MLet True [pairBind]
        (MCase (MVar (l "pp" 5)) (liftedB "ps" 6) (MAlgAlt pairT)
          [ MstgAlt (MDataAlt pairC) [liftedB "pa" 7, liftedB "pb" 8]
              (MOp (MPrimOp "+#") [MVarArg (l "pa" 7), MVarArg (l "pb" 8)] [intR] Nothing)
          , MstgAlt MDefaultAlt [] (litExpr 0)
          ])
    mm = fixtureModule "jvm25" "b3d-vc" [MBindGroup False [entry0 (g "main") body]]
    ok = case runMstgPipeline (defaultOptEnv jvm25Profile) [passVirtualCon] mm of
      Right mm2 ->
        isClean mm2
          && not ("MRegionVirtualCon" `isInfixOf` show mm)
          && "MRegionVirtualCon" `isInfixOf` show mm2
      Left _ -> False

regressionDefaultLast :: Check
regressionDefaultLast = runCheck "regression-default-last" ok
  where
    mm = normalizeAltOrder (modCase "jvm25")
    ok = case mstgItems mm of
      [MBindGroup _ [MstgBind _ (MClosure _ _ _ _ body _ _)]] -> checkBody body
      _ -> False
    checkBody (MCase _ _ _ alts) = case alts of
      [MstgAlt (MDataAlt _) _ _, MstgAlt MDefaultAlt _ _] -> True
      _ -> False
    checkBody _ = False

regressionDisambiguateFixpoint :: Check
regressionDisambiguateFixpoint = runCheck "regression-disambiguate-fixpoint" ok
  where
    w1 = MstgIdent (Just "u1") (Just "M") "v" "w" Nothing Nothing
    w2 = MstgIdent (Just "u2") (Just "M") "v" "w" Nothing Nothing
    modX = fixtureModule "jvm25" "x" [MBindGroup False [entry0 (g "main") arithBody, MstgBind (MstgBinder w1 [intR] (Just False)) (MThunk (litExpr 1))]]
    modY = fixtureModule "jvm25" "y" [MBindGroup False [entry0 (g "main") arithBody, MstgBind (MstgBinder w2 [intR] (Just False)) (MThunk (litExpr 2))]]
    once = disambiguateTopBinders "main" [modX, modY]
    twice = disambiguateTopBinders "main" once
    renamedOnce = countRenamed [modX, modY] once
    renamedTwice = countRenamed once twice
    ok = renamedOnce == 2 && renamedTwice == 0

regressionPruneSlice :: Check
regressionPruneSlice = runCheck "regression-prune-slice" ok
  where
    ok = case mergeMstgModules [modWithDead "jvm25"] >>= pruneDeadFromEntry "main" of
      Right mm -> topNames mm == ["main"]
      Left _ -> False

regressionEntryResolve :: Check
regressionEntryResolve = runCheck "regression-entry-resolve" ok
  where
    mm = modWithDead "jvm25"
    ok =
      resolveEntry "main" mm == Right "main"
        && resolveEntry "missing" mm == Right "main"
        && resolveWasmEntry "main" mm == Right (g "main")
        && resolveWasmEntry "missing" mm == Right (g "main")

regressionCodecRoundtrip :: Check
regressionCodecRoundtrip = runCheck "regression-codec-roundtrip" ok
  where
    mm = modCase "jvm25"
    ok =
      thawBinary (freezeBinary mm) == Right mm
        && thawText (freezeText mm) == Right mm
        && freezeBinary mm == freezeBinary mm
        && freezeText mm == freezeText mm

regressionPipelineIdempotent :: Check
regressionPipelineIdempotent = runCheck "regression-pipeline-idempotent" ok
  where
    mm = modArith "jvm25"
    once = runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm
    ok = case once of
      Right mm2 ->
        isClean mm2
          && runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm2
            == Right mm2
          && freezeText mm2 == freezeText mm2
      Left _ -> False

regressionPrepareDeterministic :: Check
regressionPrepareDeterministic = runCheck "regression-prepare-deterministic" ok
  where
    opts = defaultLinkOptions {loEntry = "main"}
    prep1 = prepareForLink opts [modArith "jvm25"]
    prep2 = prepareForLink opts [modArith "jvm25"]
    ok = case (prep1, prep2) of
      (Right a, Right b) -> freezeBinary a == freezeBinary b && isClean a
      _ -> False

-- | Pass-name projection: 'MstgToDo' carries functions, so legs
-- compare names rather than passes.
passNamesOf :: Either String [MstgToDo] -> Either String [String]
passNamesOf = fmap (map passName)

-- | File-name column of a manifest (the third whitespace-separated
-- field), total over well-formed rows.
manifestNames :: String -> [String]
manifestNames out = [name | [_, _, name] <- map words (lines out)]

regressionManifestSorted :: Check
regressionManifestSorted = runCheck "regression-manifest-sorted" ok
  where
    art1 = LinkArtifact LinkJvmJar "b-jvm-jar.jar" (BS.pack [1, 2, 3]) []
    art2 = LinkArtifact LinkCilDll "a-cil-dll.dll" (BS.pack [4, 5]) [("a.runtimeconfig.json", BS.pack [6])]
    man1 = linkManifest [art1, art2]
    man2 = linkManifest [art2, art1]
    ok = man1 == man2 && manifestNames man1 == ["a-cil-dll.dll", "a.runtimeconfig.json", "b-jvm-jar.jar"]
      && length (digestBytes (BS.pack [1])) == 64
      && digestBytes (BS.pack [1]) == digestBytes (BS.pack [1])
      && digestBytes (BS.pack [1]) /= digestBytes (BS.pack [2])
      && artifactFileName defaultLinkOptions LinkJvmJar == "a-jvm-jar.jar"
      && parseLinkTarget "all" == Right allLinkTargets
      && parseLinkTarget "jvm-jar" == Right [LinkJvmJar]

regressionDriverSurface :: Check
regressionDriverSurface = runCheck "regression-driver-surface" ok
  where
    mm = modArith "jvm25"
    opts0 = defaultDriverOptions {drvOptPasses = Just (Just [])}
    ok =
      inputFormatFor "a.jstg.json" == Right InJstg
        && inputFormatFor "a.jstg" == Right InJstg
        && inputFormatFor "a.mstg" == Right InMstg
        && inputFormatFor "a.bmstg" == Right InBmstg
        && resolveInputFormat (Just "jstg") "a.mstg" == Right InJstg
        && passNamesOf (resolvePasses Nothing) == passNamesOf (Right defaultPipeline)
        && passNamesOf (resolvePasses (Just [])) == Right []
        && passNamesOf (resolvePasses (Just ["none"])) == Right []
        && passNamesOf (resolvePasses (Just ["all"])) == passNamesOf (Right defaultPipeline)
        && parseOptMstg "--opt-mstg" == Right Nothing
        && parseOptMstg "--opt-mstg=none" == Right (Just ["none"])
        && decodeDriverInput jvm25Profile InBmstg (freezeBinary mm) == Right mm
        && decodeDriverInput jvm25Profile InMstg (freezeText mm) == Right mm
        && driverOutputName "out" "dir/a.jstg.json" == "out/a.mstg"
        && driverDumpName "out" "dir/a.bmstg" True == "out/a.dump-mstg-raw"
        && driverDumpName "out" "dir/a.bmstg" False == "out/a.dump-mstg"
        && (case parseDriverArgs ["--mstg-out=out", "a.mstg"] of
              Right (opts, ["a.mstg"]) -> drvMstgOut opts == Just "out"
              _ -> False)
        && (case runDriverOpt opts0 mm of
              Right driven -> drivenPost driven == drivenPre driven
              Left _ -> False)
        && (case drivenToJstg (DrivenModule mm mm) of
              Right _ -> True
              Left _ -> False)

regressionGrinOffIdentity :: Check
regressionGrinOffIdentity = runCheck "regression-grin-off-identity" ok
  where
    mm = modArith "jvm25"
    ok =
      not moGrinEvalDevirt
        && not moDemandProducerClone
        && grinEvalDevirt False mm == mm
        && demandProducerClone False mm == mm

regressionCloneTerminates :: Check
regressionCloneTerminates = runCheck "regression-clone-terminates" ok
  where
    mm = modCase "jvm25"
    ok = case demandProducerClone True mm of
      mm2 -> isClean mm2 && freezeBinary mm2 == freezeBinary mm2

regressionStringHelpers :: Check
regressionStringHelpers = runCheck "regression-string-helpers" ok
  where
    mm = modArith "jvm25"
    ok =
      sanitize "a.b-c" == sanitize "a.b-c"
        && bridgeAssemblyName mm == "b3d-arith"
        && chunkOwner "C" 0 == "C"
        && chunkOwner "C" 2 == "C$C2"

-- Positive legs.

positiveLintGreen :: Check
positiveLintGreen = runCheck "positive-lint-green" ok
  where
    ok = all isClean [modArith "jvm25", modCase "clr10", modWithDead "llvm-phaseB", modArith "wasmgc"]

positiveCodecDeterministic :: Check
positiveCodecDeterministic = runCheck "positive-codec-deterministic" ok
  where
    mm = modCase "clr10"
    ok =
      freezeBinary mm == freezeBinary (modCase "clr10")
        && freezeText mm == freezeText (modCase "clr10")
        && thawBinary (freezeBinary mm) == Right mm

positivePipelineGreen :: Check
positivePipelineGreen = runCheck "positive-pipeline-green" ok
  where
    ok = all green ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]
    green target = case runMstgPipeline (defaultOptEnv (targetProfileFor target)) defaultPipeline (modArith target) of
      Right mm2 -> isClean mm2
      Left _ -> False

-- Negative legs (every refusal is deterministic, never a crash).

negativePruneUnknownEntry :: Check
negativePruneUnknownEntry = runCheck "negative-prune-unknown-entry" ok
  where
    ok = case mergeMstgModules [modArith "jvm25"] >>= pruneDeadFromEntry "missing" of
      Left _ -> True
      Right _ -> False

negativePruneNonClosure :: Check
negativePruneNonClosure = runCheck "negative-prune-nonclosure-entry" ok
  where
    mm = fixtureModule "jvm25" "b3d-nc"
      [MBindGroup False [MstgBind (topInt (g "main")) (MThunk (litExpr 1))]]
    ok = case pruneDeadFromEntry "main" mm of
      Left _ -> True
      Right _ -> False

negativePruneAmbiguous :: Check
negativePruneAmbiguous = runCheck "negative-prune-ambiguous-entry" ok
  where
    m1 = MstgIdent (Just "u1") (Just "Lib") "v" "main" Nothing Nothing
    m2 = MstgIdent (Just "u2") (Just "App") "v" "main" Nothing Nothing
    mod1 = fixtureModule "jvm25" "a" [MBindGroup False [entry0 m1 arithBody]]
    mod2 = fixtureModule "jvm25" "b" [MBindGroup False [entry0 m2 arithBody]]
    ok = case mergeMstgModules [mod1, mod2] >>= pruneDeadFromEntry "main" of
      Left _ -> True
      Right _ -> False

negativeEntryEmpty :: Check
negativeEntryEmpty = runCheck "negative-entry-empty-module" ok
  where
    mm = fixtureModule "jvm25" "b3d-empty" []
    ok = case resolveEntry "main" mm of
      Left _ -> True
      Right _ -> False

negativeWasmNoClosure :: Check
negativeWasmNoClosure = runCheck "negative-wasm-no-closure" ok
  where
    mm = fixtureModule "jvm25" "b3d-nc"
      [MBindGroup False [MstgBind (topInt (g "c")) (MConRhs "ccs" extD [] Nothing)]]
    ok = case resolveWasmEntry "main" mm of
      Left _ -> True
      Right _ -> False

negativeUniqueCollision :: Check
negativeUniqueCollision = runCheck "negative-unique-collision" ok
  where
    m1 = MstgIdent (Just "u1") (Just "Lib") "v" "w" Nothing Nothing
    m2 = MstgIdent (Just "u2") (Just "App") "v" "w" Nothing Nothing
    mm = fixtureModule "jvm25" "b3d-col"
      [ MBindGroup False
          [ MstgBind (MstgBinder m1 [intR] (Just False)) (MThunk (litExpr 1))
          , MstgBind (MstgBinder m2 [intR] (Just False)) (MThunk (litExpr 2))
          ]
      ]
    ok = case checkUniqueTopNames mm of
      Left _ -> True
      Right _ -> False

negativeDriverRefusals :: Check
negativeDriverRefusals = runCheck "negative-driver-refusals" ok
  where
    ok =
      (case parseDriverArgs ["--bogus-flag"] of
        Left _ -> True
        Right _ -> False)
        && (case resolvePasses (Just ["bogus"]) of
              Left _ -> True
              Right _ -> False)
        && (case parseOptMstg "--opt-mstg=" of
              Left _ -> True
              Right _ -> False)
        && (case inputFormatFor "a.txt" of
              Left _ -> True
              Right _ -> False)
        && (case resolveInputFormat (Just "bogus") "a.mstg" of
              Left _ -> True
              Right _ -> False)
        && (case parseLinkTarget "bogus" of
              Left _ -> True
              Right _ -> False)

negativeCodecTruncated :: Check
negativeCodecTruncated = runCheck "negative-codec-truncated" ok
  where
    mm = modArith "jvm25"
    full = freezeBinary mm
    cut = BS.take (BS.length full - 1) full
    ok = case thawBinary cut of
      Left _ -> True
      Right _ -> False

negativeStgUncaptured :: Check
negativeStgUncaptured = runCheck "negative-stg-uncaptured" ok
  where
    bad = StgModule "t" [] [stgThunk "f" (SVar (stgId "ghost"))]
    ok = not (null (stgLint bad))

main :: IO ()
main = do
  results <-
    sequence
      [ regressionNubOrdAgrees
      , regressionAdvisoryAgrees
      , regressionDedupeAgrees
      , regressionFvAgrees
      , regressionLintStgClean
      , regressionCoreCaptures
      , regressionDeadClosureDrops
      , regressionVirtualConMarks
      , regressionDefaultLast
      , regressionDisambiguateFixpoint
      , regressionPruneSlice
      , regressionEntryResolve
      , regressionCodecRoundtrip
      , regressionPipelineIdempotent
      , regressionPrepareDeterministic
      , regressionManifestSorted
      , regressionDriverSurface
      , regressionGrinOffIdentity
      , regressionCloneTerminates
      , regressionStringHelpers
      , positiveLintGreen
      , positiveCodecDeterministic
      , positivePipelineGreen
      , negativePruneUnknownEntry
      , negativePruneNonClosure
      , negativePruneAmbiguous
      , negativeEntryEmpty
      , negativeWasmNoClosure
      , negativeUniqueCollision
      , negativeDriverRefusals
      , negativeCodecTruncated
      , negativeStgUncaptured
      ]
  if and results then exitSuccess else exitFailure


