-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B12 of the unified in-process driver: multi-target bundle
-- builds with cross-leg consistency and interface-delta propagation.
-- One source roster is built for several backend legs through the B11
-- incremental executor; the bundle checks that the legs agree on the
-- sources and reports, per leg, which modules changed their interface
-- and which were rebuilt only because a dependency changed. Pure and
-- total: no process delegation and no file reads (INV-COMP-006).
-- See Note [Unified driver bundle consistency].
module DriverBundle
  ( InterfaceDelta (..)
  , LegBuild (..)
  , Bundle (..)
  , interfaceDelta
  , runBundle
  , runBundleArgv
  , verifyBundle
  , renderBundle
  , driverBundleSelfCheck
  ) where

import Data.List (intercalate, nub, sort)

import DriverClosure (ClosureReceipt (..), UnitKey (..), closeDriverPlan)
import DriverIncremental (IncrementalPlan (..))
import DriverIncrementalBuild
  ( IncrementalBuild (..)
  , runIncrementalBuild
  , verifyIncrementalBuild
  )
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DiagSeverity (..)
  , LegArtifact (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , DriverEmission (..)
  , asDriverDiag
  )
import UnifiedBackend (UnifiedBackend (..), backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..), planUnifiedDriver)

-- Note [Unified driver bundle consistency]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A multi-target build (@--target jvm,clr,...@) compiles one source
-- roster once per leg. Phase B12 builds every leg with
-- 'runIncrementalBuild' and then checks what no single leg can see:
--
-- * Cross-leg consistency. Interface hashes depend on the source only
--   (Note [Unified driver closure keys]), so every leg must report the
--   same module roster with the same interface hash per module. Unit
--   keys fold the same dependency keys, so they agree as well, while
--   the closure keys differ because they cover the leg. A bundle with
--   no legs, a serve plan, or two legs selecting the same backend
--   refuses.
--
-- * Interface delta. Against the previous closure of a leg, a module
--   is /changed/ when its interface hash is new or differs, and
--   /propagated/ when its interface is unchanged but its unit key
--   differs, which can only happen through a changed dependency.
--   Every other module is /stable/. Soundness is checked: each
--   propagated module must be a transitive dependent of a changed
--   module, and the changed and propagated sets must be exactly the
--   modules whose unit key differs. Modules that vanished are
--   reported as /removed/. Without a previous closure every module is
--   changed.
--
-- 'verifyBundle' re-runs every leg through 'verifyIncrementalBuild'
-- and recomputes the bundle, so a stale leg, delta or receipt line
-- refuses fail-closed. Nothing here spawns a process or reads a file.

-- | What changed between the previous closure of one leg and the
-- fresh one.
data InterfaceDelta = InterfaceDelta
  { idChanged :: ![String]
  , idPropagated :: ![String]
  , idStable :: ![String]
  , idRemoved :: ![String]
  } deriving (Eq, Show)

-- | One leg of a bundle: its incremental build and its delta.
data LegBuild = LegBuild
  { lbBackend :: !UnifiedBackend
  , lbBuild :: !IncrementalBuild
  , lbDelta :: !InterfaceDelta
  } deriving (Eq, Show)

-- | A consistent multi-target build.
data Bundle = Bundle
  { bdLegs :: ![LegBuild]
  , bdReceipt :: !String
  } deriving (Eq, Show)

-- | Interface delta of a fresh closure against an optional previous one.
-- Dependents are resolved through @deps@. Total.
-- See Note [Unified driver bundle consistency].
interfaceDelta :: Maybe ClosureReceipt -> ClosureReceipt -> InterfaceDelta
interfaceDelta prev fresh = InterfaceDelta changed propagated stable removed
  where
    old :: [UnitKey]
    old = maybe [] crUnits prev
    names :: [String]
    names = map ukModule (crUnits fresh)
    lookupOld :: String -> [UnitKey]
    lookupOld m = [o | o <- old, ukModule o == m]
    changed = [ukModule u | u <- crUnits fresh, all ((/= ukInterface u) . ukInterface) (lookupOld (ukModule u))]
    propagated = [ ukModule u | u <- crUnits fresh, ukModule u `notElem` changed
                 , all ((/= ukKey u) . ukKey) (lookupOld (ukModule u)) ]
    stable = [m | m <- names, m `notElem` changed, m `notElem` propagated]
    removed = [ukModule o | o <- old, ukModule o `notElem` names]

-- | Transitive dependents of a module set, in fixpoint order. Total.
dependentsOf :: [(String, [String])] -> [String] -> [String]
dependentsOf deps seeds = go seeds []
  where
    go :: [String] -> [String] -> [String]
    go [] acc = acc
    go (m : rest) acc =
      let direct = [n | (n, ds) <- deps, m `elem` ds, n `notElem` acc, n `notElem` rest]
      in go (rest ++ direct) (acc ++ direct)

-- | Soundness of one delta against the dependency edges.
deltaSound :: [(String, [String])] -> InterfaceDelta -> Bool
deltaSound deps d = all (`elem` dependentsOf deps (idChanged d)) (idPropagated d)

-- | Build every leg and check cross-leg consistency.
-- See Note [Unified driver bundle consistency].
runBundle
  :: [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag Bundle
runBundle legs inputs deps boot
  | null legs = Left (bundleDiag "bundle: no target legs")
  | otherwise = case traverse selectLeg legs of
      Left diag -> Left diag
      Right backends
        | length (nub backends) /= length backends -> Left (bundleDiag "bundle: duplicate leg")
        | otherwise -> case traverse buildLeg (zip backends legs) of
            Left diag -> Left diag
            Right built -> checked built
  where
    selectLeg :: (UnifiedDriverPlan, Maybe ClosureReceipt) -> Either DriverDiag UnifiedBackend
    selectLeg (PlanCompileJob job, _) = Right (cjBackend job)
    selectLeg (PlanServeDaemon _, _) = Left (asDriverDiag "mstg" "mstg: plan serves daemon in-process; no compilation to verify")
    buildLeg :: (UnifiedBackend, (UnifiedDriverPlan, Maybe ClosureReceipt)) -> Either DriverDiag LegBuild
    buildLeg (backend, (plan, prev)) = case runIncrementalBuild plan prev inputs deps boot of
      Left diag -> Left diag
      Right build ->
        let closure = ipClosure (ibPlan build)
            delta = interfaceDelta prev closure
        in if deltaSound deps delta
             then Right (LegBuild backend build delta)
             else Left (bundleDiag ("bundle: unsound delta for " ++ backendFlag backend))
    checked :: [LegBuild] -> Either DriverDiag Bundle
    checked built = case crossLegProblem built of
      Just err -> Left (bundleDiag err)
      Nothing -> Right (Bundle built (receiptOf built))

bundleDiag :: String -> DriverDiag
bundleDiag = DriverDiag "bundle" DiagError

-- | First cross-leg disagreement, if any. Total.
crossLegProblem :: [LegBuild] -> Maybe String
crossLegProblem built = case map units built of
  [] -> Just "bundle: no target legs"
  (first : rest)
    | any ((/= map ukModule first) . map ukModule) rest -> Just "bundle: legs disagree on module roster"
    | any ((/= map ukInterface first) . map ukInterface) rest -> Just "bundle: legs disagree on interface hashes"
    | any ((/= map ukKey first) . map ukKey) rest -> Just "bundle: legs disagree on unit keys"
    | length (nub keys) /= length keys -> Just "bundle: legs share a closure key"
    | otherwise -> Nothing
  where
    units :: LegBuild -> [UnitKey]
    units = crUnits . ipClosure . ibPlan . lbBuild
    keys :: [String]
    keys = map (crKey . ipClosure . ibPlan . lbBuild) built

receiptOf :: [LegBuild] -> String
receiptOf built =
  "bundle: legs=" ++ show (length built)
    ++ " targets=" ++ intercalate "," (map (backendFlag . lbBackend) built)
    ++ " emitted=" ++ intercalate "," (map (show . emittedOf) built)
    ++ " changed=" ++ show (length (sort (nub (concatMap (idChanged . lbDelta) built))))
  where
    emittedOf :: LegBuild -> Int
    emittedOf b = maybe 0 (length . laModules . deArtifact) (ibEmitted (lbBuild b))

-- | Argv entry: one argv per leg, each classified with
-- 'planUnifiedDriver'. A refused argv answers a @cli@-stage
-- diagnostic. Total.
runBundleArgv
  :: [([String], Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag Bundle
runBundleArgv legs inputs deps boot = case traverse classify legs of
  Left refusal -> Left (asDriverDiag "cli" refusal)
  Right planned -> runBundle planned inputs deps boot
  where
    classify :: ([String], Maybe ClosureReceipt) -> Either String (UnifiedDriverPlan, Maybe ClosureReceipt)
    classify (argv, prev) = fmap (\plan -> (plan, prev)) (planUnifiedDriver argv)

-- | Re-run the bundle and refuse on any difference.
-- See Note [Unified driver bundle consistency].
verifyBundle
  :: Bundle -> [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyBundle claimed legs inputs deps boot
  | length (bdLegs claimed) /= length legs = Left "bundle: stale leg count"
  | otherwise = case traverse verifyLeg (zip (bdLegs claimed) legs) of
      Left err -> Left err
      Right _ -> case runBundle legs inputs deps boot of
        Left diag -> Left (show diag)
        Right fresh
          | map lbDelta (bdLegs claimed) /= map lbDelta (bdLegs fresh) -> Left "bundle: stale interface delta"
          | map lbBackend (bdLegs claimed) /= map lbBackend (bdLegs fresh) -> Left "bundle: stale leg order"
          | bdLegs claimed /= bdLegs fresh -> Left "bundle: stale leg build"
          | bdReceipt claimed /= bdReceipt fresh -> Left "bundle: stale receipt line"
          | otherwise -> Right ()
  where
    verifyLeg :: (LegBuild, (UnifiedDriverPlan, Maybe ClosureReceipt)) -> Either String ()
    verifyLeg (leg, (plan, prev)) = verifyIncrementalBuild (lbBuild leg) plan prev inputs deps boot

-- | One deterministic status line.
renderBundle :: Bundle -> String
renderBundle = bdReceipt

-- | Offline self-check rows. Pure and total.
driverBundleSelfCheck :: [SelfCheckItem]
driverBundleSelfCheck =
  [ SelfCheckItem "bundle-cold-emits-every-leg"
      (fmap (map (emitted . lbBuild) . bdLegs) (bundle [jvmLeg, clrLeg] sampleTwo) == Right [2, 2])
  , SelfCheckItem "bundle-legs-agree-on-interfaces"
      (case bundle [jvmLeg, clrLeg] sampleTwo of
        Right b -> crossLegProblem (bdLegs b) == Nothing
        Left _ -> False)
  , SelfCheckItem "bundle-closure-keys-differ-per-leg"
      (either (const False) (\b -> length (nub (map (crKey . ipClosure . ibPlan . lbBuild) (bdLegs b))) == 2)
        (bundle [jvmLeg, clrLeg] sampleTwo))
  , SelfCheckItem "bundle-leaf-delta-is-leaf-only"
      (fmap deltas (warmBundle changedMain) == Right (replicate 2 (InterfaceDelta ["Main"] [] ["LibA"] [])))
  , SelfCheckItem "bundle-lib-delta-propagates"
      (fmap deltas (warmBundle changedLib) == Right (replicate 2 (InterfaceDelta ["LibA"] ["Main"] [] [])))
  , SelfCheckItem "bundle-removed-module-reported"
      (either (const False) (\c -> idRemoved (interfaceDelta (Just c) c { crUnits = drop 1 (crUnits c) }) == ["LibA"]) prevJvm)
  , SelfCheckItem "bundle-refuses-duplicate-leg"
      (either ddMessage (const "") (bundle [jvmLeg, jvmLeg] sampleTwo) == "bundle: duplicate leg")
  , SelfCheckItem "bundle-refuses-no-legs"
      (either ddMessage (const "") (bundle [] sampleTwo) == "bundle: no target legs")
  ]
  where
    sampleTwo, changedLib, changedMain :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
    changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJobOf, clrJobOf :: UnifiedDriverPlan
    jvmJobOf = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJobOf = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    jvmLeg, clrLeg :: (UnifiedDriverPlan, Maybe ClosureReceipt)
    jvmLeg = (jvmJobOf, Nothing)
    clrLeg = (clrJobOf, Nothing)
    prevJvm :: Either DriverDiag ClosureReceipt
    prevJvm = closeDriverPlan jvmJobOf sampleTwo deps ["Prelude"]
    bundle :: [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput] -> Either DriverDiag Bundle
    bundle legs ins = runBundle legs ins deps ["Prelude"]
    warmBundle :: [MstgInput] -> Either DriverDiag Bundle
    warmBundle ins = do
      pj <- prevJvm
      pc <- closeDriverPlan clrJobOf sampleTwo deps ["Prelude"]
      bundle [(jvmJobOf, Just pj), (clrJobOf, Just pc)] ins
    deltas :: Bundle -> [InterfaceDelta]
    deltas = map lbDelta . bdLegs
    emitted :: IncrementalBuild -> Int
    emitted = maybe 0 (length . laModules . deArtifact) . ibEmitted
