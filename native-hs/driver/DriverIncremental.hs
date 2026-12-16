-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B10 of the unified in-process driver: checked incremental
-- planning. Splits the home roster of one plan into units reusable from
-- a previous 'ClosureReceipt' and units to rebuild, using the B9 unit
-- keys. Pure and total: no process delegation and no file reads
-- (INV-COMP-006). See Note [Unified driver incremental planning].
module DriverIncremental
  ( IncrementalPlan (..)
  , planIncremental
  , verifyIncrementalPlan
  , renderIncrementalPlan
  , driverIncrementalSelfCheck
  , LegDelta (..)
  , legDelta
  , LegsIncremental (..)
  , planIncrementalLegs
  , planIncrementalLegsArgv
  , verifyIncrementalLegs
  , renderIncrementalLegs
  , driverIncrementalLegsSelfCheck
  ) where

import Data.List (nub)

import DriverClosure
  ( ClosureReceipt (..)
  , UnitKey (..)
  , closeDriverPlan
  , interfaceHash
  , verifyClosureChain
  , verifyClosureReceipt
  )
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DriverEmission (..)
  , ExeReceipt (..)
  , LegArtifact (..)
  , LinkReceipt (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , asDriverDiag
  )
import UnifiedBackend (UnifiedBackend (..), backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..), planUnifiedLegs)

-- Note [Unified driver incremental planning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Given the closure receipt of a previous build and the current
-- sources, a module is /cached/ iff the previous closure holds a unit
-- of the same name with the same unit key, and the two builds agree on
-- the leg (backend flag, capability, object format, package) and on
-- the sorted boot roster. Otherwise it is /rebuilt/. Because a unit
-- key folds the keys of its home dependencies (Note [Unified driver
-- closure keys]), the cached set is dependency-closed: no cached unit
-- depends on a rebuilt one. If the leg or boot roster differs, every
-- unit is rebuilt, since those inputs are not part of a unit key.
--
-- The previous receipt is first checked with 'verifyClosureChain', so a
-- forged receipt line refuses fail-closed. Its unit keys cannot be
-- recomputed here (the old sources are gone); a stale claim therefore
-- costs at most a rebuild or, if the claim is forged consistently, a
-- wrong reuse, which is why consumers still compare CAS digests.
-- 'verifyIncrementalPlan' re-derives the whole plan from the same
-- inputs and refuses on any difference.

-- | Outcome of incremental planning, in home roster order.
data IncrementalPlan = IncrementalPlan
  { ipCached :: ![String]
  , ipRebuilt :: ![String]
  , ipClosure :: !ClosureReceipt
  } deriving (Eq, Show)

-- | The leg and boot inputs that unit keys do not cover.
legOf :: ClosureReceipt -> (String, String, String, String, [String])
legOf c =
  ( backendFlag (laBackend art), laCapability art, laObjectFormat art
  , lrPackage link, lrBoot link )
  where
    link = erLink (crExe c)
    art = deArtifact (lrEmission link)

-- | Plan an incremental build. See Note [Unified driver incremental planning].
planIncremental
  :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalPlan
planIncremental plan prev inputs deps boot = case closeDriverPlan plan inputs deps boot of
  Left diag -> Left diag
  Right fresh -> case prev of
    Nothing -> Right (IncrementalPlan [] (map ukModule (crUnits fresh)) fresh)
    Just old -> case verifyClosureChain [old] of
      Left err -> Left (asDriverDiag "cache" err)
      Right _ -> Right (split old fresh)
  where
    split :: ClosureReceipt -> ClosureReceipt -> IncrementalPlan
    split old fresh =
      let reusable u = legOf old == legOf fresh && ukKey u `elem` map ukKey (sameModule u old)
          (hit, miss) = partitionBy reusable (crUnits fresh)
      in IncrementalPlan (map ukModule hit) (map ukModule miss) fresh
    sameModule :: UnitKey -> ClosureReceipt -> [UnitKey]
    sameModule u c = [o | o <- crUnits c, ukModule o == ukModule u]

partitionBy :: (a -> Bool) -> [a] -> ([a], [a])
partitionBy p xs = ([x | x <- xs, p x], [x | x <- xs, not (p x)])

-- | Re-derive the plan and refuse on any difference.
-- See Note [Unified driver incremental planning].
verifyIncrementalPlan
  :: IncrementalPlan -> UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyIncrementalPlan claimed plan prev inputs deps boot =
  case planIncremental plan prev inputs deps boot of
    Left diag -> Left (show diag)
    Right fresh
      | verifyClosureReceipt (ipClosure claimed) inputs deps /= Right () -> Left "cache: stale incremental closure"
      | ipCached claimed /= ipCached fresh -> Left "cache: stale cached subset"
      | ipRebuilt claimed /= ipRebuilt fresh -> Left "cache: stale rebuilt subset"
      | otherwise -> Right ()

-- | One deterministic status line.
renderIncrementalPlan :: IncrementalPlan -> String
renderIncrementalPlan p =
  "cache: incremental cached=" ++ show (length (ipCached p))
    ++ " rebuilt=" ++ show (length (ipRebuilt p))
    ++ " key=" ++ crKey (ipClosure p)

-- | Offline self-check rows. Pure and total.
driverIncrementalSelfCheck :: [SelfCheckItem]
driverIncrementalSelfCheck =
  [ SelfCheckItem "incr-cold-rebuilds-all" (fmap ipRebuilt (planFor jvmJob Nothing sampleTwo) == Right ["LibA", "Main"])
  , SelfCheckItem "incr-unchanged-all-cached"
      (fmap (\p -> (ipCached p, ipRebuilt p)) (warm jvmJob sampleTwo) == Right (["LibA", "Main"], []))
  , SelfCheckItem "incr-dependent-rebuilt"
      (fmap (\p -> (ipCached p, ipRebuilt p)) (warm jvmJob changedLib) == Right ([], ["LibA", "Main"]))
  , SelfCheckItem "incr-leaf-change-keeps-dependency"
      (fmap (\p -> (ipCached p, ipRebuilt p)) (warm jvmJob changedMain) == Right (["LibA"], ["Main"]))
  , SelfCheckItem "incr-leg-change-rebuilds-all"
      (fmap ipCached (either Left (\c -> planFor clrJob (Just c) sampleTwo) (closeOf jvmJob)) == Right [])
  , SelfCheckItem "incr-forged-previous-refuses"
      (either (const False) (\c -> either ddStage (const "") (planFor jvmJob (Just c { crReceipt = "x" }) sampleTwo) == "cache") (closeOf jvmJob))
  , SelfCheckItem "incr-verify-fresh"
      (either (const False) (\p -> verifyIncrementalPlan p jvmJob Nothing sampleTwo deps ["Prelude"] == Right ())
        (planFor jvmJob Nothing sampleTwo))
  , SelfCheckItem "incr-verify-stale-subset"
      (either (const False)
        (\p -> verifyIncrementalPlan p { ipRebuilt = [] } jvmJob Nothing sampleTwo deps ["Prelude"] == Left "cache: stale rebuilt subset")
        (planFor jvmJob Nothing sampleTwo))
  ]
  where
    sampleTwo, changedLib, changedMain :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
    changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJob, clrJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    closeOf :: UnifiedDriverPlan -> Either DriverDiag ClosureReceipt
    closeOf job = closeDriverPlan job sampleTwo deps ["Prelude"]
    planFor :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput] -> Either DriverDiag IncrementalPlan
    planFor job prev ins = planIncremental job prev ins deps ["Prelude"]
    warm :: UnifiedDriverPlan -> [MstgInput] -> Either DriverDiag IncrementalPlan
    warm job ins = closeOf job >>= \c -> planFor job (Just c) ins

-- Note [Unified driver incremental legs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @--and@ bundle compiles one module graph for several legs. Two
-- things do not depend on the leg and are therefore computed once:
--
-- * the module graph: the home roster with each module's interface
--   hash ('interfaceHash' covers the module name and declaration set
--   only, never the leg), kept in 'liGraph';
-- * the interface delta against the previous build of that leg
--   ('LegDelta'): a rebuilt module is /changed/ when its own
--   interface hash is new or differs from the previous closure, and
--   /recompiled/ when only a dependency or the leg changed (its own
--   interface is the same). Reused modules are /reused/. The three
--   sets partition the home roster, in roster order.
--
-- Each leg keeps its own 'IncrementalPlan' because unit keys fold the
-- leg (Note [Unified driver closure keys]); a previous receipt of one
-- leg is never offered to another. 'planIncrementalLegs' takes one
-- previous receipt per leg, positionally, and refuses a length
-- mismatch rather than guessing the pairing. Every leg's closure must
-- agree with 'liGraph' on module order and interface hashes;
-- 'verifyIncrementalLegs' re-derives everything and refuses on any
-- difference. 'DriverBundle' (B12) derives a closure-based delta with
-- removed-module and propagation checks on top of this layer; the names
-- here are distinct because that module imports this one. Nothing here
-- spawns a process or reads a file.

-- | Interface-level classification of one leg's home roster.
-- See Note [Unified driver incremental legs].
data LegDelta = LegDelta
  { ldChanged :: ![String]
  , ldRecompiled :: ![String]
  , ldReused :: ![String]
  } deriving (Eq, Show)

-- | Classify the rebuilt and cached modules of a plan against the
-- previous closure of the same leg. Total.
-- See Note [Unified driver incremental legs].
legDelta :: Maybe ClosureReceipt -> IncrementalPlan -> LegDelta
legDelta prev iplan = LegDelta
  { ldChanged = [ukModule u | u <- units, ukModule u `elem` ipRebuilt iplan, not (sameInterface u)]
  , ldRecompiled = [ukModule u | u <- units, ukModule u `elem` ipRebuilt iplan, sameInterface u]
  , ldReused = [ukModule u | u <- units, ukModule u `elem` ipCached iplan]
  }
  where
    units = crUnits (ipClosure iplan)
    sameInterface :: UnitKey -> Bool
    sameInterface u = ukInterface u `elem` [ukInterface o | o <- maybe [] crUnits prev, ukModule o == ukModule u]

-- | Incremental plans of every leg of a bundle over one shared module
-- graph. See Note [Unified driver incremental legs].
data LegsIncremental = LegsIncremental
  { liGraph :: ![(String, String)]
  , liLegs :: ![(IncrementalPlan, LegDelta)]
  } deriving (Eq, Show)

-- | Plan all legs at once, one previous receipt per leg.
-- See Note [Unified driver incremental legs].
planIncrementalLegs
  :: [UnifiedDriverPlan] -> [Maybe ClosureReceipt] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag LegsIncremental
planIncrementalLegs plans prevs inputs deps boot
  | null plans = Left (asDriverDiag "cache" "cache: no legs to plan")
  | length plans /= length prevs = Left (asDriverDiag "cache" "cache: previous receipts do not match legs")
  | length (nub plans) /= length plans = Left (asDriverDiag "cache" "cache: duplicate leg plan")
  | otherwise = fmap (LegsIncremental graph) (traverse leg (zip plans prevs))
  where
    graph :: [(String, String)]
    graph = [(miModule i, interfaceHash i) | i <- inputs]
    leg :: (UnifiedDriverPlan, Maybe ClosureReceipt) -> Either DriverDiag (IncrementalPlan, LegDelta)
    leg (plan, prev) = fmap (\p -> (p, legDelta prev p)) (planIncremental plan prev inputs deps boot)

-- | Argv entry: legs as already split argvs, planned through
-- 'planUnifiedLegs'. A refused leg answers a @cli@-stage diagnostic.
-- Total. See Note [Unified driver leg plans].
planIncrementalLegsArgv
  :: [[String]] -> [Maybe ClosureReceipt] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag LegsIncremental
planIncrementalLegsArgv legs prevs inputs deps boot = case planUnifiedLegs legs of
  Left refusal -> Left (asDriverDiag "cli" refusal)
  Right plans -> planIncrementalLegs plans prevs inputs deps boot

-- | Re-derive the legs plan and refuse on any difference.
-- See Note [Unified driver incremental legs].
verifyIncrementalLegs
  :: LegsIncremental -> [UnifiedDriverPlan] -> [Maybe ClosureReceipt] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyIncrementalLegs claimed plans prevs inputs deps boot =
  case planIncrementalLegs plans prevs inputs deps boot of
    Left diag -> Left (show diag)
    Right fresh
      | liGraph claimed /= liGraph fresh -> Left "cache: stale module graph"
      | length (liLegs claimed) /= length (liLegs fresh) -> Left "cache: stale leg count"
      | otherwise -> mapM_ checkLeg (zip3 (liLegs claimed) (liLegs fresh) (zip plans prevs))
  where
    checkLeg :: ((IncrementalPlan, LegDelta), (IncrementalPlan, LegDelta), (UnifiedDriverPlan, Maybe ClosureReceipt)) -> Either String ()
    checkLeg ((cp, cd), (_, fd), (plan, prev))
      | cd /= fd = Left "cache: stale interface delta"
      | otherwise = verifyIncrementalPlan cp plan prev inputs deps boot

-- | One deterministic status line over all legs.
renderIncrementalLegs :: LegsIncremental -> String
renderIncrementalLegs l =
  "cache: legs=" ++ show (length ls)
    ++ " graph=" ++ show (length (liGraph l))
    ++ " changed=" ++ show (sum [length (ldChanged d) | (_, d) <- ls])
    ++ " recompiled=" ++ show (sum [length (ldRecompiled d) | (_, d) <- ls])
    ++ " reused=" ++ show (sum [length (ldReused d) | (_, d) <- ls])
  where
    ls = liLegs l

-- | Offline self-check rows for the multi-leg layer. Pure and total.
driverIncrementalLegsSelfCheck :: [SelfCheckItem]
driverIncrementalLegsSelfCheck =
  [ SelfCheckItem "legs-cold-all-changed"
      (fmap deltas (legs sampleTwo [Nothing, Nothing]) == Right (replicate 2 (["LibA", "Main"], [], [])))
  , SelfCheckItem "legs-warm-all-reused"
      (fmap deltas (warm sampleTwo) == Right (replicate 2 ([], [], ["LibA", "Main"])))
  , SelfCheckItem "legs-dependency-change-recompiles-dependent"
      (fmap deltas (warm changedLib) == Right (replicate 2 (["LibA"], ["Main"], [])))
  , SelfCheckItem "legs-leaf-change-reuses-dependency"
      (fmap deltas (warm changedMain) == Right (replicate 2 (["Main"], [], ["LibA"])))
  , SelfCheckItem "legs-other-leg-receipt-recompiles-without-interface-change"
      (case (closeOf jvmJob, closeOf clrJob) of
        (Right j, Right c) -> fmap deltas (legs sampleTwo [Just c, Just j]) == Right (replicate 2 ([], ["LibA", "Main"], []))
        _ -> False)
  , SelfCheckItem "legs-graph-shared-interface-hashes"
      (fmap liGraph (legs sampleTwo [Nothing, Nothing]) == Right [(miModule i, interfaceHash i) | i <- sampleTwo])
  , SelfCheckItem "legs-refuse-receipt-count-mismatch"
      (either ddStage (const "") (legs sampleTwo [Nothing]) == "cache")
  , SelfCheckItem "legs-argv-refuses-daemon-leg"
      (either ddStage (const "") (planIncrementalLegsArgv [["--make", "Foo.hs"], ["--lsp"]] [Nothing, Nothing] sampleTwo deps ["Prelude"]) == "cli")
  , SelfCheckItem "legs-verify-fresh"
      (either (const False) (\l -> verifyIncrementalLegs l [jvmJob, clrJob] [Nothing, Nothing] sampleTwo deps ["Prelude"] == Right ())
        (legs sampleTwo [Nothing, Nothing]))
  , SelfCheckItem "legs-verify-stale-delta"
      (either (const False)
        (\l -> verifyIncrementalLegs l { liLegs = [(p, d { ldReused = ["LibA"] }) | (p, d) <- liLegs l] } [jvmJob, clrJob] [Nothing, Nothing] sampleTwo deps ["Prelude"]
          == Left "cache: stale interface delta")
        (legs sampleTwo [Nothing, Nothing]))
  ]
  where
    sampleTwo, changedLib, changedMain :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
    changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJob, clrJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    closeOf :: UnifiedDriverPlan -> Either DriverDiag ClosureReceipt
    closeOf job = closeDriverPlan job sampleTwo deps ["Prelude"]
    legs :: [MstgInput] -> [Maybe ClosureReceipt] -> Either DriverDiag LegsIncremental
    legs ins prevs = planIncrementalLegs [jvmJob, clrJob] prevs ins deps ["Prelude"]
    warm :: [MstgInput] -> Either DriverDiag LegsIncremental
    warm ins = do
      j <- closeOf jvmJob
      c <- closeOf clrJob
      legs ins [Just j, Just c]
    deltas :: LegsIncremental -> [([String], [String], [String])]
    deltas l = [(ldChanged d, ldRecompiled d, ldReused d) | (_, d) <- liLegs l]
