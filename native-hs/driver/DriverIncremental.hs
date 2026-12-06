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
  ) where

import DriverClosure
  ( ClosureReceipt (..)
  , UnitKey (..)
  , closeDriverPlan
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
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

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
