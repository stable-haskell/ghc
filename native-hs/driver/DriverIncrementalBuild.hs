-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B11 of the unified in-process driver: execution of a checked
-- incremental plan. Cached units are reused from the previous
-- 'ClosureReceipt'; only the rebuilt subset goes through the emission
-- stage; the result carries the full checked 'ExeReceipt' of the
-- package. Pure and total: no process delegation and no file reads
-- (INV-COMP-006). See Note [Unified driver incremental execution].
module DriverIncrementalBuild
  ( IncrementalBuild (..)
  , runIncrementalBuild
  , runIncrementalBuildArgv
  , verifyIncrementalBuild
  , renderIncrementalBuild
  , driverIncrementalBuildSelfCheck
  ) where

import DriverClosure (ClosureReceipt (..), UnitKey (..), closeDriverPlan)
import DriverIncremental
  ( IncrementalPlan (..)
  , planIncremental
  , verifyIncrementalPlan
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
  , executeDriverPlan
  )
import UnifiedBackend (UnifiedBackend (..))
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..), planUnifiedDriver)

-- Note [Unified driver incremental execution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'planIncremental' (Note [Unified driver incremental planning]) only
-- decides which units are reusable. Phase B11 acts on that decision:
--
-- * the cached units are taken, unit key and all, from the previous
--   closure receipt; nothing is re-emitted for them;
-- * the rebuilt units alone are sent through 'executeDriverPlan', so
--   the emission receipt names exactly the rebuilt roster (and is
--   absent when nothing was rebuilt);
-- * the package-level 'ExeReceipt' is the one of the fresh closure,
--   which 'closeDriverPlan' already linked and assembled over the full
--   home roster, so the final artifact never depends on how much of
--   the previous build was reused.
--
-- 'verifyIncrementalBuild' re-runs the whole build from the same
-- inputs and refuses on any difference. A claimed reused unit that is
-- not in the previous closure refuses first, since it would smuggle in
-- an artifact that was never built. Reuse is only as strong as the
-- unit key (a 64-bit cache identity, see Note [Unified driver closure
-- keys]); consumers that need integrity must still compare CAS
-- digests. Nothing here spawns a process or reads a file.

-- | Result of executing an incremental plan.
data IncrementalBuild = IncrementalBuild
  { ibPlan :: !IncrementalPlan
  , ibReused :: ![UnitKey]
  , ibEmitted :: !(Maybe DriverEmission)
  , ibExe :: !ExeReceipt
  , ibReceipt :: !String
  } deriving (Eq, Show)

-- | Execute an incremental build. See Note [Unified driver incremental execution].
runIncrementalBuild
  :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalBuild
runIncrementalBuild plan prev inputs deps boot = case planIncremental plan prev inputs deps boot of
  Left diag -> Left diag
  Right iplan -> case emitRebuilt iplan of
    Left err -> Left (asDriverDiag "mstg" err)
    Right emitted ->
      let closure = ipClosure iplan
          reused = [u | u <- crUnits closure, ukModule u `elem` ipCached iplan]
      in Right IncrementalBuild
           { ibPlan = iplan
           , ibReused = reused
           , ibEmitted = emitted
           , ibExe = crExe closure
           , ibReceipt = receiptOf iplan emitted
           }
  where
    emitRebuilt :: IncrementalPlan -> Either String (Maybe DriverEmission)
    emitRebuilt iplan = case [i | i <- inputs, miModule i `elem` ipRebuilt iplan] of
      [] -> Right Nothing
      subset -> fmap Just (executeDriverPlan plan subset)

-- | Argv entry: classify with 'planUnifiedDriver', then build.
-- A refused argv answers a @cli@-stage diagnostic. Total.
runIncrementalBuildArgv
  :: [String] -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalBuild
runIncrementalBuildArgv argv prev inputs deps boot = case planUnifiedDriver argv of
  Left refusal -> Left (asDriverDiag "cli" refusal)
  Right plan -> runIncrementalBuild plan prev inputs deps boot

receiptOf :: IncrementalPlan -> Maybe DriverEmission -> String
receiptOf iplan emitted =
  "build: incremental reused=" ++ show (length (ipCached iplan))
    ++ " emitted=" ++ show (maybe 0 (length . laModules . deArtifact) emitted)
    ++ " key=" ++ crKey (ipClosure iplan)
    ++ " package=" ++ lrPackage (erLink (crExe (ipClosure iplan)))

-- | Re-run the build and refuse on any difference.
-- See Note [Unified driver incremental execution].
verifyIncrementalBuild
  :: IncrementalBuild -> UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyIncrementalBuild claimed plan prev inputs deps boot
  | any (`notElem` previousUnits) (ibReused claimed) = Left "build: reused unit not in previous closure"
  | otherwise = case runIncrementalBuild plan prev inputs deps boot of
      Left diag -> Left (show diag)
      Right fresh -> case verifyIncrementalPlan (ibPlan claimed) plan prev inputs deps boot of
        Left err -> Left err
        Right () -> compareWith fresh
  where
    previousUnits :: [UnitKey]
    previousUnits = maybe [] crUnits prev
    compareWith :: IncrementalBuild -> Either String ()
    compareWith fresh
      | ibReused claimed /= ibReused fresh = Left "build: stale reused units"
      | ibEmitted claimed /= ibEmitted fresh = Left "build: stale emission"
      | ibExe claimed /= ibExe fresh = Left "build: stale executable receipt"
      | ibReceipt claimed /= ibReceipt fresh = Left "build: stale receipt line"
      | otherwise = Right ()

-- | One deterministic status line.
renderIncrementalBuild :: IncrementalBuild -> String
renderIncrementalBuild = ibReceipt

-- | Offline self-check rows. Pure and total.
driverIncrementalBuildSelfCheck :: [SelfCheckItem]
driverIncrementalBuildSelfCheck =
  [ SelfCheckItem "build-cold-emits-all"
      (fmap (\b -> (length (ibReused b), emittedCount b)) (build jvmJob Nothing sampleTwo) == Right (0, 2))
  , SelfCheckItem "build-unchanged-emits-nothing"
      (fmap (\b -> (length (ibReused b), ibEmitted b)) (warm sampleTwo) == Right (2, Nothing))
  , SelfCheckItem "build-leaf-change-emits-leaf"
      (fmap (\b -> (map ukModule (ibReused b), emittedCount b)) (warm changedMain) == Right (["LibA"], 1))
  , SelfCheckItem "build-exe-covers-full-roster"
      (fmap (lrHome . erLink . ibExe) (warm changedMain) == Right ["LibA", "Main"])
  , SelfCheckItem "build-exe-independent-of-reuse"
      (fmap ibExe (warm changedMain) == fmap ibExe (build jvmJob Nothing changedMain))
  , SelfCheckItem "build-argv-refusal-is-cli-diag"
      (either ddStage (const "") (runIncrementalBuildArgv ["-fjvm", "-fclr", "x.hs"] Nothing sampleTwo deps ["Prelude"]) == "cli")
  , SelfCheckItem "build-verify-fresh"
      (case (prevOf, warm changedMain) of
        (Right c, Right b) -> verifyIncrementalBuild b jvmJob (Just c) changedMain deps ["Prelude"] == Right ()
        _ -> False)
  , SelfCheckItem "build-verify-forged-reuse"
      (case (prevOf, warm changedMain) of
        (Right c, Right b) ->
          verifyIncrementalBuild b { ibReused = [UnitKey "Ghost" "0" "0"] } jvmJob (Just c) changedMain deps ["Prelude"]
            == Left "build: reused unit not in previous closure"
        _ -> False)
  ]
  where
    sampleTwo, changedMain :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    prevOf :: Either DriverDiag ClosureReceipt
    prevOf = closeDriverPlan jvmJob sampleTwo deps ["Prelude"]
    build :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput] -> Either DriverDiag IncrementalBuild
    build job p ins = runIncrementalBuild job p ins deps ["Prelude"]
    warm :: [MstgInput] -> Either DriverDiag IncrementalBuild
    warm ins = prevOf >>= \c -> build jvmJob (Just c) ins
    emittedCount :: IncrementalBuild -> Int
    emittedCount b = maybe 0 (length . laModules . deArtifact) (ibEmitted b)
