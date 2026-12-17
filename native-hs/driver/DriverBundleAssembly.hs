-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B13 of the unified in-process driver: checked executable /
-- archive assembly of a multi-target bundle. A consistent 'Bundle'
-- (B12) is folded into one 'BundleManifest' that names, per leg, the
-- executable/archive file, its linked package, its closure key and how
-- much of it was reused or emitted, under one aggregate manifest key.
-- Pure and total: no process delegation and no file reads
-- (INV-COMP-006). See Note [Unified driver bundle assembly].
module DriverBundleAssembly
  ( BundleMember (..)
  , BundleManifest (..)
  , assembleBundle
  , assembleBundleArgv
  , verifyBundleManifest
  , verifyAssembledBundle
  , renderBundleManifest
  , driverBundleAssemblySelfCheck
  ) where

import Data.List (intercalate, nub)

import DriverBundle
  ( Bundle (..)
  , LegBuild (..)
  , runBundle
  , runBundleArgv
  , verifyBundle
  )
import DriverClosure (ClosureReceipt (..), closeDriverPlan, interfaceHash)
import DriverIncremental (IncrementalPlan (..))
import DriverIncrementalBuild (IncrementalBuild (..))
import InTreeMstgPipeline
  ( DriverDiag (..)
  , DiagSeverity (..)
  , DriverEmission (..)
  , ExeReceipt (..)
  , LegArtifact (..)
  , LinkReceipt (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , linkPackageName
  )
import UnifiedBackend (UnifiedBackend (..), backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

-- Note [Unified driver bundle assembly]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'runBundle' (Note [Unified driver bundle consistency]) proves that the
-- legs of a multi-target build agree on the sources. Phase B13 adds the
-- output side: what a consumer of the bundle may rely on when it picks
-- up the produced files. 'assembleBundle' refuses unless, for every leg,
--
-- * the executable/archive name is the one derived from the linked
--   package (@exe-@ ahead of the package name),
-- * the package name is the canonical 'linkPackageName' of the leg and
--   its home and boot rosters, so a forged or renamed package cannot be
--   claimed,
-- * the executable receipt belongs to the same backend as the leg, and
-- * no two legs share an executable or package file name, since they
--   would overwrite each other in one output directory.
--
-- The manifest key hashes the leg flags, executable names and closure
-- keys as one ordered declaration ('interfaceHash' sorts declarations,
-- so the members are joined first), so any changed source, leg set or leg order changes it. It is a
-- 64-bit cache identity like the closure keys (Note [Unified driver
-- closure keys]), not an integrity proof. 'verifyBundleManifest'
-- re-derives the manifest from the bundle and refuses on any
-- difference; 'verifyAssembledBundle' also re-runs the bundle itself.
-- Nothing here spawns a process or reads a file.

-- | One leg of the manifest.
data BundleMember = BundleMember
  { bmBackend :: !UnifiedBackend
  , bmExecutable :: !String
  , bmPackage :: !String
  , bmClosureKey :: !String
  , bmReused :: !Int
  , bmEmitted :: !Int
  } deriving (Eq, Show)

-- | The assembled output of a bundle.
data BundleManifest = BundleManifest
  { bmMembers :: ![BundleMember]
  , bmKey :: !String
  , bmReceipt :: !String
  } deriving (Eq, Show)

assemblyDiag :: String -> DriverDiag
assemblyDiag = DriverDiag "bundle" DiagError

-- | First problem of one leg's output, if any. Total.
-- See Note [Unified driver bundle assembly].
legProblem :: LegBuild -> Maybe String
legProblem leg
  | exeBackend /= lbBackend leg = Just ("assembly: executable receipt of another backend for " ++ flag)
  | package /= linkPackageName (lbBackend leg) (lrHome link) (lrBoot link) =
      Just ("assembly: non-canonical package name for " ++ flag)
  | erExecutable exe /= "exe-" ++ package = Just ("assembly: non-canonical executable name for " ++ flag)
  | otherwise = Nothing
  where
    exe :: ExeReceipt
    exe = ibExe (lbBuild leg)
    link :: LinkReceipt
    link = erLink exe
    package :: String
    package = lrPackage link
    exeBackend :: UnifiedBackend
    exeBackend = laBackend (deArtifact (lrEmission link))
    flag :: String
    flag = backendFlag (lbBackend leg)

memberOf :: LegBuild -> BundleMember
memberOf leg = BundleMember
  { bmBackend = lbBackend leg
  , bmExecutable = erExecutable exe
  , bmPackage = lrPackage (erLink exe)
  , bmClosureKey = crKey (ipClosure (ibPlan build))
  , bmReused = length (ibReused build)
  , bmEmitted = maybe 0 (length . laModules . deArtifact) (ibEmitted build)
  }
  where
    build :: IncrementalBuild
    build = lbBuild leg
    exe :: ExeReceipt
    exe = ibExe build

-- | Fold a consistent bundle into its manifest. Total.
-- See Note [Unified driver bundle assembly].
assembleBundle :: Bundle -> Either DriverDiag BundleManifest
assembleBundle bundle = case [p | Just p <- map legProblem legs] of
  (problem : _) -> Left (assemblyDiag problem)
  [] | null members -> Left (assemblyDiag "assembly: no legs")
     | hasDuplicate (map bmExecutable members) -> Left (assemblyDiag "assembly: legs share an executable name")
     | hasDuplicate (map bmPackage members) -> Left (assemblyDiag "assembly: legs share a package name")
     -- 'runBundle' refuses a repeated backend and a shared closure
     -- key before assembly, but 'assembleBundle' is also reachable
     -- directly with a hand-built 'Bundle'. Two legs for one backend
     -- can still carry distinct package/executable names (different
     -- roster lengths), and two legs can be forged to one closure
     -- key, so both shapes refuse here too -- after the name checks
     -- above, preserving their established refusal texts.
     | hasDuplicate (map (backendFlag . bmBackend) members) -> Left (assemblyDiag "assembly: legs share a backend")
     | hasDuplicate (map bmClosureKey members) -> Left (assemblyDiag "assembly: legs share a closure key")
     | otherwise -> Right (BundleManifest members key (receiptOf members key))
  where
    legs :: [LegBuild]
    legs = bdLegs bundle
    members :: [BundleMember]
    members = map memberOf legs
    key :: String
    key = interfaceHash (MstgInput "bundle-manifest" [intercalate "|" (map identity members)])
    identity :: BundleMember -> String
    identity m = intercalate ":" [backendFlag (bmBackend m), bmExecutable m, bmClosureKey m]
    hasDuplicate :: [String] -> Bool
    hasDuplicate xs = length (nub xs) /= length xs

receiptOf :: [BundleMember] -> String -> String
receiptOf members key =
  "manifest: legs=" ++ show (length members)
    ++ " key=" ++ key
    ++ " executables=" ++ intercalate "," (map bmExecutable members)
    ++ " emitted=" ++ intercalate "," (map (show . bmEmitted) members)
    ++ " reused=" ++ intercalate "," (map (show . bmReused) members)

-- | Argv entry: one argv per leg, classified by 'runBundleArgv' (and so
-- by 'planUnifiedDriver'), built, then assembled. Total.
-- See Note [Unified driver bundle assembly].
assembleBundleArgv
  :: [([String], Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag BundleManifest
assembleBundleArgv legs inputs deps boot = runBundleArgv legs inputs deps boot >>= assembleBundle

-- | Re-derive the manifest from the bundle and refuse on any difference.
-- See Note [Unified driver bundle assembly].
verifyBundleManifest :: BundleManifest -> Bundle -> Either String ()
verifyBundleManifest claimed bundle = case assembleBundle bundle of
  Left diag -> Left (show diag)
  Right fresh
    | bmMembers claimed /= bmMembers fresh -> Left "manifest: stale members"
    | bmKey claimed /= bmKey fresh -> Left "manifest: stale key"
    | bmReceipt claimed /= bmReceipt fresh -> Left "manifest: stale receipt line"
    | otherwise -> Right ()

-- | Re-run the bundle from its inputs, then verify the manifest.
-- See Note [Unified driver bundle assembly].
verifyAssembledBundle
  :: BundleManifest -> Bundle -> [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyAssembledBundle claimed bundle legs inputs deps boot =
  verifyBundle bundle legs inputs deps boot >> verifyBundleManifest claimed bundle

-- | One deterministic status line.
renderBundleManifest :: BundleManifest -> String
renderBundleManifest = bmReceipt

-- | Offline self-check rows. Pure and total.
driverBundleAssemblySelfCheck :: [SelfCheckItem]
driverBundleAssemblySelfCheck =
  [ SelfCheckItem "assembly-names-every-leg"
      (fmap (map bmBackend . bmMembers) manifest == Right [BackendJvm, BackendClr])
  , SelfCheckItem "assembly-executables-distinct"
      (either (const False) (\m -> length (nub (map bmExecutable (bmMembers m))) == 2) manifest)
  , SelfCheckItem "assembly-key-is-hex16"
      (fmap (length . bmKey) manifest == Right 16)
  , SelfCheckItem "assembly-key-follows-sources"
      (fmap bmKey manifest /= fmap bmKey (manifestOf [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]))
  , SelfCheckItem "assembly-key-follows-leg-order"
      (fmap bmKey manifest /= fmap bmKey (assembleFrom [clrLeg, jvmLeg]))
  , SelfCheckItem "assembly-verifies-fresh"
      (case (bundleOf sampleTwo, manifest) of
        (Right b, Right m) -> verifyBundleManifest m b == Right ()
        _ -> False)
  , SelfCheckItem "assembly-refuses-forged-package"
      (either ddMessage (const "") (forged (\e -> e { erLink = (erLink e) { lrPackage = "other.jar" } }))
        == "assembly: non-canonical package name for -fjvm")
  , SelfCheckItem "assembly-refuses-foreign-executable"
      (either ddMessage (const "") sharedExe == "assembly: executable receipt of another backend for -fclr")
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmLeg, clrLeg :: (UnifiedDriverPlan, Maybe ClosureReceipt)
    jvmLeg = (PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"]), Nothing)
    clrLeg = (PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"]), Nothing)
    bundleFrom :: [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput] -> Either DriverDiag Bundle
    bundleFrom legs ins = runBundle legs ins deps ["Prelude"]
    bundleOf :: [MstgInput] -> Either DriverDiag Bundle
    bundleOf = bundleFrom [jvmLeg, clrLeg]
    assembleFrom :: [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> Either DriverDiag BundleManifest
    assembleFrom legs = bundleFrom legs sampleTwo >>= assembleBundle
    manifestOf :: [MstgInput] -> Either DriverDiag BundleManifest
    manifestOf ins = bundleOf ins >>= assembleBundle
    manifest :: Either DriverDiag BundleManifest
    manifest = manifestOf sampleTwo
    forged :: (ExeReceipt -> ExeReceipt) -> Either DriverDiag BundleManifest
    forged f = bundleOf sampleTwo >>= \b -> assembleBundle b { bdLegs = mapFirst (onExe f) (bdLegs b) }
    -- The JVM executable receipt smuggled into the CLR leg.
    sharedExe :: Either DriverDiag BundleManifest
    sharedExe = do
      b <- bundleOf sampleTwo
      c <- closeDriverPlan (fst jvmLeg) sampleTwo deps ["Prelude"]
      case bdLegs b of
        (j : l : rest) -> assembleBundle b { bdLegs = j : onExe (const (crExe c)) l : rest }
        [_] -> Left (assemblyDiag "selfcheck: unexpected leg count")
        [] -> Left (assemblyDiag "selfcheck: unexpected leg count")
    onExe :: (ExeReceipt -> ExeReceipt) -> LegBuild -> LegBuild
    onExe f leg = leg { lbBuild = (lbBuild leg) { ibExe = f (ibExe (lbBuild leg)) } }
    mapFirst :: (a -> a) -> [a] -> [a]
    mapFirst f (x : xs) = f x : xs
    mapFirst _ [] = []
