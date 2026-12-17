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
  , BuildOptTier (..)
  , buildOptTierName
  , defaultBuildOptTier
  , optTierOfArgv
  , optTierOfPlan
  , TieredClosure (..)
  , runIncrementalBuild
  , runIncrementalBuildTiered
  , runIncrementalBuildArgv
  , verifyIncrementalBuild
  , verifyIncrementalBuildTiered
  , renderIncrementalBuild
  , driverIncrementalBuildSelfCheck
  , driverIncrementalBuildOptTierSelfCheck
  , driverIncrementalBuildSigReuseSelfCheck
  ) where

import Data.List (isPrefixOf)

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

-- Note [Unified driver incremental opt tiers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @-O@ tier changes optimized output, so it is part of cache
-- identity (INV-COMP-008), but closure unit keys do not cover argv.
-- A bare 'ClosureReceipt' therefore carries no tier provenance and
-- must never be reused for an explicitly tiered plan: the plain
-- entry points treat such a previous receipt as cold (rebuild all,
-- never an error, never a stale serve). Callers that know the tier
-- a receipt was built at wrap it in 'TieredClosure' and use
-- 'runIncrementalBuildTiered': same tier reuses, a switched tier
-- rebuilds cleanly. No @-O@ flag keeps the legacy default tier and
-- the legacy untagged-reuse behaviour. Every build records its tier
-- in 'ibOptTier' and in the receipt line, and verification refuses
-- a build whose tier is not the plan's tier. Unsupported @-O...@
-- spellings (@-O3@, @-Ofast@, ...) fail closed at the @cli@ stage.

-- | Optimization tier of one compile job (see
-- Note [Unified driver incremental opt tiers]).
data BuildOptTier = BuildO0 | BuildO1 | BuildO2 deriving (Eq, Ord, Show)

-- | Tier spelling used in receipt lines.
buildOptTierName :: BuildOptTier -> String
buildOptTierName BuildO0 = "-O0"
buildOptTierName BuildO1 = "-O1"
buildOptTierName BuildO2 = "-O2"

-- | Tier when argv carries no @-O@ flag (legacy default pipeline).
defaultBuildOptTier :: BuildOptTier
defaultBuildOptTier = BuildO2

-- | Scan argv for @-O@ flags: the last one wins, bare @-O@ is
-- @-O1@, and the result records whether any tier was explicit.
-- The long pipe spellings @--opt-O@\/@--opt-O0@\/@--opt-O1@\/
-- @--opt-O2@ select the same tiers (parity with
-- @UnifiedMstgPhasePipe.optTierForArg@, so a composable
-- @--emit-bmstg | --opt-O2 | --target@ stage is tiered exactly
-- like one-shot @-O2@ and never falls back to the untagged
-- default). Any other @-O...@\/@--opt-O...@ spelling is refused.
-- Total.
optTierOfArgv :: [String] -> Either String (BuildOptTier, Bool)
optTierOfArgv = go (Right (defaultBuildOptTier, False))
  where
    -- Scanning stops at the @--@ terminator: arguments after it are
    -- positional inputs, not flags, so a trailing @-O...@ there must
    -- neither select nor refuse a tier. The verdict for ordinary
    -- argv is unchanged.
    go :: Either String (BuildOptTier, Bool) -> [String] -> Either String (BuildOptTier, Bool)
    go acc [] = acc
    go acc@Left {} _ = acc
    go acc (arg : rest)
      | arg == "--" = acc
      | arg == "-O" || arg == "--opt-O" = go (Right (BuildO1, True)) rest
      | arg == "-O0" || arg == "--opt-O0" = go (Right (BuildO0, True)) rest
      | arg == "-O1" || arg == "--opt-O1" = go (Right (BuildO1, True)) rest
      | arg == "-O2" || arg == "--opt-O2" = go (Right (BuildO2, True)) rest
      | "-O" `isPrefixOf` arg || "--opt-O" `isPrefixOf` arg =
          Left ("opt tier: unsupported flag " ++ arg ++ " (want -O0, -O1 or -O2)")
      | otherwise = go acc rest

-- | Tier of a driver plan, with explicitness. Daemon plans carry
-- no compile argv and refuse. Total.
optTierOfPlan :: UnifiedDriverPlan -> Either String (BuildOptTier, Bool)
optTierOfPlan (PlanCompileJob job) = optTierOfArgv (cjArgv job)
optTierOfPlan (PlanServeDaemon _) =
  Left "opt tier: daemon plan carries no compile argv"

-- | Tier of a plan when one is determinate; 'Nothing' for daemon
-- plans and unsupported @-O@ spellings.
planTier :: UnifiedDriverPlan -> Maybe BuildOptTier
planTier plan = case optTierOfPlan plan of
  Right (tier, _) -> Just tier
  Left _ -> Nothing

-- | A closure receipt tagged with the tier it was built at: the
-- tier provenance a bare 'ClosureReceipt' lacks.
data TieredClosure = TieredClosure
  { tcTier :: !BuildOptTier
  , tcClosure :: !ClosureReceipt
  } deriving (Eq, Show)

-- | Result of executing an incremental plan.
data IncrementalBuild = IncrementalBuild
  { ibPlan :: !IncrementalPlan
  , ibReused :: ![UnitKey]
  , ibEmitted :: !(Maybe DriverEmission)
  , ibExe :: !ExeReceipt
  , ibReceipt :: !String
  , ibOptTier :: !BuildOptTier
  } deriving (Eq, Show)

-- | Execute an incremental build at the plan's opt tier (see Note [Unified driver incremental execution] and the opt-tiers note below): an untagged previous
-- receipt is reused only for a plan with no explicit @-O@ flag; an
-- explicitly tiered plan rebuilds cold rather than risk serving
-- another tier's output, and unsupported @-O@ spellings refuse at
-- the @cli@ stage.
runIncrementalBuild
  :: UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalBuild
runIncrementalBuild plan prev inputs deps boot = case plan of
  PlanCompileJob job -> case optTierOfArgv (cjArgv job) of
    Left refusal -> Left (asDriverDiag "cli" refusal)
    Right (tier, explicit) ->
      buildWithTier tier (if explicit then Nothing else prev) plan inputs deps boot
  PlanServeDaemon _ -> buildWithTier defaultBuildOptTier prev plan inputs deps boot

-- | Execute an incremental build reusing a tier-tagged previous
-- closure only when its tier is the plan's tier; a switched tier is
-- a clean cold rebuild. See Note [Unified driver incremental execution] and
-- Note [Unified driver incremental opt tiers].
runIncrementalBuildTiered
  :: UnifiedDriverPlan -> Maybe TieredClosure -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalBuild
runIncrementalBuildTiered plan prevTiered inputs deps boot = case plan of
  PlanCompileJob job -> case optTierOfArgv (cjArgv job) of
    Left refusal -> Left (asDriverDiag "cli" refusal)
    Right (tier, _) -> buildWithTier tier effectivePrev plan inputs deps boot
      where
        effectivePrev = case prevTiered of
          Just tagged | tcTier tagged == tier -> Just (tcClosure tagged)
          _ -> Nothing
  PlanServeDaemon _ -> buildWithTier defaultBuildOptTier Nothing plan inputs deps boot

-- | Shared build core at an already-resolved tier.
buildWithTier
  :: BuildOptTier -> Maybe ClosureReceipt -> UnifiedDriverPlan -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag IncrementalBuild
buildWithTier tier prev plan inputs deps boot =
  case planIncremental plan prev inputs deps boot of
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
             , ibReceipt = receiptOf tier iplan emitted
             , ibOptTier = tier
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

receiptOf :: BuildOptTier -> IncrementalPlan -> Maybe DriverEmission -> String
receiptOf tier iplan emitted =
  "build: incremental reused=" ++ show (length (ipCached iplan))
    ++ " emitted=" ++ show (maybe 0 (length . laModules . deArtifact) emitted)
    ++ " key=" ++ crKey (ipClosure iplan)
    ++ " package=" ++ lrPackage (erLink (crExe (ipClosure iplan)))
    ++ " opt=" ++ buildOptTierName tier

-- | Re-run the build and refuse on any difference.
-- See Note [Unified driver incremental execution].
verifyIncrementalBuild
  :: IncrementalBuild -> UnifiedDriverPlan -> Maybe ClosureReceipt -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyIncrementalBuild claimed plan prev inputs deps boot
  | any (`notElem` previousUnits) (ibReused claimed) = Left "build: reused unit not in previous closure"
  | Just tier <- planTier plan, ibOptTier claimed /= tier = Left "build: stale opt tier"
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
      | ibOptTier claimed /= ibOptTier fresh = Left "build: stale opt tier"
      | ibReused claimed /= ibReused fresh = Left "build: stale reused units"
      | ibEmitted claimed /= ibEmitted fresh = Left "build: stale emission"
      | ibExe claimed /= ibExe fresh = Left "build: stale executable receipt"
      | ibReceipt claimed /= ibReceipt fresh = Left "build: stale receipt line"
      | otherwise = Right ()

-- | Tiered counterpart of 'verifyIncrementalBuild': the claimed
-- tier must be the plan's tier, reused units must come from the
-- tagged previous closure (or none, when the tier switched), and
-- the re-derived tiered build must match field for field. See
-- Note [Unified driver incremental opt tiers].
verifyIncrementalBuildTiered
  :: IncrementalBuild -> UnifiedDriverPlan -> Maybe TieredClosure -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyIncrementalBuildTiered claimed plan prevTiered inputs deps boot
  | any (`notElem` previousUnits) (ibReused claimed) =
      Left "build: reused unit not in previous closure"
  | Just tier <- planTier plan, ibOptTier claimed /= tier =
      Left "build: stale opt tier"
  | otherwise = case runIncrementalBuildTiered plan prevTiered inputs deps boot of
      Left diag -> Left (show diag)
      Right fresh
        | ibOptTier claimed /= ibOptTier fresh -> Left "build: stale opt tier"
        | ibReused claimed /= ibReused fresh -> Left "build: stale reused units"
        | ibEmitted claimed /= ibEmitted fresh -> Left "build: stale emission"
        | ibExe claimed /= ibExe fresh -> Left "build: stale executable receipt"
        | ibReceipt claimed /= ibReceipt fresh -> Left "build: stale receipt line"
        | otherwise -> Right ()
  where
    -- Only a tier-matching tagged previous closure can supply
    -- reused units (mirroring 'runIncrementalBuildTiered'); units
    -- from a switched-tier receipt are never legitimate reuse.
    previousUnits :: [UnitKey]
    previousUnits = case prevTiered of
      Just tagged | Just tier <- planTier plan, tcTier tagged == tier -> crUnits (tcClosure tagged)
      _ -> []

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

-- | Opt-tier self-check rows (see Note [Unified driver incremental
-- opt tiers]): same tier hits, switched tier rebuilds cleanly,
-- untagged reuse across an explicit tier never leaks, unsupported
-- tiers refuse, and tiered verification catches a forged tier.
driverIncrementalBuildOptTierSelfCheck :: [SelfCheckItem]
driverIncrementalBuildOptTierSelfCheck =
  [ SelfCheckItem "tier-same-tier-reuses"
      (fmap (\b -> (length (ibReused b), ibOptTier b)) (tieredJob BuildO2 (Just (TieredClosure BuildO2 sampleClosure))) == Right (2, BuildO2))
  , SelfCheckItem "tier-switch-rebuilds-all"
      (fmap (\b -> (length (ibReused b), emittedCount b)) (tieredJob BuildO2 (Just (TieredClosure BuildO0 sampleClosure))) == Right (0, 2))
  , SelfCheckItem "tier-untagged-explicit-rebuilds-all"
      (fmap (\b -> (length (ibReused b), emittedCount b, ibOptTier b)) (buildAt BuildO0 (Just sampleClosure)) == Right (0, 2, BuildO0))
  , SelfCheckItem "tier-absent-legacy-reuse"
      (fmap (\b -> (length (ibReused b), ibOptTier b)) (build plainJob (Just sampleClosure)) == Right (2, BuildO2))
  , SelfCheckItem "tier-unsupported-refuses-cli"
      (either ddStage (const "") (buildAt' ["-O3", "--make", "Foo.hs"] Nothing) == "cli")
  , SelfCheckItem "tier-verify-forged-tier"
      (case (tieredJob BuildO2 (Just (TieredClosure BuildO2 sampleClosure)), sampleClosure) of
        (Right b, c) -> verifyIncrementalBuildTiered b { ibOptTier = BuildO0 } (jobAt BuildO2) (Just (TieredClosure BuildO2 c)) sampleTwo deps' ["Prelude"] == Left "build: stale opt tier"
        _ -> False)
  , SelfCheckItem "tier-verify-fresh"
      (case (tieredJob BuildO1 (Just (TieredClosure BuildO1 sampleClosure)), sampleClosure) of
        (Right b, c) -> verifyIncrementalBuildTiered b (jobAt BuildO1) (Just (TieredClosure BuildO1 c)) sampleTwo deps' ["Prelude"] == Right ()
        _ -> False)
  , SelfCheckItem "tier-last-flag-wins"
      (optTierOfArgv ["-O0", "-O2"] == Right (BuildO2, True) && optTierOfArgv ["-O"] == Right (BuildO1, True)
        && optTierOfArgv ["-O0", "--", "-O2"] == Right (BuildO0, True)
        && optTierOfArgv ["--", "-O3"] == Right (defaultBuildOptTier, False))
  , SelfCheckItem "tier-long-spelling-parity"
      (optTierOfArgv ["--opt-O2"] == Right (BuildO2, True) && optTierOfArgv ["--opt-O0"] == Right (BuildO0, True)
        && optTierOfArgv ["--opt-O"] == Right (BuildO1, True) && optTierOfArgv ["-O0", "--opt-O2"] == Right (BuildO2, True))
  , SelfCheckItem "tier-long-spelling-unsupported-refuses"
      (either (const True) (const False) (optTierOfArgv ["--opt-O3"]) && either (const True) (const False) (optTierOfArgv ["--opt-Ox"]))
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    deps' :: [(String, [String])]
    deps' = [("Main", ["LibA"])]
    plainJob :: UnifiedDriverPlan
    plainJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    jobAt :: BuildOptTier -> UnifiedDriverPlan
    jobAt tier = PlanCompileJob (CompilerJob BackendJvm [buildOptTierName tier, "--make", "Foo.hs"])
    sampleClosure :: ClosureReceipt
    sampleClosure = case closeDriverPlan plainJob sampleTwo deps' ["Prelude"] of
      Right c -> c
      Left _ -> ClosureReceipt
        (ExeReceipt (LinkReceipt (DriverEmission (LegArtifact BackendJvm [] 0 "" "" 0) "") [] [] "" "") "" "")
        [] "" ""
    build :: UnifiedDriverPlan -> Maybe ClosureReceipt -> Either DriverDiag IncrementalBuild
    build job prev = runIncrementalBuild job prev sampleTwo deps' ["Prelude"]
    buildAt :: BuildOptTier -> Maybe ClosureReceipt -> Either DriverDiag IncrementalBuild
    buildAt tier prev = build (jobAt tier) prev
    buildAt' :: [String] -> Maybe ClosureReceipt -> Either DriverDiag IncrementalBuild
    buildAt' argv prev = build (PlanCompileJob (CompilerJob BackendJvm argv)) prev
    tieredJob :: BuildOptTier -> Maybe TieredClosure -> Either DriverDiag IncrementalBuild
    tieredJob tier prev = runIncrementalBuildTiered (jobAt tier) prev sampleTwo deps' ["Prelude"]
    emittedCount :: IncrementalBuild -> Int
    emittedCount b = maybe 0 (length . laModules . deArtifact) (ibEmitted b)

-- Note [Driver signature-selective reuse]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The PhasePipe signature-selective CAS probe (Note
-- [Signature-selective CAS reuse] in UnifiedMstgPhasePipe) decides
-- which modules must re-enter the -O2 pipeline. The driver tiered
-- build mirrors that contract over unit keys: a downstream-only edit
-- (Main's declaration set changes, LibA untouched) reuses the
-- unchanged upstream unit and emits only the dependent, while an
-- upstream signature edit (LibA's declaration set changes) folds a
-- new interface hash through the dependent's unit key, so both
-- rebuild cleanly at the same tier and unrelated reuse never leaks.
-- Verification refuses a forged reused unit that was never in the
-- previous closure, exactly as the untiered verifier does.

-- | Signature-reuse self-check rows at an explicit -O2 tier (see
-- Note [Driver signature-selective reuse]): downstream edits reuse
-- unchanged upstream units, signature edits invalidate dependents,
-- and forged reuse refuses.
driverIncrementalBuildSigReuseSelfCheck :: [SelfCheckItem]
driverIncrementalBuildSigReuseSelfCheck =
  [ SelfCheckItem "sigreuse-downstream-edit-reuses-upstream"
      (fmap reuseShape (tiered changedMain) == Right (["LibA"], 1, BuildO2))
  , SelfCheckItem "sigreuse-signature-edit-invalidates-dependent"
      (fmap reuseShape (tiered changedLib) == Right ([], 2, BuildO2))
  , SelfCheckItem "sigreuse-unchanged-all-reused"
      (fmap reuseShape (tiered sampleTwo) == Right (["LibA", "Main"], 0, BuildO2))
  , SelfCheckItem "sigreuse-verify-forged-reuse-refused"
      (case (tiered changedMain, sampleClosure) of
        (Right b, c) -> verifyIncrementalBuildTiered b { ibReused = [UnitKey "Ghost" "0" "0"] } jobO2 (Just (TieredClosure BuildO2 c)) changedMain deps' ["Prelude"] == Left "build: reused unit not in previous closure"
        _ -> False)
  , SelfCheckItem "sigreuse-verify-fresh"
      (case (tiered changedLib, sampleClosure) of
        (Right b, c) -> verifyIncrementalBuildTiered b jobO2 (Just (TieredClosure BuildO2 c)) changedLib deps' ["Prelude"] == Right ()
        _ -> False)
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedLib, changedMain :: [MstgInput]
    changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
    changedMain = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main", "extra"]]
    deps' :: [(String, [String])]
    deps' = [("Main", ["LibA"])]
    jobO2 :: UnifiedDriverPlan
    jobO2 = PlanCompileJob (CompilerJob BackendJvm ["-O2", "--make", "Foo.hs"])
    sampleClosure :: ClosureReceipt
    sampleClosure = case closeDriverPlan jobO2 sampleTwo deps' ["Prelude"] of
      Right c -> c
      Left _ -> ClosureReceipt
        (ExeReceipt (LinkReceipt (DriverEmission (LegArtifact BackendJvm [] 0 "" "" 0) "") [] [] "" "") "" "")
        [] "" ""
    tiered :: [MstgInput] -> Either DriverDiag IncrementalBuild
    tiered ins = runIncrementalBuildTiered jobO2 (Just (TieredClosure BuildO2 sampleClosure)) ins deps' ["Prelude"]
    reuseShape :: IncrementalBuild -> ([String], Int, BuildOptTier)
    reuseShape b = (map ukModule (ibReused b), maybe 0 (length . laModules . deArtifact) (ibEmitted b), ibOptTier b)
