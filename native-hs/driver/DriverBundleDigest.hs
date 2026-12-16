-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B21 of the unified in-process driver: artifact digest binding
-- and cross-backend convergence for multi-target bundles.
--
-- A 'BundleManifest' (B13) names per-leg output files, but nothing binds
-- those names to the compilation that produced them: a manifest line can
-- be repointed at another leg's executable or at a stale closure without
-- changing shape. This module binds every member to its artifact digest
-- ('memberDigest' over the leg flag, executable name, package name and
-- closure key) and folds the ordered digests into one manifest key
-- ('digestManifest'). 'convergeManifest' additionally checks the
-- cross-leg property a single leg can never prove: at least two legs
-- with distinct backends, so the four managed emission legs
-- ('managedEmissionLegs': @-fjvm@, @-fclr@, @-fllvm@, @-fwasmgc@)
-- converge on one roster through one in-process pipeline.
-- 'verifyBundleDigests' and 'verifyConvergedInputs' re-derive everything
-- from the manifest and its inputs and refuse fail-closed on any
-- difference. Pure and total: no process delegation, no file reads and
-- no standalone Python/Java compiler glue (INV-COMP-006).
-- See Note [Unified driver bundle digest binding].
module DriverBundleDigest
  ( MemberDigest (..)
  , BundleDigests (..)
  , memberDigest
  , digestManifest
  , verifyBundleDigests
  , renderBundleDigests
  , convergeManifest
  , convergeBundleArgv
  , verifyConvergedInputs
  , managedEmissionLegs
  , driverBundleDigestSelfCheck
  ) where

import Data.Either (isRight)
import Data.List (intercalate, nub)

import DriverBundle (runBundle)
import DriverBundleAssembly
  ( BundleManifest (..)
  , BundleMember (..)
  , assembleBundle
  , assembleBundleArgv
  , verifyBundleManifest
  )
import DriverClosure (ClosureReceipt, interfaceHash)
import InTreeMstgPipeline
  ( DiagSeverity (..)
  , DriverDiag (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  )
import UnifiedBackend (UnifiedBackend (..), backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

-- Note [Unified driver bundle digest binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'assembleBundle' (Note [Unified driver bundle assembly]) proves that
-- the legs of a multi-target build agree on the sources and name
-- canonical outputs. Phase B21 binds those outputs to the compilations
-- that produced them, in-process, without touching the standalone
-- Python/Java compiler glue:
--
-- * Artifact binding. 'memberDigest' hashes the leg flag, the
--   executable name, the package name and the closure key of one
--   'BundleMember' through 'interfaceHash' (the same 64-bit FNV-1a
--   cache identity the closure keys use, Note [Unified driver closure
--   keys]). The four fields are joined with a NUL separator into ONE
--   declaration before hashing (as the B13 manifest key does), because
--   'interfaceHash' sorts separate declarations: passing the fields as
--   separate declarations would make a field swap (executable name
--   traded for package name) digest-identical, and joining keeps leg
--   order and leg count in the binding. Renaming an executable,
--   repointing a package, swapping fields, or rebuilding a closure
--   changes the digest; like the closure keys, digests are cache
--   identities, never integrity proofs.
--
-- * Convergence. 'convergeManifest' folds a manifest to its
--   'BundleDigests' only when the bundle has at least two legs with
--   distinct backends. A single leg cannot converge with anything, and
--   two legs sharing a backend never arise from 'runBundle' (which
--   refuses duplicate legs), so either shape at this layer is a forged
--   or truncated manifest and refuses fail-closed.
--
-- * Re-verification. 'verifyBundleDigests' re-derives the digests from
--   the manifest and refuses on any difference; 'verifyConvergedInputs'
--   additionally re-runs 'runBundle' from the inputs and re-checks the
--   manifest through 'verifyBundleManifest', so a stale leg build, a
--   stale manifest line, or a stale digest all refuse. Nothing here
--   spawns a process or reads a file.
--
-- Every case branch below names its constructor explicitly; the module
-- carries no catch-all wildcard branches.

-- | One manifest member bound to its artifact digest.
-- See Note [Unified driver bundle digest binding].
data MemberDigest = MemberDigest
  { mdMember :: !BundleMember
  , mdDigest :: !String
  } deriving (Eq, Show)

-- | The digest binding of a whole manifest: one digest per member in
-- leg order plus the aggregate key and receipt line.
-- See Note [Unified driver bundle digest binding].
data BundleDigests = BundleDigests
  { bdsMembers :: ![MemberDigest]
  , bdsKey :: !String
  , bdsReceipt :: !String
  } deriving (Eq, Show)

-- | Artifact digest of one member: the leg flag, executable name,
-- package name and closure key hashed as one ordered declaration.
-- Total.
-- See Note [Unified driver bundle digest binding].
memberDigest :: BundleMember -> String
memberDigest member =
  interfaceHash
    (MstgInput "bundle-member"
      [ intercalate "\0"
          [ backendFlag (bmBackend member)
          , bmExecutable member
          , bmPackage member
          , bmClosureKey member
          ]
      ])

-- | Fold a manifest to its digest binding: one digest per member in
-- leg order, the aggregate key over the ordered digests, and the
-- receipt line. Total.
-- See Note [Unified driver bundle digest binding].
digestManifest :: BundleManifest -> BundleDigests
digestManifest manifest = BundleDigests bound key receipt
  where
    bound :: [MemberDigest]
    bound = [MemberDigest member (memberDigest member) | member <- bmMembers manifest]
    key :: String
    key = interfaceHash (MstgInput "bundle-digests" [intercalate "|" [mdDigest entry | entry <- bound]])
    receipt :: String
    receipt =
      "digests: legs=" ++ show (length bound)
        ++ " key=" ++ key
        ++ " digests=" ++ intercalate "," [mdDigest entry | entry <- bound]

-- | Re-derive the binding from the manifest and refuse on any
-- difference. Total.
-- See Note [Unified driver bundle digest binding].
verifyBundleDigests :: BundleDigests -> BundleManifest -> Either String ()
verifyBundleDigests claimed manifest
  | bdsMembers claimed /= bdsMembers fresh = Left "digest: stale member digests"
  | bdsKey claimed /= bdsKey fresh = Left "digest: stale digest key"
  | bdsReceipt claimed /= bdsReceipt fresh = Left "digest: stale receipt line"
  | otherwise = Right ()
  where
    fresh :: BundleDigests
    fresh = digestManifest manifest

-- | One deterministic status line.
-- See Note [Unified driver bundle digest binding].
renderBundleDigests :: BundleDigests -> String
renderBundleDigests = bdsReceipt

-- | Error diagnostic of the digest stage carrying the canonical
-- refusal message. Total.
-- See Note [Unified driver bundle digest binding].
digestDiag :: String -> DriverDiag
digestDiag = DriverDiag "digest" DiagError

-- | Fold a manifest to its digest binding only when the bundle
-- converges: at least two legs with distinct backends. A shorter or
-- backend-sharing manifest refuses fail-closed.
-- See Note [Unified driver bundle digest binding].
convergeManifest :: BundleManifest -> Either DriverDiag BundleDigests
convergeManifest manifest
  | null members = Left (digestDiag "digest: bundle has no legs")
  | length members < 2 = Left (digestDiag "digest: bundle has fewer than two legs")
  | length (nub backends) /= length members = Left (digestDiag "digest: bundle repeats a backend leg")
  | any blankMember members = Left (digestDiag "digest: bundle member has empty field")
  | any negativeMember members = Left (digestDiag "digest: bundle member has negative count")
  | repeats bmExecutable = Left (digestDiag "digest: bundle repeats an executable name")
  | repeats bmPackage = Left (digestDiag "digest: bundle repeats a package name")
  | repeats bmClosureKey = Left (digestDiag "digest: bundle repeats a closure key")
  | otherwise = Right (digestManifest manifest)
  where
    members :: [BundleMember]
    members = bmMembers manifest
    backends :: [UnifiedBackend]
    backends = [bmBackend member | member <- members]
    blankMember :: BundleMember -> Bool
    blankMember member =
      null (bmExecutable member) || null (bmPackage member) || null (bmClosureKey member)
    negativeMember :: BundleMember -> Bool
    negativeMember member = bmReused member < 0 || bmEmitted member < 0
    repeats :: (BundleMember -> String) -> Bool
    repeats field = length (nub (map field members)) /= length members

-- | Argv entry: one argv per leg, built and assembled exactly like
-- 'assembleBundleArgv', then converged. Total.
-- See Note [Unified driver bundle digest binding].
convergeBundleArgv
  :: [([String], Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either DriverDiag BundleDigests
convergeBundleArgv legs inputs deps boot =
  case assembleBundleArgv legs inputs deps boot of
    Left diag -> Left diag
    Right manifest -> convergeManifest manifest

-- | Re-run the bundle from its inputs, re-check the manifest, then
-- re-derive the digests; any stale leg, line, or digest refuses.
-- See Note [Unified driver bundle digest binding].
verifyConvergedInputs
  :: BundleDigests -> BundleManifest -> [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput]
  -> [(String, [String])] -> [String] -> Either String ()
verifyConvergedInputs claimed manifest legs inputs deps boot =
  case runBundle legs inputs deps boot of
    Left diag -> Left (show diag)
    Right freshBundle ->
      case verifyBundleManifest manifest freshBundle of
        Left err -> Left err
        Right () -> verifyBundleDigests claimed manifest

-- | The managed emission legs one convergence run covers: JVM, CLR,
-- LLVM, and WasmGC. The native assembler leg emits raw objects through
-- a different packaging contract and converges separately.
-- See Note [Unified driver bundle digest binding].
managedEmissionLegs :: [UnifiedBackend]
managedEmissionLegs = [BackendJvm, BackendClr, BackendLlvm, BackendWasmGc]

-- | Offline self-check rows. Pure and total.
driverBundleDigestSelfCheck :: [SelfCheckItem]
driverBundleDigestSelfCheck =
  [ SelfCheckItem "digest-binds-every-leg"
      (fmap (length . bdsMembers) digests == Right 4)
  , SelfCheckItem "digest-distinct-per-leg"
      (either (const False) distinct digests)
  , SelfCheckItem "digest-key-is-hex16"
      (fmap (length . bdsKey) digests == Right 16)
  , SelfCheckItem "digest-converges-four-legs"
      (isRight (manifest >>= convergeManifest))
  , SelfCheckItem "digest-key-follows-sources"
      (fmap bdsKey digests /= fmap bdsKey (digestsOf changedLib))
  , SelfCheckItem "digest-key-follows-leg-order"
      (fmap bdsKey digests /= fmap bdsKey swapped)
  , SelfCheckItem "digest-render-deterministic"
      (fmap renderBundleDigests digests == fmap renderBundleDigests digests
        && either (const "") renderBundleDigests digests
          == either (const "") bdsReceipt digests)
  , SelfCheckItem "digest-refuses-no-legs"
      (either ddMessage (const "") (convergeManifest emptyManifest) == "digest: bundle has no legs")
  , SelfCheckItem "digest-refuses-single-leg"
      (either ddMessage (const "") (single >>= convergeManifest) == "digest: bundle has fewer than two legs")
  , SelfCheckItem "digest-refuses-duplicate-backend"
      (either ddMessage (const "") (doubled >>= convergeManifest) == "digest: bundle repeats a backend leg")
  , SelfCheckItem "digest-verify-fresh"
      (either (const False) (\m -> verifyBundleDigests (digestManifest m) m == Right ()) manifest)
  , SelfCheckItem "digest-verify-refuses-forged-executable"
      (either (const False) checkForged manifest)
  , SelfCheckItem "digest-inputs-verify-fresh"
      (either (const False) checkInputs manifest)
  , SelfCheckItem "digest-inputs-refuse-stale-sources"
      (either (const False) checkStale manifest)
  ]
  where
    sampleTwo, changedLib :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    changedLib = [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJob, clrJob, llvmJob, wasmgcJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    llvmJob = PlanCompileJob (CompilerJob BackendLlvm ["-fllvm", "Foo.hs"])
    wasmgcJob = PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])
    legs :: [(UnifiedDriverPlan, Maybe ClosureReceipt)]
    legs = [(jvmJob, Nothing), (clrJob, Nothing), (llvmJob, Nothing), (wasmgcJob, Nothing)]
    bundleOf :: [(UnifiedDriverPlan, Maybe ClosureReceipt)] -> [MstgInput] -> Either DriverDiag BundleManifest
    bundleOf legSet ins =
      case runBundle legSet ins deps ["Prelude"] of
        Left diag -> Left diag
        Right bundle -> assembleBundle bundle
    manifest :: Either DriverDiag BundleManifest
    manifest = bundleOf legs sampleTwo
    digests :: Either DriverDiag BundleDigests
    digests = manifest >>= convergeManifest
    digestsOf :: [MstgInput] -> Either DriverDiag BundleDigests
    digestsOf ins = bundleOf legs ins >>= convergeManifest
    swapped :: Either DriverDiag BundleDigests
    swapped =
      bundleOf
        [(wasmgcJob, Nothing), (llvmJob, Nothing), (clrJob, Nothing), (jvmJob, Nothing)]
        sampleTwo
        >>= convergeManifest
    emptyManifest :: BundleManifest
    emptyManifest = BundleManifest [] "key" "receipt"
    single :: Either DriverDiag BundleManifest
    single = bundleOf [(jvmJob, Nothing)] sampleTwo
    doubled :: Either DriverDiag BundleManifest
    doubled = fmap double manifest
    double :: BundleManifest -> BundleManifest
    double m = BundleManifest (bmMembers m ++ bmMembers m) (bmKey m) (bmReceipt m)
    distinct :: BundleDigests -> Bool
    distinct d = length (nub (map mdDigest (bdsMembers d))) == 4
    checkForged :: BundleManifest -> Bool
    checkForged m =
      verifyBundleDigests (digestManifest m) (forgeManifest m) == Left "digest: stale member digests"
    forgeManifest :: BundleManifest -> BundleManifest
    forgeManifest m = BundleManifest (map forge (bmMembers m)) (bmKey m) (bmReceipt m)
    forge :: BundleMember -> BundleMember
    forge member =
      BundleMember (bmBackend member) "forged.exe" (bmPackage member)
        (bmClosureKey member) (bmReused member) (bmEmitted member)
    checkInputs :: BundleManifest -> Bool
    checkInputs m =
      verifyConvergedInputs (digestManifest m) m legs sampleTwo deps ["Prelude"] == Right ()
    checkStale :: BundleManifest -> Bool
    checkStale m =
      verifyConvergedInputs (digestManifest m) m legs changedLib deps ["Prelude"]
        == Left "manifest: stale members"
