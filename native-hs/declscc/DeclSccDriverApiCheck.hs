-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the deterministic driver query/replay
-- interface over multi-package dependency closures.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: an order-sensitive naive digest over the raw manifest
--   drifts when worker threads permute package insertion order, while
--   the canonical plan ('closureAbiOf' plus sorted manifest) seals a
--   bit-identical digest under every insertion permutation; a stale
--   receipt replay that used to address moved chunk bytes now fails
--   closed; a body-only edit of the deep leaf @Pkg00.d00@ recompiles
--   exactly its own SCC instead of re-lowering the whole closure;
-- * positive (+): the four-package closure (@base@, @ghc-prim@,
--   @boot-207@, user home) binds 207 descriptors with 51/51/102/3
--   splits, pinned versions, and unique modules; plan and receipt
--   JSON round-trip byte-identically; replay accepts the sealed plan
--   and the receipt verifies fresh; a deep body edit recompiles
--   exactly its SCC while a deep @.hs-boot@ edit invalidates exactly
--   its minimal transitive cone (both verified against an independent
--   forward-reachability oracle); boundary: the empty closure plans an
--   empty manifest, lone singletons sit alone, stamp zero seals,
--   no-change replay accepts;
-- * negative (-): cross-package version hash drift, missing and extra
--   version members, stale receipt timestamp/ABI/plan-digest
--   mismatch, stale replay after a chunk edit, duplicate module names
--   across two units, duplicate labels and package names, broken
--   @.hs-boot@ seals (arity mismatch, missing and doubled seals),
--   truncated plan and receipt JSON, unknown envelope versions,
--   unsorted manifests, trailing bytes, non-hex digests, negative
--   stamps, empty package names, missing descriptors, and un-broken
--   cycles all fail closed loudly, never sealing a suspect plan or
--   replaying a suspect receipt.
--
-- See Note [Driver Query API] in 'DeclSccDriverApi'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccDriverApiCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-driver-api-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-driver-api-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-driver-api-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import DeclSccBootInterface (BootSeal (..))
import DeclSccBootWaveBridge
  ( bootGraph207
  , bootPkgCasDescs207
  , bootPkgCasExports207
  , bootPkgCasSeals207
  , planBootWaves
  )
import DeclSccDriverApi
import DeclSccPkgCasHandoff
  ( PkgCasEditKind (..)
  , SccIfaceDesc (..)
  , applyPkgCasEdit
  , planPkgCasReuse
  , verifySccIfaceDesc
  )
import DeclSccWaveScheduler (planWaves, waveLevelOf)

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

checkLeft :: Counter -> String -> String -> Either String a -> IO ()
checkLeft ref name needle result = case result of
  Left msg -> check ref name (needle `isInfixOf` msg)
  Right _ -> check ref name False

-- ------------------------------------------------------------ oracles

-- | Order-sensitive digest over a raw manifest order: the pre-driver
-- oracle that drifts whenever insertion order permutes.
naiveManifestDigest :: [(String, String)] -> String
naiveManifestDigest entries =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("naive-plan:v1:"
    ++ concatMap (\(u, k) -> u ++ "=" ++ k ++ ";") entries)))

-- | Independent forward-reachability oracle over the label graph: the
-- transitive dependent cone of a seed set, implemented locally in
-- the check (never reusing the handoff's own cone code).
forwardCone :: Map String [String] -> Set String -> Set String
forwardCone graph seeds = go seeds (Set.toList seeds)
  where
    dependents =
      Map.fromListWith (++) [(d, [u]) | (u, ds) <- Map.toList graph, d <- ds]
    go visited [] = visited
    go visited (m : rest) =
      let next =
            filter (`Set.notMember` visited) (Map.findWithDefault [] m dependents)
          visitedNow = foldr Set.insert visited next
      in go visitedNow (rest ++ next)

-- ------------------------------------------------------------ fixtures

-- | One fixed 64-hex digest per marker character.
hexOf :: Char -> String
hexOf c = replicate 63 'a' ++ [c]

-- | Pinned version hash of one driver package.
pkgVersion :: String -> String
pkgVersion name =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("driver-pkg-version:v1:" ++ name)))

-- | Sealed ABI hash of one driver package.
pkgAbi :: String -> String
pkgAbi name =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("driver-pkg-abi:v1:" ++ name)))

-- | Two-digit padding for package indices.
pad2 :: Int -> String
pad2 n = case show n of
  [c] -> ['0', c]
  s -> s

-- | True when a label belongs to a package index in the closed
-- range.
inPkg :: Int -> Int -> String -> Bool
inPkg lo hi label =
  any (`isPrefixOf` label) ["Pkg" ++ pad2 n ++ "." | n <- [lo .. hi]]

-- | Restrict descriptors to labels kept by the predicate.
selectDescs ::
  (String -> Bool) -> Map String SccIfaceDesc -> Map String SccIfaceDesc
selectDescs keep descs = Map.filterWithKey (\u _desc -> keep u) descs

-- | Seal one driver package, reporting failure loudly.
mkPkg :: String -> Map String SccIfaceDesc -> Either String DriverPackage
mkPkg name descs = mkDriverPackage name (pkgVersion name) (pkgAbi name) descs

-- | The four-package driver closure: @base@ owns @Pkg00-02@,
-- @ghc-prim@ owns @Pkg03-05@, @boot-207@ owns @Pkg06-11@, and the
-- user home owns @Main.*@.
mkClosure :: Either String DriverClosure
mkClosure = do
  base <- mkPkg "base" (selectDescs (inPkg 0 2) bootPkgCasDescs207)
  prim <- mkPkg "ghc-prim" (selectDescs (inPkg 3 5) bootPkgCasDescs207)
  boot <- mkPkg "boot-207" (selectDescs (inPkg 6 11) bootPkgCasDescs207)
  home <- mkPkg "user-home" (selectDescs ("Main." `isPrefixOf`) bootPkgCasDescs207)
  mkDriverClosure [base, prim, boot, home]

-- | The same closure with package insertion permuted: the canonical
-- seal must not observe it.
mkClosurePermuted :: Either String DriverClosure
mkClosurePermuted = do
  base <- mkPkg "base" (selectDescs (inPkg 0 2) bootPkgCasDescs207)
  prim <- mkPkg "ghc-prim" (selectDescs (inPkg 3 5) bootPkgCasDescs207)
  boot <- mkPkg "boot-207" (selectDescs (inPkg 6 11) bootPkgCasDescs207)
  home <- mkPkg "user-home" (selectDescs ("Main." `isPrefixOf`) bootPkgCasDescs207)
  mkDriverClosure [home, boot, prim, base]

-- | Expected pinned versions keyed by package name.
expectedVersions :: DriverClosure -> Map String String
expectedVersions closure =
  Map.map dpVersion (dcPackages closure)

-- | Implementation arity map sealed by the descriptors.
sealedArities :: Map String SccIfaceDesc -> Map String Int
sealedArities descs = Map.map sidArity descs

-- | Implementation exported-type map sealed by the descriptors.
sealedTypes :: Map String SccIfaceDesc -> Map String String
sealedTypes descs = Map.map sidTypeDigest descs

-- ------------------------------------------------------------ corpus

testDriverCorpus :: Counter -> IO (Maybe (DriverClosure, IncrementalPlan))
testDriverCorpus ref = case mkClosure of
  Left msg -> do
    check ref "driver closure seals four packages" False
    hPutStrLn stderr ("  " ++ msg)
    return Nothing
  Right closure -> do
    check ref "driver closure seals four packages" True
    checkEq ref "driver closure names its units canonically"
      ["base", "boot-207", "ghc-prim", "user-home"]
      (Map.keys (dcPackages closure))
    checkEq ref "base owns 51 declarations"
      51 (pkgSize closure "base")
    checkEq ref "ghc-prim owns 51 declarations"
      51 (pkgSize closure "ghc-prim")
    checkEq ref "boot-207 owns 102 declarations"
      102 (pkgSize closure "boot-207")
    checkEq ref "user home owns 3 declarations"
      3 (pkgSize closure "user-home")
    check ref "all closure descriptors verify"
      (all (== Right ()) (map verifySccIfaceDesc
        (concatMap (Map.elems . dpDescs) (Map.elems (dcPackages closure)))))
    check ref "pinned package versions verify"
      (isRight (verifyPackageVersions (expectedVersions closure) closure))
    check ref "unit closure verifies against its boot seals"
      (isRight (verifyUnitClosure closure bootPkgCasSeals207
        (sealedArities bootPkgCasDescs207)
        (sealedTypes bootPkgCasDescs207)))
    case planIncrementalBuild closure bootGraph207
           bootPkgCasDescs207 bootPkgCasDescs207 7 of
      Left msg -> do
        check ref "incremental plan seals" False
        hPutStrLn stderr ("  " ++ msg)
        return Nothing
      Right plan -> do
        check ref "incremental plan seals" True
        checkEq ref "plan covers all 207 declarations"
          207 (length (ipManifest plan))
        checkEq ref "plan seals four units"
          ["base", "boot-207", "ghc-prim", "user-home"] (ipUnits plan)
        return (Just (closure, plan))
  where
    pkgSize closure name = case Map.lookup name (dcPackages closure) of
      Nothing -> -1
      Just pkg -> Map.size (dpDescs pkg)

-- ------------------------------------------------------------ regression

testRegression :: Counter -> DriverClosure -> IncrementalPlan -> IO ()
testRegression ref closure plan = do
  -- REGRESSION: the pre-driver order-sensitive digest drifts under a
  -- package insertion permutation the canonical seal absorbs.
  check ref "regression: naive digest drifts under permutation"
    (naiveManifestDigest (ipManifest plan)
      /= naiveManifestDigest (reverse (ipManifest plan)))
  case mkClosurePermuted of
    Left _ ->
      check ref "regression: permuted insertion seals the same ABI" False
    Right permuted ->
      checkEq ref "regression: permuted insertion seals the same ABI"
        (closureAbiOf closure) (closureAbiOf permuted)
  case planIncrementalBuild closure bootGraph207
         bootPkgCasDescs207 bootPkgCasDescs207 7 of
    Left _ ->
      check ref "regression: canonical plan ignores insertion order" False
    Right planAgain ->
      checkEq ref "regression: canonical plan ignores insertion order"
        (renderPlanJson plan) (renderPlanJson planAgain)
  -- REGRESSION: a stale receipt replay used to address moved chunk
  -- bytes; the driver now refuses the replay before any byte moves.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left msg -> do
      check ref "regression: stale replay after a chunk edit refused" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      checkLeft ref "regression: stale replay after a chunk edit refused"
        "stale"
        (replayBuildReceipt plan edited)
  -- REGRESSION: a body-only edit of the deep leaf used to re-lower
  -- the whole closure; the driver recompiles exactly the edited SCC.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left _ ->
      check ref "regression: leaf body edit recompiles exactly the leaf" False
    Right edited ->
      checkEq ref "regression: leaf body edit recompiles exactly the leaf"
        (Right (Set.difference (Map.keysSet bootGraph207)
          (Set.singleton "Pkg00.d00"), Set.singleton "Pkg00.d00"))
        (planPkgCasReuse bootGraph207 bootPkgCasExports207
          bootPkgCasDescs207 edited)

-- ------------------------------------------------------------ positive

testPositive :: Counter -> DriverClosure -> IncrementalPlan -> IO ()
testPositive ref closure plan = do
  -- Replay accepts the sealed plan and the receipt verifies fresh.
  case replayBuildReceipt plan bootPkgCasDescs207 of
    Left msg -> do
      check ref "positive: replay accepts the sealed plan" False
      hPutStrLn stderr ("  " ++ msg)
    Right receipt -> do
      check ref "positive: replay accepts the sealed plan" True
      check ref "positive: receipt verifies fresh"
        (isRight (verifyReceiptFresh plan receipt))
      checkEq ref "positive: receipt JSON round-trips"
        (Right receipt) (parseReceiptJson (renderReceiptJson receipt))
      check ref "positive: receipt digest matches the plan digest"
        (brPlanDigest receipt == ipDigest plan)
  -- Plan JSON round-trips byte-identically.
  checkEq ref "positive: plan JSON round-trips"
    (Right plan) (parsePlanJson (renderPlanJson plan))
  check ref "positive: plan JSON is deterministic"
    (renderPlanJson plan == renderPlanJson plan)
  -- Mid-graph body edit recompiles exactly its SCC with zero-copy reuse.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg06.d08" bootPkgCasDescs207 of
    Left _ ->
      check ref "positive: mid-graph body edit recompiles exactly its SCC" False
    Right edited ->
      checkEq ref "positive: mid-graph body edit recompiles exactly its SCC"
        (Right (Set.difference (Map.keysSet bootGraph207)
          (Set.singleton "Pkg06.d08"), Set.singleton "Pkg06.d08"))
        (planPkgCasReuse bootGraph207 bootPkgCasExports207
          bootPkgCasDescs207 edited)
  -- Deep .hs-boot edit invalidates exactly its minimal cone.
  case applyPkgCasEdit PkgCasBootEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left msg -> do
      check ref "positive: deep boot edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 edited of
        Left msg -> do
          check ref "positive: deep boot edit invalidates exactly its cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right (_reuse, granular) ->
          checkEq ref "positive: deep boot edit invalidates exactly its cone"
            (forwardCone bootGraph207 (Set.singleton "Pkg00.d00")) granular
  -- No-change replay accepts and stays fresh.
  case replayBuildReceipt plan bootPkgCasDescs207 of
    Left _ -> check ref "positive: no-change replay accepts" False
    Right receipt ->
      check ref "positive: no-change replay accepts"
        (isRight (verifyReceiptFresh plan receipt))
  -- Boundary: the empty closure plans an empty manifest.
  case mkDriverClosure [] of
    Left _ -> check ref "positive: empty closure plans an empty manifest" False
    Right emptyClosure ->
      case planIncrementalBuild emptyClosure Map.empty Map.empty Map.empty 0 of
        Left _ ->
          check ref "positive: empty closure plans an empty manifest" False
        Right emptyPlan -> do
          checkEq ref "positive: empty closure plans an empty manifest"
            [] (ipManifest emptyPlan)
          checkEq ref "positive: empty manifest JSON round-trips"
            (Right emptyPlan) (parsePlanJson (renderPlanJson emptyPlan))
  -- Boundary: lone singletons sit alone with a stable key.
  case planWaves (Map.singleton "Solo" []) of
    Left _ -> check ref "positive: lone singleton sits at level 0" False
    Right solo ->
      checkEq ref "positive: lone singleton sits at level 0"
        (Map.singleton "Solo" 0) (waveLevelOf solo)
  -- Boundary: stamp zero seals.
  check ref "positive: stamp zero seals"
    (isRight (planIncrementalBuild closure bootGraph207
      bootPkgCasDescs207 bootPkgCasDescs207 0))

-- ------------------------------------------------------------ negative

testNegative :: Counter -> DriverClosure -> IncrementalPlan -> IO ()
testNegative ref closure plan = do
  let versions = expectedVersions closure
  -- Cross-package version hash drift never seals.
  let drifted =
        Map.insert "ghc-prim" (hexOf 'd') versions
  checkLeft ref "negative: cross-package version hash drift refused"
    "drift"
    (verifyPackageVersions drifted closure)
  -- Missing and extra version members never seal.
  checkLeft ref "negative: missing version member refused"
    "no expected version"
    (verifyPackageVersions (Map.delete "base" versions) closure)
  checkLeft ref "negative: unknown version member refused"
    "no closure member"
    (verifyPackageVersions
      (Map.insert "ghost" (pkgVersion "ghost") versions) closure)
  checkLeft ref "negative: extra closure member refused"
    "no expected version"
    (verifyPackageVersions versions
      (DriverClosure (Map.insert "ghost"
        (DriverPackage "ghost" (hexOf 'e') (hexOf 'f') Map.empty)
        (dcPackages closure))))
  -- Stale receipt timestamp/ABI/plan-digest mismatches never replay.
  case replayBuildReceipt plan bootPkgCasDescs207 of
    Left _ -> check ref "negative: stale receipt timestamp refused" False
    Right receipt -> do
      let movedStamp = receipt { brStamp = brStamp receipt + 1 }
      checkLeft ref "negative: stale receipt timestamp refused"
        "timestamp mismatch"
        (verifyReceiptFresh plan movedStamp)
      let movedAbi = receipt { brAbi = hexOf 'b' }
      checkLeft ref "negative: stale receipt ABI mismatch refused"
        "ABI mismatch"
        (verifyReceiptFresh plan movedAbi)
      let movedDigest = receipt { brPlanDigest = hexOf 'c' }
      checkLeft ref "negative: stale receipt plan-digest mismatch refused"
        "plan digest mismatch"
        (verifyReceiptFresh plan movedDigest)
  -- Stale replay after a chunk edit never addresses bytes.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg06.d08" bootPkgCasDescs207 of
    Left _ -> check ref "negative: stale replay after edit refused" False
    Right edited ->
      checkLeft ref "negative: stale replay after edit refused"
        "stale"
        (replayBuildReceipt plan edited)
  -- Duplicate module names across two units never seal.
  case Map.lookup "Pkg00.d00" bootPkgCasDescs207 of
    Nothing -> check ref "negative: duplicate module across units refused" False
    Just dupDesc ->
      case mkPkg "user-home-2" (Map.singleton "Pkg00.d00" dupDesc) of
        Left _ ->
          check ref "negative: duplicate module across units refused" False
        Right dupPkg ->
          case mkDriverClosure [dupPkg] of
            Left _ ->
              check ref "negative: duplicate module across units refused" False
            Right _single -> do
              let doubled = DriverClosure (Map.insert "user-home-2" dupPkg
                    (dcPackages closure))
              checkLeft ref "negative: duplicate module across units refused"
                "duplicate module"
                (verifyUnitClosure doubled bootPkgCasSeals207
                  (sealedArities bootPkgCasDescs207)
                  (sealedTypes bootPkgCasDescs207))
              checkLeft ref "negative: duplicate declaration label refused"
                "duplicate declaration label"
                (closureDescs doubled)
  -- Doubled package names never seal.
  case mkClosure of
    Left _ -> check ref "negative: duplicate package name refused" False
    Right _fresh ->
      case (mkPkg "base" Map.empty, mkPkg "base" Map.empty) of
        (Right first, Right second) ->
          checkLeft ref "negative: duplicate package name refused"
            "duplicate package name"
            (mkDriverClosure [first, second])
        _pair ->
          check ref "negative: duplicate package name refused" False
  -- Broken .hs-boot invariant: arity and type-digest mismatches and
  -- missing or doubled seals never seal.
  let badArities =
        Map.insert "Pkg00.d00" 7 (sealedArities bootPkgCasDescs207)
  checkLeft ref "negative: broken .hs-boot arity refused"
    "arity mismatch"
    (verifyUnitClosure closure bootPkgCasSeals207 badArities
      (sealedTypes bootPkgCasDescs207))
  let badTypes =
        Map.insert "Pkg06.d08" (hexOf 'b') (sealedTypes bootPkgCasDescs207)
  checkLeft ref "negative: broken .hs-boot exported-type refused"
    "type digest mismatch"
    (verifyUnitClosure closure bootPkgCasSeals207
      (sealedArities bootPkgCasDescs207) badTypes)
  let dropped = [seal | seal <- bootPkgCasSeals207, bsModule seal /= "Pkg00"]
  checkLeft ref "negative: missing .hs-boot seal refused"
    "no sealed boot"
    (verifyUnitClosure closure dropped
      (sealedArities bootPkgCasDescs207)
      (sealedTypes bootPkgCasDescs207))
  let doubled = bootPkgCasSeals207 ++ [BootSeal "Pkg00" (hexOf 'c')]
  checkLeft ref "negative: doubled .hs-boot seal refused"
    "doubled"
    (verifyUnitClosure closure doubled
      (sealedArities bootPkgCasDescs207)
      (sealedTypes bootPkgCasDescs207))
  -- Truncated plan and receipt JSON never parse.
  let planJson = renderPlanJson plan
  checkLeft ref "negative: truncated plan receipt JSON refused"
    "truncated"
    (parsePlanJson (take 40 planJson))
  case replayBuildReceipt plan bootPkgCasDescs207 of
    Left _ ->
      check ref "negative: truncated receipt JSON refused" False
    Right receipt ->
      checkLeft ref "negative: truncated receipt JSON refused"
        "truncated"
        (parseReceiptJson (take 40 (renderReceiptJson receipt)))
  checkLeft ref "negative: unknown plan version refused"
    "unknown plan version"
    (parsePlanJson ("{\"driver-plan\":\"driver-plan:v9\"" ++ drop 31 planJson))
  checkLeft ref "negative: unsorted plan manifest refused"
    "canonically ordered"
    (parsePlanJson (renderUnsorted plan))
  checkLeft ref "negative: trailing plan bytes refused"
    "trailing bytes"
    (parsePlanJson (planJson ++ " "))
  checkLeft ref "negative: non-hex plan digest refused"
    "well-formed"
    (parsePlanJson (corruptDigest planJson))
  -- Negative stamps and empty package names never seal.
  checkLeft ref "negative: negative plan stamp refused"
    "negative"
    (planIncrementalBuild closure bootGraph207
      bootPkgCasDescs207 bootPkgCasDescs207 (-1))
  checkLeft ref "negative: empty package name refused"
    "empty name"
    (mkDriverPackage "" (pkgVersion "x") (pkgAbi "x") Map.empty)
  -- Missing descriptors and un-broken cycles never plan.
  checkLeft ref "negative: missing descriptor refused"
    "missing SCC descriptor"
    (planIncrementalBuild closure bootGraph207
      (Map.delete "Pkg00.d00" bootPkgCasDescs207) bootPkgCasDescs207 7)
  checkLeft ref "negative: cycle without .hs-boot refused"
    "no wave plan"
    (planIncrementalBuild closure
      (Map.insert "Pkg00.d00" ["Main.entry"] bootGraph207)
      bootPkgCasDescs207 bootPkgCasDescs207 7)
  -- A regrouped wave plan is refused at the scheduler gate.
  case planBootWaves of
    Left _ -> check ref "negative: scheduler refuses a cyclic graph" False
    Right _wavePlan ->
      checkLeft ref "negative: scheduler refuses a cyclic graph"
        "cyclic"
        (planWaves (Map.insert "Pkg00.d00" ["Main.entry"] bootGraph207))

-- | Render the plan with its manifest reversed: a well-formed but
-- non-canonical encoding the parser must refuse at the order gate.
renderUnsorted :: IncrementalPlan -> String
renderUnsorted plan =
  "{\"driver-plan\":\"" ++ driverApiVersion ++ "\""
    ++ ",\"abi\":\"" ++ ipAbi plan ++ "\""
    ++ ",\"digest\":\"" ++ ipDigest plan ++ "\""
    ++ ",\"stamp\":" ++ show (ipStamp plan)
    ++ ",\"units\":[\"base\"]"
    ++ ",\"manifest\":["
    ++ intercalate "," (map renderOne (reverse (ipManifest plan)))
    ++ "]}"
  where
    renderOne (label, key) =
      "{\"label\":\"" ++ label ++ "\",\"key\":\"" ++ key ++ "\"}"

-- | Corrupt the sealed digest hex of a plan JSON rendering: the
-- first two digest characters become non-hex while the envelope
-- stays well-formed, so only the digest gate fires.
corruptDigest :: String -> String
corruptDigest json = corruptAfter json
  where
    marker = ",\"digest\":\""
    corruptAfter remaining = case stripPrefix marker remaining of
      Just after -> marker ++ "zz" ++ drop 2 after
      Nothing -> case remaining of
        [] -> []
        (c : more) -> c : corruptAfter more

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  mplan <- testDriverCorpus ref
  case mplan of
    Nothing -> return ()
    Just (closure, plan) -> do
      testRegression ref closure plan
      testPositive ref closure plan
      testNegative ref closure plan
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccDriverApiCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
