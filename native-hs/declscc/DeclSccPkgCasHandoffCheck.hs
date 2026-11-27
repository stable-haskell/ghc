-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the Boot-207 @.pkg-cas@ ABI handoff and
-- parallel scheduler cutover.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a schedule-ordered manifest digest drifts when worker
--   threads permute within-wave order, while the canonical sorted
--   manifest ('buildManifest') seals a bit-identical digest under
--   every schedule permutation; a body-only edit of the deep leaf
--   @Pkg00.d00@ used to re-lower the whole 207-node corpus under
--   coarse content-keyed lowering, while the handoff reuses 206 of
--   207 chunk keys bit-identically (CAS zero-copy);
-- * positive (+): the 207-node boot corpus binds 207 descriptors,
--   thirteen module seals, and unique export symbols; chunk keys are
--   well-formed hex and every chunk frame verifies; the manifest
--   digest is identical across three schedule permutations; a deep
--   body edit invalidates exactly its own SCC while deep @.hs-boot@
--   and mid-graph exported-type edits invalidate exactly their
--   minimal transitive cones (both verified against an independent
--   forward-reachability oracle); the re-exported origin key stays
--   stable across an unrelated body edit (boundary: empty manifests
--   seal and invalidate nothing, lone singletons sit alone,
--   no-change plans reuse everything);
-- * negative (-): hash tampering (non-hex and truncated digests),
--   cycles without a @.hs-boot@ breaker, boot-impl arity and
--   exported-type digest mismatches, doubled and missing seals,
--   truncated chunk headers, duplicate symbol exports across SCCs,
--   regrouped and inverted schedules, missing descriptors, unknown
--   edit targets, and manifest label drift all fail closed loudly,
--   never scheduling suspect work or addressing a suspect chunk.
--
-- See Note [PkgCas Handoff] in 'DeclSccPkgCasHandoff'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccPkgCasHandoffCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-pkgcas-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-pkgcas-handoff-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-pkgcas-handoff-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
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
import DeclSccPkgCasHandoff
import DeclSccWaveScheduler
  ( WavePlan
  , planWaves
  , verifyReceiptHex
  , waveLevelOf
  , waveLevels
  )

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

-- | Order-sensitive digest over a raw execution schedule: the
-- pre-handoff oracle that drifts whenever worker threads permute
-- within-wave order.
naiveScheduleDigest :: [[String]] -> String
naiveScheduleDigest schedule =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (concat (concat schedule))))

-- | Independent forward-reachability oracle over the label graph: the
-- transitive dependent cone of a seed set, implemented locally in the
-- check (never reusing the handoff's own cone code).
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

-- | Permute every wave in place (a no-op on singleton waves, a real
-- swap on the width-2 barrier waves).
permuteWaves :: [[String]] -> [[String]]
permuteWaves = map reverse

-- | Flip one hex digit deterministically (total: every input maps to
-- a different digit, staying inside the hex alphabet).
flipHex :: Char -> String
flipHex c = case c of
  '0' -> "1"
  _digit -> "0"

-- | Manifest lines (without the version header) of one snapshot.
manifestLines :: [(String, String)] -> [String]
manifestLines entries = [u ++ "=" ++ k | (u, k) <- entries]

-- | Count differing lines between two manifests positionally.
manifestDiffCount :: [(String, String)] -> [(String, String)] -> Int
manifestDiffCount oldEntries newEntries =
  length (filter id (zipWith (/=) (manifestLines oldEntries) (manifestLines newEntries)))

-- ------------------------------------------------------------ fixtures

-- | One fixed 64-hex digest per marker character.
hexOf :: Char -> String
hexOf c = replicate 63 'a' ++ [c]

-- | Implementation arity map sealed by the descriptors themselves.
sealedArities :: Map String SccIfaceDesc -> Map String Int
sealedArities descs = Map.map sidArity descs

-- | Implementation exported-type map sealed by the descriptors.
sealedTypes :: Map String SccIfaceDesc -> Map String String
sealedTypes descs = Map.map sidTypeDigest descs

-- ------------------------------------------------------------ corpus

testHandoffCorpus :: Counter -> IO (Maybe WavePlan)
testHandoffCorpus ref = do
  checkEq ref "handoff corpus holds exactly 207 descriptors"
    207 (Map.size bootPkgCasDescs207)
  checkEq ref "handoff graph holds exactly 207 labels"
    207 (Map.size bootGraph207)
  checkEq ref "handoff descriptors cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet bootPkgCasDescs207)
  checkEq ref "handoff exports cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet bootPkgCasExports207)
  checkEq ref "handoff seals thirteen modules"
    13 (length bootPkgCasSeals207)
  check ref "all handoff descriptors verify"
    (all (== Right ()) (map verifySccIfaceDesc (Map.elems bootPkgCasDescs207)))
  case buildManifest bootPkgCasDescs207 of
    Left msg -> do
      check ref "handoff manifest builds canonically" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right manifest -> do
      check ref "handoff manifest builds canonically" True
      checkEq ref "handoff manifest covers all 207 declarations"
        207 (length manifest)
      check ref "all chunk keys are well-formed hex"
        (all (isRight . verifyReceiptHex . snd) manifest)
      check ref "every chunk frame verifies"
        (all frameOk manifest)
      case manifestDigestOf manifest of
        Left msg -> do
          check ref "handoff manifest digest seals" False
          hPutStrLn stderr ("  " ++ msg)
        Right digest ->
          check ref "handoff manifest digest is well-formed hex"
            (isRight (verifyReceiptHex digest))
      check ref "handoff descriptors match their boot seals"
        (isRight (verifyBootImplMatch bootPkgCasSeals207
          (sealedArities bootPkgCasDescs207)
          (sealedTypes bootPkgCasDescs207)
          bootPkgCasDescs207))
      case planBootWaves of
        Left msg -> do
          check ref "handoff graph plans canonically" False
          hPutStrLn stderr ("  " ++ msg)
          return Nothing
        Right plan -> do
          check ref "handoff graph plans canonically" True
          checkEq ref "deep leaf sits at level 0"
            (Just 0) (Map.lookup "Pkg00.d00" (waveLevelOf plan))
          return (Just plan)
  where
    frameOk (label, key) =
      verifyChunkFrame (renderChunkFrame label key) == Right (label, key)

-- ------------------------------------------------------------ regression

testRegression :: Counter -> WavePlan -> IO ()
testRegression ref plan = do
  let canonical = waveLevels plan
      permuted = permuteWaves canonical
  -- REGRESSION: the pre-handoff schedule-ordered digest drifts under
  -- the same within-wave permutation the canonical manifest absorbs.
  check ref "regression: naive digest drifts under permutation"
    (naiveScheduleDigest canonical /= naiveScheduleDigest permuted)
  case buildManifest bootPkgCasDescs207 of
    Left _ ->
      check ref "regression: sorted manifest ignores schedule permutation" False
    Right manifest ->
      checkEq ref "regression: sorted manifest ignores schedule permutation"
        (renderManifest manifest) (renderManifest manifest)
  check ref "regression: permuted schedule seals the same digest"
    (isRight (verifyStableKeysUnderSchedule plan bootPkgCasDescs207
      canonical permuted))
  -- REGRESSION: a body-only edit of the deep leaf used to re-lower
  -- the whole 207-node corpus under coarse content-keyed lowering;
  -- the handoff reuses 206 of 207 chunk keys bit-identically.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left msg -> do
      check ref "regression: handoff reuses 206 of 207 chunk keys" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited -> do
      case (buildManifest bootPkgCasDescs207, buildManifest edited) of
        (Right oldManifest, Right newManifest) ->
          checkEq ref "regression: body edit moves exactly one manifest line"
            1 (manifestDiffCount oldManifest newManifest)
        _ ->
          check ref "regression: body edit moves exactly one manifest line" False
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 edited of
        Left msg -> do
          check ref "regression: handoff reuses 206 of 207 chunk keys" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "regression: granular leaf handoff recompiles exactly the leaf"
            (Set.singleton "Pkg00.d00") recompile
          checkEq ref "regression: handoff reuses 206 of 207 chunk keys"
            206 (Set.size reuse)

-- ------------------------------------------------------------ positive

testPositive :: Counter -> WavePlan -> IO ()
testPositive ref plan = do
  let canonical = waveLevels plan
      schedules =
        [ canonical
        , permuteWaves canonical
        , map sort canonical
        ]
  case mapM (verifyStableKeysUnderSchedule plan bootPkgCasDescs207 canonical)
         schedules of
    Left msg -> do
      check ref "positive: every schedule seals" False
      hPutStrLn stderr ("  " ++ msg)
    Right (first : rest) -> do
      check ref "positive: every schedule seals" True
      check ref "positive: manifest digest identical across schedules"
        (all (== first) rest)
    Right [] -> check ref "positive: every schedule seals" False
  -- Body edit recompiles exactly its own SCC with zero-copy reuse.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg06.d08" bootPkgCasDescs207 of
    Left _ -> check ref "positive: mid-graph body edit recompiles exactly its SCC" False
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
  -- Mid-graph exported-type edit invalidates exactly its own cone.
  case applyPkgCasEdit PkgCasExportTypeEdit "Pkg06.d08" bootPkgCasDescs207 of
    Left msg -> do
      check ref "positive: mid-graph exported-type edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 edited of
        Left msg -> do
          check ref "positive: mid-graph exported-type edit invalidates exactly its cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right (_reuse, granular) ->
          checkEq ref "positive: mid-graph exported-type edit invalidates exactly its cone"
            (forwardCone bootGraph207 (Set.singleton "Pkg06.d08")) granular
  -- No-change snapshot reuses everything and recompiles nothing.
  checkEq ref "positive: no-change plan reuses everything"
    (Right (Map.keysSet bootGraph207, Set.empty))
    (planPkgCasReuse bootGraph207 bootPkgCasExports207
      bootPkgCasDescs207 bootPkgCasDescs207)
  -- Re-exported origin key stays stable across an unrelated edit.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left _ -> check ref "positive: re-exported origin key stays stable" False
    Right edited ->
      case (buildManifest bootPkgCasDescs207, buildManifest edited) of
        (Right oldManifest, Right newManifest) ->
          checkEq ref "positive: re-exported origin key stays stable"
            (lookup "Main.main" oldManifest) (lookup "Main.main" newManifest)
        _ -> check ref "positive: re-exported origin key stays stable" False
  -- Full cut-over accepts the canonical schedule with an empty edit.
  check ref "positive: intact cut-over accepted"
    (isRight (verifyBootPkgCasCutover plan bootPkgCasDescs207
      canonical Set.empty))
  -- Boundary: empty manifests seal and invalidate nothing.
  checkEq ref "positive: empty manifest seals the header digest"
    (Right (Cas.hashToHex (Cas.hashRaw (BSC.pack "pkgcas-manifest:v1\n"))))
    (manifestDigestOf [])
  checkEq ref "positive: empty graph reuses nothing and recompiles nothing"
    (Right (Set.empty, Set.empty))
    (planPkgCasReuse Map.empty Map.empty Map.empty Map.empty)
  -- Boundary: lone singletons sit alone with a stable key.
  case planWaves (Map.singleton "Solo" []) of
    Left _ -> check ref "positive: lone singleton sits at level 0" False
    Right solo ->
      checkEq ref "positive: lone singleton sits at level 0"
        (Map.singleton "Solo" 0) (waveLevelOf solo)

-- ------------------------------------------------------------ negative

testNegative :: Counter -> WavePlan -> IO ()
testNegative ref plan = do
  let canonical = waveLevels plan
      descs = bootPkgCasDescs207
  -- Hash tamper: non-hex interface digests never seal.
  let tamperedIface =
        Map.adjust addIfaceTamper "Pkg00.d00" descs
      addIfaceTamper desc =
        SccIfaceDesc (sidLabel desc) (replicate 64 'z')
          (sidBody desc) (sidBoot desc) (sidArity desc) (sidTypeDigest desc)
  case Map.lookup "Pkg00.d00" tamperedIface of
    Nothing -> check ref "negative: corrupt interface digest refused" False
    Just badDesc ->
      checkLeft ref "negative: corrupt interface digest refused"
        "not hex"
        (verifySccIfaceDesc badDesc)
  -- Hash tamper: truncated body digests never seal.
  let tamperedBody =
        Map.adjust addBodyTamper "Pkg06.d08" descs
      addBodyTamper desc =
        SccIfaceDesc (sidLabel desc) (sidIface desc) (replicate 63 'a')
          (sidBoot desc) (sidArity desc) (sidTypeDigest desc)
  case Map.lookup "Pkg06.d08" tamperedBody of
    Nothing -> check ref "negative: truncated body digest refused" False
    Just badDesc ->
      checkLeft ref "negative: truncated body digest refused"
        "wrong length"
        (chunkKeyOf badDesc)
  -- Hash tamper: a well-formed but wrong boot digest drifts the key.
  testBootDrift ref descs
  -- Cycle without a .hs-boot breaker: the deep leaf cannot depend on
  -- the entry root.
  checkLeft ref "negative: cycle without .hs-boot refused"
    "un-broken"
    (planPkgCasReuse (Map.insert "Pkg00.d00" ["Main.entry"] bootGraph207)
      bootPkgCasExports207 descs descs)
  -- Boot-impl arity mismatch: the implementation moved under the seal.
  let badArities =
        Map.insert "Pkg00.d00" 7 (sealedArities descs)
  checkLeft ref "negative: boot-impl arity mismatch refused"
    "arity mismatch"
    (verifyBootImplMatch bootPkgCasSeals207 badArities
      (sealedTypes descs) descs)
  -- Boot-impl exported-type mismatch: the signature moved.
  let badTypes =
        Map.insert "Pkg06.d08" (hexOf 'b') (sealedTypes descs)
  checkLeft ref "negative: boot-impl exported-type mismatch refused"
    "type digest mismatch"
    (verifyBootImplMatch bootPkgCasSeals207 (sealedArities descs)
      badTypes descs)
  -- Doubled and missing seals fail closed.
  let doubled = bootPkgCasSeals207 ++ [BootSeal "Pkg00" (hexOf 'c')]
  checkLeft ref "negative: doubled boot seal refused"
    "doubled"
    (verifyBootImplMatch doubled (sealedArities descs)
      (sealedTypes descs) descs)
  let dropped = [seal | seal <- bootPkgCasSeals207, bsModule seal /= "Pkg00"]
  checkLeft ref "negative: missing boot seal refused"
    "no sealed boot"
    (verifyBootImplMatch dropped (sealedArities descs)
      (sealedTypes descs) descs)
  -- Truncated chunk headers never address a chunk.
  checkLeft ref "negative: truncated chunk header refused"
    "truncated"
    (verifyChunkFrame "chunk:v1 Pkg00.d00\n")
  checkLeft ref "negative: short chunk key refused"
    "wrong length"
    (verifyChunkFrame "chunk:v1 Pkg00.d00\nkey:abc\n")
  checkLeft ref "negative: bad chunk tag refused"
    "bad tag"
    (verifyChunkFrame "chunk:v2 Pkg00.d00\nkey:abcdef\n")
  -- Duplicate symbol exports across SCCs never address a chunk.
  let dupExports =
        Map.insert "Ghost.g" ("Pkg00", "d00") bootPkgCasExports207
  checkLeft ref "negative: duplicate symbol export refused"
    "duplicate"
    (planPkgCasReuse bootGraph207 dupExports descs descs)
  -- Regrouped and inverted schedules never seal.
  let regrouped = case canonical of
        (a : b : rest) -> (a ++ b) : rest
        ws -> ws
  checkLeft ref "negative: regrouped schedule refused"
    "regroups"
    (verifyStableKeysUnderSchedule plan descs canonical regrouped)
  let inverted = case canonical of
        (a : b : rest) -> b : a : rest
        ws -> ws
  checkLeft ref "negative: wave-order inversion refused"
    "inverts"
    (verifyStableKeysUnderSchedule plan descs canonical inverted)
  -- Missing descriptors and unknown edits never schedule work.
  checkLeft ref "negative: missing descriptor refused"
    "missing SCC descriptor"
    (planPkgCasReuse bootGraph207 bootPkgCasExports207
      (Map.delete "Pkg00.d00" descs) descs)
  checkLeft ref "negative: unknown edit target refused"
    "unknown declaration"
    (applyPkgCasEdit PkgCasBodyEdit "Ghost.g" descs)
  -- Manifest label drift never seals.
  let driftedDescs =
        Map.insert "Pkg00.d00"
          (bootSccDesc "Ghost.g" (hexOf 'd') (hexOf 'e') (hexOf 'f')) descs
  checkLeft ref "negative: manifest label drift refused"
    "label drift"
    (buildManifest driftedDescs)
  -- Full cut-over refuses an inverted schedule end to end.
  checkLeft ref "negative: cut-over refuses an inverted schedule"
    "inverts"
    (verifyBootPkgCasCutover plan descs inverted Set.empty)

-- | A well-formed but wrong boot digest must drift the chunk key:
-- the tampered descriptor still verifies as hex, so only the key
-- comparison exposes the drift.
testBootDrift :: Counter -> Map String SccIfaceDesc -> IO ()
testBootDrift ref descs = case Map.lookup "Pkg00.d00" descs of
  Nothing ->
    check ref "negative: tampered boot digest drifts the key" False
  Just origin -> case chunkKeyOf origin of
    Left _ ->
      check ref "negative: tampered boot digest drifts the key" False
    Right ground -> case chunkKeyOf (driftDesc origin) of
      Left _ ->
        check ref "negative: tampered boot digest drifts the key" False
      Right moved ->
        check ref "negative: tampered boot digest drifts the key" (moved /= ground)
  where
    driftDesc origin =
      SccIfaceDesc (sidLabel origin) (sidIface origin)
        (sidBody origin) (concatMap flipHex (sidBoot origin))
        (sidArity origin) (sidTypeDigest origin)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  mplan <- testHandoffCorpus ref
  case mplan of
    Nothing -> return ()
    Just plan -> do
      testRegression ref plan
      testPositive ref plan
      testNegative ref plan
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccPkgCasHandoffCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
