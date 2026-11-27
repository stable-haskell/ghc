-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the Boot-207 wave planner and parallel
-- compilation cut-over bridge.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: an order-sensitive digest over a raw execution schedule
--   drifts when worker threads permute within-wave order, while the
--   canonical parallel lowering ('lowerWaveParallel') agrees
--   byte-for-byte with the sequential ground truth ('renderBootBlob')
--   under every schedule permutation; a body-only edit of the deep leaf
--   @Pkg00.d00@ used to recompile the whole 207-node downstream cone
--   under coarse content-keyed invalidation, while the granular cutoff
--   recompiles exactly the edited SCC (a strict subset of the coarse
--   cone);
-- * positive (+): the 207-node boot graph plans canonical wave levels
--   (@level[u] = 1 + max level[dep]@, 111 waves, width at most 2);
--   parallel lowering emits byte-identical blobs under three schedule
--   permutations with an identical ABI digest; a deep body edit
--   invalidates exactly its own SCC and a deep interface edit
--   invalidates exactly its minimal transitive cone (both verified
--   against an independent forward-reachability oracle); the
--   cross-package re-export chain seals transitively while the
--   body-pull set stays exactly the directly referenced SCC (boundary:
--   empty graphs invalidate nothing, lone singletons sit at level 0);
-- * negative (-): missing cross-unit lowering hashes, wave-order
--   inversion, regrouped schedules, cycle injection, unknown
--   dependency targets, self-loops, ABI checksum tamper (non-hex and
--   digest drift), missing ABI records, and re-export signature drifts
--   all fail closed loudly, never scheduling suspect work or sealing a
--   suspect cut-over.
--
-- See Note [Boot-207 Wave Cut-Over] in 'DeclSccBootWaveBridge'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccBootWaveBridgeCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-bootwave-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-boot-wave-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-boot-wave-check" \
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

import qualified AbiReusePlanner as Planner
import qualified MstgCasHasher as Cas
import DeclSccBootWaveBridge
import DeclSccGranularCutoff (verifyGranularRecord)
import DeclSccWaveScheduler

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
-- pre-wave oracle that drifts whenever worker threads permute
-- within-wave order.
naiveScheduleDigest :: [[String]] -> String
naiveScheduleDigest schedule =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (concat (concat schedule))))

-- | Independent forward-reachability oracle over the label graph: the
-- transitive dependent cone of a seed set, implemented locally in the
-- check (never reusing the bridge's own cone code).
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

-- | Flip one hex digit deterministically (total: every input maps to a
-- different digit, staying inside the hex alphabet).
flipHex :: Char -> String
flipHex c = case c of
  '0' -> "1"
  _ -> "0"

-- ------------------------------------------------------------ corpus

testBootCorpus :: Counter -> IO (Maybe WavePlan)
testBootCorpus ref = do
  checkEq ref "boot corpus holds exactly 207 declarations"
    207 bootNodeCount
  checkEq ref "boot graph holds exactly 207 labels"
    207 (Map.size bootGraph207)
  checkEq ref "boot ABI records cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet bootAbiRecords207)
  checkEq ref "boot ABI hashes cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet bootAbiHashes207)
  check ref "all boot records verify"
    (all (== Right ()) (map verifyGranularRecord (Map.elems bootAbiRecords207)))
  check ref "all boot hashes are well-formed hex"
    (all (== Right ()) (map verifyReceiptHex (Map.elems bootAbiHashes207)))
  case planBootWaves of
    Left msg -> do
      check ref "boot graph plans canonically" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right plan -> do
      check ref "boot graph plans canonically" True
      checkEq ref "boot corpus plans 111 waves" 111 (waveCount plan)
      let waves = waveLevels plan
          widths = map length waves
      check ref "every boot wave holds at most two members"
        (all (<= 2) widths)
      check ref "at least one boot wave is a real barrier"
        (any (== 2) widths)
      checkEq ref "boot waves cover all 207 declarations"
        207 (sum widths)
      checkEq ref "deep leaf sits at level 0"
        (Just 0) (Map.lookup "Pkg00.d00" (waveLevelOf plan))
      checkEq ref "entry root sits at the deepest level"
        (Just 110) (Map.lookup "Main.entry" (waveLevelOf plan))
      check ref "canonical schedule verifies"
        (isRight (verifyWaveSchedule plan bootGraph207))
      return (Just plan)

-- ------------------------------------------------------------ regression

testRegression :: Counter -> WavePlan -> IO ()
testRegression ref plan = do
  let canonical = waveLevels plan
      permuted = permuteWaves canonical
  -- REGRESSION: the pre-wave order-sensitive digest drifts under the
  -- same within-wave permutation the canonical lowering absorbs.
  check ref "regression: naive digest drifts under permutation"
    (naiveScheduleDigest canonical /= naiveScheduleDigest permuted)
  case (renderBootBlob plan bootAbiHashes207, lowerWaveParallel plan bootAbiHashes207 permuted) of
    (Right seqBlob, Right parBlob) ->
      checkEq ref "regression: parallel lowering ignores schedule permutation"
        seqBlob parBlob
    _ -> check ref "regression: parallel lowering ignores schedule permutation" False
  check ref "regression: permuted schedule verifies deterministic"
    (isRight (verifyDeterministicDigest plan bootAbiHashes207 permuted))
  -- REGRESSION: a body-only edit of the deep leaf used to recompile
  -- the whole downstream cone under coarse content-keyed
  -- invalidation; the granular cutoff recompiles exactly the edited
  -- SCC, a strict subset of the coarse cone.
  case applyBootEdit BootBodyEdit "Pkg00.d00" bootAbiRecords207 of
    Left msg -> do
      check ref "regression: granular cutoff is a strict subset of coarse" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited -> do
      let changed = ["Pkg00.d00"]
          coarse =
            Planner.transitiveCone
              (Planner.reverseDependents (Planner.DependencyGraph bootGraph207))
              (Set.fromList changed)
      checkEq ref "regression: coarse leaf cone recompiles the whole corpus"
        207 (Set.size coarse)
      case planBootInvalidation bootGraph207 bootAbiRecords207 edited of
        Left msg -> do
          check ref "regression: granular cutoff is a strict subset of coarse" False
          hPutStrLn stderr ("  " ++ msg)
        Right granular -> do
          checkEq ref "regression: granular leaf cutoff recompiles exactly the leaf"
            (Set.singleton "Pkg00.d00") granular
          check ref "regression: granular cutoff is a strict subset of coarse"
            (Set.isProperSubsetOf granular coarse)

-- ------------------------------------------------------------ positive

testPositive :: Counter -> WavePlan -> IO ()
testPositive ref plan = do
  let canonical = waveLevels plan
      schedules =
        [ canonical
        , permuteWaves canonical
        , map sort canonical
        ]
  case mapM (lowerWaveParallel plan bootAbiHashes207) schedules of
    Left msg -> do
      check ref "positive: every schedule lowers" False
      hPutStrLn stderr ("  " ++ msg)
    Right (first : rest) -> do
      check ref "positive: every schedule lowers" True
      check ref "positive: parallel lowering identical across schedules"
        (all (== first) rest)
      checkEq ref "positive: lowering blob covers all 207 declarations"
        207 (length (filter (== '=') first))
    Right [] -> check ref "positive: every schedule lowers" False
  case waveDigestOf plan bootAbiHashes207 of
    Left msg -> do
      check ref "positive: ABI digest is well-formed hex" False
      hPutStrLn stderr ("  " ++ msg)
    Right d -> do
      check ref "positive: ABI digest is well-formed hex"
        (isRight (verifyReceiptHex d))
      check ref "positive: ABI digest identical across schedules"
        (all isRight
          [verifyDeterministicDigest plan bootAbiHashes207 s | s <- schedules])
  -- Deep interface edit invalidates exactly the minimal cone.
  case applyBootEdit BootInterfaceEdit "Pkg00.d00" bootAbiRecords207 of
    Left msg -> do
      check ref "positive: deep interface edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      case planBootInvalidation bootGraph207 bootAbiRecords207 edited of
        Left msg -> do
          check ref "positive: deep interface edit invalidates exactly its cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right granular ->
          checkEq ref "positive: deep interface edit invalidates exactly its cone"
            (forwardCone bootGraph207 (Set.singleton "Pkg00.d00")) granular
  -- Mid-graph interface edit invalidates exactly its own cone.
  case applyBootEdit BootInterfaceEdit "Pkg06.d08" bootAbiRecords207 of
    Left msg -> do
      check ref "positive: mid-graph interface edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      case planBootInvalidation bootGraph207 bootAbiRecords207 edited of
        Left msg -> do
          check ref "positive: mid-graph interface edit invalidates exactly its cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right granular ->
          checkEq ref "positive: mid-graph interface edit invalidates exactly its cone"
            (forwardCone bootGraph207 (Set.singleton "Pkg06.d08")) granular
  -- Body-only mid-graph edit recompiles exactly its own SCC.
  case applyBootEdit BootBodyEdit "Pkg06.d08" bootAbiRecords207 of
    Left _ -> check ref "positive: mid-graph body edit recompiles exactly its SCC" False
    Right edited ->
      checkEq ref "positive: mid-graph body edit recompiles exactly its SCC"
        (Right (Set.singleton "Pkg06.d08"))
        (planBootInvalidation bootGraph207 bootAbiRecords207 edited)
  -- No-change snapshot recompiles nothing.
  checkEq ref "positive: no-change plan recompiles nothing"
    (Right Set.empty)
    (planBootInvalidation bootGraph207 bootAbiRecords207 bootAbiRecords207)
  -- Re-export chain seals transitively with a minimal body-pull set.
  case Map.lookup "Pkg00.d00" bootAbiHashes207 of
    Nothing ->
      check ref "positive: re-export chain seals the origin hash" False
    Just originHash ->
      checkEq ref "positive: re-export chain seals the origin hash"
        (Right originHash) (resolveReexportChain bootReexportChain)
  checkEq ref "positive: body-pull set is exactly the direct refs"
    (Right bootReexportDirect) verifyBootReexports
  -- Boundary: empty graphs invalidate nothing, singletons sit alone.
  checkEq ref "positive: empty graph invalidates nothing"
    (Right Set.empty) (planBootInvalidation Map.empty Map.empty Map.empty)
  case planWaves (Map.singleton "Solo" []) of
    Left _ -> check ref "positive: lone singleton sits at level 0" False
    Right solo ->
      checkEq ref "positive: lone singleton sits at level 0"
        (Map.singleton "Solo" 0) (waveLevelOf solo)

-- ------------------------------------------------------------ negative

testNegative :: Counter -> WavePlan -> IO ()
testNegative ref plan = do
  let canonical = waveLevels plan
  -- Missing cross-unit lowering hash: nothing is rendered.
  checkLeft ref "negative: missing lowering hash refused"
    "missing lowering hash"
    (renderBootBlob plan (Map.delete "Pkg00.d00" bootAbiHashes207))
  -- Wave-order inversion: same grouping, swapped barriers.
  let inverted = case canonical of
        (a : b : rest) -> b : a : rest
        ws -> ws
  checkLeft ref "negative: wave-order inversion refused"
    "inverts"
    (lowerWaveParallel plan bootAbiHashes207 inverted)
  -- Regrouped schedule: merged barriers.
  let regrouped = case canonical of
        (a : b : rest) -> (a ++ b) : rest
        ws -> ws
  checkLeft ref "negative: regrouped schedule refused"
    "regroups"
    (lowerWaveParallel plan bootAbiHashes207 regrouped)
  checkLeft ref "negative: cross-wave move refused"
    "wave"
    (verifyWaveSchedule (WavePlan regrouped) bootGraph207)
  -- Cycle injection: the deep leaf cannot depend on the entry root.
  checkLeft ref "negative: cycle injection refused"
    "cyclic"
    (planWaves (Map.insert "Pkg00.d00" ["Main.entry"] bootGraph207))
  checkLeft ref "negative: self-loop refused"
    "cyclic"
    (planWaves (Map.insert "Pkg06.d08" ["Pkg06.d08"] bootGraph207))
  checkLeft ref "negative: unknown dependency refused"
    "missing dependency"
    (planWaves (Map.singleton "X" ["Ghost"]))
  -- ABI checksum tamper: non-hex receipts never render.
  let tamperedHex = Map.insert "Pkg00.d00" (replicate 64 'z') bootAbiHashes207
  checkLeft ref "negative: corrupt ABI checksum refused"
    "not hex"
    (renderBootBlob plan tamperedHex)
  -- ABI checksum tamper: a well-formed but wrong digest drifts from
  -- the sealed ground truth.
  case (Map.lookup "Pkg00.d00" bootAbiHashes207, waveDigestOf plan bootAbiHashes207) of
    (Just origin, Right ground) -> do
      let drifted = Map.insert "Pkg00.d00" (concatMap flipHex origin) bootAbiHashes207
      case waveDigestOf plan drifted of
        Left _ -> check ref "negative: tampered digest drifts from ground truth" False
        Right moved ->
          check ref "negative: tampered digest drifts from ground truth" (moved /= ground)
    _ -> check ref "negative: tampered digest drifts from ground truth" False
  -- Missing ABI record: no invalidation without both snapshots.
  checkLeft ref "negative: missing ABI record refused"
    "missing ABI record"
    (planBootInvalidation bootGraph207
      (Map.delete "Pkg00.d00" bootAbiRecords207) bootAbiRecords207)
  checkLeft ref "negative: unknown edit target refused"
    "unknown declaration"
    (applyBootEdit BootBodyEdit "Ghost.g" bootAbiRecords207)
  -- Re-export signature drift: the middle link must seal the origin.
  case (bootReexportChain, Map.lookup "Pkg00.d00" bootAbiHashes207) of
    ([o, m, h], Just origin) ->
      checkLeft ref "negative: re-export drift refused"
        "drift"
        (resolveReexportChain
          [ o
          , CrossUnitReceipt (curUnit m) (curScc m) (concatMap flipHex origin) (curBody m)
          , h
          ])
    _ -> check ref "negative: re-export drift refused" False
  -- Full cut-over refuses an inverted schedule end to end.
  checkLeft ref "negative: cut-over refuses an inverted schedule"
    "inverts"
    (verifyBootCutover plan bootAbiHashes207 inverted
      bootGraph207 bootAbiRecords207 bootAbiRecords207 Set.empty)
  -- Full cut-over accepts the canonical schedule with an empty edit.
  check ref "negative: intact cut-over accepted"
    (isRight (verifyBootCutover plan bootAbiHashes207 canonical
      bootGraph207 bootAbiRecords207 bootAbiRecords207 Set.empty))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  mplan <- testBootCorpus ref
  case mplan of
    Nothing -> return ()
    Just plan -> do
      testRegression ref plan
      testPositive ref plan
      testNegative ref plan
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccBootWaveBridgeCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
