-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the parallel Decl-SCC topological wave planner
-- and cross-unit re-export ABI verifier.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: an order-sensitive digest over a raw execution schedule
--   drifts when worker threads permute within-wave order; the canonical
--   wave digest ('DeclSccWaveScheduler.waveDigestOf') is bit-for-bit
--   identical under every schedule permutation (permuted schedules
--   verify through 'verifyDeterministicDigest');
-- * positive (+): diamond and chain fixtures plan exact canonical wave
--   levels (@level[u] = 1 + max level[dep]@); a simulated concurrent
--   lowering emits byte-identical blobs under three schedule
--   permutations; re-export chains seal transitively while the
--   body-pull set stays exactly the directly referenced SCCs (boundary:
--   empty graph plans zero waves, singletons sit at level 0);
-- * negative (-): cyclic graphs, self-loops, unknown dependency
--   targets, corrupt receipts (non-hex, truncated, empty names),
--   missing cross-unit dependencies, signature mismatches, hash drifts
--   along re-export chains, regrouped schedules, and undeclared direct
--   references all fail closed loudly, never scheduling suspect work.
--
-- See Note [Parallel Decl-SCC Wave Scheduler] in
-- 'DeclSccWaveScheduler'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 120 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccWaveSchedCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-wave-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-wave-sched-check"
-- > timeout -k 5 60 "$BUILD_ROOT/native-cli/bin/declscc-wave-sched-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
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

-- ------------------------------------------------------------ fixtures

-- | Diamond with an independent singleton: A needs B and C, both need
-- D, E stands alone. Canonical waves: [D,E], [B,C], [A].
diamondGraph :: Map String [String]
diamondGraph = Map.fromList
  [ ("A", ["B", "C"])
  , ("B", ["D"])
  , ("C", ["D"])
  , ("D", [])
  , ("E", [])
  ]

-- | Linear chain of four singletons: four waves, depth 4.
chainGraph :: Map String [String]
chainGraph = Map.fromList
  [ ("N3", ["N2"])
  , ("N2", ["N1"])
  , ("N1", ["N0"])
  , ("N0", [])
  ]

-- | Two-node dependency cycle: unplannable, refused loudly.
cyclicGraph :: Map String [String]
cyclicGraph = Map.fromList
  [ ("A", ["B"])
  , ("B", ["A"])
  ]

-- | One 64-hex digest per marker character.
hashOf :: Char -> String
hashOf c = replicate 64 c

-- | Per-SCC ABI hashes for the diamond fixture.
diamondAbi :: Map String String
diamondAbi = Map.fromList
  [ ("A", hashOf 'a')
  , ("B", hashOf 'b')
  , ("C", hashOf 'c')
  , ("D", hashOf 'd')
  , ("E", hashOf 'e')
  ]

-- | Order-sensitive digest over a raw execution schedule: concatenates
-- labels in the exact order given. This is the pre-wave oracle that
-- used to drift whenever worker threads permuted within-wave order.
naiveScheduleDigest :: [[String]] -> String
naiveScheduleDigest schedule =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (concat (concat schedule))))

-- | Simulated concurrent lowering: each wave renders its blobs in
-- canonical (sorted) order, so every schedule permutation of the same
-- grouping emits byte-identical output.
emitSchedule :: [[String]] -> Map String String -> String
emitSchedule schedule abi =
  concatMap emitWave schedule
  where
    emitWave wave = concatMap emitOne (sort wave)
    emitOne u = case Map.lookup u abi of
      Nothing -> "missing:" ++ u ++ ";"
      Just h -> "blob:" ++ u ++ "=" ++ h ++ ";"

-- | Well-formed receipt helper.
mkReceipt :: String -> String -> String -> Maybe String -> CrossUnitReceipt
mkReceipt unit scc iface body =
  CrossUnitReceipt unit scc iface body

-- | Three-link re-export chain: origin O seals hash 'f', middle M and
-- head H re-export it unchanged.
reexportChain :: [CrossUnitReceipt]
reexportChain =
  [ mkReceipt "libO" "o" (hashOf 'f') (Just (hashOf '0'))
  , mkReceipt "libM" "m" (hashOf 'f') Nothing
  , mkReceipt "libH" "h" (hashOf 'f') Nothing
  ]

-- ------------------------------------------------------------ groups

testPlan :: Counter -> IO (Maybe WavePlan)
testPlan ref = do
  case planWaves diamondGraph of
    Left msg -> do
      check ref "diamond plans" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right plan -> do
      check ref "diamond plans" True
      checkEq ref "diamond wave count" 3 (waveCount plan)
      checkEq ref "diamond wave 0 holds the leaves"
        ["D", "E"] (case waveLevels plan of
          (w : _) -> w
          [] -> [])
      checkEq ref "diamond wave 1 holds the middle"
        ["B", "C"] (case waveLevels plan of
          (_ : w : _) -> w
          _ -> [])
      checkEq ref "diamond wave 2 holds the root"
        ["A"] (case waveLevels plan of
          (_ : _ : w : _) -> w
          _ -> [])
      let levels = waveLevelOf plan
      checkEq ref "leaf levels are 0"
        (Just 0) (Map.lookup "D" levels)
      checkEq ref "singleton level is 0"
        (Just 0) (Map.lookup "E" levels)
      checkEq ref "middle levels are 1"
        [Just 1, Just 1] [Map.lookup "B" levels, Map.lookup "C" levels]
      checkEq ref "root level is 2"
        (Just 2) (Map.lookup "A" levels)
      checkEq ref "wave members cover the graph"
        (Map.keysSet diamondGraph) (waveMembers plan)
      check ref "canonical schedule verifies"
        (isRight (verifyWaveSchedule plan diamondGraph))
      return (Just plan)

testBoundary :: Counter -> IO ()
testBoundary ref = do
  case planWaves Map.empty of
    Left _ -> check ref "empty graph plans zero waves" False
    Right plan -> do
      checkEq ref "empty graph plans zero waves" 0 (waveCount plan)
      checkEq ref "empty graph has no members" Set.empty (waveMembers plan)
      check ref "empty schedule verifies" (isRight (verifyWaveSchedule plan Map.empty))
  case planWaves (Map.singleton "Solo" []) of
    Left _ -> check ref "lone singleton sits at level 0" False
    Right plan -> do
      checkEq ref "lone singleton sits at level 0"
        (Map.singleton "Solo" 0) (waveLevelOf plan)
      check ref "singleton schedule verifies"
        (isRight (verifyWaveSchedule plan (Map.singleton "Solo" [])))
  case planWaves chainGraph of
    Left _ -> check ref "chain plans four singleton waves" False
    Right plan ->
      checkEq ref "chain plans four singleton waves"
        [["N0"], ["N1"], ["N2"], ["N3"]] (waveLevels plan)

testRegression :: Counter -> WavePlan -> IO ()
testRegression ref plan = do
  let canonical = waveLevels plan
      permuted = map reverse canonical
  -- REGRESSION: the pre-wave order-sensitive digest drifts under the
  -- same permutation the canonical digest absorbs.
  check ref "regression: naive digest drifts under permutation"
    (naiveScheduleDigest canonical /= naiveScheduleDigest permuted)
  case (waveDigestOf plan diamondAbi, waveDigestOf (WavePlan permuted) diamondAbi) of
    (Right d1, Right d2) ->
      checkEq ref "regression: canonical digest ignores schedule permutation" d1 d2
    _ -> check ref "regression: canonical digest ignores schedule permutation" False
  check ref "regression: permuted schedule verifies deterministic"
    (isRight (verifyDeterministicDigest plan diamondAbi permuted))
  check ref "regression: canonical schedule verifies deterministic"
    (isRight (verifyDeterministicDigest plan diamondAbi canonical))

testPositive :: Counter -> WavePlan -> IO ()
testPositive ref plan = do
  let schedules =
        [ waveLevels plan
        , map reverse (waveLevels plan)
        , [sort wave | wave <- waveLevels plan]
        ]
      outputs = map (`emitSchedule` diamondAbi) schedules
  case outputs of
    (first : _) -> check ref "concurrent lowering emits byte-identical blobs"
      (all (== first) outputs)
    [] -> check ref "concurrent lowering emits byte-identical blobs" False
  case mapM ((`waveDigestOf` diamondAbi) . WavePlan) schedules of
    Left _ -> check ref "positive: every schedule digests" False
    Right (d : ds) -> do
      check ref "positive: every schedule digests" True
      check ref "positive: ABI digest identical across schedules" (all (== d) ds)
    Right [] -> check ref "positive: every schedule digests" False
  case waveDigestOf plan diamondAbi of
    Left _ -> check ref "positive: digest is well-formed hex" False
    Right d -> check ref "positive: digest is well-formed hex"
      (isRight (verifyReceiptHex d))
  -- Re-export transitivity without transitive body pulls.
  checkEq ref "positive: re-export chain seals the origin hash"
    (Right (hashOf 'f')) (resolveReexportChain reexportChain)
  let receipts = Map.fromList
        [(receiptKey r, r) | r <- reexportChain]
      expected = Map.fromList
        [ ("libO:o", hashOf 'f')
        , ("libM:m", hashOf 'f')
        , ("libH:h", hashOf 'f')
        ]
      direct = Set.fromList ["libH:h"]
  checkEq ref "positive: body-pull set is exactly the direct refs"
    (Right direct) (verifyCrossUnitDeps receipts expected direct)

testNegative :: Counter -> WavePlan -> IO ()
testNegative ref plan = do
  checkLeft ref "negative: cyclic Decl-SCC graph refused"
    "cyclic" (planWaves cyclicGraph)
  checkLeft ref "negative: self-loop refused"
    "cyclic" (planWaves (Map.singleton "S" ["S"]))
  checkLeft ref "negative: unknown dependency refused"
    "missing dependency" (planWaves (Map.singleton "X" ["Ghost"]))
  checkLeft ref "negative: non-hex receipt refused"
    "not hex" (verifyReceiptHex (replicate 64 'z'))
  checkLeft ref "negative: truncated receipt refused"
    "wrong length" (verifyReceiptHex "abc")
  checkLeft ref "negative: empty receipt name refused"
    "empty unit" (verifyCrossUnitReceipt (mkReceipt "" "s" (hashOf 'a') Nothing))
  checkLeft ref "negative: missing cross-unit dependency refused"
    "missing cross-unit" (verifyCrossUnitDeps Map.empty
      (Map.singleton "libO:o" (hashOf 'f')) (Set.singleton "libO:o"))
  checkLeft ref "negative: signature mismatch refused"
    "mismatch" (verifyCrossUnitDeps
      (Map.singleton "libO:o" (mkReceipt "libO" "o" (hashOf 'a') Nothing))
      (Map.singleton "libO:o" (hashOf 'b')) (Set.singleton "libO:o"))
  checkLeft ref "negative: re-export drift refused"
    "drift" (resolveReexportChain
      [ mkReceipt "libO" "o" (hashOf 'f') Nothing
      , mkReceipt "libM" "m" (hashOf 'e') Nothing
      ])
  checkLeft ref "negative: empty re-export chain refused"
    "empty" (resolveReexportChain [])
  let regrouped = [["D", "E", "B", "C"], ["A"]]
  checkLeft ref "negative: regrouped schedule refused"
    "regroups" (verifyDeterministicDigest plan diamondAbi regrouped)
  checkLeft ref "negative: cross-wave move refused"
    "wave" (verifyWaveSchedule (WavePlan regrouped) diamondGraph)
  checkLeft ref "negative: undeclared direct reference refused"
    "without expected" (verifyCrossUnitDeps
      (Map.singleton "libH:h" (mkReceipt "libH" "h" (hashOf 'f') Nothing))
      Map.empty (Set.singleton "libH:h"))
  checkLeft ref "negative: corrupt wave ABI receipt refused"
    "not hex" (waveDigestOf plan (Map.insert "A" (replicate 64 'z') diamondAbi))
  check ref "negative: intact receipt accepted"
    (verifyReceiptHex (hashOf 'd') == Right ())

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  mplan <- testPlan ref
  testBoundary ref
  case mplan of
    Nothing -> return ()
    Just plan -> do
      testRegression ref plan
      testPositive ref plan
      testNegative ref plan
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccWaveSchedCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
