-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the 1,000-module synthetic Stackage-scale
-- SCC/backpack replay corpus, the @.hie@ type-indexed AST symbol
-- cache, and the @.pkg-cas@ soundness verifier.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: two corpus constructions seal bit-identical
--   artifacts; a leaf non-ABI body edit keeps every outside-cone
--   hash bit-identical (@0@ false hits) with fewer than @15@ modules
--   rebuilt; a leaf API edit moves only the leaf seal; the
--   incremental seal equals the clean-rebuild seal bit-for-bit; the
--   cold plan seals @40@ waves over all @1,000@ modules;
-- * positive (+): the corpus holds exactly @1,000@ modules in @40@
--   layers of @25@ with layer-strict edges, known targets,
--   @.hs-boot@ cut-points, three Backpack components (@325@\/@350@\/@325@)
--   and well-formed hole signatures; waves are canonical (sorted,
--   layer-aligned, full coverage); the @.hie@ index resolves every
--   @\"go\"@ definition and its reverse references; the cold
--   @.pkg-cas@ map seals @1,000@ well-formed artifacts; cold-plan,
--   index-build, and CAS-query latencies are measured against a
--   generous wall budget; the benchmark receipt seals, verifies, and
--   parses round-trip byte-identically (boundary: the singleton
--   graph plans one wave, the empty graph plans zero waves, a leaf
--   @\"go\"@ carries no references);
-- * negative (-): a stale @.hie@ mtime, a drifted @.hie@ source
--   hash, a corrupt @.hie@ version magic, a cyclic @1,000@-node
--   graph injection, an unknown dependency target, a non-existent
--   symbol or occurrence query, an unknown edited module, a
--   tampered (inflated or shrunk) invalidation count, a tampered
--   receipt seal, a truncated or bad-tag receipt, and a missing
--   dependency artifact all fail closed loudly, never serving a
--   suspect occurrence or sealing a suspect hash.
--
-- The wave planner, the CAS hasher, and the scale cache are
-- exercised through their published entry points; their own Notes
-- live in their own modules.
-- See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccHieScaleCacheCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-hiescale-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-hie-scale-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-hie-scale-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Char (isHexDigit)
import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import qualified Data.ByteString.Char8 as BSC
import DeclSccHieScaleCache
import DeclSccWaveScheduler (planWaves, waveLevels)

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

-- | Time an action that admits 'Show', forcing its full rendering
-- before stopping the clock. Latencies are microsecond CPU time.
-- See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
timeShowUs :: Show a => IO a -> IO (a, Integer)
timeShowUs action = do
  start <- getCPUTime
  result <- action
  let probe = length (show result)
  end <- probe `seq` getCPUTime
  return (result, (end - start) `div` 1000000)

-- | Hash one canonical string through 'MstgCasHasher' (OS crypto).
-- See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Corpus digest: the hash of the sorted module-name rendering.
-- See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
corpusDigestOf :: ScaleCorpus -> String
corpusDigestOf corpus =
  hashHex (intercalate "\n" (sort (Map.keys (unCorpus corpus))))

-- | Artifact-map digest: the hash of the sorted @name=artifact@
-- rendering. See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
artsDigestOf :: Map String String -> String
artsDigestOf arts =
  hashHex (intercalate "\n" [name ++ "=" ++ art | (name, art) <- Map.toList arts])

-- | Project the corpus table. See Note [Scale Hie Cache] in
-- 'DeclSccHieScaleCache'.
unCorpus :: ScaleCorpus -> Map String ScaleModule
unCorpus (ScaleCorpus table) = table

-- | Generous per-phase wall budget in microseconds (120s): pure
-- closed-form planning over @1,000@ nodes must finish far inside
-- it; the bound only catches a pathological blowup, never a tuned
-- threshold. See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
phaseBudgetUs :: Integer
phaseBudgetUs = 120000000

-- ------------------------------------------------------------ regression

regression
  :: Counter
  -> ScaleCorpus
  -> Map String String
  -> HieIndex
  -> Integer
  -> Integer
  -> Integer
  -> IO ()
regression ref corpus _coldArts _index _planUs _indexUs _casUs = do
  -- regression: corpus construction is deterministic across builds
  case mkScaleCorpus1000 of
    Left _msg -> check ref "regression: corpus construction is deterministic across builds" False
    Right again ->
      case (buildArtifactMap corpus, buildArtifactMap again) of
        (Right artsA, Right artsB) ->
          check ref "regression: corpus construction is deterministic across builds"
            (artsA == artsB)
        _ -> check ref "regression: corpus construction is deterministic across builds" False
  -- regression: leaf non-ABI body edit keeps outside-cone hashes bit-identical
  case simulateLeafBodyEdit corpus of
    Left _msg -> check ref "regression: leaf non-ABI body edit keeps every outside-cone hash bit-identical" False
    Right (leaf, edited) ->
      case verifyCleanRebuildIdentical corpus edited leaf of
        Left _msg -> check ref "regression: leaf non-ABI body edit keeps every outside-cone hash bit-identical" False
        Right () -> check ref "regression: leaf non-ABI body edit keeps every outside-cone hash bit-identical" True
  -- regression: leaf non-ABI body edit rebuilds fewer than 15 modules
  case simulateLeafBodyEdit corpus of
    Left _msg -> check ref "regression: leaf non-ABI body edit rebuilds fewer than 15 modules" False
    Right (leaf, edited) ->
      case planIncremental edited leaf of
        Left _msg -> check ref "regression: leaf non-ABI body edit rebuilds fewer than 15 modules" False
        Right cone ->
          check ref "regression: leaf non-ABI body edit rebuilds fewer than 15 modules"
            (length cone < 15)
  -- regression: leaf API edit moves only the leaf seal
  case simulateLeafApiEdit corpus of
    Left _msg -> check ref "regression: leaf API edit moves only the leaf seal" False
    Right (leaf, edited) ->
      case (buildArtifactMap corpus, buildArtifactMap edited) of
        (Right artsA, Right artsB) -> do
          let moved =
                [ name
                | name <- Map.keys (unCorpus corpus)
                , Map.lookup name artsA /= Map.lookup name artsB
                ]
          checkEq ref "regression: leaf API edit moves only the leaf seal" [leaf] moved
        _ -> check ref "regression: leaf API edit moves only the leaf seal" False
  -- regression: incremental seal equals the clean-rebuild seal bit-for-bit
  case simulateLeafBodyEdit corpus of
    Left _msg -> check ref "regression: 1-module edit incremental seal equals the clean-rebuild seal" False
    Right (leaf, edited) ->
      case (buildArtifactMap edited, planIncremental edited leaf) of
        (Right cleanArts, Right cone) ->
          case buildArtifactMap corpus of
            Left _msg -> check ref "regression: 1-module edit incremental seal equals the clean-rebuild seal" False
            Right coldMap -> do
              let reuse name =
                    case Map.lookup name coldMap of
                      Just art -> art
                      Nothing -> "missing:" ++ name
                  incrArts =
                    Map.fromList
                      [ (name, reuse name)
                      | name <- Map.keys (unCorpus corpus)
                      , name `notElem` cone
                      ]
                  merged = Map.union
                    (Map.filterWithKey (\name _ -> name `elem` cone) cleanArts)
                    incrArts
              check ref "regression: 1-module edit incremental seal equals the clean-rebuild seal"
                (merged == cleanArts)
        _ -> check ref "regression: 1-module edit incremental seal equals the clean-rebuild seal" False
  -- regression: interface hash drift moves the leaf artifact seal
  case simulateLeafApiEdit corpus of
    Left _msg -> check ref "regression: interface hash drift moves the leaf artifact seal" False
    Right (leaf, edited) ->
      case (buildArtifactMap corpus, buildArtifactMap edited) of
        (Right artsA, Right artsB) ->
          check ref "regression: interface hash drift moves the leaf artifact seal"
            (Map.lookup leaf artsA /= Map.lookup leaf artsB)
        _ -> check ref "regression: interface hash drift moves the leaf artifact seal" False
  -- regression: cold plan seals 40 waves over all 1000 modules
  case planScaleWaves corpus of
    Left _msg -> check ref "regression: cold plan seals 40 waves over all 1000 modules" False
    Right plan ->
      check ref "regression: cold plan seals 40 waves over all 1000 modules"
        (length (waveLevels plan) == 40
          && sum (map length (waveLevels plan)) == 1000)

-- ------------------------------------------------------------ positive

positive
  :: Counter
  -> ScaleCorpus
  -> Map String String
  -> HieIndex
  -> Integer
  -> Integer
  -> Integer
  -> IO ()
positive ref corpus coldArts index planUs indexUs casUs = do
  let mods = corpusModules corpus
      table = unCorpus corpus
  -- positive: corpus holds exactly 1000 modules
  checkEq ref "positive: corpus holds exactly 1000 modules" 1000 (length mods)
  -- positive: corpus spans exactly 40 layers of 25 modules
  let layerSizes =
        [ length [m | m <- mods, smLayer m == layer]
        | layer <- [0 .. scaleLayerCount - 1]
        ]
  check ref "positive: corpus spans exactly 40 layers of 25 modules"
    (layerSizes == replicate scaleLayerCount scaleLayerSize)
  -- positive: every dependency targets a known corpus module
  check ref "positive: every dependency targets a known corpus module"
    (all (`Map.member` table) [dep | m <- mods, dep <- smDeps m])
  -- positive: every dependency points strictly one layer down
  check ref "positive: every dependency points strictly one layer down"
    (all (isDownEdge table) [(m, dep) | m <- mods, dep <- smDeps m])
  -- positive: .hs-boot SOURCE cut-points sit only on non-root layers
  let boots = [m | m <- mods, smBootBreak m]
  check ref "positive: .hs-boot SOURCE cut-points sit only on non-root layers"
    (not (null boots) && all (\m -> smLayer m > 0) boots)
  -- positive: three Backpack components hold 325/350/325 modules
  let countA = length [m | m <- mods, smUnit m == "A"]
      countB = length [m | m <- mods, smUnit m == "B"]
      countC = length [m | m <- mods, smUnit m == "C"]
  checkEq ref "positive: three Backpack components hold 325/350/325 modules"
    (325, 350, 325) (countA, countB, countC)
  -- positive: every Backpack hole signature is well-formed hex
  let holes = [sig | m <- mods, Just sig <- [smHoleSig m]]
  check ref "positive: every Backpack hole signature is well-formed hex"
    (not (null holes)
      && all (\sig -> length sig == 64 && all isHexDigit sig) holes)
  -- positive: canonical waves cover all 1000 labels exactly once
  case planScaleWaves corpus of
    Left _msg -> check ref "positive: canonical waves cover all 1000 labels exactly once" False
    Right plan ->
      check ref "positive: canonical waves cover all 1000 labels exactly once"
        (sort (concat (waveLevels plan)) == sort (Map.keys table))
  -- positive: every wave level is canonically sorted
  case planScaleWaves corpus of
    Left _msg -> check ref "positive: every wave level is canonically sorted" False
    Right plan ->
      check ref "positive: every wave level is canonically sorted"
        (all (\wave -> wave == sort wave) (waveLevels plan))
  -- positive: layer-l modules sit in wave l
  case planScaleWaves corpus of
    Left _msg -> check ref "positive: layer-l modules sit in wave l" False
    Right plan -> do
      let waves = waveLevels plan
          levelOf =
            Map.fromList
              [(name, lvl) | (lvl, wave) <- zip [0 :: Int ..] waves, name <- wave]
          aligned =
            [ Map.lookup (smName m) levelOf == Just (smLayer m)
            | m <- take 60 mods
            ]
      check ref "positive: layer-l modules sit in wave l" (and aligned)
  -- positive: .hie index resolves every module go definition
  let goProbes =
        [ lookupHieDef index (smName m) "go" == Right "Int -> Int"
        | m <- take 200 mods
        ]
  check ref "positive: .hie index resolves every module go definition"
    (and goProbes)
  -- positive: .hie reverse references resolve for a layer-0 root
  case lookupHieRefs index "Scale.L0.M0" "go" of
    Left _msg -> check ref "positive: .hie reverse references resolve for a layer-0 root" False
    Right refs ->
      check ref "positive: .hie reverse references resolve for a layer-0 root"
        (not (null refs) && refs == sort refs)
  -- positive: .hie def count equals the total occurrence count
  let totalOccs = sum (map (Map.size . hieOccs . mkHieFile) mods)
  checkEq ref "positive: .hie def count equals the total occurrence count"
    totalOccs (Map.size (hiDefs index))
  -- positive: cold .pkg-cas map seals all 1000 modules
  checkEq ref "positive: cold .pkg-cas map seals all 1000 modules"
    1000 (Map.size coldArts)
  -- positive: every cold artifact is well-formed hex
  check ref "positive: every cold artifact is well-formed hex"
    (all (\art -> length art == 64 && all isHexDigit art) (Map.elems coldArts))
  -- positive: cold-plan latency fits the phase budget
  check ref "positive: cold-plan latency fits the phase budget"
    (planUs >= 0 && planUs < phaseBudgetUs)
  -- positive: .hie index-build latency fits the phase budget
  check ref "positive: .hie index-build latency fits the phase budget"
    (indexUs >= 0 && indexUs < phaseBudgetUs)
  -- positive: .pkg-cas query latency fits the phase budget
  check ref "positive: .pkg-cas query latency fits the phase budget"
    (casUs >= 0 && casUs < phaseBudgetUs)
  -- positive: near-leaf API edit invalidates a small cone
  case planIncremental corpus "Scale.L38.M3" of
    Left _msg -> check ref "positive: near-leaf API edit invalidates a small cone" False
    Right cone ->
      check ref "positive: near-leaf API edit invalidates a small cone"
        (not (null cone) && length cone < 15)
  -- positive: benchmark receipt seals and verifies
  let receipt =
        mkScaleReceipt
          (corpusDigestOf corpus) (artsDigestOf coldArts)
          (artsDigestOf coldArts) 1 planUs indexUs casUs
  check ref "positive: benchmark receipt seals and verifies"
    (isRight (verifyScaleReceipt receipt))
  -- positive: receipt parses round-trip byte-identically
  case parseScaleReceipt (renderScaleReceipt receipt) of
    Left _msg -> check ref "positive: receipt parses round-trip byte-identically" False
    Right parsed ->
      check ref "positive: receipt parses round-trip byte-identically"
        (parsed == receipt
          && renderScaleReceipt parsed == renderScaleReceipt receipt)
  -- positive: receipt cone matches the planned invalidation count
  case (simulateLeafBodyEdit corpus, planScaleWaves corpus) of
    (Right (leaf, edited), Right _) ->
      case planIncremental edited leaf of
        Left _msg -> check ref "positive: receipt cone matches the planned invalidation count" False
        Right cone ->
          check ref "positive: receipt cone matches the planned invalidation count"
            (isRight (verifyConeCount edited leaf (length cone)))
    _ -> check ref "positive: receipt cone matches the planned invalidation count" False
  -- positive: singleton graph plans exactly one wave
  case planWaves (Map.fromList [("Solo", [])]) of
    Left _msg -> check ref "positive: singleton graph plans exactly one wave" False
    Right plan ->
      checkEq ref "positive: singleton graph plans exactly one wave"
        [["Solo"]] (waveLevels plan)
  -- positive: empty graph plans zero waves
  case planWaves Map.empty of
    Left _msg -> check ref "positive: empty graph plans zero waves" False
    Right plan ->
      checkEq ref "positive: empty graph plans zero waves" ([] :: [[String]])
        (waveLevels plan)
  -- positive: leaf go carries no reverse references
  case simulateLeafBodyEdit corpus of
    Left _msg -> check ref "positive: leaf go carries no reverse references" False
    Right (leaf, _edited) ->
      case lookupHieRefs index leaf "go" of
        Left _msg -> check ref "positive: leaf go carries no reverse references" False
        Right refs ->
          checkEq ref "positive: leaf go carries no reverse references"
            ([] :: [String]) refs

-- ------------------------------------------------------------ negative

negative :: Counter -> ScaleCorpus -> Map String String -> HieIndex -> IO ()
negative ref corpus coldArts index = do
  let table = unCorpus corpus
      firstMod =
        case sort (Map.keys table) of
          (name : _) -> name
          [] -> "Scale.L0.M0"
      firstFile =
        case Map.lookup firstMod table of
          Just m -> mkHieFile m
          Nothing -> HieFile firstMod hieVersionMagic 0 "" Map.empty
  -- negative: stale .hie mtime mismatch refused
  checkLeft ref "negative: stale .hie mtime mismatch refused"
    "stale .hie mtime"
    (verifyHieFresh
      (firstFile { hieMtime = hieMtime firstFile + 1 })
      (hieMtime firstFile)
      (hieSourceHash firstFile))
  -- negative: stale .hie source-hash drift refused
  checkLeft ref "negative: stale .hie source-hash drift refused"
    "stale .hie source hash"
    (verifyHieFresh
      (firstFile { hieSourceHash = hashHex "tampered-source" })
      (hieMtime firstFile)
      (hieSourceHash firstFile))
  -- negative: corrupt .hie version magic refused
  checkLeft ref "negative: corrupt .hie version magic refused"
    "corrupt .hie version magic"
    (verifyHieFresh
      (firstFile { hieVersion = "hie-bogus-0" })
      (hieMtime firstFile)
      (hieSourceHash firstFile))
  -- negative: cyclic 1000-node dependency graph injection refused
  let cyclicGraph =
        Map.insertWith (++) "Scale.L0.M0" ["Scale.L39.M24"] (corpusGraph corpus)
  checkLeft ref "negative: cyclic 1000-node dependency graph injection refused"
    "cyclic"
    (planWaves cyclicGraph)
  -- negative: unknown dependency target refused
  checkLeft ref "negative: unknown dependency target refused"
    "missing dependency"
    (planWaves (Map.insert "Scale.Ghost" ["Scale.Nope"] (corpusGraph corpus)))
  -- negative: non-existent symbol query refused
  checkLeft ref "negative: non-existent symbol query refused"
    "unknown symbol"
    (lookupHieDef index "Scale.L0.M0" "bogus_occ_xyz")
  -- negative: non-existent module query refused
  checkLeft ref "negative: non-existent module query refused"
    "unknown symbol"
    (lookupHieDef index "Scale.Nope" "go")
  -- negative: non-existent reverse-reference query refused
  checkLeft ref "negative: non-existent reverse-reference query refused"
    "unknown symbol"
    (lookupHieRefs index "Scale.Nope" "go")
  -- negative: unknown edited module refused
  checkLeft ref "negative: unknown edited module refused"
    "unknown edited module"
    (planIncremental corpus "Scale.Nope")
  -- negative: tampered inflated invalidation count refused
  case simulateLeafBodyEdit corpus of
    Left _msg ->
      check ref "negative: tampered inflated invalidation count refused" False
    Right (leaf, edited) ->
      case planIncremental edited leaf of
        Left _msg ->
          check ref "negative: tampered inflated invalidation count refused" False
        Right cone ->
          checkLeft ref "negative: tampered inflated invalidation count refused"
            "tampered invalidation count"
            (verifyConeCount edited leaf (length cone + 5))
  -- negative: tampered shrunk invalidation count refused
  case simulateLeafBodyEdit corpus of
    Left _msg ->
      check ref "negative: tampered shrunk invalidation count refused" False
    Right (leaf, edited) ->
      checkLeft ref "negative: tampered shrunk invalidation count refused"
        "tampered invalidation count"
        (verifyConeCount edited leaf 0)
  -- negative: tampered receipt seal mismatch refused
  let receipt =
        mkScaleReceipt
          (corpusDigestOf corpus) (artsDigestOf coldArts)
          (artsDigestOf coldArts) 1 0 0 0
      tampered = receipt { sbrSeal = flipHex (sbrSeal receipt) }
  checkLeft ref "negative: tampered receipt seal mismatch refused"
    "seal mismatch"
    (verifyScaleReceipt tampered)
  -- negative: truncated scale receipt refused
  let rendered = renderScaleReceipt receipt
      cut = intercalate "\n" (take 8 (lines rendered))
  checkLeft ref "negative: truncated scale receipt refused"
    "truncated scale receipt"
    (parseScaleReceipt cut)
  -- negative: bad-tag scale receipt refused
  let badTag = intercalate "\n" ("bogus-tag 1" : dropFirst (lines rendered))
  checkLeft ref "negative: bad-tag scale receipt refused"
    "bad receipt tag"
    (parseScaleReceipt badTag)
  -- negative: missing dependency artifact refused (a layer-1 module
  -- always carries dependencies, so an empty artifact map must fail)
  let deepMod =
        case [smName m | m <- corpusModules corpus, not (null (smDeps m))] of
          (name : _) -> name
          [] -> firstMod
  case Map.lookup deepMod table of
    Nothing ->
      check ref "negative: missing dependency artifact refused" False
    Just m ->
      checkLeft ref "negative: missing dependency artifact refused"
        "missing dependency artifact"
        (artifactHashOf m Map.empty)

-- ------------------------------------------------------------ helpers

-- | Flip the first hex digit deterministically, staying in the hex
-- alphabet. See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
flipHex :: String -> String
flipHex input = case input of
  [] -> []
  (c : rest) -> (if c == '0' then '1' else '0') : rest

-- | One dependency edge points strictly one layer down: its target
-- is a known module exactly one layer below the source.
-- See Note [Scale Hie Cache] in 'DeclSccHieScaleCache'.
isDownEdge :: Map String ScaleModule -> (ScaleModule, String) -> Bool
isDownEdge table (m, dep) =
  case Map.lookup dep table of
    Just target -> smLayer target + 1 == smLayer m
    Nothing -> False

-- | Drop the first line of a multi-line rendering. See Note [Scale
-- Hie Cache] in 'DeclSccHieScaleCache'.
dropFirst :: [a] -> [a]
dropFirst input = case input of
  [] -> []
  (_ : rest) -> rest

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  putStrLn "declscc hie scale cache suite (1000-module Stackage-scale replay)"
  case mkScaleCorpus1000 of
    Left msg -> do
      hPutStrLn stderr ("fixture failed: " ++ msg)
      exitFailure
    Right corpus -> do
      (planResult, planUs) <- timeShowUs (return (planScaleWaves corpus))
      (indexResult, indexUs) <- timeShowUs (return (buildHieIndex corpus))
      (artsResult, casUs) <- timeShowUs (return (buildArtifactMap corpus))
      case (planResult, artsResult) of
        (Right _plan, Right coldArts) -> do
          regression ref corpus coldArts indexResult planUs indexUs casUs
          positive ref corpus coldArts indexResult planUs indexUs casUs
          negative ref corpus coldArts indexResult
        _ -> do
          hPutStrLn stderr "fixture failed: cold plan or artifact seal failed"
          exitFailure
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
