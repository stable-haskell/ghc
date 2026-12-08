{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance acceptance for the DeclSCC content-addressed CAS
-- dependency graph, delta interface, work-stealing driver and PkgCas
-- bundle slice: every graph/symbol/cutoff scan is O(N log N) with
-- deterministic SCC/CAS hashes and cutoff results, zero new flags.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a body-only edit of a depended-upon declaration used
--   to recompile its whole dependent cone under coarse content-keyed
--   invalidation; the granular cutoff recompiles exactly the edited
--   SCC (strict-subset differential against the independent
--   forward-cone oracle). Permuted bundle entry order and permuted
--   wave schedules seal byte-identical bytes and digests.
-- * positive (+): SCC condensation, Kahn layering, wave planning,
--   cutoff seeding, bundle round-trips, parallel cache barriers, the
--   207-node boot corpus cut-over, and the 1000-module scale corpus
--   all agree with their sequential/oracle ground truths, with TIMING
--   legs bounding the O(N log N) scaling ratios.
-- * negative (-): cyclic graphs, missing dependencies, truncated and
--   tampered bundles, duplicate cache labels, corrupt digests, and
--   uncovered cutoff snapshots all fail closed loudly.
-- * resolver (+): 'UnitSymbolResolver' and 'SurfaceSyntax' traversals,
--   the 'oracleForwardCone' queue, the driver JSON codec, the
--   boot-member probe, and constructor-spine lowering agree with
--   naive quadratic references (or pinned exact values), with TIMING
--   legs bounding the resolver, free-variable, and cone scaling.
-- * resolver (-): duplicate modules\/methods\/signatures, overlapping
--   and unknown-class instances, dangling signatures, truncated JSON
--   envelopes, and orphan boot files fail closed loudly.
--
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
--
-- Run with the pinned GHC 9.14, e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > "$PINNED_GHC" --make -O1 -Wall -Werror -Wincomplete-patterns \
-- >   -threaded -rtsopts -hide-all-packages \
-- >   -package base -package bytestring -package containers \
-- >   -package directory -package filepath \
-- >   -inative-hs/declscc -i<support>/native-hs/mstg -i<support>/native-hs/jstg \
-- >   -main-is Main native-hs/declscc/PerfNativeDeclSccB3Check.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-b3-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/perf-native-declscc-b3-check"
-- > "$BUILD_ROOT/native-cli/bin/perf-native-declscc-b3-check" +RTS -N2 -M2G -RTS
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified AbiReusePlanner as Planner
import DeclSccGraph
import DeclSccWaveScheduler
import DeclSccGranularCutoff
  ( DeclAbiRecord (..)
  , GranularAction (..)
  , GranularPlan (..)
  , planGranularCutoff
  , granularRecompileSet
  , granularReuseSet
  , verifyGranularRecord
  , checkSha256Hex
  , exportRemovedSeeds
  )
import DeclSccIfaceDelta
  ( IfaceDeltaDesc (..)
  , IfaceDeltaEdit (..)
  , IfaceDeltaClass (..)
  , forwardConeDelta
  , verifyIfaceDeltaDesc
  , applyIfaceDeltaEdit
  , classifyIfaceDelta
  , planIfaceCutoff
  , witnessAbiInvariant
  , ifaceDeltaDescs207
  , ifaceDeltaExports207
  , ifaceDeltaBootSeals207
  , checkHex
  )
import DeclSccBootWaveBridge
import DeclSccBoot207Oracle (oracleBootSealOf, oracleForwardCone)
import DeclSccDriverApi
  ( BuildReceipt (..)
  , IncrementalPlan (..)
  , parsePlanJson
  , parseReceiptJson
  , renderPlanJson
  , renderReceiptJson
  )
import DeclSccHieScaleCache
import DeclSccCachePar
import DeclSccMultimodJn (checkBoots)
import DeclSccToMstg (DeclUnit (..), compileDeclUnit)
import PkgCasBundle
import SurfaceSyntax
import UnitSymbolResolver

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f, r) -> if ok then (p + 1, f, r) else (p, f + 1, r))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

refuse :: Counter -> String -> Either String a -> IO ()
refuse ref name result = do
  modifyIORef' ref (\(p, f, r) -> case result of
    Left _ -> (p + 1, f, r + 1)
    Right _ -> (p, f + 1, r))
  case result of
    Left _ -> putStrLn ("ok - " ++ name)
    Right _ -> hPutStrLn stderr ("FAIL - " ++ name ++ " (suspect input accepted)")

-- | Fully evaluate an 'Int' checksum while wall-timing the action.
-- 'Int' is evaluated to WHNF, which is its full value.
timed :: String -> IO Int -> IO Double
timed name act = do
  t0 <- getCurrentTime
  v <- act
  t1 <- getCurrentTime
  let dt = realToFrac (diffUTCTime t1 t0) :: Double
  putStrLn ("TIMING " ++ name ++ " seconds=" ++ show dt ++ " checksum=" ++ show v)
  return dt

deepSize :: Show a => a -> Int
deepSize = sum . map fromEnum . show

-- ------------------------------------------------------------ synthetic graphs

qnode :: Int -> (String, String)
qnode i = ("C", "u" ++ pad i)
  where
    pad n =
      let s = show n
      in replicate (5 - length s) '0' ++ s

-- | Linear chain: @u1@ depends on @u2@, ..., @u(n-1)@ on @un@.
chainQ :: Int -> Map (String, String) [(String, String)]
chainQ n = Map.fromList
  [(qnode i, if i == n then [] else [qnode (i + 1)]) | i <- [1 .. n]]

-- | Layered DAG: @L@ layers of @W@ nodes; node @(l,i)@ depends on two
-- nodes of layer @l-1@. Leaves (layer 0) have no dependencies.
layerQ :: Int -> Int -> Map (String, String) [(String, String)]
layerQ layers width = Map.fromList
  [((show l, "w" ++ show i), deps l i) | l <- [0 .. layers - 1], i <- [0 .. width - 1]]
  where
    deps 0 _ = []
    deps l i = [(show (l - 1), "w" ++ show i), (show (l - 1), "w" ++ show ((i + 1) `mod` width))]

-- | Two-node cycle plus an isolated singleton.
cycleQ :: Map (String, String) [(String, String)]
cycleQ = Map.fromList
  [(("C", "a"), [(("C", "b"))]), (("C", "b"), [(("C", "a"))]), (("C", "s"), [])]

labelGraphOf :: Map (String, String) [(String, String)] -> Map String [String]
labelGraphOf = sccCallGraph

hexTag :: Int -> String
hexTag k = take 64 (cycle ("0123456789abcdef" ++ show (abs k)))

bumpHex :: String -> String
bumpHex [] = []
bumpHex (c : rest) = (if c == 'a' then 'b' else 'a') : rest

coarseCone :: Map String [String] -> Set String -> Set String
coarseCone graph seeds =
  Planner.transitiveCone
    (Planner.reverseDependents (Planner.DependencyGraph graph))
    seeds

-- ------------------------------------------------------------ graph legs

graphLegs :: Counter -> IO ()
graphLegs ref = do
  let g6 = chainQ 6
  check ref "sccs chain6 count" (length (sccsOf g6) == 6)
  check ref "sccs chain6 singletons"
    (all (\s -> length s == 1) (sccsOf g6))
  check ref "layers chain6 depth" (length (sccLayers g6) == 6)
  check ref "condensation chain6 depth" (condensationDepth g6 == 6)
  let wide = Map.fromList [(qnode i, []) | i <- [1 .. 5]]
  check ref "layers wide depth" (length (sccLayers wide) == 1)
  check ref "condensation wide depth" (condensationDepth wide == 1)
  check ref "sccs cycle count" (length (sccsOf cycleQ) == 2)
  check ref "sccs cycle members"
    (sort (map length (sccsOf cycleQ)) == [1, 2])
  -- The 2-cycle collapses into one SCC with no external dependencies,
  -- so it shares layer 0 with the isolated singleton.
  check ref "layers cycle depth" (length (sccLayers cycleQ) == 1)
  check ref "layers cycle covers"
    (sort (concat (concat (sccLayers cycleQ))) == sort (Map.keys cycleQ))
  check ref "label order invariant"
    (declSccLabelOf [(("M", "b")), (("M", "a"))] == declSccLabelOf [(("M", "a")), (("M", "b"))])
  check ref "ordNub first occurrence"
    (ordNub [3 :: Int, 1, 2, 1, 3, 2] == [3, 1, 2])
  check ref "ordNub empty" (ordNub ([] :: [Int]) == [])
  let ix = occIndexOf (Map.fromList [(("M", "f"), 1 :: Int), (("N", "f"), 2), (("M", "g"), 3)])
  check ref "occIndex unique hit" (Map.findWithDefault [] "g" ix == [(("M", "g"))])
  check ref "occIndex ambiguous miss"
    (length (Map.findWithDefault [] "f" ix) == 2)
  check ref "occIndex unknown miss" (Map.findWithDefault [] "z" ix == [])
  let cg = labelGraphOf g6
  check ref "callgraph chain count" (Map.size cg == 6)
  check ref "callgraph chain edges"
    (Map.lookup "u00001" cg == Just ["u00002"]
     && Map.lookup "u00006" cg == Just [])
  check ref "callgraph no self edges"
    (all (\(u, ds) -> u `notElem` ds) (Map.toList cg))
  check ref "callgraph shuffled deps stable"
    (sccCallGraph (Map.map reverse g6) == cg)
  let cyc = labelGraphOf cycleQ
  check ref "callgraph cycle self dropped"
    (all (\(u, ds) -> u `notElem` ds) (Map.toList cyc))
  check ref "members cover all"
    (sort (concat (Map.elems (sccMembersByKey g6))) == sort (Map.keys g6))

-- ------------------------------------------------------------ wave legs

waveLegs :: Counter -> IO ()
waveLegs ref = do
  let g6 = chainQ 6
      lg = labelGraphOf g6
  case planWaves lg of
    Left err -> check ref ("waves chain plans: " ++ err) False
    Right plan -> do
      check ref "waves chain count" (waveCount plan == 6)
      case waveLevels plan of
        (first : _) ->
          check ref "waves chain leaves first" (first == ["u00006"])
        [] -> check ref "waves chain leaves first" False
      check ref "waves verify accepts" (verifyWaveSchedule plan lg == Right ())
      check ref "waves regroup refused"
        (isLeft (verifyWaveSchedule (WavePlan [concat (waveLevels plan)]) lg))
      let abi = Map.fromList [(u, hexTag i) | (i, u) <- zip [0 :: Int ..] (Map.keys lg)]
      case waveDigestOf plan abi of
        Left err -> check ref ("waves digest: " ++ err) False
        Right d1 -> do
          check ref "waves digest hex" (length d1 == 64)
          case waveDigestOf (WavePlan (map sort (waveLevels plan))) abi of
            Left err -> check ref ("waves redigest: " ++ err) False
            Right d2 -> check ref "waves digest stable" (d1 == d2)
          let permuted = map reverse (waveLevels plan)
          check ref "waves permuted schedule verifies"
            (verifyDeterministicDigest plan abi permuted == Right ())
          refuse ref "waves regrouped digest refused"
            (verifyDeterministicDigest plan abi [concat (waveLevels plan)])
          refuse ref "waves missing hash refused"
            (waveDigestOf plan (Map.delete "u00001" abi))
          refuse ref "waves corrupt hash refused"
            (waveDigestOf plan (Map.insert "u00001" "ZZZ" abi))
  let wide = Map.fromList [("w" ++ show i, []) | i <- [1 :: Int .. 8]]
  case planWaves wide of
    Left err -> check ref ("waves wide plans: " ++ err) False
    Right plan -> check ref "waves wide single" (waveCount plan == 1)
  refuse ref "waves cycle refused"
    (planWaves (Map.fromList [("a", ["b"]), ("b", ["a"])]))
  refuse ref "waves self loop refused"
    (planWaves (Map.fromList [("a", ["a"])]))
  refuse ref "waves missing dep refused"
    (planWaves (Map.fromList [("a", ["ghost"])]))
  check ref "waves empty plans" (planWaves Map.empty == Right (WavePlan []))
  where
    isLeft (Left _) = True
    isLeft _ = False

-- ------------------------------------------------------------ cutoff legs

cutoffLegs :: Counter -> IO ()
cutoffLegs ref = do
  let g5 = chainQ 5
      qs5 = Map.keys g5
      labels = map declSccLabelOf (sccsOf g5)
      old = Map.fromList
        [(q, DeclAbiRecord (snd q) (hexTag i) (hexTag (100000 + i)))
        | (i, q) <- zip [0 :: Int ..] qs5]
  check ref "cutoff no-change recompiles none"
    (planGranularCutoff g5 old old == GranularPlan
      (Map.fromList [(u, ReuseCutoff) | u <- labels]))
  -- Body-only edit of a depended-upon node: exactly the edited SCC.
  let editedBody = Map.adjust
        (\r -> r { darBody = bumpHex (darBody r) }) (qnode 3) old
      planBody = planGranularCutoff g5 old editedBody
      recompBody = granularRecompileSet planBody
  check ref "cutoff body recompiles one" (recompBody == Set.singleton "u00003")
  check ref "cutoff body reuses rest"
    (Set.size (granularReuseSet planBody) == length labels - 1)
  let oracleBody = forwardConeDelta (labelGraphOf g5) (Set.singleton "u00003")
  check ref "cutoff oracle cone wider" (Set.size oracleBody == 3)
  check ref "cutoff strict subset" (recompBody `Set.isProperSubsetOf` oracleBody)
  check ref "cutoff oracle agrees planner"
    (oracleBody == coarseCone (labelGraphOf g5) (Set.singleton "u00003"))
  -- Interface edit: exactly the minimal transitive cone.
  let editedIface = Map.adjust
        (\r -> r { darIface = bumpHex (darIface r) }) (qnode 3) old
      seeds = Set.singleton "u00003"
      oracleIface = forwardConeDelta (labelGraphOf g5) seeds
      planIface = planGranularCutoff g5 old editedIface
  check ref "cutoff iface cone exact"
    (granularRecompileSet planIface == oracleIface)
  -- Added and removed declarations escalate to interface.
  let addedLabel = "u00006"
      addedQ = qnode 6
      g6 = chainQ 6
      qs6 = Map.keys g6
      mkRec (i, q) = (q, DeclAbiRecord (snd q) (hexTag i) (hexTag (100000 + i)))
      old6 = Map.fromList [mkRec pair | pair <- zip [0 :: Int ..] qs6, snd pair /= addedQ]
      new6 = Map.fromList (map mkRec (zip [0 :: Int ..] qs6))
      planAdded = planGranularCutoff g6 old6 new6
  check ref "cutoff added recompiles"
    (addedLabel `Set.member` granularRecompileSet planAdded)
  let planRemoved = planGranularCutoff g6 new6 old6
  check ref "cutoff removed recompiles"
    (addedLabel `Set.member` granularRecompileSet planRemoved)
  let missingOld = Map.delete (qnode 1) old
      planMissing = planGranularCutoff g5 missingOld old
  check ref "cutoff missing old escalates"
    ("u00001" `Set.member` granularRecompileSet planMissing)
  check ref "granular record good"
    (verifyGranularRecord (DeclAbiRecord "f" (hexTag 1) (hexTag 2)) == Right ())
  refuse ref "granular record empty occ refused"
    (verifyGranularRecord (DeclAbiRecord "" (hexTag 1) (hexTag 2)))
  refuse ref "granular record bad hex refused"
    (verifyGranularRecord (DeclAbiRecord "f" "ZZZ" (hexTag 2)))
  check ref "sha hex good" (checkSha256Hex (hexTag 9) == Right ())
  refuse ref "sha hex short refused" (checkSha256Hex "abc")

-- ------------------------------------------------------------ resolution legs

tinyUnit :: [Module]
tinyUnit =
  [ Module "M" Nothing []
    [ DSig "f" (TFun (TCon "Int") (TCon "Int"))
    , DVal "f" [([PVar "x"], EVar Nothing "x")]
    , DVal "g" [([], EApp (EVar Nothing "f") (ELit (LInt 1)))]
    , DVal "h" [([], EVar Nothing "g")]
    , DSplice "g"
    ]
  ]

resolveLegs :: Counter -> IO ()
resolveLegs ref = do
  case resolveUnit tinyUnit of
    Left errs -> check ref ("resolve tiny unit: " ++ show errs) False
    Right ru -> do
      let full = valueGraphFull ru
      check ref "full g refs f"
        (Map.lookup ("M", "g") full == Just [(("M", "f"))])
      check ref "full h refs g"
        (Map.lookup ("M", "h") full == Just [(("M", "g"))])
      let cut = valueGraphCut ru
      check ref "cut signed f dropped"
        (Map.lookup ("M", "g") cut == Just [])
      check ref "cut unsigned kept"
        (Map.lookup ("M", "h") cut == Just [(("M", "g"))])
      check ref "full depth three" (condensationDepth full == 3)
      check ref "cut depth two" (condensationDepth cut == 2)
      check ref "typecheck depth two" (typecheckDepth ru == 2)
      check ref "splice cone covers"
        (spliceCone ru ("M", "g") == Set.fromList [(("M", "g")), (("M", "f"))])
      check ref "splicer cone covers"
        (spliceCone ru ("M", "$splice$g")
          == Set.fromList [(("M", "$splice$g")), (("M", "g")), (("M", "f"))])
      case typeSccGraph ru of
        Left err -> check ref ("type graph: " ++ err) False
        Right tg -> check ref "type graph empty" (Map.null tg)
      case verifyBoot ru "M" [] of
        Left _ -> check ref "boot empty verifies" False
        Right () -> check ref "boot empty verifies" True
      case verifyBoot ru "M" [BSig "ghost" (TCon "Int")] of
        Left _ -> check ref "boot ghost refused" True
        Right () -> check ref "boot ghost refused" False
  let membersByKey = Map.fromList
        [("k1", [(("M", "a"))]), (("k2", [(("M", "b"))]))]
      oldMods = [Module "M" (Just [XVar "a", XVar "b"]) [] []]
      newMods = [Module "M" (Just [XVar "a"]) [] []]
  check ref "export seed removed"
    (exportRemovedSeeds oldMods newMods membersByKey == Set.singleton "k2")
  check ref "export seed none"
    (Set.null (exportRemovedSeeds oldMods oldMods membersByKey))

-- ------------------------------------------------------------ boot-207 legs

bootLegs :: Counter -> IO ()
bootLegs ref = do
  case planBootWaves of
    Left err -> check ref ("boot207 plans: " ++ err) False
    Right plan -> do
      check ref "boot207 node count" (Map.size bootGraph207 == 207)
      check ref "boot207 waves non-empty" (waveCount plan > 0)
      case renderBootBlob plan bootAbiHashes207 of
        Left err -> check ref ("boot207 seq blob: " ++ err) False
        Right seqBlob -> do
          check ref "boot207 blob non-empty" (not (null seqBlob))
          case lowerWaveParallel plan bootAbiHashes207 (waveLevels plan) of
            Left err -> check ref ("boot207 par blob: " ++ err) False
            Right parBlob ->
              check ref "boot207 par agrees seq" (parBlob == seqBlob)
          refuse ref "boot207 inverted refused"
            (lowerWaveParallel plan bootAbiHashes207 (reverse (waveLevels plan)))
          refuse ref "boot207 regrouped refused"
            (lowerWaveParallel plan bootAbiHashes207 [concat (waveLevels plan)])
  let graph = bootGraph207
  case applyBootEdit BootBodyEdit "Pkg00.d00" bootAbiRecords207 of
    Left err -> check ref ("boot207 body edit: " ++ err) False
    Right newRecs -> case planBootInvalidation graph bootAbiRecords207 newRecs of
      Left err -> check ref ("boot207 body cone: " ++ err) False
      Right cone -> check ref "boot207 body recompiles one" (Set.size cone == 1)
  case applyBootEdit BootInterfaceEdit "Pkg00.d00" bootAbiRecords207 of
    Left err -> check ref ("boot207 iface edit: " ++ err) False
    Right newRecs -> case planBootInvalidation graph bootAbiRecords207 newRecs of
      Left err -> check ref ("boot207 iface cone: " ++ err) False
      Right cone -> do
        check ref "boot207 iface cone covers edit"
          (Set.member "Pkg00.d00" cone)
        check ref "boot207 iface cone wider" (Set.size cone > 1)
  refuse ref "boot207 unknown edit refused"
    (applyBootEdit BootBodyEdit "Ghost.ghost" bootAbiRecords207)

-- ------------------------------------------------------------ bundle legs

bundleEntries :: Int -> [BundleEntry]
bundleEntries n =
  [ BundleEntry ("scc:u" ++ show i) (hexTag i) (BSC.pack ("payload-" ++ show i))
  | i <- [1 .. n]
  ]

bundleLegs :: Counter -> IO ()
bundleLegs ref = do
  let entries = bundleEntries 500
  check ref "bundle sorted order"
    (map beLabel (sortBundleEntries (reverse entries))
      == map beLabel (sortBundleEntries entries))
  let blob = renderBundle entries
      shuffled = renderBundle (reverse entries)
  check ref "bundle permutation stable" (blob == shuffled)
  check ref "bundle digest stable" (bundleDigestOf blob == bundleDigestOf shuffled)
  case verifyBundle blob of
    Left err -> check ref ("bundle roundtrip: " ++ err) False
    Right back ->
      check ref "bundle roundtrip count" (length back == 500)
  refuse ref "bundle empty label refused" (mkBundleEntry "" (hexTag 1) B.empty)
  refuse ref "bundle path label refused"
    (mkBundleEntry "../evil" (hexTag 1) B.empty)
  refuse ref "bundle slash label refused"
    (mkBundleEntry "a/b" (hexTag 1) B.empty)
  refuse ref "bundle bad key refused"
    (mkBundleEntry "scc:u1" "ZZZ" B.empty)
  refuse ref "bundle short key refused"
    (mkBundleEntry "scc:u1" "abc" B.empty)
  let two = renderBundle (take 2 entries)
  case verifyBundle two of
    Left err -> check ref ("bundle two roundtrip: " ++ err) False
    Right _ -> do
      let reversedFrames = B.concat
            [ renderEntryFrame e | e <- reverse (take 2 entries) ]
          badOrder = BSC.pack "pkgcas-bundle:v1\ncount:2\n" `B.append` reversedFrames
      refuse ref "bundle unsorted refused" (verifyBundle badOrder)
      let dupFrames = B.concat
            [ renderEntryFrame e | e <- take 1 entries ++ take 1 entries ]
          dupBlob = BSC.pack "pkgcas-bundle:v1\ncount:2\n" `B.append` dupFrames
      refuse ref "bundle duplicates refused" (verifyBundle dupBlob)
      refuse ref "bundle truncated refused"
        (verifyBundle (B.take (B.length two - 10) two))
      refuse ref "bundle trailing refused"
        (verifyBundle (two `B.append` BSC.pack "junk"))
      refuse ref "bundle count skew refused"
        (verifyBundle (BSC.pack "pkgcas-bundle:v1\ncount:99\n"))
  case manifestDigestOf [("b", hexTag 2), ("a", hexTag 1)] of
    Left err -> check ref ("bundle manifest: " ++ err) False
    Right d1 -> case manifestDigestOf [("a", hexTag 1), ("b", hexTag 2)] of
      Left err -> check ref ("bundle manifest sorted: " ++ err) False
      Right d2 -> check ref "bundle manifest order stable" (d1 == d2)

-- ------------------------------------------------------------ cache legs

cacheTasks :: Int -> [CacheTask]
cacheTasks n = [CacheTask ("scc:u" ++ show i) ("body-" ++ show i) | i <- [1 .. n]]

cacheLegs :: Counter -> IO ()
cacheLegs ref = do
  let tasks = cacheTasks 300
  case writeCacheSeq tasks of
    Left err -> check ref ("cache seq: " ++ err) False
    Right seqReceipt -> do
      check ref "cache seq count" (crCount seqReceipt == 300)
      par <- writeCachePar 4 tasks
      case par of
        Left err -> check ref ("cache par: " ++ err) False
        Right parReceipt -> do
          check ref "cache par digest agrees"
            (crDigest parReceipt == crDigest seqReceipt)
          check ref "cache par bytes agree"
            (crBytes parReceipt == crBytes seqReceipt)
          check ref "cache par lanes engaged" (crWorkersUsed parReceipt == 4)
          check ref "cache receipt verifies"
            (verifyCacheReceipt parReceipt tasks == Right ())
  one <- writeCachePar 1 (take 5 tasks)
  case one of
    Left err -> check ref ("cache par1: " ++ err) False
    Right r -> check ref "cache par1 single lane" (crWorkersUsed r == 1)
  refuse ref "cache duplicate refused"
    (writeCacheSeq (CacheTask "scc:dup" "x" : CacheTask "scc:dup" "y" : tasks))
  refuse ref "cache newline refused"
    (writeCacheSeq [CacheTask "scc:nl" "bad\npayload"])
  case writeCacheSeq [] of
    Left err -> check ref ("cache empty: " ++ err) False
    Right r -> check ref "cache empty count" (crCount r == 0)

-- ------------------------------------------------------------ scale legs

scaleLegs :: Counter -> IO ()
scaleLegs ref = do
  case mkScaleCorpus1000 of
    Left err -> check ref ("scale corpus: " ++ err) False
    Right corpus -> do
      check ref "scale module count"
        (length (corpusModules corpus) == scaleModuleCount)
      check ref "scale corpus size" (scaleModuleCount == 1000)
      case planScaleWaves corpus of
        Left err -> check ref ("scale waves: " ++ err) False
        Right plan ->
          check ref "scale waves layered" (waveCount plan == scaleLayerCount)
      case buildArtifactMap corpus of
        Left err -> check ref ("scale artifacts: " ++ err) False
        Right arts ->
          check ref "scale artifacts cover" (Map.size arts == scaleModuleCount)
      case simulateLeafBodyEdit corpus of
        Left err -> check ref ("scale body edit: " ++ err) False
        Right (edited, corpus2) -> do
          case planIncremental corpus2 edited of
            Left err -> check ref ("scale cone: " ++ err) False
            Right cone -> do
              check ref "scale body cone small" (length cone < 20)
              check ref "scale cone covers edit" (edited `elem` cone)
              check ref "scale cone count verifies"
                (verifyConeCount corpus2 edited (length cone) == Right ())
              refuse ref "scale cone tamper refused"
                (verifyConeCount corpus2 edited (length cone + 1))
          case (buildArtifactMap corpus, buildArtifactMap corpus2) of
            (Right before, Right after) -> do
              let outside = filter (`notElem` coneOf corpus2 edited) (Map.keys before)
                  drifted = [m | m <- outside
                               , Map.lookup m before /= Map.lookup m after]
              check ref "scale cutoff holds" (null drifted)
            _ -> check ref "scale cutoff holds" False
          case verifyCleanRebuildIdentical corpus corpus2 edited of
            Left err -> check ref ("scale clean rebuild: " ++ err) False
            Right () -> check ref "scale clean rebuild" True
      case simulateLeafApiEdit corpus of
        Left err -> check ref ("scale api edit: " ++ err) False
        Right (edited, corpus2) ->
          case planIncremental corpus2 edited of
            Left err -> check ref ("scale api cone: " ++ err) False
            Right cone -> do
              -- A top-layer leaf has no dependents: exactly its own
              -- seal moves.
              check ref "scale api cone covers edit" (cone == [edited])
              case (buildArtifactMap corpus, buildArtifactMap corpus2) of
                (Right before, Right after) ->
                  check ref "scale api own seal moves"
                    (Map.lookup edited before /= Map.lookup edited after)
                _ -> check ref "scale api own seal moves" False
      let receipt = mkScaleReceipt (hexTag 1) (hexTag 2) (hexTag 3) 7 10 20 30
          rendered = renderScaleReceipt receipt
      case parseScaleReceipt rendered of
        Left err -> check ref ("scale receipt parse: " ++ err) False
        Right back -> do
          check ref "scale receipt roundtrip" (back == receipt)
          check ref "scale receipt verifies" (verifyScaleReceipt back == Right ())
      refuse ref "scale receipt truncated refused"
        (parseScaleReceipt (take (length rendered - 8) rendered))
  where
    coneOf corpus edited = case planIncremental corpus edited of
      Left _ -> []
      Right cone -> cone

-- ------------------------------------------------------------ delta legs

deltaLegs :: Counter -> IO ()
deltaLegs ref = do
  let descs = ifaceDeltaDescs207
  check ref "delta corpus count" (Map.size descs == 207)
  check ref "delta exports cover"
    (Map.size ifaceDeltaExports207 == 207)
  case Map.toList descs of
    [] -> check ref "delta non-empty" False
    ((label, desc) : _) -> do
      check ref "delta desc verifies" (verifyIfaceDeltaDesc desc == Right ())
      check ref "delta dynhi hex" (checkHex (iddDynHi desc) == Right ())
      case applyIfaceDeltaEdit EditDocOnly label descs of
        Left err -> check ref ("delta doc edit: " ++ err) False
        Right edited -> do
          check ref "delta doc abi stable"
            (witnessAbiInvariant descs edited == Right ())
          case planIfaceCutoff bootGraph207 ifaceDeltaExports207 descs edited of
            Left err -> check ref ("delta doc cutoff: " ++ err) False
            Right (reuse, recompile) -> do
              check ref "delta doc recompiles none" (Set.null recompile)
              check ref "delta doc reuses all"
                (Set.size reuse == Map.size bootGraph207)
      case applyIfaceDeltaEdit EditBodyOnly label descs of
        Left err -> check ref ("delta body edit: " ++ err) False
        Right edited ->
          check ref "delta body escalates"
            (classifyIfaceDelta (Map.lookup label descs)
              (Map.lookup label edited) == DeltaBodyOnly)
      case applyIfaceDeltaEdit EditSignature label descs of
        Left err -> check ref ("delta sig edit: " ++ err) False
        Right edited ->
          check ref "delta sig escalates"
            (classifyIfaceDelta (Map.lookup label descs)
              (Map.lookup label edited) == DeltaInterface)
      refuse ref "delta arity range refused"
        (applyIfaceDeltaEdit (EditWorkerArity 99) label descs)
      refuse ref "delta unknown refused"
        (applyIfaceDeltaEdit EditDocOnly "Ghost.ghost" descs)
      let badDesc = desc { iddLabel = "", iddArity = 99 }
      refuse ref "delta bad desc refused" (verifyIfaceDeltaDesc badDesc)
      refuse ref "delta bad hex refused" (checkHex "not-hex")
  check ref "delta boot seals non-empty" (not (null ifaceDeltaBootSeals207))

-- ------------------------------------------------------------ resolver perf legs
--
-- B3 single-pass symbol resolution, traversal, cone, codec, boot, and
-- lowering legs: every optimized path agrees with a naive
-- quadratic reference (or a pinned exact value), errors keep
-- byte-identical strings and order, and scaling legs bound the
-- O(N log N) ratios. See Note [B3 DeclSCC Resolver Perf] in
-- 'UnitSymbolResolver'.

-- | Test-only naive deduplication mirroring the pre-B3 'nub'.
naiveNub :: Eq a => [a] -> [a]
naiveNub [] = []
naiveNub (x : xs) = x : naiveNub (filter (/= x) xs)

-- | Test-only naive free-variable traversal with '(++)' at every
-- node: the old 'exprFreeVars' shape.
naiveFreeVars :: Expr -> [(Maybe ModName, Name)]
naiveFreeVars e = case e of
  EVar q n -> [(q, n)]
  ELit _ -> []
  EApp f a -> naiveFreeVars f ++ naiveFreeVars a
  EInfix _ x y -> naiveFreeVars x ++ naiveFreeVars y
  ELam vs b -> filter ((`notElem` vs) . sndN) (naiveFreeVars b)
  ELet bs b ->
    let bound = map fst bs
        inBody = filter ((`notElem` bound) . sndN) (naiveFreeVars b)
    in concatMap (filter ((`notElem` bound) . sndN) . naiveFreeVars . snd) bs
      ++ inBody
  ECase s alts -> naiveFreeVars s ++ concatMap naiveAlt alts
  EIf c t f -> naiveFreeVars c ++ naiveFreeVars t ++ naiveFreeVars f
  ESplice n -> [(Nothing, n)]
  where
    sndN (_, n) = n
    naiveAlt (p, b) =
      filter ((`notElem` naivePatVars p) . sndN) (naiveFreeVars b)
    naivePatVars p = case p of
      PVar v -> [v]
      PWild -> []
      PLit _ -> []
      PBool _ -> []
      PCon _ ps -> concatMap naivePatVars ps
      PAs v p' -> v : naivePatVars p'
      PView _ p' -> naivePatVars p'

-- | Test-only naive type-variable traversal: the old 'tyFreeVars'.
naiveTyFreeVars :: Ty -> [Name]
naiveTyFreeVars t = case t of
  TVar v -> [v]
  TCon _ -> []
  TApp a b -> naiveTyFreeVars a ++ naiveTyFreeVars b
  TFun a b -> naiveTyFreeVars a ++ naiveTyFreeVars b
  TList a -> naiveTyFreeVars a
  TForall vs b -> filter (`notElem` vs) (naiveTyFreeVars b)

-- | Test-only naive cone with 'rest ++ next' queue appends.
naiveCone :: Map String [String] -> Set String -> Set String
naiveCone graph seeds = go seeds (Set.toList seeds)
  where
    dependents =
      Map.fromListWith (++) [(d, [u]) | (u, ds) <- Map.toList graph, d <- ds]
    go visited [] = visited
    go visited (m : rest) =
      let next = filter (`Set.notMember` visited)
            (Map.findWithDefault [] m dependents)
      in go (foldr Set.insert visited next) (rest ++ next)

refuseRes :: Counter -> String -> Either [ResError] a -> IO ()
refuseRes ref name result =
  refuse ref name (either (Left . show) Right result)

-- | Chain unit: @M{i}@ imports @M{i+1}@ and aliases its value.
chainUnit :: Int -> [Module]
chainUnit n =
  [ Module ("M" ++ show i) Nothing
    (if i == n then [] else [ImportDecl False False ("M" ++ show (i + 1)) Nothing False Nothing])
    [ DSig f (TCon "Int")
    , DVal f [([], body i)]
    ]
  | i <- [1 .. n]
  , let f = "f" ++ show i
        body k = if k == n then ELit (LInt 1)
                 else EVar Nothing ("f" ++ show (k + 1))
  ]

-- | Left-nested application spine over distinct variables.
-- Total: explicit strict recursion (no bare 'foldl').
deepSpine :: Int -> Expr
deepSpine n = buildSpine (EVar Nothing "x0")
  [EVar Nothing ("x" ++ show i) | i <- [1 .. n]]
  where
    buildSpine !f [] = f
    buildSpine !f (a : rest) = buildSpine (EApp f a) rest

-- | Left-nested type application spine over distinct constructors.
-- Total: explicit strict recursion (no bare 'foldl').
deepTyApp :: Int -> Ty
deepTyApp n = buildTySpine (TCon "F") (replicate n (TCon "G"))
  where
    buildTySpine !f [] = f
    buildTySpine !f (a : rest) = buildTySpine (TApp f a) rest

ctorFiles :: [(String, String)]
ctorFiles =
  [ ("C.hs", unlines
      [ "module C where"
      , "data Box = MkBox Int"
      , "data Box2 = MkBox2 Box Int"
      , "f :: Box"
      , "f = MkBox 1"
      , "g :: Box2"
      , "g = MkBox2 f 2"
      ])
  ]

resolverPerfLegs :: Counter -> IO ()
resolverPerfLegs ref = do
  -- Duplicate errors keep first-occurrence order (dupsByCount).
  let dupMods =
        [ Module m Nothing [] [DVal "f" [([], ELit (LInt 1))]]
        | m <- ["B", "A", "B", "A", "C"] ]
  case resolveUnit dupMods of
    Left errs -> check ref "resolver dup modules exact"
      (errs == [ResError "" "duplicate modules: [\"B\",\"A\"]"])
    Right _ -> check ref "resolver dup modules exact" False
  let dupMeths =
        [ Module "M1" Nothing []
          [DClass "C1" [] [("m", TCon "Int")]]
        , Module "M2" Nothing []
          [DClass "C2" [] [("m", TCon "Int")]]
        ]
  case resolveUnit dupMeths of
    Left errs -> check ref "resolver dup methods exact"
      (errs == [ResError "" "duplicate method names across classes: [\"m\"]"])
    Right _ -> check ref "resolver dup methods exact" False
  let dupSigs =
        [ Module "M" Nothing []
          [ DSig "f" (TCon "Int")
          , DSig "f" (TCon "Int")
          , DVal "f" [([], ELit (LInt 1))]
          ]
        ]
  case resolveUnit dupSigs of
    Left errs -> check ref "resolver dup sigs exact"
      (errs == [ResError "M" "duplicate signatures for [\"f\"]"])
    Right _ -> check ref "resolver dup sigs exact" False
  refuseRes ref "resolver dangling sig refused"
    (resolveUnit [Module "M" Nothing [] [DSig "f" (TCon "Int")]])
  let overlap =
        [ Module "M1" Nothing []
          [ DClass "C" [] [("m", TCon "Int")]
          , DData "T" [] [ConDecl "MkT" []]
          , DInst "C" (TCon "T") [("m", [([], ELit (LInt 1))])]
          ]
        , Module "M2" Nothing []
          [ DInst "C" (TCon "T") [("m", [([], ELit (LInt 2))])]
          ]
        ]
  case resolveUnit overlap of
    Left errs -> check ref "resolver overlap exact"
      (errs == [ResError "M2" "overlapping instances for `C T`: M1 and M2"])
    Right _ -> check ref "resolver overlap exact" False
  let unknownCls =
        [ Module "M1" Nothing []
          [ DData "T" [] [ConDecl "MkT" []]
          , DInst "Ghost" (TCon "T") []
          ]
        ]
  case resolveUnit unknownCls of
    Left errs -> check ref "resolver unknown class exact"
      (errs == [ResError "M1" "unknown class `Ghost` in instance declaration"])
    Right _ -> check ref "resolver unknown class exact" False
  let orphans =
        [ Module "M1" Nothing [] [DClass "C" [] [("m", TCon "Int")]]
        , Module "M2" Nothing [] [DData "T" [] [ConDecl "MkT" []]]
        , Module "M3" Nothing []
          [DInst "C" (TCon "T") [("m", [([], ELit (LInt 1))])]]
        ]
  case resolveUnit orphans of
    Left errs -> check ref ("resolver orphans resolve: " ++ show errs) False
    Right ru -> do
      check ref "resolver orphan recorded"
        (map riMod (ruOrphanInstances ru) == ["M3"])
      check ref "resolver orphan class kept"
        (Map.size (ruClasses ru) == 1)
  -- Splice target keeps left-to-right traversal order.
  let spliceMod =
        [ Module "M" Nothing []
          [ DVal "pair" [([PVar "x", PVar "y"], EVar Nothing "x")]
          , DVal "a" [([], ELit (LInt 1))]
          , DVal "b" [([], ELit (LInt 2))]
          , DVal "f" [([], EApp (EApp (EVar Nothing "pair") (ESplice "a")) (ESplice "b"))]
          ]
        ]
  case resolveUnit spliceMod of
    Left errs -> check ref ("resolver splice unit: " ++ show errs) False
    Right ru -> case Map.lookup ("M", "f") (ruValues ru) of
      Nothing -> check ref "resolver splice binding kept" False
      Just rv -> do
        check ref "resolver splice first wins"
          (rvSpliceTarget rv == Just ("M", "a"))
        -- Splice targets are not value references: 'rvRefs' keeps
        -- exactly the 'RVar' set, sorted.
        check ref "resolver splice refs sorted"
          (rvRefs rv == [("M", "pair")])
  -- Signature type references keep left-to-right order.
  let sigMod =
        [ Module "M" Nothing []
          [ DData "Box" ["a"] [ConDecl "MkBox" [TVar "a"]]
          , DData "D" [] [ConDecl "MkD" []]
          , DSig "f" (TFun (TCon "Int") (TApp (TCon "Box") (TCon "D")))
          , DVal "f" [([PWild], EVar Nothing "MkD")]
          ]
        ]
  case resolveUnit sigMod of
    Left errs -> check ref ("resolver sig unit: " ++ show errs) False
    Right ru -> case Map.lookup ("M", "f") (ruValues ru) of
      Nothing -> check ref "resolver sig binding kept" False
      Just rv -> check ref "resolver sig refs order"
        (rvSigTypeRefs rv == [("M", "Box"), ("M", "D")])
  -- Chain resolution: edge counts, input-order stability, and
  -- sorted-unique parity with the naive dedup.
  case resolveUnit (chainUnit 50) of
    Left errs -> check ref ("resolver chain50: " ++ show errs) False
    Right ru -> do
      let full = valueGraphFull ru
      check ref "resolver chain edges"
        (sum (map length (Map.elems full)) == 49)
      case resolveUnit (reverse (chainUnit 50)) of
        Left errs -> check ref ("resolver chain50 rev: " ++ show errs) False
        Right ru2 -> check ref "resolver chain order stable"
          (valueGraphFull ru == valueGraphFull ru2)
      let refsAll = concatMap (\(q, qs) -> q : qs) (Map.toList full)
      check ref "resolver chain dedup parity"
        (Set.toAscList (Set.fromList refsAll) == sort (naiveNub refsAll))
  -- Traversal parity against the naive references.
  let spine = deepSpine 1200
  check ref "freevars spine parity" (exprFreeVars spine == naiveFreeVars spine)
  check ref "freevars spine order"
    (map snd (exprFreeVars spine) == ["x0"] ++ ["x" ++ show i | i <- [1 :: Int .. 1200]])
  let lets = foldr (\i b -> ELet [("v" ++ show i, ELit (LInt i))] b)
        (EVar Nothing "z") [1 :: Integer .. 200]
  check ref "freevars lets parity" (exprFreeVars lets == naiveFreeVars lets)
  check ref "tyfreevars parity"
    (tyFreeVars (deepTyApp 800) == naiveTyFreeVars (deepTyApp 800))
  -- Forward-cone parity and seal determinism.
  let lg = labelGraphOf (chainQ 2000)
  check ref "cone chain parity"
    (oracleForwardCone lg (Set.singleton "u00001")
      == naiveCone lg (Set.singleton "u00001"))
  let lay = sccCallGraph (layerQ 30 20)
  check ref "cone layered parity"
    (oracleForwardCone lay (Set.fromList (Map.keys lay))
      == naiveCone lay (Set.fromList (Map.keys lay)))
  let sealMembers = [("M", "b"), ("M", "a")]
  check ref "boot seal order stable"
    (oracleBootSealOf sealMembers == oracleBootSealOf (reverse sealMembers))
  check ref "boot seal hex" (length (oracleBootSealOf sealMembers) == 64)
  -- Constructor-headed lowering over a saturated multi-level spine
  -- (the 'rconHead' path): deterministic across runs.
  r1 <- compileDeclUnit 1 ctorFiles
  case r1 of
    Left err -> check ref ("ctor unit compiles: " ++ err) False
    Right u1 -> do
      check ref "ctor schemes cover"
        (all (`Map.member` duSchemes u1) [(("C", "f")), (("C", "g"))])
      r2 <- compileDeclUnit 1 ctorFiles
      case r2 of
        Left err -> check ref ("ctor unit recompiles: " ++ err) False
        Right u2 -> check ref "ctor unit deterministic"
          (deepSize (show u1) == deepSize (show u2))

-- ------------------------------------------------------------ codec perf legs
--
-- Driver JSON codec and boot-file seal legs: the rewritten escaper,
-- array parsers, and boot-member probe keep byte-identical output.

codecPerfLegs :: Counter -> IO ()
codecPerfLegs ref = do
  let plan = IncrementalPlan
        { ipAbi = hexTag 7
        , ipDigest = hexTag 1
        , ipStamp = 7
        , ipUnits = ["u\"1", "u\\2", "u\n3"]
        , ipManifest = [("l\n2", hexTag 2), ("l\"1", hexTag 8)]
        }
      rendered = renderPlanJson plan
  case parsePlanJson rendered of
    Left err -> check ref ("plan json roundtrip: " ++ err) False
    Right back -> check ref "plan json roundtrip" (back == plan)
  let tinyPlan = IncrementalPlan "a\"b" (hexTag 1) 0 [] []
  check ref "plan json escapes exact"
    (renderPlanJson tinyPlan == "{\"driver-plan\":\"driver-plan:v1\",\"abi\":\"a\\\"b\",\"digest\":\""
      ++ hexTag 1 ++ "\",\"stamp\":0,\"units\":[],\"manifest\":[]}")
  refuse ref "plan json truncated refused"
    (parsePlanJson (take 24 rendered))
  refuse ref "plan json garbage refused" (parsePlanJson "not json")
  let receipt = BuildReceipt
        { brPlanDigest = hexTag 3
        , brAbi = hexTag 6
        , brStamp = 9
        , brChunks = [("c\"1", hexTag 4), ("c\\2", hexTag 5)]
        }
      renderedR = renderReceiptJson receipt
  case parseReceiptJson renderedR of
    Left err -> check ref ("receipt json roundtrip: " ++ err) False
    Right back -> check ref "receipt json roundtrip" (back == receipt)
  refuse ref "receipt json truncated refused"
    (parseReceiptJson (take 24 renderedR))
  let rendered500 = renderPlanJson plan
        { ipUnits = ["u" ++ show i | i <- [1 :: Int .. 500]]
        , ipManifest = [("l" ++ show i, hexTag i) | i <- [1 :: Int .. 500]]
        }
  case parsePlanJson rendered500 of
    Left err -> check ref ("plan json 500 roundtrip: " ++ err) False
    Right back -> check ref "plan json 500 count"
      (length (ipUnits back) == 500 && length (ipManifest back) == 500)
  case resolveUnit (chainUnit 2) of
    Left errs -> check ref ("codec boots resolve: " ++ show errs) False
    Right ru -> do
      case checkBoots ru [("M1", []), ("M2", [])] of
        Left err -> check ref ("codec boots seal: " ++ err) False
        Right seals -> check ref "codec boots seals cover" (Map.size seals == 2)
      case checkBoots ru [("Ghost", [])] of
        Left err -> check ref "codec boots orphan exact"
          (err == "multimod-jn: orphan .hs-boot without .hs for module \"Ghost\"")
        Right _ -> check ref "codec boots orphan exact" False

-- ------------------------------------------------------------ timing legs

timingLegs :: Counter -> IO ()
timingLegs ref = do
  dtSmall <- timed "scc-chain-3000"
    (return $! deepSize (sccLayers (chainQ 3000)))
  dtBig <- timed "scc-chain-12000"
    (return $! deepSize (sccLayers (chainQ 12000)))
  check ref "scale chain ratio bounded"
    (dtSmall <= 0 || dtBig / dtSmall < 12)
  check ref "scale chain big budget" (dtBig < 60)
  dtCall <- timed "callgraph-layered-40x25"
    (return $! deepSize (sccCallGraph (layerQ 40 25)))
  check ref "scale callgraph budget" (dtCall < 60)
  let g40 = layerQ 40 25
      qs40 = Map.keys g40
      recs40 = Map.fromList
        [(q, DeclAbiRecord (snd q) (hexTag i) (hexTag (100000 + i)))
        | (i, q) <- zip [0 :: Int ..] qs40]
      firstQ40 = case qs40 of
        (first : _) -> first
        [] -> ("0", "w0")
      edited40 = Map.adjust
        (\r -> r { darBody = bumpHex (darBody r) }) firstQ40 recs40
  dtCut <- timed "cutoff-layered-40x25"
    (return $! deepSize (granularRecompileSet (planGranularCutoff g40 recs40 edited40)))
  check ref "scale cutoff budget" (dtCut < 60)
  dtWave <- timed "waves-chain-12000"
    (return $! deepSize (fmap waveCount (planWaves (labelGraphOf (chainQ 12000)))))
  check ref "scale waves budget" (dtWave < 60)
  dtBundle <- timed "bundle-4000"
    (return $! deepSize (bundleDigestOf (renderBundle (bundleEntries 4000))))
  check ref "scale bundle budget" (dtBundle < 60)
  dtVerify <- timed "bundle-verify-4000"
    (return $! case verifyBundle (renderBundle (bundleEntries 4000)) of
      Left _ -> -1
      Right back -> length back)
  check ref "scale bundle verify budget" (dtVerify < 60)
  dtCache <- timed "cache-4000"
    (return $! case writeCacheSeq (cacheTasks 4000) of
      Left _ -> -1
      Right r -> crCount r)
  check ref "scale cache budget" (dtCache < 60)
  dtResolveSmall <- timed "resolve-chain-400"
    (return $! case resolveUnit (chainUnit 400) of
      Left _ -> -1
      Right ru -> Map.size (valueGraphFull ru))
  dtResolveBig <- timed "resolve-chain-1600"
    (return $! case resolveUnit (chainUnit 1600) of
      Left _ -> -1
      Right ru -> Map.size (valueGraphFull ru))
  check ref "scale resolve ratio bounded"
    (dtResolveSmall <= 0 || dtResolveBig / dtResolveSmall < 12)
  check ref "scale resolve big budget" (dtResolveBig < 60)
  dtFreeVars <- timed "freevars-spine-3000"
    (return $! length (exprFreeVars (deepSpine 3000)))
  check ref "scale freevars budget" (dtFreeVars < 60)
  dtCone <- timed "cone-chain-5000"
    (return $! Set.size
      (oracleForwardCone (labelGraphOf (chainQ 5000)) (Set.singleton "u00001")))
  check ref "scale cone budget" (dtCone < 60)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int, 0 :: Int)
  graphLegs ref
  waveLegs ref
  cutoffLegs ref
  resolveLegs ref
  bootLegs ref
  bundleLegs ref
  cacheLegs ref
  scaleLegs ref
  deltaLegs ref
  resolverPerfLegs ref
  codecPerfLegs ref
  timingLegs ref
  (good, bad, refusals) <- readIORef ref
  putStrLn ("B3CHECK pass=" ++ show good
    ++ " fail=" ++ show bad
    ++ " refusals=" ++ show refusals)
  if bad == 0
    then exitSuccess
    else do
      hPutStrLn stderr ("B3CHECK failures: " ++ show bad)
      exitFailure
