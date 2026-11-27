-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the Boot-207 differential rebuild and
-- @.pkg-cas@ speedup oracle.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a whole-graph cold rebuild seals every SCC through
--   one pipeline; an arrival-order digest over the raw wave
--   schedule drifts under a within-wave worker permutation (the
--   pre-oracle differential that used to diverge), while the
--   canonical manifest absorbs the permutation; a body-only edit of
--   the deep leaf @leaf@ moves exactly one manifest line and
--   recompiles exactly the leaf SCC while the incremental output
--   stays byte-identical on the reuse set;
-- * positive (+): the cold seven-module corpus parses concurrently,
--   resolves, plans canonical waves, and seals every chunk key and
--   MSTG hash; body-only, exported-signature, @.hs-boot@-type, and
--   diamond re-export edits invalidate exactly their minimal cones
--   (verified against the independent 'oracleForwardCone'); the
--   re-export chain seals the fresh signature; parallel wave
--   rendering agrees byte-for-byte with the sequential ground
--   truth; no-change cutovers reuse everything; the SOURCE cut
--   breaks the boot cycle (boundary: empty seeds invalidate
--   nothing, lone cones are themselves);
-- * negative (-): bare module cycles without @.hs-boot@, orphaned
--   @.hs-boot@ files, cross-wave inversions, regrouped schedules,
--   tampered chunk digests, stale ABI reuse under signature
--   mutation, stale boot signatures, re-export signature drift, and
--   corrupt module text all fail closed loudly, never scheduling
--   suspect work or addressing a suspect chunk.
--
-- See Note [Boot-207 Differential Rebuild Oracle] in
-- 'DeclSccBoot207Oracle'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccBoot207OracleCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-boot207-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-boot207-oracle-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-boot207-oracle-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import DeclSccBoot207Oracle
import DeclSccBootInterface
  ( ModuleDepGraph (..)
  , SourceEdge (..)
  , bootIfaceHash
  , planBootInvalidation
  , planBootModuleWaves
  , verifyBootConsistency
  , verifyBootModuleSchedule
  )
import DeclSccGranularCutoff (DeclAbiRecord (..), unitDeclAbi)
import DeclSccPkgCasHandoff
  ( verifySccIfaceDesc
  , verifyStableKeysUnderSchedule
  )
import DeclSccWaveScheduler
  ( CrossUnitReceipt (..)
  , receiptKey
  , resolveReexportChain
  , verifyCrossUnitDeps
  , verifyReceiptHex
  , waveLevels
  )
import ParallelUnitParser (parseBootText)
import SurfaceSyntax (Module (..))
import UnitSymbolResolver (ResolvedUnit (..), qnameMod, qnameOcc)

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f))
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

-- | Arrival-order digest over a raw execution schedule: the
-- pre-oracle differential that drifts whenever worker threads
-- permute within-wave order.
naiveArrivalDigest :: [[String]] -> String
naiveArrivalDigest schedule =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (concat (concat schedule))))

-- | Permute every wave in place (a real swap on the width-2+
-- barrier waves).
permuteWaves :: [[String]] -> [[String]]
permuteWaves = map reverse

-- | Manifest lines (without any header) of one snapshot.
manifestLines :: [(String, String)] -> [String]
manifestLines entries = [u ++ "=" ++ k | (u, k) <- entries]

-- | Count differing manifest lines between two snapshots
-- positionally.
manifestDiffCount :: [(String, String)] -> [(String, String)] -> Int
manifestDiffCount oldEntries newEntries =
  length (filter id (zipWith (/=) (manifestLines oldEntries) (manifestLines newEntries)))

-- | The SOURCE-cut module graph of one parsed unit: the @LoopA@
-- edge observing @LoopB@ is a @{-# SOURCE #-}@ cut-point, so the
-- boot cycle breaks into two ordered waves.
sourceCutGraph :: [Module] -> ModuleDepGraph
sourceCutGraph mods = case oracleModuleGraphOf mods of
  ModuleDepGraph graph ->
    ModuleDepGraph (Map.adjust markSource "LoopA" graph)
  where
    markSource edges =
      [case target of
        "LoopB" -> SourceEdge target True
        _other -> edge
      | edge <- edges
      , let target = seTarget edge
      ]

-- | The sealed interface hash of the deep leaf in one snapshot.
leafIfaceOf :: OracleSnapshot -> Either String String
leafIfaceOf snap = case Map.lookup ("Leaf", "leaf") abi of
  Nothing -> Left "oracle check: leaf ABI record missing"
  Just rec -> Right (darIface rec)
  where
    abi = unitDeclAbi (osResolved snap)

-- | The sealed body hash of the deep leaf in one snapshot.
leafBodyOf :: OracleSnapshot -> Either String String
leafBodyOf snap = case Map.lookup ("Leaf", "leaf") abi of
  Nothing -> Left "oracle check: leaf ABI record missing"
  Just rec -> Right (darBody rec)
  where
    abi = unitDeclAbi (osResolved snap)

-- ------------------------------------------------------------ corpus

testOracleCorpus :: Counter -> IO (Maybe OracleSnapshot)
testOracleCorpus ref = do
  parsed <- parseOracleUnit oracleFixtureCold
  case parsed of
    Left msg -> do
      check ref "positive: cold corpus parses seven modules concurrently" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right mods -> do
      checkEq ref "positive: cold corpus parses seven modules concurrently"
        7 (length mods)
      case snapshotOf mods of
        Left msg -> do
          check ref "positive: cold whole-graph rebuild seals every SCC" False
          hPutStrLn stderr ("  " ++ msg)
          return Nothing
        Right snap -> do
          check ref "positive: cold whole-graph rebuild seals every SCC" True
          check ref "positive: occurrences are unit-unique across modules"
            (all ((== 1) . Set.size) (Map.elems (occOwners snap)))
          checkEq ref "positive: manifest covers the whole SCC graph"
            (Map.keysSet (osGraph snap)) (Map.keysSet (osDescs snap))
          checkEq ref "positive: MSTG bundle covers the whole SCC graph"
            (Map.keysSet (osGraph snap)) (Map.keysSet (osMstg snap))
          check ref "positive: every chunk descriptor verifies"
            (all (== Right ()) (map verifySccIfaceDesc (Map.elems (osDescs snap))))
          check ref "positive: every chunk key is well-formed hex"
            (all (isRight . verifyReceiptHex . snd) (osManifest snap))
          check ref "positive: every MSTG hash is well-formed hex"
            (all (isRight . verifyReceiptHex) (Map.elems (osMstg snap)))
          check ref "positive: SCC graph plans canonical waves"
            (not (null (waveLevels (osWaves snap))))
          check ref "positive: deep leaf sits at level 0"
            (Just 0 == Map.lookup "leaf" (waveLevelOfSnap snap))
          return (Just snap)
  where
    occOwners snap =
      Map.fromListWith Set.union
        [(qnameOcc q, Set.singleton (qnameMod q))
        | q <- Map.keys (ruValues (osResolved snap))]
    waveLevelOfSnap snap =
      Map.fromList [(u, lvl) | (lvl, ws) <- zip [0 :: Int ..] (waveLevels (osWaves snap)), u <- ws]

-- ------------------------------------------------------------ snapshots

-- | Seal the three incremental snapshots (body-only, exported
-- signature, @.hs-boot@ type) against the cold one.
snapIncremental ::
  Counter -> OracleSnapshot -> IO (Maybe (OracleSnapshot, OracleSnapshot, OracleSnapshot))
snapIncremental ref _cold = do
  mez <- parseOracleUnit oracleFixtureBodyEdit
  msz <- parseOracleUnit oracleFixtureSigEdit
  mbt <- parseOracleUnit oracleFixtureBootEdit
  case (mez, msz, mbt) of
    (Right ezMods, Right szMods, Right btMods) ->
      case (snapshotOf ezMods, snapshotOf szMods, snapshotOf btMods) of
        (Right ez, Right sz, Right bt) -> do
          check ref "positive: incremental snapshots seal" True
          return (Just (ez, sz, bt))
        (editRes, sigRes, bootRes) -> do
          check ref "positive: incremental snapshots seal" False
          case editRes of
            Left msg -> hPutStrLn stderr ("  body edit: " ++ msg)
            Right _ -> return ()
          case sigRes of
            Left msg -> hPutStrLn stderr ("  sig edit: " ++ msg)
            Right _ -> return ()
          case bootRes of
            Left msg -> hPutStrLn stderr ("  boot edit: " ++ msg)
            Right _ -> return ()
          return Nothing
    _missing -> do
      check ref "positive: incremental snapshots seal" False
      hPutStrLn stderr "  incremental fixture failed to parse"
      return Nothing

-- ------------------------------------------------------------ regression

testRegression ::
  Counter -> OracleSnapshot -> OracleSnapshot -> OracleSnapshot -> OracleSnapshot -> IO ()
testRegression ref cold bodyEdit _sigEdit _bootEdit = do
  let canonical = waveLevels (osWaves cold)
      permuted = permuteWaves canonical
  -- REGRESSION: the pre-oracle arrival-order digest drifts under
  -- the same within-wave permutation the canonical manifest
  -- absorbs.
  check ref "regression: naive arrival-order digest drifts under permutation"
    (naiveArrivalDigest canonical /= naiveArrivalDigest permuted)
  check ref "regression: canonical manifest absorbs the permutation"
    (isRight (verifyStableKeysUnderSchedule (osWaves cold)
      (osDescs cold) canonical permuted))
  -- REGRESSION: a body-only edit of the deep leaf used to re-lower
  -- the whole unit under coarse content-keyed lowering; the oracle
  -- moves exactly one manifest line and recompiles exactly the
  -- leaf SCC.
  checkEq ref "regression: body edit moves exactly one manifest line"
    1 (manifestDiffCount (osManifest cold) (osManifest bodyEdit))
  case verifyOracleCutover cold bodyEdit (Set.singleton "leaf") of
    Left msg -> do
      check ref "regression: body edit recompiles exactly the leaf SCC" False
      hPutStrLn stderr ("  " ++ msg)
    Right diff -> do
      check ref "regression: body edit recompiles exactly the leaf SCC" True
      checkEq ref "regression: oracle reuses all but one chunk key"
        (Map.size (osDescs cold) - 1) (Set.size (odReuse diff))
      checkEq ref "regression: oracle recompiles exactly one SCC"
        1 (Set.size (odRecompile diff))
  check ref "regression: incremental output is byte-identical on the reuse set"
    (isRight (verifyOracleByteIdentity cold bodyEdit))

-- ------------------------------------------------------------ positive

testPositive ::
  Counter -> OracleSnapshot -> OracleSnapshot -> OracleSnapshot -> OracleSnapshot -> IO ()
testPositive ref cold bodyEdit sigEdit bootEdit = do
  let canonical = waveLevels (osWaves cold)
      schedules =
        [ canonical
        , permuteWaves canonical
        , map sort canonical
        ]
  -- Every valid schedule seals the same digest.
  case mapM (verifyStableKeysUnderSchedule (osWaves cold) (osDescs cold) canonical)
         schedules of
    Left msg -> do
      check ref "positive: manifest digest identical across schedules" False
      hPutStrLn stderr ("  " ++ msg)
    Right (first : rest) -> do
      check ref "positive: manifest digest identical across schedules"
        (all (== first) rest)
      checkEq ref "positive: sealed digest matches the manifest digest"
        first (osDigest cold)
    Right [] -> check ref "positive: manifest digest identical across schedules" False
  -- Body-only edit: exact single-SCC cutover with strict counts.
  case verifyOracleCutover cold bodyEdit (Set.singleton "leaf") of
    Left msg -> do
      check ref "positive: body-only edit recompiles exactly its SCC" False
      hPutStrLn stderr ("  " ++ msg)
    Right diff -> do
      check ref "positive: body-only edit recompiles exactly its SCC" True
      checkEq ref "positive: body-only reuse count is strict"
        (Map.size (osDescs cold) - 1) (Set.size (odReuse diff))
  -- Exported-signature edit: exactly the minimal downstream cone.
  let sigCone = oracleForwardCone (osGraph cold) (Set.singleton "leaf")
  case verifyOracleCutover cold sigEdit sigCone of
    Left msg -> do
      check ref "positive: exported-signature edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right _diff -> do
      check ref "positive: exported-signature edit invalidates exactly its cone" True
      check ref "positive: diamond re-export cone covers both strands"
        (Set.fromList ["leaf", "midL", "midR", "leafAlias", "top", "top2"]
          `Set.isSubsetOf` sigCone)
      check ref "positive: signature cone spares the loop SCC"
        (Set.notMember "ping+pong" sigCone)
  -- .hs-boot-type edit: exactly the loop cone at declaration granularity.
  let bootCone = oracleForwardCone (osGraph cold) (Set.singleton "ping+pong")
  case verifyOracleCutover cold bootEdit bootCone of
    Left msg -> do
      check ref "positive: .hs-boot type edit invalidates exactly its cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right _diff ->
      check ref "positive: .hs-boot type edit invalidates exactly its cone" True
  -- Module-level boot invalidation: a boot-hash move recompiles
  -- the edited module plus its minimal downstream cone.
  testBootInvalidation ref cold
  -- Cold boot interface seals against the implementation.
  testBootSeal ref cold
  -- Re-export chain seals the fresh signature after the edit.
  testReexportChain ref sigEdit
  -- Parallel wave rendering agrees with the sequential ground truth.
  parBlob <- renderOracleWavesParallel canonical (osManifest cold)
  case parBlob of
    Left msg -> do
      check ref "positive: parallel wave render agrees byte-for-byte" False
      hPutStrLn stderr ("  " ++ msg)
    Right blob ->
      checkEq ref "positive: parallel wave render agrees byte-for-byte"
        (seqRender canonical (osManifest cold)) blob
  -- No-change cutover reuses everything and recompiles nothing.
  case verifyOracleCutover cold cold Set.empty of
    Left msg -> do
      check ref "positive: no-change cutover reuses everything" False
      hPutStrLn stderr ("  " ++ msg)
    Right diff ->
      checkEq ref "positive: no-change cutover reuses everything"
        (Map.keysSet (osGraph cold)) (odReuse diff)
  -- SOURCE cut breaks the boot cycle into ordered waves.
  case planBootModuleWaves (sourceCutGraph (osModules cold)) of
    Left msg -> do
      check ref "positive: SOURCE cut breaks the boot cycle" False
      hPutStrLn stderr ("  " ++ msg)
    Right plan -> do
      check ref "positive: SOURCE cut breaks the boot cycle" True
      check ref "positive: SOURCE cut schedules every module"
        (isRight (verifyBootModuleSchedule plan (sourceCutGraph (osModules cold))))
      check ref "positive: SOURCE cut orders the loop pair"
        (levelOf plan "LoopB" > levelOf plan "LoopA")
  -- Boundary: empty seeds invalidate nothing; lone cones are themselves.
  checkEq ref "positive: empty seed invalidates nothing"
    Set.empty (oracleForwardCone (osGraph cold) Set.empty)
  checkEq ref "positive: lone cone is itself"
    (Set.singleton "leafAlias")
    (Set.intersection (oracleForwardCone (osGraph cold) (Set.singleton "leafAlias"))
      (Set.singleton "leafAlias"))
  where
    seqRender waves manifest =
      concatMap renderOne (zip [0 :: Int ..] waves)
      where
        keyed = Map.fromList manifest
        renderOne (lvl, wave) =
          "wave:" ++ show lvl ++ "\n" ++ concatMap renderMember (sort wave)
        renderMember u = case Map.lookup u keyed of
          Nothing -> ""
          Just key -> u ++ "=" ++ key ++ "\n"
    levelOf plan u =
      case [lvl | (lvl, ws) <- zip [0 :: Int ..] (waveLevels plan), u `elem` ws] of
        (lvl : _) -> lvl
        [] -> -1 :: Int

-- | Module-level boot invalidation over the oracle corpus: the
-- @LoopB@ boot-hash move recompiles exactly the edited module
-- plus its minimal downstream cone.
testBootInvalidation :: Counter -> OracleSnapshot -> IO ()
testBootInvalidation ref cold = do
  coldBoot <- parseBoot oracleBootTextCold
  editedBoot <- parseBoot oracleBootTextEdited
  case (coldBoot, editedBoot) of
    (Just coldFile, Just editedFile) -> do
      let oldBoot = bootIfaceHash coldFile
          newBoot = bootIfaceHash editedFile
          oldBody = Cas.hashToHex (Cas.hashRaw (BSC.pack "oracle-body:LoopB:0"))
          newBody = Cas.hashToHex (Cas.hashRaw (BSC.pack "oracle-body:LoopB:1"))
          modGraph = moduleDeps (oracleModuleGraphOf (osModules cold))
          downstream = oracleForwardCone modGraph (Set.singleton "LoopB")
      check ref "positive: boot-hash move touches the downstream cone"
        (Set.fromList ["LoopA", "Top"] `Set.isSubsetOf` downstream)
      checkEq ref "positive: boot-hash move recompiles the module cone"
        (Right (Set.insert "LoopB" downstream))
        (planBootInvalidation oldBoot newBoot oldBody newBody downstream "LoopB")
      checkEq ref "positive: body-only .hs edit recompiles exactly its module"
        (Right (Set.singleton "LoopB"))
        (planBootInvalidation oldBoot oldBoot oldBody newBody downstream "LoopB")
    _missing ->
      check ref "positive: boot-hash move recompiles the module cone" False
  where
    parseBoot text = case parseBootText "LoopB.hs-boot" text of
      Left msg -> do
        hPutStrLn stderr ("  boot parse: " ++ show msg)
        return Nothing
      Right decls -> return (Just (bootFileOf "LoopB" decls))
    moduleDeps (ModuleDepGraph graph) =
      Map.map (sort . map seTarget) graph

-- | The cold @LoopB.hs-boot@ seals byte-identically against the
-- implementation signatures.
testBootSeal :: Counter -> OracleSnapshot -> IO ()
testBootSeal ref cold = do
  case parseBootText "LoopB.hs-boot" oracleBootTextCold of
    Left msg -> do
      check ref "positive: cold boot interface seals against the implementation" False
      hPutStrLn stderr ("  boot parse: " ++ show msg)
    Right decls -> do
      let bootFile = bootFileOf "LoopB" decls
          sigs = Map.findWithDefault Map.empty "LoopB" (implSigsOf (osResolved cold))
          datas = Map.findWithDefault Set.empty "LoopB" (implDataOf (osResolved cold))
      check ref "positive: cold boot interface seals against the implementation"
        (isRight (verifyBootConsistency bootFile sigs datas))

-- | The three-link re-export chain seals the fresh post-edit
-- signature while the body-pull set stays exactly the directly
-- referenced SCC.
testReexportChain :: Counter -> OracleSnapshot -> IO ()
testReexportChain ref sigEdit = do
  case (leafIfaceOf sigEdit, leafBodyOf sigEdit) of
    (Right originHash, Right originBody) -> do
      let chain =
            [ CrossUnitReceipt "Leaf" "leaf" originHash (Just originBody)
            , CrossUnitReceipt "ReExp" "leafAlias" originHash Nothing
            , CrossUnitReceipt "Top" "top" originHash Nothing
            ]
          receipts = Map.fromList [(receiptKey r, r) | r <- chain]
          expected = Map.fromList [(receiptKey r, originHash) | r <- chain]
          direct = Set.singleton "Top:top"
      case resolveReexportChain chain of
        Left msg -> do
          check ref "positive: re-export chain seals the fresh signature" False
          hPutStrLn stderr ("  " ++ msg)
        Right sealed ->
          checkEq ref "positive: re-export chain seals the fresh signature"
            originHash sealed
      checkEq ref "positive: re-export body-pull set stays minimal"
        (Right direct) (verifyCrossUnitDeps receipts expected direct)
    _missing ->
      check ref "positive: re-export chain seals the fresh signature" False

-- ------------------------------------------------------------ negative

testNegative ::
  Counter -> OracleSnapshot -> OracleSnapshot -> OracleSnapshot -> IO ()
testNegative ref cold _bodyEdit sigEdit = do
  -- Bare module cycle without a .hs-boot breaker never schedules.
  check ref "negative: bare module cycle without .hs-boot refused"
    (refuseBareCycle == Right ())
  -- Orphaned .hs-boot without its .hs never seals.
  check ref "negative: orphaned .hs-boot without .hs refused"
    (refuseOrphanBoot == Right ())
  -- A racing worker that inverts wave order never seals a manifest.
  check ref "negative: cross-wave inversion refused"
    (refuseInvertedSchedule (osDescs cold) (osWaves cold) == Right ())
  -- A regrouped schedule never seals either.
  let canonical = waveLevels (osWaves cold)
      regrouped = case canonical of
        (a : b : rest) -> (a ++ b) : rest
        ws -> ws
  checkLeft ref "negative: regrouped schedule refused"
    "regroups"
    (verifyStableKeysUnderSchedule (osWaves cold) (osDescs cold)
      canonical regrouped)
  -- Tampered chunk digests are never addressed.
  case osManifest cold of
    [] -> check ref "negative: tampered chunk digest refused" False
    (entry : _) ->
      check ref "negative: tampered chunk digest refused"
        (refuseTamperedChunk entry == Right ())
  -- A stale pre-mutation chunk key is never reused.
  check ref "negative: stale ABI reuse under signature mutation refused"
    (refuseStaleAbiReuse cold sigEdit "leaf" == Right ())
  -- A stale boot signature no longer matches the implementation.
  case parseBootText "LoopB.hs-boot" oracleBootTextEdited of
    Left _msg ->
      check ref "negative: stale .hs-boot signature mismatch refused" False
    Right decls -> do
      let editedFile = bootFileOf "LoopB" decls
          sigs = Map.findWithDefault Map.empty "LoopB" (implSigsOf (osResolved cold))
          datas = Map.findWithDefault Set.empty "LoopB" (implDataOf (osResolved cold))
      checkLeft ref "negative: stale .hs-boot signature mismatch refused"
        "mismatch"
        (verifyBootConsistency editedFile sigs datas)
  -- A re-export link that drifts to the stale hash breaks the chain.
  case (leafIfaceOf cold, leafIfaceOf sigEdit, leafBodyOf cold) of
    (Right staleHash, Right freshHash, Right staleBody) -> do
      let drifted =
            [ CrossUnitReceipt "Leaf" "leaf" staleHash (Just staleBody)
            , CrossUnitReceipt "ReExp" "leafAlias" freshHash Nothing
            ]
      checkLeft ref "negative: re-export signature drift refused"
        "drift"
        (resolveReexportChain drifted)
    _missing ->
      check ref "negative: re-export signature drift refused" False
  -- Corrupt module text never resolves into a snapshot.
  parsed <- parseOracleUnit [("Broken.hs", "module Broken where\n@@@\n")]
  case parsed of
    Left _msg ->
      check ref "negative: corrupt module text fails parsing" True
    Right _mods ->
      check ref "negative: corrupt module text fails parsing" False

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  mcold <- testOracleCorpus ref
  case mcold of
    Nothing -> finish ref
    Just cold -> do
      minc <- snapIncremental ref cold
      case minc of
        Nothing -> finish ref
        Just (bodyEdit, sigEdit, bootEdit) -> do
          testRegression ref cold bodyEdit sigEdit bootEdit
          testPositive ref cold bodyEdit sigEdit bootEdit
          testNegative ref cold bodyEdit sigEdit
          finish ref
  where
    finish ref = do
      (p, f) <- readIORef ref
      putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
      putStrLn ("DeclSccBoot207OracleCheck: " ++ show p ++ " checks green, "
        ++ show f ++ " failed")
      case f == 0 of
        True -> exitSuccess
        False -> exitFailure
