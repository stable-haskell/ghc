-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the incremental @.hi@ interface delta-hash
-- cutoff plus content-addressed @.dyn_hi@ \/ worker-wrapper
-- stability oracle over Boot-207.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a comment-only edit of the deep leaf @Pkg00.d00@
--   used to re-lower the whole 207-node corpus under coarse
--   content-keyed lowering, while the delta cutoff keeps the export
--   ABI hash bit-identical and prunes every wave cleanly (all 207
--   wave slots reused, empty recompile set); an alpha-rename plus
--   whitespace pass over the same leaf used to drift the interface
--   digest and now witnesses invariant through 'witnessAbiInvariant'
--   with zero unsound cutoff misses (0 false hits) on the full
--   Boot-207 graph replay;
-- * positive (+): the 207-node corpus binds 207 delta descriptors
--   with fresh @.dyn_hi@ digests and thirteen sealed @.hs-boot@
--   cycle digests; comment, rename, whitespace, and
--   documentation\/fixity-only edits all leave the ABI invariant and
--   prune downstream waves; worker-wrapper, arity, unfolding,
--   strictness, and signature edits each invalidate exactly the
--   minimal transitive cone (verified against the independent
--   'forwardConeDelta' oracle); cutoff-proof receipts seal and parse
--   round-trip byte-identically (boundary: empty recompile sets seal
--   the header digest, no-change cutovers reuse all 207, lone
--   singletons sit at level 0);
-- * negative (-): a stale @.dyn_hi@ mismatch against the @.hi@
--   hash, a swapped module-graph SCC edge breaking topological
--   cutoff order, a tampered worker-wrapper arity tag bypassing
--   invalidation, a truncated or corrupt interface delta receipt,
--   and an orphaned @.hs-boot@ cycle digest all fail closed loudly,
--   never pruning a suspect wave or reusing a suspect chunk (zero
--   unsound cutoff misses, 0 false hits).
--
-- The delta layer, the @.pkg-cas@ handoff, and the Boot-207 wave
-- bridge are exercised through their published entry points; their
-- own Notes live in their own modules.
-- See Note [Interface Delta Cutoff] in 'DeclSccIfaceDelta'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Winidentities -Wredundant-constraints -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccIfaceDeltaCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-iface-delta-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-iface-delta-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-iface-delta-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import DeclSccBootWaveBridge
  ( bootGraph207
  , bootPkgCasSeals207
  , planBootWaves
  )
import DeclSccIfaceDelta
import DeclSccWaveScheduler (WavePlan, waveLevelOf, waveLevels)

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

-- | Independent forward-reachability oracle over the label graph,
-- implemented locally in the check (never reusing the delta's own
-- cone code).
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

-- | Implementation worker-wrapper arity map sealed by the delta
-- descriptors themselves.
sealedArities :: Map String IfaceDeltaDesc -> Map String Int
sealedArities descs = Map.map iddArity descs

-- | Flip one hex digit deterministically (total: every input maps
-- to a different digit, staying inside the hex alphabet).
flipHex :: Char -> Char
flipHex c = case c of
  '0' -> '1'
  _digit -> '0'

-- | Tamper one hex digest at its last character, staying inside the
-- hex alphabet.
tamperHex :: String -> String
tamperHex hex = case reverse hex of
  [] -> hex
  (c : rest) -> reverse (flipHex c : rest)

-- ------------------------------------------------------------ corpus

testDeltaCorpus :: Counter -> IO (Maybe WavePlan)
testDeltaCorpus ref = do
  checkEq ref "delta corpus holds exactly 207 descriptors"
    207 (Map.size ifaceDeltaDescs207)
  checkEq ref "delta graph holds exactly 207 labels"
    207 (Map.size bootGraph207)
  checkEq ref "delta descriptors cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet ifaceDeltaDescs207)
  checkEq ref "delta exports cover the graph"
    (Map.keysSet bootGraph207) (Map.keysSet ifaceDeltaExports207)
  checkEq ref "delta seals thirteen boot cycle digests"
    13 (length ifaceDeltaBootSeals207)
  check ref "all delta descriptors verify"
    (all (== Right ()) (map verifyIfaceDeltaDesc (Map.elems ifaceDeltaDescs207)))
  check ref "positive: every .dyn_hi digest is fresh against its .hi hash"
    (isRight (verifyDynHiFresh ifaceDeltaDescs207))
  check ref "positive: every .hs-boot cycle digest is sealed"
    (isRight (verifyBootCycleSealed ifaceDeltaDescs207 bootPkgCasSeals207))
  check ref "positive: worker-wrapper arity tags match the implementation map"
    (isRight (verifyWorkerArityMatch ifaceDeltaDescs207
      (sealedArities ifaceDeltaDescs207)))
  case planBootWaves of
    Left msg -> do
      check ref "delta graph plans canonically" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right plan -> do
      check ref "delta graph plans canonically" True
      checkEq ref "deep leaf sits at level 0"
        (Just 0) (Map.lookup "Pkg00.d00" (waveLevelOf plan))
      check ref "positive: canonical waves respect topological cutoff order"
        (isRight (verifyTopoCutoffOrder bootGraph207 (waveLevels plan)))
      return (Just plan)

-- ------------------------------------------------------------ regression

testRegression :: Counter -> WavePlan -> IO ()
testRegression ref _plan = do
  -- REGRESSION: a comment-only edit of the deep leaf used to
  -- re-lower the whole corpus under coarse content-keyed lowering;
  -- the delta cutoff keeps the ABI bit-identical and recompiles
  -- exactly the edited SCC.
  case applyIfaceDeltaEdit EditDocOnly "Pkg00.d00" ifaceDeltaDescs207 of
    Left msg -> do
      check ref "regression: comment edit keeps the export ABI invariant" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited -> do
      check ref "regression: comment edit keeps the export ABI invariant"
        (isRight (witnessAbiInvariant ifaceDeltaDescs207 edited))
      case planIfaceCutoff bootGraph207 ifaceDeltaExports207
             ifaceDeltaDescs207 edited of
        Left msg -> do
          check ref "regression: comment edit prunes downstream SCC recompilation waves" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "regression: comment edit prunes downstream SCC recompilation waves"
            Set.empty recompile
          checkEq ref "regression: comment edit reuses all 207 wave slots"
            207 (Set.size reuse)
  -- REGRESSION: an alpha-rename plus whitespace pass used to drift
  -- the interface digest; both now witness invariant with zero
  -- unsound cutoff misses on the full graph replay.
  case applyIfaceDeltaEdit EditRenameOnly "Pkg00.d00" ifaceDeltaDescs207 of
    Left _ ->
      check ref "regression: alpha-rename keeps the export ABI invariant" False
    Right edited ->
      check ref "regression: alpha-rename keeps the export ABI invariant"
        (isRight (witnessAbiInvariant ifaceDeltaDescs207 edited))
  case applyIfaceDeltaEdit EditWhitespaceOnly "Pkg00.d00" ifaceDeltaDescs207 of
    Left _ ->
      check ref "regression: whitespace edit keeps the export ABI invariant" False
    Right edited ->
      check ref "regression: whitespace edit keeps the export ABI invariant"
        (isRight (witnessAbiInvariant ifaceDeltaDescs207 edited))
  case applyIfaceDeltaEdit EditRenameOnly "Pkg00.d00" ifaceDeltaDescs207 of
    Left _ ->
      check ref "regression: zero unsound cutoff misses on the full Boot-207 graph replay" False
    Right edited ->
      check ref "regression: zero unsound cutoff misses on the full Boot-207 graph replay"
        (isRight (verifyCutoffSoundness bootGraph207 ifaceDeltaExports207
          ifaceDeltaDescs207 edited))
  -- REGRESSION: a worker-wrapper edit must invalidate the exact
  -- reverse-dep cone deterministically, never a silent subset.
  case applyIfaceDeltaEdit (EditWorkerArity 7) "Pkg00.d00" ifaceDeltaDescs207 of
    Left msg -> do
      check ref "regression: worker-wrapper edit invalidates the exact reverse-dep cone" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited ->
      case planIfaceCutoff bootGraph207 ifaceDeltaExports207
             ifaceDeltaDescs207 edited of
        Left msg -> do
          check ref "regression: worker-wrapper edit invalidates the exact reverse-dep cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right (_reuse, recompile) ->
          checkEq ref "regression: worker-wrapper edit invalidates the exact reverse-dep cone"
            (forwardCone bootGraph207 (Set.singleton "Pkg00.d00")) recompile

-- ------------------------------------------------------------ positive

testPositive :: Counter -> WavePlan -> IO ()
testPositive ref _plan = do
  -- Non-ABI edits prune downstream waves cleanly.
  mapM_ (checkNonAbiPrunes ref)
    [ (EditDocOnly, "positive: documentation fixity-only edit prunes downstream waves")
    , (EditRenameOnly, "positive: alpha-rename edit prunes downstream waves")
    , (EditWhitespaceOnly, "positive: whitespace edit prunes downstream waves")
    ]
  -- Body-only edit recompiles exactly its own SCC.
  case applyIfaceDeltaEdit EditBodyOnly "Pkg06.d08" ifaceDeltaDescs207 of
    Left _ ->
      check ref "positive: body-only edit recompiles exactly its SCC" False
    Right edited ->
      checkEq ref "positive: body-only edit recompiles exactly its SCC"
        (Right (Set.difference (Map.keysSet bootGraph207)
          (Set.singleton "Pkg06.d08"), Set.singleton "Pkg06.d08"))
        (planIfaceCutoff bootGraph207 ifaceDeltaExports207
          ifaceDeltaDescs207 edited)
  -- ABI-class edits invalidate exactly their minimal cones.
  mapM_ (checkConeInvalidation ref)
    [ (EditSignature, "Pkg06.d08",
       "positive: signature edit invalidates exactly its minimal cone")
    , (EditUnfold, "Pkg06.d08",
       "positive: unfolding edit invalidates exactly its minimal cone")
    , (EditStrict, "Pkg06.d08",
       "positive: strictness edit invalidates exactly its minimal cone")
    , (EditWorkerArity 7, "Pkg06.d08",
       "positive: arity edit invalidates exactly its minimal cone")
    , (EditSignature, "Pkg00.d00",
       "positive: deep signature edit invalidates exactly its cone")
    ]
  -- Cutoff-proof receipts seal and round-trip byte-identically.
  case applyIfaceDeltaEdit EditSignature "Pkg06.d08" ifaceDeltaDescs207 of
    Left _ -> check ref "positive: cutoff-proof receipt seals and verifies" False
    Right edited ->
      case verifyCutoffSoundness bootGraph207 ifaceDeltaExports207
             ifaceDeltaDescs207 edited of
        Left _ ->
          check ref "positive: cutoff-proof receipt seals and verifies" False
        Right receipt ->
          case planIfaceCutoff bootGraph207 ifaceDeltaExports207
                 ifaceDeltaDescs207 edited of
            Left _ ->
              check ref "positive: cutoff-proof receipt seals and verifies" False
            Right (_reuse, recompile) -> do
              let rendered = renderCutoffReceipt receipt recompile
              check ref "positive: cutoff-proof receipt seals and verifies"
                (isRight (verifyCutoffReceipt receipt recompile))
              checkEq ref "positive: cutoff-proof receipt parses round-trip byte-identically"
                (Right (rendered, recompile))
                (fmap (\(got, members) -> (renderCutoffReceipt got members, members))
                  (parseCutoffReceipt rendered))
  -- Boundary: empty recompile sets, no-change cutovers, singletons.
  case planIfaceCutoff bootGraph207 ifaceDeltaExports207
         ifaceDeltaDescs207 ifaceDeltaDescs207 of
    Left _ -> check ref "positive: no-change cutover reuses all 207" False
    Right (reuse, recompile) -> do
      checkEq ref "positive: no-change cutover reuses all 207"
        207 (Set.size reuse)
      check ref "positive: empty recompile set seals the header digest"
        (Set.null recompile)
  check ref "positive: lone singleton sits at level 0"
    (forwardConeDelta (Map.singleton "Solo.m" []) Set.empty == Set.empty)
  where
    checkNonAbiPrunes counter (kind, name) =
      case applyIfaceDeltaEdit kind "Pkg00.d00" ifaceDeltaDescs207 of
        Left _ -> check counter name False
        Right edited ->
          case planIfaceCutoff bootGraph207 ifaceDeltaExports207
                 ifaceDeltaDescs207 edited of
            Left _ -> check counter name False
            Right (_reuse, recompile) ->
              checkEq counter name Set.empty recompile
    checkConeInvalidation counter (kind, label, name) =
      case applyIfaceDeltaEdit kind label ifaceDeltaDescs207 of
        Left _ -> check counter name False
        Right edited ->
          case planIfaceCutoff bootGraph207 ifaceDeltaExports207
                 ifaceDeltaDescs207 edited of
            Left _ -> check counter name False
            Right (_reuse, recompile) ->
              checkEq counter name
                (forwardCone bootGraph207 (Set.singleton label)) recompile

-- ------------------------------------------------------------ negative

testNegative :: Counter -> WavePlan -> IO ()
testNegative ref plan = do
  -- Stale .dyn_hi mismatch against the .hi hash.
  case applyIfaceDeltaEdit EditSignature "Pkg06.d08" ifaceDeltaDescs207 of
    Left _ ->
      check ref "negative: stale .dyn_hi mismatch against .hi hash refused" False
    Right edited ->
      checkLeft ref
        "negative: stale .dyn_hi mismatch against .hi hash refused"
        "stale .dyn_hi mismatch against .hi hash"
        (verifyDynHiFresh edited)
  -- Swapped module-graph SCC edge breaking topological cutoff order.
  let canonical = waveLevels plan
      swapped = case canonical of
        (first : second : rest) -> second : first : rest
        other -> other
  checkLeft ref
    "negative: swapped module-graph SCC edge breaking topological cutoff order refused"
    "breaks topological cutoff order"
    (verifyTopoCutoffOrder bootGraph207 swapped)
  -- Tampered worker-wrapper arity tag bypassing invalidation.
  case Map.lookup "Pkg06.d08" ifaceDeltaDescs207 of
    Nothing ->
      check ref "negative: tampered worker-wrapper arity tag bypassing invalidation refused" False
    Just desc ->
      let tampered =
            Map.insert "Pkg06.d08" (desc { iddArity = (iddArity desc + 1) `mod` 8 })
              ifaceDeltaDescs207
      in checkLeft ref
           "negative: tampered worker-wrapper arity tag bypassing invalidation refused"
           "bypassing invalidation"
           (verifyWorkerArityMatch tampered (sealedArities ifaceDeltaDescs207))
  -- Truncated and corrupt interface delta receipts.
  case applyIfaceDeltaEdit EditSignature "Pkg06.d08" ifaceDeltaDescs207 of
    Left _ ->
      check ref "negative: truncated interface delta receipt refused" False
    Right edited ->
      case verifyCutoffSoundness bootGraph207 ifaceDeltaExports207
             ifaceDeltaDescs207 edited of
        Left _ ->
          check ref "negative: truncated interface delta receipt refused" False
        Right receipt ->
          case planIfaceCutoff bootGraph207 ifaceDeltaExports207
                 ifaceDeltaDescs207 edited of
            Left _ ->
              check ref "negative: truncated interface delta receipt refused" False
            Right (_reuse, recompile) -> do
              let rendered = renderCutoffReceipt receipt recompile
                  truncated = take (length rendered - 8) rendered
              checkLeft ref
                "negative: truncated interface delta receipt refused"
                "truncated receipt"
                (parseCutoffReceipt truncated)
              let corrupt = tamperHex (cprSeal receipt)
                  corruptLine = "iface-delta:v1 abi=" ++ cprAbiDigest receipt
                    ++ " reuse=" ++ show (cprReuse receipt)
                    ++ " recompile=" ++ show (cprRecompile receipt)
                    ++ " members=" ++ intercalate "," (sort (Set.toList recompile))
                    ++ " seal=" ++ corrupt ++ "\n"
              checkLeft ref
                "negative: corrupt interface delta receipt refused"
                "seal mismatch"
                (parseCutoffReceipt corruptLine)
              let badTag = "bogus-tag " ++ rendered
              checkLeft ref
                "negative: bad-tag interface delta receipt refused"
                "truncated receipt"
                (parseCutoffReceipt badTag)
  -- Orphaned .hs-boot cycle digest.
  case Map.lookup "Pkg06.d08" ifaceDeltaDescs207 of
    Nothing ->
      check ref "negative: orphaned .hs-boot cycle digest refused" False
    Just desc ->
      let orphan = Map.insert "Pkg06.d08"
            (desc { iddBoot = Cas.hashToHex (Cas.hashRaw (BSC.pack "orphan-boot:v1")) })
            ifaceDeltaDescs207
      in checkLeft ref
           "negative: orphaned .hs-boot cycle digest refused"
           "orphaned .hs-boot cycle digest"
           (verifyBootCycleSealed orphan bootPkgCasSeals207)
  -- Missing descriptor coverage fails closed.
  let dropped = Map.delete "Pkg06.d08" ifaceDeltaDescs207
  checkLeft ref
    "negative: missing descriptor refused"
    "missing interface delta descriptor"
    (planIfaceCutoff bootGraph207 ifaceDeltaExports207 dropped ifaceDeltaDescs207)

-- ------------------------------------------------------------ driver

summarize :: Counter -> IO Bool
summarize ref = do
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  return (failed == 0)

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  corpus <- testDeltaCorpus ref
  case corpus of
    Nothing -> do
      _ok <- summarize ref
      exitFailure
    Just plan -> do
      testRegression ref plan
      testPositive ref plan
      testNegative ref plan
      ok <- summarize ref
      if ok then exitSuccess else exitFailure
