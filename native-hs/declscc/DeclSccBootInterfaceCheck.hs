-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the @.hs-boot@ interface SCC breaker and
-- incremental re-export cutoff.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a mutually-recursive @A <-> B@ pair used to plan as
--   one refused dependency cycle, and an implementation-only @.hs@
--   edit used to invalidate the whole downstream cone under coarse
--   content-keyed invalidation; with the @B.hs-boot@ SOURCE breaker
--   the same pair plans two deterministic waves (@[B]@ then @[A]@)
--   while a body-only edit recompiles exactly the edited module (a
--   strict subset of the coarse cone);
-- * positive (+): SOURCE edges cut before planning while ordinary
--   edges keep their order; matching boot signatures seal the boot
--   hash; declaration order never moves the seal; boot-hash moves
--   invalidate exactly the edited module plus its downstream cone
--   (boundary: the empty graph plans zero waves, lone singletons sit
--   at level 0, a SOURCE self-edge breaks cleanly, no-change plans
--   recompile exactly the edited module alone);
-- * negative (-): @.hs-boot@ signature mismatches against the
--   defining @.hs@, missing signatures and types, orphan @.hs-boot@
--   files without @.hs@, un-broken SOURCE-less mutual cycles,
--   self-loops, unknown dependency targets, tampered ABI digests
--   (non-hex and truncated), empty module names, unknown boot
--   modules, and inverted schedules all fail closed loudly, never
--   scheduling suspect work or sealing a suspect cutover.
--
-- See Note [Hs-Boot Interface Cutoff] in 'DeclSccBootInterface'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 120 "$PINNED_GHC" --make -O1 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccBootInterfaceCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-hsboot-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-hsboot-check"
-- > timeout -k 5 60 "$BUILD_ROOT/native-cli/bin/declscc-hsboot-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DeclSccBootInterface
import DeclSccWaveScheduler (WavePlan, waveCount, waveLevels)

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

-- | One 64-hex digest per marker character: the marker folds into a
-- lowercase hex tail, so distinct markers digest distinctly while
-- every digest passes 'checkSha256Hex'.
hashOf :: Char -> String
hashOf c = replicate 63 '0' ++ [hexTail c]
  where
    hexTail ch
      | ch >= '0' && ch <= '9' = ch
      | ch >= 'a' && ch <= 'f' = ch
      | otherwise = toEnum (fromEnum 'a' + fromEnum ch `mod` 6)

-- | @A@ imports @B@ normally, @B.hs-boot@ breaks the back edge via
-- @{-# SOURCE #-}@: the SOURCE-cut graph is @A -> B@.
mutualGraph :: ModuleDepGraph
mutualGraph = ModuleDepGraph (Map.fromList
  [ ("A", [SourceEdge "B" False])
  , ("B", [SourceEdge "A" True])
  ])

-- | The same pair with no SOURCE breaker: an un-broken mutual
-- cycle, refused loudly.
unbrokenGraph :: ModuleDepGraph
unbrokenGraph = ModuleDepGraph (Map.fromList
  [ ("A", [SourceEdge "B" False])
  , ("B", [SourceEdge "A" False])
  ])

-- | The abstract @B.hs-boot@ interface node.
bootB :: BootIfaceFile
bootB = BootIfaceFile "B" [BootData "T", BootSig "f" "Int -> Int"]

-- | The defining @B.hs@ signatures and types.
implSigsB :: Map String String
implSigsB = Map.fromList [("f", "Int -> Int")]

implDataB :: Set.Set String
implDataB = Set.singleton "T"

-- ------------------------------------------------------------ groups

testPlan :: Counter -> IO (Maybe WavePlan)
testPlan ref = do
  checkEq ref "SOURCE edges listed exactly"
    [("B", "A")] (sourceEdgesOf mutualGraph)
  checkEq ref "SOURCE cut keeps only the ordinary edge"
    (Map.fromList [("A", ["B"]), ("B", [])]) (cutSourceEdges mutualGraph)
  case planBootModuleWaves mutualGraph of
    Left msg -> do
      check ref "mutual pair plans two waves" False
      hPutStrLn stderr ("  " ++ msg)
      return Nothing
    Right plan -> do
      check ref "mutual pair plans two waves" True
      checkEq ref "mutual pair wave count" 2 (waveCount plan)
      checkEq ref "boot module plans first"
        ["B"] (case waveLevels plan of
          (w : _) -> w
          [] -> [])
      checkEq ref "importer plans second"
        ["A"] (case waveLevels plan of
          (_ : w : _) -> w
          _ -> [])
      check ref "canonical boot schedule verifies"
        (isRight (verifyBootModuleSchedule plan mutualGraph))
      return (Just plan)

testBoundary :: Counter -> IO ()
testBoundary ref = do
  case planBootModuleWaves (ModuleDepGraph Map.empty) of
    Left _ -> check ref "empty graph plans zero waves" False
    Right plan ->
      checkEq ref "empty graph plans zero waves" 0 (waveCount plan)
  case planBootModuleWaves
         (ModuleDepGraph (Map.singleton "Solo" [])) of
    Left _ -> check ref "lone singleton sits at level 0" False
    Right plan ->
      checkEq ref "lone singleton sits at level 0"
        [["Solo"]] (waveLevels plan)
  case planBootModuleWaves (ModuleDepGraph (Map.fromList
         [ ("S", [SourceEdge "S" True])
         ])) of
    Left _ -> check ref "SOURCE self-edge breaks cleanly" False
    Right plan ->
      checkEq ref "SOURCE self-edge breaks cleanly"
        [["S"]] (waveLevels plan)

testRegression :: Counter -> WavePlan -> IO ()
testRegression ref plan = do
  -- REGRESSION: the uncut pair is one refused dependency cycle; the
  -- SOURCE breaker turns it into two deterministic waves.
  checkLeft ref "regression: uncut mutual pair is a refused cycle"
    "cyclic" (planBootModuleWaves unbrokenGraph)
  checkEq ref "regression: SOURCE breaker plans deterministic waves"
    [["B"], ["A"]] (waveLevels plan)
  check ref "regression: cut schedule verifies deterministic"
    (isRight (verifyBootModuleSchedule plan mutualGraph))
  -- REGRESSION: coarse content-keyed invalidation recompiles the
  -- whole downstream cone for a body-only edit, while the
  -- interface-hash cutoff recompiles exactly the edited module.
  let oldBoot = hashOf 'b'
      newBoot = hashOf 'b'
      oldBody = hashOf 'x'
      newBody = hashOf 'y'
      downstream = Set.fromList ["A"]
  checkEq ref "regression: body-only edit recompiles exactly the leaf"
    (Right (Set.singleton "B"))
    (planBootInvalidation oldBoot newBoot oldBody newBody downstream "B")
  let coarse = Set.insert "B" downstream
  case planBootInvalidation oldBoot newBoot oldBody newBody downstream "B" of
    Right exact ->
      check ref "regression: granular cutoff is a strict subset of coarse"
        (Set.size exact < Set.size coarse)
    Left _ ->
      check ref "regression: granular cutoff is a strict subset of coarse" False

testPositive :: Counter -> WavePlan -> IO ()
testPositive ref _ = do
  case verifyBootConsistency bootB implSigsB implDataB of
    Left _ -> check ref "positive: matching boot signatures seal" False
    Right seal -> do
      check ref "positive: matching boot signatures seal" True
      checkEq ref "positive: seal names the defining module"
        "B" (bsModule seal)
      check ref "positive: sealed digest is well-formed hex"
        (isRight (checkSha256Hex (bsIfaceHash seal)))
  let reordered = BootIfaceFile "B" [BootSig "f" "Int -> Int", BootData "T"]
  checkEq ref "positive: declaration order never moves the seal"
    (bootIfaceHash bootB) (bootIfaceHash reordered)
  check ref "positive: owned boot file is not an orphan"
    (verifyBootOrphan (Set.fromList ["A", "B"]) bootB == Right ())
  let downstream = Set.fromList ["A"]
  checkEq ref "positive: no-change plan recompiles exactly the edited module"
    (Right (Set.singleton "B"))
    (planBootInvalidation (hashOf 'b') (hashOf 'b') (hashOf 'x') (hashOf 'x') downstream "B")
  checkEq ref "positive: boot-hash move invalidates exactly the cone"
    (Right (Set.fromList ["A", "B"]))
    (planBootInvalidation (hashOf 'b') (hashOf 'c') (hashOf 'x') (hashOf 'x') downstream "B")
  case verifyBootCutover mutualGraph
         (Map.singleton "B" bootB)
         (Set.fromList ["A", "B"])
         (Map.fromList [("A", Map.empty), ("B", implSigsB)])
         (Map.fromList [("A", Set.empty), ("B", implDataB)]) of
    Left _ -> check ref "positive: end-to-end cutover seals both waves" False
    Right seals -> do
      check ref "positive: end-to-end cutover seals both waves" True
      checkEq ref "positive: cutover seals exactly the boot owner"
        ["B"] [bsModule seal | seal <- seals]

testNegative :: Counter -> WavePlan -> IO ()
testNegative ref _ = do
  let driftBoot = BootIfaceFile "B" [BootData "T", BootSig "f" "Bool -> Bool"]
  checkLeft ref "negative: boot signature mismatch refused"
    "mismatch" (verifyBootConsistency driftBoot implSigsB implDataB)
  let unsignedBoot = BootIfaceFile "B" [BootSig "g" "Int"]
  checkLeft ref "negative: boot signature without implementation refused"
    "no implementation" (verifyBootConsistency unsignedBoot implSigsB implDataB)
  let typelessBoot = BootIfaceFile "B" [BootData "Ghost"]
  checkLeft ref "negative: boot data without implementation refused"
    "no implementation" (verifyBootConsistency typelessBoot implSigsB implDataB)
  checkLeft ref "negative: orphan .hs-boot without .hs refused"
    "orphan" (verifyBootOrphan (Set.singleton "A") bootB)
  checkLeft ref "negative: un-broken SOURCE-less mutual cycle refused"
    "un-broken" (planBootModuleWaves unbrokenGraph)
  checkLeft ref "negative: self-loop refused"
    "un-broken" (planBootModuleWaves
      (ModuleDepGraph (Map.singleton "S" [SourceEdge "S" False])))
  checkLeft ref "negative: unknown dependency refused"
    "missing dependency" (planBootModuleWaves
      (ModuleDepGraph (Map.singleton "X" [SourceEdge "Ghost" False])))
  checkLeft ref "negative: non-hex ABI digest refused"
    "not hex" (checkSha256Hex (replicate 64 'z'))
  checkLeft ref "negative: truncated ABI digest refused"
    "wrong length" (checkSha256Hex "abc")
  checkLeft ref "negative: tampered boot digest refused"
    "not hex" (planBootInvalidation
      (replicate 64 'z') (hashOf 'b') (hashOf 'x') (hashOf 'x')
      (Set.singleton "A") "B")
  checkLeft ref "negative: empty module name refused"
    "empty module" (planBootInvalidation
      (hashOf 'b') (hashOf 'b') (hashOf 'x') (hashOf 'x')
      (Set.singleton "A") "")
  checkLeft ref "negative: boot file for unknown module refused"
    "unknown module" (verifyBootCutover mutualGraph
      (Map.singleton "Ghost" bootB)
      (Set.fromList ["A", "B", "Ghost"])
      (Map.fromList [("Ghost", implSigsB)])
      (Map.fromList [("Ghost", implDataB)]))
  checkLeft ref "negative: missing implementation signatures refused"
    "no implementation signatures" (verifyBootCutover mutualGraph
      (Map.singleton "B" bootB)
      (Set.fromList ["A", "B"])
      Map.empty
      (Map.fromList [("B", implDataB)]))
  let flipped = ModuleDepGraph (Map.fromList
        [ ("A", [])
        , ("B", [SourceEdge "A" False])
        ])
  case planBootModuleWaves flipped of
    Left _ -> check ref "negative: inverted schedule refused" False
    Right badPlan ->
      checkLeft ref "negative: inverted schedule refused"
        "strictly earlier" (verifyBootModuleSchedule badPlan mutualGraph)
  check ref "negative: intact digest accepted"
    (checkSha256Hex (hashOf 'd') == Right ())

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
  putStrLn ("DeclSccBootInterfaceCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure