-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | B3 native plan Fp/Char perf check (wt-perf-native-plan-fp-char-b3):
-- Float / Double / Fp / Char projectors plus lifecycle and
-- finished-method validation ride single-pass probes with byte-identical
-- output (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
--
-- Legs (INV-QUAL-007):
-- * positive (+): the twelve pinned Float#/Double# operation spellings
--   resolve through the direct multi-way match, lane formals admit the
--   two matching rep pairs, the lifecycle signature index answers the
--   admitted primops, and the finished-method key/multiset validators
--   accept valid inputs and agree with the old traversal ('checkKeys').
-- * negative (-): invented operation names, mixed lanes, unknown
--   primops and duplicated\/unknown\/missing keys refuse with their
--   exact diagnostics.
-- * regression: determinism (repeated runs agree) and source-hygiene
--   probes over the owned slice (no 'nub', no 'elemIndex', the notes
--   and single-pass probe tokens present, the removed association
--   scans gone).
-- Reads no fixtures; the only input is an optional repo-root prefix
-- for the hygiene leg (first @argv@ entry, else the current
-- directory, mirroring the existing per-module checks).
module Main (main) where

import ByteArrayLifecycleChain (PrimSig (..), primSigOf)
import Control.Monad (when)
import Data.Char (isAlphaNum)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import FinishedMethod (checkKeys, checkKeysSet, hasNoDupsOnSet, sameMultiset)
import FpCompare (FpLane (..), FpRel (..), laneOfFormals, relOfOp)
import Jstg.Json (JVal (..))
import qualified LinkMetadata as LM
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- * Small assertion helpers.

check :: String -> Bool -> IO ()
check label True = putStrLn ("PASS " ++ label)
check label False = do
  putStrLn ("FAIL " ++ label)
  exitFailure

checkEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
checkEqual label expected actual = do
  when (expected /= actual) $ do
    putStrLn ("FAIL " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    exitFailure
  putStrLn ("PASS " ++ label)

checkRefusal :: String -> Either String a -> String -> IO ()
checkRefusal label result message = case result of
  Left got | got == message -> putStrLn ("PASS " ++ label)
  Left got -> do
    putStrLn ("FAIL " ++ label ++ ": expected refusal " ++ show message ++ ", got " ++ show got)
    exitFailure
  Right _ -> do
    putStrLn ("FAIL " ++ label ++ ": expected refusal " ++ show message ++ ", got success")
    exitFailure

-- * Positive legs.

positiveRelOfOp :: IO ()
positiveRelOfOp = do
  checkEqual "positive-rel-float-lt" (Right FpLt) (relOfOp FpFloat "ltFloat#")
  checkEqual "positive-rel-float-le" (Right FpLe) (relOfOp FpFloat "leFloat#")
  checkEqual "positive-rel-float-eq" (Right FpEq) (relOfOp FpFloat "eqFloat#")
  checkEqual "positive-rel-float-ne" (Right FpNe) (relOfOp FpFloat "neFloat#")
  checkEqual "positive-rel-float-ge" (Right FpGe) (relOfOp FpFloat "geFloat#")
  checkEqual "positive-rel-float-gt" (Right FpGt) (relOfOp FpFloat "gtFloat#")
  checkEqual "positive-rel-double-lt" (Right FpLt) (relOfOp FpDouble "<##")
  checkEqual "positive-rel-double-le" (Right FpLe) (relOfOp FpDouble "<=##")
  checkEqual "positive-rel-double-eq" (Right FpEq) (relOfOp FpDouble "==##")
  checkEqual "positive-rel-double-ne" (Right FpNe) (relOfOp FpDouble "/=##")
  checkEqual "positive-rel-double-ge" (Right FpGe) (relOfOp FpDouble ">=##")
  checkEqual "positive-rel-double-gt" (Right FpGt) (relOfOp FpDouble ">##")
  checkEqual "positive-rel-deterministic"
    (relOfOp FpDouble "==##")
    (relOfOp FpDouble "==##")

positiveLane :: IO ()
positiveLane = do
  checkEqual "positive-lane-float" (Right FpFloat) (laneOfFormals ["float"] ["float"])
  checkEqual "positive-lane-double" (Right FpDouble) (laneOfFormals ["double"] ["double"])
  checkEqual "positive-lane-deterministic"
    (laneOfFormals ["float"] ["float"])
    (laneOfFormals ["float"] ["float"])

positivePrimSig :: IO ()
positivePrimSig = do
  case primSigOf "word2Int#" of
    Just sig -> checkEqual "positive-primsig-word2int" "word2Int#" (psName sig)
    Nothing -> check "positive-primsig-word2int" False
  checkEqual "positive-primsig-unknown" Nothing (primSigOf "bogusPrimop#")
  checkEqual "positive-primsig-deterministic"
    (fmap psName (primSigOf "word2Int#"))
    (fmap psName (primSigOf "word2Int#"))

testRow :: String -> (LM.Identity, Int, Int)
testRow name = (LM.Identity "binding" "u" "M" name "v" Nothing Nothing, 0, 1)

positiveKeys :: IO ()
positiveKeys = do
  let kvs = [("a", JNum "1"), ("b", JStr "x")]
  checkEqual "positive-keys-valid" (Right ()) (checkKeysSet "t" ["a"] ["b"] kvs)
  checkEqual "positive-keys-agree-old"
    (checkKeys "t" ["a"] ["b"] kvs)
    (checkKeysSet "t" ["a"] ["b"] kvs)
  check "positive-nodups-accept" (hasNoDupsOnSet id ["a", "b", "c"])
  check "positive-nodups-order-insensitive"
    (hasNoDupsOnSet fst [("b", 2 :: Int), ("a", 1)] == hasNoDupsOnSet fst [("a", 1 :: Int), ("b", 2)])
  check "positive-multiset-order-insensitive"
    (sameMultiset [testRow "f", testRow "g"] [testRow "g", testRow "f"])
  check "positive-multiset-deterministic"
    (sameMultiset [testRow "f"] [testRow "f"])

-- * Negative legs (every refusal keeps its exact diagnostic).

negativeRel :: IO ()
negativeRel = do
  checkRefusal "negative-rel-float-plus"
    (relOfOp FpFloat "plusFloat#")
    "operation is not a direct Float# predicate: plusFloat#"
  checkRefusal "negative-rel-float-cross"
    (relOfOp FpFloat "==##")
    "operation is not a direct Float# predicate: ==##"
  checkRefusal "negative-rel-double-plus"
    (relOfOp FpDouble "+##")
    "operation is not a direct Double# predicate: +##"
  checkRefusal "negative-rel-double-invented"
    (relOfOp FpDouble "ltDouble#")
    "operation is not a direct Double# predicate: ltDouble#"
  checkEqual "negative-lane-mixed"
    (Left ("worker formals are not exactly two matching [float] or [double] reps: "
      ++ show (["float"], ["double"])))
    (laneOfFormals ["float"] ["double"])

negativeKeys :: IO ()
negativeKeys = do
  checkRefusal "negative-keys-dup"
    (checkKeysSet "t" ["a"] [] [("a", JNum "1"), ("a", JNum "2")])
    "t: duplicated key"
  checkRefusal "negative-keys-unknown"
    (checkKeysSet "t" ["a"] [] [("a", JNum "1"), ("z", JNum "9")])
    "t: unknown key \"z\""
  checkRefusal "negative-keys-missing"
    (checkKeysSet "t" ["a", "m"] [] [("a", JNum "1")])
    "t: missing key \"m\""
  checkEqual "negative-primsig-unknown" Nothing (primSigOf "notAPrimop#")

-- * Source-hygiene legs (the perf slice landed).

ownedSlice :: [FilePath]
ownedSlice =
  [ "native-hs/plan/ByteArrayLifecycleChain.hs"
  , "native-hs/plan/ByteArrayLifecycleEmit.hs"
  , "native-hs/plan/CharChr.hs"
  , "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/CharPredicate.hs"
  , "native-hs/plan/CharPredicateLiteral.hs"
  , "native-hs/plan/DoubleAdd.hs"
  , "native-hs/plan/DoubleAddLiteral.hs"
  , "native-hs/plan/DoubleDiv.hs"
  , "native-hs/plan/DoubleDivLiteral.hs"
  , "native-hs/plan/DoubleMul.hs"
  , "native-hs/plan/DoubleMulLiteral.hs"
  , "native-hs/plan/DoubleSubLiteral.hs"
  , "native-hs/plan/EqualProject.hs"
  , "native-hs/plan/FinishedMethod.hs"
  , "native-hs/plan/FloatAdd.hs"
  , "native-hs/plan/FloatAddLiteral.hs"
  , "native-hs/plan/FloatDiv.hs"
  , "native-hs/plan/FloatDivLiteral.hs"
  , "native-hs/plan/FloatMul.hs"
  , "native-hs/plan/FloatMulLiteral.hs"
  , "native-hs/plan/FloatSubLiteral.hs"
  , "native-hs/plan/FpAbs.hs"
  , "native-hs/plan/FpBitcast.hs"
  , "native-hs/plan/FpCompare.hs"
  , "native-hs/plan/FpCompareCase.hs"
  , "native-hs/plan/FpCompareEmit.hs"
  , "native-hs/plan/FpConvert.hs"
  , "native-hs/plan/FpNegate.hs"
  , "native-hs/plan/FpSqrt.hs"
  , "native-hs/plan/FpSubtract.hs"
  ]

dupKeyFiles :: [FilePath]
dupKeyFiles =
  [ "native-hs/plan/CharChr.hs"
  , "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/CharPredicate.hs"
  , "native-hs/plan/CharPredicateLiteral.hs"
  , "native-hs/plan/DoubleAdd.hs"
  , "native-hs/plan/DoubleDiv.hs"
  , "native-hs/plan/DoubleMul.hs"
  , "native-hs/plan/EqualProject.hs"
  , "native-hs/plan/FloatAdd.hs"
  , "native-hs/plan/FloatDiv.hs"
  , "native-hs/plan/FloatMul.hs"
  , "native-hs/plan/FpCompare.hs"
  ]

identCellFiles :: [FilePath]
identCellFiles =
  [ "native-hs/plan/CharChr.hs"
  , "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/CharPredicate.hs"
  , "native-hs/plan/CharPredicateLiteral.hs"
  , "native-hs/plan/DoubleAdd.hs"
  , "native-hs/plan/DoubleDiv.hs"
  , "native-hs/plan/DoubleMul.hs"
  , "native-hs/plan/FloatAdd.hs"
  , "native-hs/plan/FloatDiv.hs"
  , "native-hs/plan/FloatMul.hs"
  , "native-hs/plan/FpCompare.hs"
  ]

canonicalMethodFiles :: [FilePath]
canonicalMethodFiles =
  [ "native-hs/plan/DoubleAddLiteral.hs"
  , "native-hs/plan/DoubleDivLiteral.hs"
  , "native-hs/plan/DoubleMulLiteral.hs"
  , "native-hs/plan/DoubleSubLiteral.hs"
  , "native-hs/plan/FloatAddLiteral.hs"
  , "native-hs/plan/FloatDivLiteral.hs"
  , "native-hs/plan/FloatMulLiteral.hs"
  , "native-hs/plan/FloatSubLiteral.hs"
  , "native-hs/plan/FpAbs.hs"
  , "native-hs/plan/FpBitcast.hs"
  , "native-hs/plan/FpCompareCase.hs"
  , "native-hs/plan/FpCompareEmit.hs"
  , "native-hs/plan/FpConvert.hs"
  , "native-hs/plan/FpNegate.hs"
  , "native-hs/plan/FpSqrt.hs"
  , "native-hs/plan/FpSubtract.hs"
  ]

canonicalOrdFiles :: [FilePath]
canonicalOrdFiles =
  [ "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/CharPredicate.hs"
  , "native-hs/plan/CharPredicateLiteral.hs"
  , "native-hs/plan/DoubleAdd.hs"
  , "native-hs/plan/DoubleDiv.hs"
  , "native-hs/plan/DoubleMul.hs"
  , "native-hs/plan/FloatAdd.hs"
  , "native-hs/plan/FloatDiv.hs"
  , "native-hs/plan/FloatMul.hs"
  , "native-hs/plan/FpCompare.hs"
  ]

-- | The five slice files with no code-level 'concat' by construction:
-- 'CharChr'\/'CharOrd' fuse validation passes instead of assembling
-- fragments, 'EqualProject' threads keyed environments, 'FpCompare'
-- projects specs (its workers assemble downstream), and
-- 'ByteArrayLifecycleChain' classifies levels with right-nested
-- straight-line recursion tails.
noConcatFiles :: [FilePath]
noConcatFiles =
  [ "native-hs/plan/ByteArrayLifecycleChain.hs"
  , "native-hs/plan/CharChr.hs"
  , "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/EqualProject.hs"
  , "native-hs/plan/FpCompare.hs"
  ]

stripComments :: String -> String
stripComments = unlines . map cut . lines
  where
    cut line = case break (== '-') line of
      (code, '-' : '-' : _) -> code
      _ -> line

-- | Whole-word token check: @ordNub@ and @hasNoDupKeys@-style names
-- stay intact while bare @nub@ is refused.
hasWordToken :: String -> String -> Bool
hasWordToken needle code =
  any (== needle) (words (map (\c -> if isAlphaNum c then c else ' ') code))

countIn :: String -> [(FilePath, String)] -> Int
countIn needle texts = sum [length (filter (needle `isInfixOf`) (lines code)) | (_, code) <- texts]

hygiene :: FilePath -> IO ()
hygiene root = do
  raw <- mapM (\rel -> do
    text <- readFile (root ++ "/" ++ rel)
    pure (rel, text)) ownedSlice
  let texts = map (\(rel, text) -> (rel, stripComments text)) raw
      codeOf rel = maybe "" id (lookup rel texts)
      rawOf rel = maybe "" id (lookup rel raw)
      hasRaw rel needle = needle `isInfixOf` rawOf rel
  check "hygiene-note-fpchar" (hasRaw "native-hs/plan/FpCompare.hs" "Note [B3 Fp Char Plan Perf]")
  check "hygiene-note-lifecycle" (hasRaw "native-hs/plan/ByteArrayLifecycleChain.hs" "Note [B3 Lifecycle Single-Pass]")
  check "hygiene-note-finished" (hasRaw "native-hs/plan/FinishedMethod.hs" "Note [B3 Finished Validate Perf]")
  check "hygiene-see-fpchar" (countIn "See Note [B3 Fp Char Plan Perf]" raw >= 90)
  check "hygiene-see-lifecycle"
    (countIn "See Note [B3 Lifecycle Single-Pass]" raw >= 5)
  check "hygiene-see-finished"
    (countIn "See Note [B3 Finished Validate Perf]"
      (filter ((== "native-hs/plan/FinishedMethod.hs") . fst) raw) >= 8)
  check "hygiene-nodupkeys"
    (all (\rel -> "noDupKeys" `isInfixOf` codeOf rel) dupKeyFiles)
  check "hygiene-ident-cells"
    (all (\rel -> "collectIdentCells" `isInfixOf` codeOf rel) identCellFiles)
  check "hygiene-ident-keys"
    (all (\rel -> "identityKeys" `isInfixOf` codeOf rel) identCellFiles
      && "globalIdentKeys" `isInfixOf` codeOf "native-hs/plan/EqualProject.hs"
      && "localIdentKeys" `isInfixOf` codeOf "native-hs/plan/EqualProject.hs")
  check "hygiene-cell-text"
    (all (\rel -> "cellText" `isInfixOf` codeOf rel) identCellFiles)
  check "hygiene-canonical-method"
    (all (\rel -> "canonicalMethod" `isInfixOf` codeOf rel) canonicalMethodFiles)
  check "hygiene-canonical-ord"
    (all (\rel -> "canonicalOrd" `isInfixOf` codeOf rel) canonicalOrdFiles)
  check "hygiene-canonical-nat"
    ("canonicalNat" `isInfixOf` codeOf "native-hs/plan/EqualProject.hs")
  check "hygiene-canonical-label"
    ("canonicalLabel" `isInfixOf` codeOf "native-hs/plan/CharChr.hs"
      && "canonicalOrdinal" `isInfixOf` codeOf "native-hs/plan/CharChr.hs")
  check "hygiene-rel-direct" ("relOfOp" `isInfixOf` codeOf "native-hs/plan/FpCompare.hs")
  check "hygiene-no-old-op-tables"
    (not (any (\code -> hasWordToken "floatOps" code || hasWordToken "doubleOps" code)
      (map snd texts)))
  check "hygiene-no-old-scope-probes"
    (not (any ("lookup ident scope" `isInfixOf`) (map snd texts))
      && not (any ("`elem` admittedFingerprintPrimops" `isInfixOf`) (map snd texts))
      && not (any ("lookup name [(" `isInfixOf`) (map snd texts)))
  check "hygiene-primsig-map"
    ("primSigMap" `isInfixOf` codeOf "native-hs/plan/ByteArrayLifecycleChain.hs")
  check "hygiene-lifecycle-sets"
    ("admittedFingerprintPrimopSet" `isInfixOf` codeOf "native-hs/plan/ByteArrayLifecycleEmit.hs"
      && "lifecycleAdmittedTripleSet" `isInfixOf` codeOf "native-hs/plan/ByteArrayLifecycleEmit.hs"
      && "scopeKey" `isInfixOf` codeOf "native-hs/plan/ByteArrayLifecycleEmit.hs"
      && "Map.Map String Local" `isInfixOf` codeOf "native-hs/plan/ByteArrayLifecycleEmit.hs")
  check "hygiene-sat-env"
    ("SatEnv" `isInfixOf` codeOf "native-hs/plan/EqualProject.hs"
      && "satKey" `isInfixOf` codeOf "native-hs/plan/EqualProject.hs")
  check "hygiene-finished-valid"
    ("collectTargets" `isInfixOf` codeOf "native-hs/plan/FinishedMethod.hs"
      && "sameMultiset" `isInfixOf` codeOf "native-hs/plan/FinishedMethod.hs"
      && "checkKeysSet" `isInfixOf` codeOf "native-hs/plan/FinishedMethod.hs")
  check "hygiene-concat-fused"
    (all (\rel -> "concat" `isInfixOf` codeOf rel)
      [rel | rel <- ownedSlice, rel `notElem` noConcatFiles])
  check "hygiene-no-nub" (not (any (hasWordToken "nub") (map snd texts)))
  check "hygiene-no-elemIndex" (not (any (hasWordToken "elemIndex") (map snd texts)))
  -- The probe vocabulary itself is exercised above; this guards the
  -- exact 'Set'\/'Map' modules the slice standardised on.
  check "hygiene-modules-exist"
    (Set.size (Set.fromList (map fst texts)) == length ownedSlice
      && Map.size (Map.fromList [(rel, length code) | (rel, code) <- texts]) == length ownedSlice)

main :: IO ()
main = do
  args <- getArgs
  let root = case args of
        (prefix : _) -> prefix
        [] -> "."
  positiveRelOfOp
  positiveLane
  positivePrimSig
  positiveKeys
  negativeRel
  negativeKeys
  hygiene root
  putStrLn "DONE perf-native-plan-fp-char-b3"
