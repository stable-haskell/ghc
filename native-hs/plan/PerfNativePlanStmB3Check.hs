-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | B3 performance/behavior check for the native plan STM/algebraic/
-- lexical lowering slice.
--
-- The slice replaces quadratic 'nub', nested 'elem'/'notElem' scans,
-- left-nested '(++)' folds and repeated table scans with strict
-- 'Set'/'Map' indexes, difference-list accumulation and fused
-- single-pass lowering (see @Note [B3 Native Plan Stm Perf]@ in the
-- owned modules). This check pins that contract:
--
-- * property legs prove the indexed helpers agree exactly with the
--   reference list operations they replace (order, duplicates and
--   refusal behavior included) on seeded inputs;
-- * table legs drive the real 'mkMainTables'/'mainTablesConIndex'
--   and 'mkMainContext'/'mainContextConIndex' entry points over
--   synthetic documents (agreement, resolution order and every
--   refusal path);
-- * timing legs bound scaling on synthetic inputs (sub-quadratic
--   growth plus a head-to-head facts-fold comparison);
-- * refusal legs cover missing, duplicated and ambiguous rows.
--
-- No fixture, network or flag is involved; output is deterministic.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure)

import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstConstructor (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstLiteral (..)
  , AstRep (..)
  , ConstructorLayout (..)
  , Entity (..)
  )
import ModuleLexicalThunkPlan
  ( LexicalCapture (..)
  , LexicalCase (..)
  , LexicalLiteral (..)
  , LexicalThunk (..)
  , allUniqueOn
  , censusBanks
  , factsD
  , firstWinsIx
  , lookupLocal
  , lookupLocalIx
  , ordNubOn
  , scopeIxExtend
  , scopeIxFrom
  )
import ModuleStmMainLower (ordNubLastOn)
import ModuleStmMainContext (mainContextConIndex, mkMainContext)
import ModuleStmMainTables (mainTablesConIndex, mkMainTables)

-- | Deterministic linear congruential stream (no randomness source).
lcg :: Int -> [Int]
lcg seed = drop 1 (iterate (\x -> (1103515245 * x + 12345) `mod` 2147483648) seed)

-- | One named leg: prints PASS/FAIL and returns the verdict.
leg :: String -> Bool -> IO Bool
leg name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- | Time an IO action in seconds (CPU time).
timed :: IO Int -> IO (Int, Double)
timed action = do
  start <- getCPUTime
  result <- action >>= evaluate
  end <- getCPUTime
  return (result, fromInteger (end - start) / 1.0e12)

mkIdent :: String -> AstIdent
mkIdent name = AstIdent BindingEntity (Just "u") (Just "M") "v" name Nothing Nothing

mkConIdent :: String -> AstIdent
mkConIdent name = AstIdent ConstructorEntity (Just "u") (Just "M") "d" name Nothing Nothing

mkCapture :: Int -> LexicalCapture
mkCapture n
  | n `mod` 7 == 6 = LexicalCapture (mkIdent ("c" ++ show n)) [AstRep "addr"]
  | even n = LexicalCapture (mkIdent ("c" ++ show n)) [AstRep "int"]
  | otherwise = LexicalCapture (mkIdent ("c" ++ show n)) [AstRep "lifted"]

mkThunk :: Int -> LexicalThunk
mkThunk n = LexicalThunk (mkIdent ("t" ++ show n)) [n] [] (AstLit (StringLiteral "ab"))

-- | Reference last-occurrence-order dedup (the old fold's semantics).
refNubLast :: Eq a => [a] -> [a]
refNubLast = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | Seeded integer inputs with controlled duplication.
seeded :: Int -> Int -> [Int]
seeded n k = take n (map (`mod` k) (lcg (7 * n + k + 1)))

propOrdNub :: IO Bool
propOrdNub = do
  let inputs = [seeded n k | n <- [0, 1, 2, 5, 64, 500, 2000], k <- [1, 3, 7, 251]]
      ok = all (\xs -> ordNubOn show xs == nub xs) inputs
        && all (\xs -> length (ordNubOn show xs) == Set.size (Set.fromList (map show xs))) inputs
  leg "ordNubOn matches nub order" ok

propUnique :: IO Bool
propUnique = do
  let inputs = [seeded n k | n <- [0, 1, 2, 5, 64, 500, 2000], k <- [1, 3, 7, 251]]
      ok = all (\xs -> allUniqueOn show xs == (nub xs == xs)) inputs
  leg "allUniqueOn matches nub-identity" ok

propNubLast :: IO Bool
propNubLast = do
  let inputs = [seeded n k | n <- [0, 1, 2, 5, 64, 500, 2000], k <- [1, 3, 7, 251]]
      ok = all (\xs -> ordNubLastOn show xs == refNubLast xs) inputs
  leg "ordNubLastOn matches foldr-nub order" ok

propCensus :: IO Bool
propCensus = do
  let caps = map mkCapture [1 .. 2000]
      (ni, nr, no) = censusBanks caps
      refN p = length (filter p caps)
      ok = ni == refN (\c -> captureReps c == [AstRep "int"])
        && nr == refN (\c -> captureReps c == [AstRep "lifted"])
        && no == refN (\c -> captureReps c /= [AstRep "int"] && captureReps c /= [AstRep "lifted"])
        && no > 0
  leg "censusBanks matches triple filter counts" ok

propFirstWins :: IO Bool
propFirstWins = do
  let rows = [(mkConIdent ("k" ++ show (i `mod` 5)), [AstRep "int"]) | i <- ([1 .. 50] :: [Int])]
      ix = firstWinsIx rows
      okPresent = all (\ident -> Map.lookup (show ident) ix == lookup ident rows) (map fst rows)
      okAbsent = Map.lookup "no-such-key" ix == (Nothing :: Maybe [AstRep])
  leg "firstWinsIx matches lookup incl duplicates" (okPresent && okAbsent)

propScopeIx :: IO Bool
propScopeIx = do
  let capA = LexicalCapture (mkIdent "a") [AstRep "int"]
      capAdup = LexicalCapture (mkIdent "a") [AstRep "lifted"]
      capB = LexicalCapture (mkIdent "b") [AstRep "lifted"]
      scope = [capA, capAdup, capB]
      ix = scopeIxFrom scope
      ref ident = lookupLocal scope ident
      newIx = scopeIxExtend [LexicalCapture (mkIdent "c") [AstRep "int"]] ix
      ok = show (lookupLocalIx ix (mkIdent "a")) == show (ref (mkIdent "a"))
        && show (lookupLocalIx ix (mkIdent "b")) == show (ref (mkIdent "b"))
        && show (lookupLocalIx ix (mkIdent "zz")) == show (ref (mkIdent "zz"))
        && show (lookupLocalIx newIx (mkIdent "c")) /= show (lookupLocalIx ix (mkIdent "c"))
  leg "scopeIx matches lookupLocal incl ambiguity" ok

propFactsD :: IO Bool
propFactsD = do
  let t1 = mkThunk 1
      c1 = LexicalCase Nothing [1] [AstRep "lifted"] []
      l1 = LexicalLiteral Nothing [2] "ab"
      f1 = factsD ([t1], [], [])
      f2 = factsD ([], [c1], [])
      f3 = factsD ([], [], [l1])
      composed = (f1 . f2 . f3) ([], [], [])
      appended = ([t1], [c1], [l1])
  leg "factsD composition matches append order" (composed == appended)

-- | Synthetic two-constructor document and matching request rows.
synthDoc :: AstDoc
synthDoc = AstDoc
  { astVersion = "3.0"
  , astUnit = "u"
  , astModule = "M"
  , astHeader = []
  , astItems = []
  , astConstructors =
      [ AstConstructor (mkConIdent "C1") (mkConIdent "T") 1 1 (FieldReps [AstRep "word"])
      , AstConstructor (mkConIdent "C2") (mkConIdent "T") 2 1 (FieldReps [AstRep "lifted"])
      ]
  , astTycons = []
  , astExternals = []
  }

synthRows :: [LM.Constructor]
synthRows =
  [ LM.Constructor (LM.Identity "constructor" "u" "M" "C1" "d" Nothing Nothing) 1 ["word"]
  , LM.Constructor (LM.Identity "constructor" "u" "M" "C2" "d" Nothing Nothing) 2 ["lifted"]
  ]

headRow :: LM.Constructor
headRow = LM.Constructor (LM.Identity "constructor" "u" "M" "C1" "d" Nothing Nothing) 1 ["word"]

tagRow :: LM.Constructor
tagRow = LM.Constructor (LM.Identity "constructor" "u" "M" "C1" "d" Nothing Nothing) 9 ["word"]

lastRow :: LM.Constructor
lastRow = LM.Constructor (LM.Identity "constructor" "u" "M" "C2" "d" Nothing Nothing) 2 ["lifted"]

-- | Document whose source itself repeats one constructor, so the
-- request table agrees yet resolution still refuses duplicates.
synthDupDoc :: AstDoc
synthDupDoc = synthDoc
  { astConstructors =
      [ AstConstructor (mkConIdent "C1") (mkConIdent "T") 1 1 (FieldReps [AstRep "word"])
      , AstConstructor (mkConIdent "C1") (mkConIdent "T") 1 1 (FieldReps [AstRep "word"])
      ]
  }

tableLegs :: IO Bool
tableLegs = do
  let mkOk = case mkMainTables synthDoc synthRows of
        Right _ -> True
        Left _ -> False
  okMk <- leg "mkMainTables agrees on matching rows" mkOk
  okResolve <- case mkMainTables synthDoc synthRows of
    Right ctx ->
      leg "mainTablesConIndex resolves positions" $
        mainTablesConIndex ctx (mkConIdent "C1") ["word"] == Right 0
        && mainTablesConIndex ctx (mkConIdent "C2") ["lifted"] == Right 1
    Left _ -> leg "mainTablesConIndex resolves positions" False
  okMissing <- case mkMainTables synthDoc synthRows of
    Right ctx ->
      leg "mainTablesConIndex refuses missing identity" $
        mainTablesConIndex ctx (mkConIdent "ZZ") ["word"]
          == Left "stm-main request constructor table lacks the source constructor identity"
    Left _ -> leg "mainTablesConIndex refuses missing identity" False
  okDup <- case mkMainTables synthDupDoc [headRow, headRow] of
    Right ctx ->
      leg "mainTablesConIndex refuses duplicated rows" $
        mainTablesConIndex ctx (mkConIdent "C1") ["word"]
          == Left "stm-main request constructor table duplicates the source constructor identity"
    Left _ -> leg "mainTablesConIndex refuses duplicated rows" False
  okLayout <- case mkMainTables synthDoc synthRows of
    Right ctx ->
      leg "mainTablesConIndex refuses layout mismatch" $
        mainTablesConIndex ctx (mkConIdent "C1") ["lifted"]
          == Left "stm-main request constructor tag or field layout disagrees with source"
    Left _ -> leg "mainTablesConIndex refuses layout mismatch" False
  okTag <- leg "mkMainTables refuses tag mismatch" $
    mkMainTables synthDoc [tagRow, lastRow]
      == Left "stm-main constructor request rows disagree with all source boxed constructors"
  okUnqual <- case mkMainTables synthDoc synthRows of
    Right ctx ->
      leg "mainTablesConIndex refuses unqualified identity" $
        mainTablesConIndex ctx (AstIdent ConstructorEntity Nothing (Just "M") "d" "C1" Nothing Nothing) ["word"]
          == Left "stm-main allocation constructor identity is not fully qualified"
    Left _ -> leg "mainTablesConIndex refuses unqualified identity" False
  okCtx <- case mkMainContext synthDoc synthRows of
    Right ctx ->
      leg "mkMainContext agrees and resolves" $
        mainContextConIndex ctx (mkConIdent "C2") ["lifted"] == Right 1
    Left _ -> leg "mkMainContext agrees and resolves" False
  return (and [okMk, okResolve, okMissing, okDup, okLayout, okTag, okUnqual, okCtx])

timingLegs :: IO Bool
timingLegs = do
  let bigN = 20000
      hugeN = 80000
      xs1 = seeded bigN 511
      xs4 = seeded hugeN 511
  (_, t1) <- timed (return (length (ordNubOn show xs1)))
  (_, t4) <- timed (return (length (ordNubOn show xs4)))
  putStrLn ("TIMING ordNubOn 20k=" ++ show t1 ++ "s 80k=" ++ show t4 ++ "s ratio=" ++ show (t4 / t1))
  okScale <- leg "ordNubOn scales sub-quadratically" (t4 < 10 * t1 + 0.5)
  let caps1 = map mkCapture [1 .. bigN]
      caps4 = map mkCapture [1 .. hugeN]
  (_, c1) <- timed (let (a, b, d) = censusBanks caps1 in return (a + b + d))
  (_, c4) <- timed (let (a, b, d) = censusBanks caps4 in return (a + b + d))
  putStrLn ("TIMING censusBanks 20k=" ++ show c1 ++ "s 80k=" ++ show c4 ++ "s ratio=" ++ show (c4 / c1))
  okCensus <- leg "censusBanks scales sub-quadratically" (c4 < 10 * c1 + 0.5)
  let singletonsT :: [([LexicalThunk], [LexicalCase], [LexicalLiteral])]
      singletonsT = [([mkThunk n], [], []) | n <- [1 .. 3000]]
      oldFold = strictAppend ([], [], [])
      newFold = strictCompose id (map factsD singletonsT)
      forceFacts (ts, cs, ls) = length ts + length cs + sum (map (length . literalHexBytes) ls)
  (_, tOld) <- timed (return (forceFacts (oldFold singletonsT)))
  (_, tNew) <- timed (return (forceFacts (newFold ([], [], []))))
  putStrLn ("TIMING facts foldl-append=" ++ show tOld ++ "s dlist=" ++ show tNew ++ "s")
  okFacts <- leg "factsD fold beats append fold" (tNew < tOld)
  return (okScale && okCensus && okFacts)
 where
  appendFacts (a, b, c) (d, e, f) = (a ++ d, b ++ e, c ++ f)
  -- Total: explicit strict recursion over the singleton facts, with the
  -- same append verdict as the old bare 'foldl''.
  strictAppend acc [] = acc
  strictAppend acc (x : xs) =
    let acc' = appendFacts acc x
    in acc' `seq` strictAppend acc' xs
  -- Total: explicit strict recursion over the fact transformers, with the
  -- same left-to-right composition as the old flipped-(.) bare 'foldl''.
  strictCompose acc [] = acc
  strictCompose acc (f : fs) =
    let acc' = f . acc
    in acc' `seq` strictCompose acc' fs

main :: IO ()
main = do
  putStrLn "PerfNativePlanStmB3Check: native plan STM/algebraic/lexical O(N log N) slice"
  results <- sequence
    [ propOrdNub
    , propUnique
    , propNubLast
    , propCensus
    , propFirstWins
    , propScopeIx
    , propFactsD
    , tableLegs
    , timingLegs
    ]
  let bad = length (filter not results)
  putStrLn ("legs=" ++ show (length results) ++ " failures=" ++ show bad)
  unless (bad == 0) exitFailure
  putStrLn "DONE"
