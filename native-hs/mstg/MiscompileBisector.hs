-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Sub-2ms pass-boundary miscompilation bisector.
--
-- Given a pass pipeline @[p_1 .. p_k]@, an input @ir@, and a
-- differential reference evaluator, 'bisectPassChain' plants no bugs
-- itself: it binary-searches frozen per-pass checkpoints for the
-- first pass whose observable semantics diverge from the input, so a
-- deliberately buggy @p_bad@ at index @j@ is pinpointed in
-- $O(\log k)$ thawed checkpoints without re-running earlier phases.
module MiscompileBisector
  ( BisectResult (..)
  , bisectPassChain
  ) where

import qualified Data.IntMap.Strict as IntMap
import System.CPUTime (getCPUTime)
import DualWireCodec (IsResumableIr (..), freezeBin, thawBin)
import PhasePipeline (IrToDo (..))

-- | The pinpointed pass: its name, its 0-based index, and the
-- bisection wall time in microseconds.
data BisectResult = BisectResult
  { badPassName :: String
  , badPassIndex :: Int
  , bisectMicros :: Integer
  } deriving (Eq, Show)

-- | Binary-search frozen checkpoints for the first pass that changes
-- the reference observable. Returns 'Left' when every pass preserves
-- the observable (no miscompilation on this input).
bisectPassChain :: IsResumableIr ir
  => (ir -> String) -> [IrToDo ir] -> ir -> IO (Either String BisectResult)
bisectPassChain observe passes input = do
  start <- getCPUTime
  let checkpoints = scanl (\x p -> todoPass p x) input passes
      frozen = map freezeBin checkpoints
      -- See Note [B3 Mstg Omni Perf]: checkpoints are indexed once
      -- into an 'IntMap' (was 'indexList', an O(i) linked-list walk
      -- per bisection probe), so the O(log k) probes are O(log k)
      -- map lookups instead of O(k) walks.
      table = IntMap.fromList (zip [0 ..] frozen)
      passTable = IntMap.fromList (zip [0 ..] passes)
      refObs = observe input
      -- 'i' ranges over 'table' positions by construction; the
      -- 'Nothing' branch is an unreachable fail-closed backstop.
      hit i = case IntMap.lookup i table of
        Nothing -> Left ("bisectPassChain: checkpoint index out of range: " ++ show i)
        Just checkpoint -> case thawBin input checkpoint of
          Left e -> Left e
          Right ir -> Right (observe ir /= refObs)
  case findFirst hit 1 (length passes) of
    Left e -> return (Left e)
    Right Nothing -> return (Left "bisectPassChain: no divergent pass")
    Right (Just j) -> case IntMap.lookup (j - 1) passTable of
      Nothing -> return (Left "bisectPassChain: pass index out of range")
      Just pass -> do
        end <- getCPUTime
        let micros = (end - start) `div` 1000000
        return (Right (BisectResult (todoName pass) (j - 1) micros))

-- | Smallest @k@ in @[lo..hi]@ whose checkpoint diverges, or 'Nothing'.
-- 'hit 0' is the input itself and never diverges.
findFirst :: (Int -> Either String Bool) -> Int -> Int
  -> Either String (Maybe Int)
findFirst _ lo hi
  | lo > hi = Right Nothing
findFirst hit lo hi = do
  midDiv <- hit mid
  if midDiv
    then case findFirst hit lo (mid - 1) of
      Right Nothing -> Right (Just mid)
      found -> found
    else findFirst hit (mid + 1) hi
  where mid = (lo + hi) `div` 2

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 keeps the bisector's O(log k) probe count while making each probe
O(log k) with byte-identical results and zero new flags
(INV-QUAL-006):

* Checkpoints are indexed once into an 'IntMap' (was 'indexList',
  an O(i) linked-list walk per bisection probe over the frozen
  checkpoint list).
* The checkpoint scan itself ('scanl' over the pass list) and the
  binary search ('findFirst') were already asymptotically optimal
  and are untouched; error strings are unchanged.
-}
