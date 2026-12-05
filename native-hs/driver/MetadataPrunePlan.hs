{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pure metadata filtering AFTER reachability on the same supplied snapshot.
-- Port of prune_executable_metadata.py's binding/static_defs filtering only.
-- The caller still owes original production Linker validation and same-byte
-- snapshot binding. No ZIP, payload/class filtering, hashing, IO or publication.
module MetadataPrunePlan
  ( PrunePlan (..)
  , PruneCounts (..)
  , planMetadataPrune
  , filterPrunedLinks
  , addCounts
  ) where

import Control.Monad (foldM)
import qualified Data.Set as Set
import LinkMetadata (JVal (..), renderCanonical)
import MetadataReachability (Reachability (..), analyzeReachability)

-- | Python's integer counts, without a machine-Int accumulation overflow.
-- Fields are strict: any observed 'PruneCounts' cell already holds evaluated
-- integers, so per-step forcing of a running total releases the filtered
-- rows it absorbed instead of chaining unevaluated additions to assembly.
data PruneCounts = PruneCounts
  { moduleCount :: !Integer
  , originalBindings :: !Integer
  , keptBindings :: !Integer
  , originalStaticDefs :: !Integer
  , keptStaticDefs :: !Integer
  } deriving (Eq, Show)

data PrunePlan = PrunePlan
  { prunedLinks :: [JVal]
  , pruneCounts :: PruneCounts
  , planReachability :: Reachability
  } deriving (Eq, Show)

-- | Accept the entry and ORIGINAL links together. There is deliberately no
-- caller-supplied reach set: graph decisions and filtering use these same
-- immutable values. Links, bindings and static rows keep their original order.
-- Every other field remains exactly its original JVal, including constructors,
-- imports, static slots, labels, class names and opaque unreachable metadata.
planMetadataPrune :: JVal -> [JVal] -> Either String PrunePlan
planMetadataPrune entry links = do
  reached <- analyzeReachability entry links
  (pruned, counts) <-
    filterPrunedLinks (Set.fromList (reachableKeys reached)) links
  pure (PrunePlan pruned counts reached)

-- | Filter links against an already-resolved reachable-key set. Split out so
-- a large transport can index a compact per-link skeleton once, resolve
-- reachability, then filter (and render) one original at a time without
-- retaining every original past its own filtering step.
filterPrunedLinks :: Set.Set String -> [JVal] -> Either String ([JVal], PruneCounts)
filterPrunedLinks keys links = do
  (reversed, counts) <- foldM (oneLink keys) ([], emptyCounts) links
  pure (reverse reversed, counts)

emptyCounts :: PruneCounts
emptyCounts = PruneCounts 0 0 0 0 0

-- | Running-total accumulation. Fields are strict in the type, so callers
-- must still force each step's result: forcing a total only evaluates what
-- the fold demands, and an unforced step would re-chain the whole history.
addCounts :: PruneCounts -> PruneCounts -> PruneCounts
addCounts (PruneCounts a b c d e) (PruneCounts a' b' c' d' e') =
  PruneCounts (a + a') (b + b') (c + c') (d + d') (e + e')

oneLink :: Set.Set String -> ([JVal], PruneCounts) -> JVal
        -> Either String ([JVal], PruneCounts)
oneLink keys (done, totals) (JObj fields) = do
  rows <- case lookup "bindings" fields of
    Just (JArr values) -> Right values
    _ -> Left "indexed link has no bindings array"
  -- B3: filter and count bindings in one strict left pass instead of
  -- 'filterM' plus two recounts; kept order and counts are unchanged.
  (kept, nRows, nKept) <- filterCountBindings keys rows
  let (beforeStatic, afterStatic, staticValue) = case lookup "static_defs" fields of
        Just (JArr values) ->
          -- B3: likewise one strict pass over static rows instead of
          -- 'filter' plus two recounts.
          let (filtered, nBefore, nAfter) = partitionStatic keys values
          in (nBefore, nAfter, Just (JArr filtered))
        -- Non-arrays, including a completely absent field, stay untouched.
        value -> (0, 0, value)
      replace ("bindings", _) = ("bindings", JArr kept)
      replace ("static_defs", old) =
        ("static_defs", maybe old id staticValue)
      replace other = other
      counts = PruneCounts 1 nRows nKept beforeStatic afterStatic
      !totals' = addCounts totals counts
  pure (JObj (map replace fields) : done, totals')
oneLink _ _ _ = Left "indexed link is not an object"

-- | B3: fused strict filter-plus-counts over binding rows. The kept
-- list keeps 'filterM' order; both counts are forced per row so no
-- recount pass is needed.
filterCountBindings :: Set.Set String -> [JVal] -> Either String ([JVal], Integer, Integer)
filterCountBindings keys = go [] 0 0
  where
    go !acc !total !kept [] = Right (reverse acc, total, kept)
    go !acc !total !kept (row : rest) = do
      keep <- keepBinding keys row
      let !total' = total + 1
      if keep
        then go (row : acc) total' (kept + 1) rest
        else go acc total' kept rest

-- | B3: fused strict filter-plus-counts over static rows. Unkeyable
-- rows stay kept, exactly as 'keepStaticRow' decides.
partitionStatic :: Set.Set String -> [JVal] -> ([JVal], Integer, Integer)
partitionStatic keys = go [] 0 0
  where
    go !acc !total !kept [] = (reverse acc, total, kept)
    go !acc !total !kept (row : rest) =
      let !total' = total + 1
      in if keepStaticRow keys row
           then go (row : acc) total' (kept + 1) rest
           else go acc total' kept rest

keepBinding :: Set.Set String -> JVal -> Either String Bool
keepBinding keys value = case rowKey value of
  Just key -> Right (Set.member key keys)
  Nothing -> Left "indexed binding has no non-empty identity object"

-- Preserve ALL reached-key rows, including earlier shadowed definitions.
-- An unkeyable/non-object row is kept unchanged, never reinterpreted.
keepStaticRow :: Set.Set String -> JVal -> Bool
keepStaticRow keys value = case rowKey value of
  Nothing -> True
  Just key -> Set.member key keys

rowKey :: JVal -> Maybe String
rowKey (JObj fields) = case lookup "id" fields of
  Just value@(JObj (_ : _)) -> Just (renderCanonical value)
  _ -> Nothing
rowKey _ = Nothing
