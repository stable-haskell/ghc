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
  ) where

import Control.Monad (filterM, foldM)
import qualified Data.List (foldl')
import qualified Data.Set as Set
import LinkMetadata (JVal (..), renderCanonical)
import MetadataReachability (Reachability (..), analyzeReachability)

-- | Python's integer counts, without a machine-Int accumulation overflow.
data PruneCounts = PruneCounts
  { moduleCount :: Integer
  , originalBindings :: Integer
  , keptBindings :: Integer
  , originalStaticDefs :: Integer
  , keptStaticDefs :: Integer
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
  let keys = Set.fromList (reachableKeys reached)
  (reversed, counts) <- foldM (oneLink keys) ([], emptyCounts) links
  pure (PrunePlan (reverse reversed) counts reached)

emptyCounts :: PruneCounts
emptyCounts = PruneCounts 0 0 0 0 0

addCounts :: PruneCounts -> PruneCounts -> PruneCounts
addCounts a b = PruneCounts
  (moduleCount a + moduleCount b)
  (originalBindings a + originalBindings b)
  (keptBindings a + keptBindings b)
  (originalStaticDefs a + originalStaticDefs b)
  (keptStaticDefs a + keptStaticDefs b)

count :: [a] -> Integer
count = Data.List.foldl' (\ !n _ -> n + 1) 0

oneLink :: Set.Set String -> ([JVal], PruneCounts) -> JVal
        -> Either String ([JVal], PruneCounts)
oneLink keys (done, totals) (JObj fields) = do
  rows <- case lookup "bindings" fields of
    Just (JArr values) -> Right values
    _ -> Left "indexed link has no bindings array"
  kept <- filterM (keepBinding keys) rows
  let (beforeStatic, afterStatic, staticValue) = case lookup "static_defs" fields of
        Just (JArr values) ->
          let filtered = filter (keepStaticRow keys) values
          in (count values, count filtered, Just (JArr filtered))
        -- Non-arrays, including a completely absent field, stay untouched.
        value -> (0, 0, value)
      replace ("bindings", _) = ("bindings", JArr kept)
      replace ("static_defs", old) =
        ("static_defs", maybe old id staticValue)
      replace other = other
      counts = PruneCounts 1 (count rows) (count kept) beforeStatic afterStatic
  pure (JObj (map replace fields) : done, addCounts totals counts)
oneLink _ _ _ = Left "indexed link is not an object"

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
