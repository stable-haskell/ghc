{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pure metadata reachability/pruning core.
--
-- Frozen seam (read-only, never edited by this slice):
-- @jvm/compiler/src/ghcjvm/compiler/prune/README.md@,
-- @jvm/compiler/src/ghcjvm/compiler/prune/Pruner.java@, and
-- @scripts/prune_executable_metadata.py@ (the independent parity oracle;
-- Python is NOT retired by this slice).
--
-- This module is the PURE model only: no ZIP parsing, no CRC computation,
-- no hashing, no filesystem, no process calls (dependency decision
-- separate). Callers supply already-observed metadata; per-entry CRC
-- status arrives as data ('CrcStatus'), and path-alias facts arrive as
-- explicit 'AliasPairs'. Reference maps arrive with duplicate keys
-- already in file order so last-match lookup mirrors the oracle's
-- defining-module last-match static definitions
-- (@Linker.firstVisit@) and last binding wins.
--
-- Metadata-only rule: keep/drop by reachability applies ONLY to
-- 'MetadataBinding' and 'MetadataStaticDef' records decided by
-- qualified-ID/ref-closure reachability. 'Payload' entries (class
-- bytes, resources, native data, every other ZIP payload) ALWAYS keep
-- with @payload-byte-identical@ regardless of reachability: dropping
-- an unreachable payload would be entry/class DCE, which is refused.
--
-- Pinned toolchain identity: GHC 9.14
-- (binary sha256 4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483;
-- @ghc --version@ reports
-- @The Glorious Glasgow Haskell Compilation System, version 9.14@)
-- with provisioned boot package base-4.22.0.0
-- (package db name @base-4.22.0.0.conf@).
-- No cabal, no extra packages, no handwritten FFI: only @base@ imports.
module PruneCore
  ( -- * Pure metadata types
    Entry (..)
  , EntryKind (..)
  , Roots (..)
  , RefMap
  , StaticDefs
  , AliasPairs
  , CrcStatus (..)
    -- * Decisions and refusals
  , Decision (..)
  , PruneRefusal (..)
  , renderRefusal
  , maxReachEntries
    -- * Pure functions
  , reachableSet
  , checkIdentity
  , checkCrcs
  , pruneDecision
  ) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)

-- | What reachability may decide about an entry. Only metadata
-- records ('MetadataBinding', 'MetadataStaticDef') are subject to
-- the reachability filter; 'Payload' entries always keep
-- byte-identical.
data EntryKind
  = MetadataBinding
  | MetadataStaticDef
  | Payload
  deriving (Eq, Show)

-- | One JAR entry's observed metadata. CRC and size arrive already
-- observed: this module never parses ZIPs nor computes checksums.
-- 'entryCompressed' distinguishes DEFLATED ('True') from STORED
-- ('False'); the bad-CRC refusal applies identically to both, and
-- to every 'EntryKind' (a corrupt payload is never silently
-- repacked, even when its bytes would otherwise keep verbatim).
-- 'entryKind' decides whether reachability applies at all.
data Entry = Entry
  { entryName :: String
  , entryKind :: EntryKind
  , entrySize :: Integer
  , entryCrc32 :: Word32
  , entryCompressed :: Bool
  } deriving (Eq, Show)

-- | Pruning roots: the entry root plus the optional flush root.
-- An empty root set is a refusal, never a full drop.
newtype Roots = Roots { unRoots :: [String] }
  deriving (Eq, Show)

-- | Explicit reference map: binding name to referenced binding names,
-- in file order. Duplicate keys resolve last-match-wins, mirroring
-- the oracle's defining-module last-match static definitions.
type RefMap = [(String, [String])]

-- | Static-argument dependencies: static binding name to extra
-- static-dependency names (the @args[*].static@ edges), in file
-- order, last-match-wins like 'RefMap'. Rows whose identity cannot
-- be keyed never enter this model; the production Linker owns them.
type StaticDefs = [(String, [String])]

-- | Explicit alias facts: each pair declares two spellings of one
-- path identity (symlink or parent-dir alias already resolved by
-- the caller, which owns all filesystem observation).
type AliasPairs = [(String, String)]

-- | Caller-observed CRC verdict per entry. Computation lives outside
-- this module; this type only carries the observed outcome.
data CrcStatus = CrcOk | CrcMismatch
  deriving (Eq, Show)

-- | Auditable per-entry keep/drop verdict with a machine-readable
-- reason record.
data Decision = Decision
  { decName :: String
  , decKeep :: Bool
  , decReason :: String
  } deriving (Eq, Show)

-- | Every refusal the pure core can report. Refusals emit nothing
-- else: a bad-CRC entry is never silently repacked.
data PruneRefusal
  = RefusalEmptyRoots
  | RefusalBadCrc [String]
  | RefusalAliasIdentity String
  | RefusalMissingRef String
  | RefusalTooLarge Int
  deriving (Eq, Show)

-- | Upper bound on distinct reachable names. The closure visits each
-- name at most once, so a set larger than this is refused rather
-- than expanded.
maxReachEntries :: Int
maxReachEntries = 1000000

-- | Render a refusal in the oracle's vocabulary.
renderRefusal :: PruneRefusal -> String
renderRefusal RefusalEmptyRoots =
  "metadata-prune: refused: empty roots"
renderRefusal (RefusalBadCrc names) =
  "metadata-prune: refused: corrupt ZIP payload: " ++ unwords (sort names)
renderRefusal (RefusalAliasIdentity path) =
  "metadata-prune: refused: source and destination must be different paths: " ++ path
renderRefusal (RefusalMissingRef key) =
  "metadata-prune: refused: reachable binding is missing: " ++ key
renderRefusal (RefusalTooLarge n) =
  "metadata-prune: refused: reachability bound exceeded at " ++ show n ++ " names"

-- | B3: last-wins tables over strict maps instead of a per-key
-- association-list rescan. Folding once with 'Map.insert' keeps the
-- documented last-match-wins meaning while each lookup below pays
-- one map probe instead of one file-order scan.
refTableOf :: [(String, [String])] -> Map.Map String [String]
refTableOf = goInsertAll Map.empty
  where
    goInsertAll :: Map.Map String [String] -> [(String, [String])] -> Map.Map String [String]
    goInsertAll !table [] = table
    goInsertAll !table ((key, value) : rest) =
      let !table' = Map.insert key value table
      in goInsertAll table' rest

-- | B3: order-preserving set dedupe instead of the quadratic 'nub'
-- scan. The first occurrence wins and order is unchanged, so root
-- priority and refusal precedence are exactly the legacy ones.
dedupeStable :: [String] -> [String]
dedupeStable = go Set.empty
  where
    go _ [] = []
    go !seen (key : rest)
      | key `Set.member` seen = go seen rest
      | otherwise = key : go (Set.insert key seen) rest

-- | Transitive closure over the explicit reference map plus static-arg
-- edges. Cycle-safe (each name visited once) and bounded by
-- 'maxReachEntries'. Result is sorted without duplicates.
-- Refuses 'RefusalEmptyRoots' on no roots and 'RefusalMissingRef'
-- when a reachable name has no entry in the reference map.
--
-- B3: the pending queue keeps legacy FIFO order and duplicate
-- tolerance (a queued name is skipped when first dequeued, exactly as
-- the legacy membership test skipped it), but visited membership is
-- one set probe instead of one visited-list scan per dequeue.
reachableSet :: Roots -> RefMap -> StaticDefs -> Either PruneRefusal [String]
reachableSet (Roots []) _ _ = Left RefusalEmptyRoots
reachableSet (Roots roots) refs statics = go (dedupeStable roots) Set.empty 0
  where
    refTable = refTableOf refs
    staticTable = refTableOf statics
    go [] visited _ = Right (Set.toAscList visited)
    go (key : work) !visited steps
      | key `Set.member` visited = go work visited steps
      | steps >= maxReachEntries = Left (RefusalTooLarge steps)
      | otherwise = case Map.lookup key refTable of
          Nothing -> Left (RefusalMissingRef key)
          Just deps ->
            let extra = case Map.lookup key staticTable of
                  Nothing -> []
                  Just args -> args
            in go (work ++ filter (`Set.notMember` visited) (deps ++ extra))
                  (Set.insert key visited) (steps + 1)

-- | Source/destination identity after folding explicit alias pairs.
-- Aliases form an equivalence reported via the canonical (minimal)
-- spelling; equal canonical forms refuse.
--
-- B3: the reached set accumulates in a 'Set' instead of a scanned
-- seen-list, so each neighbour test is one probe; the reported
-- canonical spelling ('Set.findMin' over the same equivalence
-- class) is unchanged.
canonicalPath :: AliasPairs -> String -> String
canonicalPath aliases path = Set.findMin (closure (Set.singleton path) [path])
  where
    neighbours p =
      [b | (a, b) <- aliases, a == p]
        ++ [a | (a, b) <- aliases, b == p]
    closure !seen [] = seen
    closure !seen (p : rest) =
      let fresh = filter (`Set.notMember` seen) (neighbours p)
          !seen' = insertFresh seen fresh
      in closure seen' (rest ++ fresh)
    insertFresh :: Set.Set String -> [String] -> Set.Set String
    insertFresh !acc [] = acc
    insertFresh !acc (x : xs) =
      let !acc' = Set.insert x acc
      in insertFresh acc' xs

-- | Refuse when source and destination name one file after alias
-- folding; 'Left' carries the canonical identity.
checkIdentity :: String -> String -> AliasPairs -> Either PruneRefusal ()
checkIdentity source dest aliases
  | canonicalPath aliases source == canonicalPath aliases dest =
      Left (RefusalAliasIdentity (canonicalPath aliases source))
  | otherwise = Right ()

-- | Refuse when any entry carries 'CrcMismatch', naming every bad
-- entry (STORED and DEFLATED alike, payloads included). Never
-- silently repacks.
checkCrcs :: [(Entry, CrcStatus)] -> Either PruneRefusal ()
checkCrcs entries =
  case sort [entryName e | (e, CrcMismatch) <- entries] of
    [] -> Right ()
    bad -> Left (RefusalBadCrc bad)

-- | Keep/drop verdict per entry with auditable reasons. Order of
-- checks mirrors the oracle: identity, CRC integrity, roots, then
-- the reachability filter. Metadata-only scope: 'Payload' entries
-- ALWAYS keep with @payload-byte-identical@ regardless of
-- reachability; keep/drop by reachability applies ONLY to
-- 'MetadataBinding'/'MetadataStaticDef' records, where roots keep
-- with @root-member@, transitively reached names keep with
-- @transitively-reachable@, and anything else drops with
-- @unreachable-from-roots@.
pruneDecision
  :: String
  -> String
  -> AliasPairs
  -> Roots
  -> RefMap
  -> StaticDefs
  -> [(Entry, CrcStatus)]
  -> Either PruneRefusal [Decision]
pruneDecision source dest aliases roots@(Roots rootNames) refs statics entries = do
  checkIdentity source dest aliases
  checkCrcs entries
  reached <- reachableSet roots refs statics
  -- B3: one member set per verdict class instead of a list scan per
  -- entry; every keep/drop boolean and reason matches the legacy
  -- membership tests exactly.
  let !reachedSet = Set.fromList reached
      !rootSet = Set.fromList rootNames
      verdict (entry, _) = case entryKind entry of
        Payload ->
          Decision
            { decName = entryName entry
            , decKeep = True
            , decReason = "payload-byte-identical"
            }
        MetadataBinding -> metadataVerdict entry
        MetadataStaticDef -> metadataVerdict entry
      metadataVerdict entry =
        Decision
          { decName = entryName entry
          , decKeep = entryName entry `Set.member` reachedSet
          , decReason =
              if entryName entry `Set.member` rootSet
                then "root-member"
                else if entryName entry `Set.member` reachedSet
                  then "transitively-reachable"
                  else "unreachable-from-roots"
          }
  return (map verdict entries)
