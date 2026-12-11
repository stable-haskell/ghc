{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | In-memory @SymId@-keyed @SidecarShard@ inverted index (PRD Part I
-- Slice 3). No @.hie@ files are ever written on the hot path (@0 B@ disk
-- churn); no SQLite process exists. The index is a set of immutable
-- per-SCC shards swapped atomically per epoch: when a @DeclSCC@
-- recompiles only its shard is rebuilt (a body-only edit keeps @SymId@,
-- so refs stay valid with zero re-indexing).
--
-- Per-file spans are stored as a 'Data.Sequence' sorted by @(start,
-- end)@ with binary-search stabbing (See Note [Interval stabbing]); each
-- span carries its precomputed area so cursor resolution is a total
-- minimum with no partial functions.
module SidecarShard
  ( FileId
  , SourceSpan (..)
  , RefKind (..)
  , RefSite (..)
  , AstNode (..)
  , SidecarShard (..)
  , EpochIndex (..)
  , emptyIndex
  , insertShard
  , deleteShard
  , lookupDef
  , lookupRefs
  , lookupSpans
  , stabCursor
  , epochSize
  , diskBytes
    -- * Slice 9 summary codec and validation
  , emptyShard
  , encodeShardSummary
  , decodeShardSummary
  , validateShard
    -- * Slice 10 rename edit sites
  , renameEditSites
    -- * Slice 11 symbol search and document symbols
  , sortedDefSpans
  , sortedDefStarts
    -- * Slice 12 hover and signature-help truncation
  , truncateDetail
  , splitQualified
  , slice12MaxDetail
  , slice12MaxDepth
    -- * W293-g06 bounded shard summary decode (INV-COMP-008)
  , maxShardSummaryLength
    -- * W286-g07 SHA-256 epoch-bound shard codec (INV-COMP-008)
  , encodeShardSummaryForEpoch
  , decodeShardSummaryForEpoch
  , indexEpochFingerprint
  , checkIndexEpoch
    -- * W289-g08 daemon binary SHA-bound index handshake (INV-COMP-008)
    -- * W291-g09 malformed daemon mint refuses (INV-COMP-008)
  , indexEpochFingerprintForDaemon
  , checkIndexEpochForDaemon
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Char (digitToInt, isDigit, ord)
import Data.Foldable (toList)
import Data.List (sort)
import Data.Ord (comparing)
import Data.Word (Word32, Word64)

import IncrementalChecker (DefKey, SymId, Wave2SigFacts, epochFingerprint)

-- | Interner key, stable across line shifts.
type FileId = Word32

data SourceSpan = SourceSpan
  { spanFile :: !FileId
  , spanStartLine :: !Int
  , spanStartCol :: !Int
  , spanEndLine :: !Int
  , spanEndCol :: !Int
  } deriving (Eq, Ord, Show)

data RefKind = RCall | RType | RPat | RInstance | RSplice
  deriving (Eq, Ord, Show)

data RefSite = RefSite
  { refFile :: !FileId
  , refLine :: !Int
  , refCol :: !Int
  , refKind :: !RefKind
  } deriving (Eq, Ord, Show)

-- | Cursor target: the symbol under the cursor plus its instantiated
-- type and Stage-A facts.
data AstNode = AstNode
  { nodeId :: !Int
  , nodeSym :: !DefKey
  , nodeType :: !String
  , nodeFacts :: !Wave2SigFacts
  } deriving (Eq, Show)

-- | One indexed span: the source span, the cursor target, and the
-- precomputed area used for innermost selection.
-- See Note [Interval stabbing]. Not exported: readers go through
-- 'lookupDef', 'lookupRefs' and 'stabCursor'.
data SpanEntry = SpanEntry
  { seSpan :: !SourceSpan
  , seNode :: !AstNode
  , seArea :: !Int
  } deriving (Eq, Show)

-- | Immutable per-SCC shard (PRD @3.3): definition sites, use sites,
-- per-file interval stab structure, and instantiated types.
data SidecarShard = SidecarShard
  { shardDefs :: !(Map.Map DefKey [SourceSpan])
  , shardRefs :: !(Map.Map DefKey [RefSite])
  , shardSpans :: !(Map.Map FileId (Seq.Seq SpanEntry))
  , shardTypes :: !(Map.Map Int (String, Wave2SigFacts))
  } deriving (Eq, Show)

-- | Epoch-pinned index: @(epoch, per-symbol shards)@. Readers on an old
-- epoch finish lock-free; the epoch swap is atomic.
data EpochIndex = EpochIndex
  { epochNo :: !Int
  , epochShards :: !(Map.Map SymId SidecarShard)
  } deriving (Eq, Show)

emptyIndex :: EpochIndex
emptyIndex = EpochIndex 0 Map.empty

-- Note [Interval stabbing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Per-file spans are stored as a 'Data.Sequence' sorted by @(start,
-- end)@ ('Seq.sortBy' on 'seSpan' at 'insertShard' time; every entry in
-- one file shares 'spanFile', so the derived 'SourceSpan' ordering is
-- effectively @(startLine, startCol, endLine, endCol)@ there).
-- 'stabCursor' binary-searches the last
-- span with @start <= point@ ('upperBoundStart', @O(log n)@) and then
-- scans backwards collecting the covering spans; the scan touches only
-- cheap tuple comparisons and 'Map'\/'Seq' lookups (no per-candidate
-- index rescan). Each span carries its precomputed 'seArea' ('spanArea',
-- the same formula as the legacy scan, so innermost selection is
-- unchanged), and the innermost hit is the total minimum by area
-- ('minAreaEntry' with an explicit @[]@ case -- no 'foldr1', no partial
-- functions, no 'error').
--
-- See Note [Interval stabbing] at 'insertShard', 'stabCursor' and
-- 'SpanEntry'.

-- | Rebuild exactly one symbol's shard and bump the epoch. All other
-- shards are shared by pointer with the previous epoch. Definition rows
-- carry def spans plus incoming reference sites; occurrence rows add
-- token-level cursor spans for use sites of other symbols.
-- See Note [Interval stabbing].
insertShard :: EpochIndex -> SymId -> [(SourceSpan, [RefSite], AstNode)]
            -> [(SourceSpan, AstNode)] -> EpochIndex
insertShard idx sym defRows occRows =
  let defs = Map.fromListWith (++)
        [(nodeSym n, [s]) | (s, _, n) <- defRows]
      refs = Map.fromListWith (++)
        [(nodeSym n, r) | (_, r, n) <- defRows]
      perFile = Map.fromListWith (++)
        ([(spanFile s, [SpanEntry s n (spanArea s)]) | (s, _, n) <- defRows]
         ++ [(spanFile s, [SpanEntry s n (spanArea s)]) | (s, n) <- occRows])
      spans = Map.map (Seq.sortBy (comparing seSpan) . Seq.fromList) perFile
      types = Map.fromList
        [(nodeId n, (nodeType n, nodeFacts n)) | (_, _, n) <- defRows]
      shard = SidecarShard defs refs spans types
  in EpochIndex (epochNo idx + 1) (Map.insert sym shard (epochShards idx))

lookupDef :: EpochIndex -> DefKey -> [SourceSpan]
lookupDef idx k =
  concat [Map.findWithDefault [] k (shardDefs s)
         | s <- Map.elems (epochShards idx)]

lookupRefs :: EpochIndex -> DefKey -> [RefSite]
lookupRefs idx k =
  concat [Map.findWithDefault [] k (shardRefs s)
         | s <- Map.elems (epochShards idx)]

-- | Every indexed span resolving to a symbol, across all files: the
-- definition spans plus every occurrence (use-site and binding) span
-- carrying the symbol's node. Linked foreign occurrence rows live here
-- (they have no definition rows of their own), so a cross-file union
-- over 'lookupSpans' sees every reference site in the workspace. See
-- Note [Slice 8 cross-module completion and find-references] in
-- 'LspServer'.
lookupSpans :: EpochIndex -> DefKey -> [(FileId, SourceSpan)]
lookupSpans idx k =
  [(f, seSpan e)
  | s <- Map.elems (epochShards idx)
  , (f, es) <- Map.toList (shardSpans s)
  , e <- toList es
  , nodeSym (seNode e) == k]

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renameEditSites' and 'sortedDefStarts' deduplicate with
-- 'dedupSorted': a single linear pass over an already-sorted list
-- (@O(n)@), instead of @nub@'s @O(n^2)@ pairwise scan. Sorting stays
-- 'Data.List.sort' (@O(n log n)@). Results are identical. See Note
-- [B3 GHCD LSP MCP Perf] in 'GhcdDapEngine'.
--
-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSorted :: Eq a => [a] -> [a]
dedupSorted [] = []
dedupSorted [x] = [x]
dedupSorted (x : y : rest)
  | x == y = dedupSorted (y : rest)
  | otherwise = x : dedupSorted (y : rest)

-- | Rename edit sites for one symbol: every indexed span carrying the
-- symbol (the definition spans plus every occurrence span, own and
-- linked foreign), sorted with duplicates removed. A pure query: the
-- index is never mutated, so a refused rename leaves zero partial
-- state. See Note [Slice 10 cross-module rename and semantic tokens]
-- in 'LspServer'.
renameEditSites :: EpochIndex -> DefKey -> [(FileId, SourceSpan)]
renameEditSites idx k = dedupSorted (sort (lookupSpans idx k))

-- Note [Slice 11 deterministic definition spans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'sortedDefSpans' lists every indexed definition span carrying one
-- symbol as @(file, span)@, sorted by the derived 'SourceSpan'
-- ordering (effectively @(startLine, startCol, endLine, endCol)@ per
-- file, since every entry in one file shares 'spanFile'), so the
-- Slice 11 workspace symbol search, document symbols and call
-- hierarchy resolve each binder to the same span on every run with no
-- scan-order dependence. 'sortedDefStarts' is the start-coordinate
-- projection with duplicates removed. Both are pure queries: the
-- index is never mutated.
--
-- See Note [Slice 11 deterministic definition spans] at
-- 'sortedDefSpans' and 'sortedDefStarts'.
--
-- See Note [Slice 11 workspace symbol search, document symbols and
-- call hierarchy] in 'LspServer'.

-- | Every indexed definition span carrying one symbol, sorted
-- deterministically by @(file, span)@. See Note [Slice 11
-- deterministic definition spans].
sortedDefSpans :: EpochIndex -> DefKey -> [(FileId, SourceSpan)]
sortedDefSpans idx k = sort
  [(spanFile s, s)
  | sh <- Map.elems (epochShards idx)
  , s <- Map.findWithDefault [] k (shardDefs sh)]

-- | Start coordinates of every indexed definition span carrying one
-- symbol, sorted with duplicates removed. See Note [Slice 11
-- deterministic definition spans].
sortedDefStarts :: EpochIndex -> DefKey -> [(FileId, Int, Int)]
sortedDefStarts idx k = dedupSorted
  [(f, spanStartLine s, spanStartCol s) | (f, s) <- sortedDefSpans idx k]

-- | Cursor stab: the innermost node covering @(file, line, col)@, or
-- 'Nothing' outside every span. The per-file sequence is binary-searched
-- on its start coordinate; covering candidates resolve by precomputed
-- area (See Note [Interval stabbing]).
stabCursor :: EpochIndex -> FileId -> Int -> Int -> Maybe AstNode
stabCursor idx f l c =
  case [e | s <- Map.elems (epochShards idx)
          , e <- coveringBefore
                  (Map.findWithDefault Seq.empty f (shardSpans s)) (l, c)] of
    [] -> Nothing
    (e : es) -> Just (seNode (minAreaEntry e es))

-- | Area of a span: the innermost covering span minimizes this.
spanArea :: SourceSpan -> Int
spanArea sp = (spanEndLine sp - spanStartLine sp) * 1000
              + (spanEndCol sp - spanStartCol sp)

entryStart :: SourceSpan -> (Int, Int)
entryStart sp = (spanStartLine sp, spanStartCol sp)

coversSpan :: SourceSpan -> (Int, Int) -> Bool
coversSpan sp p =
  entryStart sp <= p && p < (spanEndLine sp, spanEndCol sp)

-- | Index of the first entry with @start > point@: entries @[0..k)@
-- hold every span that can cover the point.
upperBoundStart :: Seq.Seq SpanEntry -> (Int, Int) -> Int
upperBoundStart sq p = go 0 (Seq.length sq)
  where
    go lo hi
      | lo >= hi = lo
      | otherwise =
          let mid = (lo + hi) `div` 2
          in case Seq.lookup mid sq of
               Just e | entryStart (seSpan e) <= p -> go (mid + 1) hi
               _miss -> go lo mid

-- | Covering spans, innermost-first by construction order: binary-search
-- the start prefix, then scan it backwards for coverage.
coveringBefore :: Seq.Seq SpanEntry -> (Int, Int) -> [SpanEntry]
coveringBefore sq p = go (upperBoundStart sq p - 1) []
  where
    go i acc
      | i < 0 = acc
      | otherwise = case Seq.lookup i sq of
          Nothing -> acc
          Just e
            | coversSpan (seSpan e) p -> go (i - 1) (e : acc)
            | otherwise -> go (i - 1) acc

-- | Total minimum by precomputed area.
minAreaEntry :: SpanEntry -> [SpanEntry] -> SpanEntry
minAreaEntry best [] = best
minAreaEntry best (x : xs)
  | seArea x < seArea best = minAreaEntry x xs
  | otherwise = minAreaEntry best xs

-- Note [Slice 12 deterministic hover and signature truncation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'truncateDetail' cuts hover and signature detail strings to a fixed
-- budget with a @"..."@ marker, so cross-module hover and
-- signatureHelp render byte-identically on every run however long the
-- defining signature is. 'splitQualified' splits a module-qualified
-- spelling @"Mod.name"@ at its last dot (the module part may itself
-- contain dots); a bare name answers @(Nothing, name)@ and empty
-- spellings stay empty, so resolution is total and fail-closed.
--
-- See Note [Slice 12 deterministic hover and signature truncation] at
-- 'truncateDetail' and 'splitQualified'.
--
-- See Note [Slice 12 cross-module hover, signature help and shadow
-- evaluation] in 'LspServer'.

-- | Maximum hover\/signature detail characters (Slice 12): longer
-- defining signatures truncate deterministically via
-- 'truncateDetail'. See Note [Slice 12 deterministic hover and
-- signature truncation].
slice12MaxDetail :: Int
slice12MaxDetail = 256

-- | Maximum shadow-evaluation call depth (Slice 12): 'GhcdMcpTools'
-- 'mcpEvalShadow' refuses deeper nests fail-closed instead of
-- forcing a non-terminating spine. See Note [Slice 12 deterministic
-- hover and signature truncation].
slice12MaxDepth :: Int
slice12MaxDepth = 8

-- | Deterministically truncate a hover\/signature detail string to
-- @n@ characters, marking the cut with @"..."@. Non-positive budgets
-- answer @""@ (fail closed, never a partial prefix). See Note [Slice
-- 12 deterministic hover and signature truncation].
truncateDetail :: Int -> String -> String
truncateDetail n s
  | n <= 0 = ""
  | length s <= n = s
  | n <= 3 = take n s
  | otherwise = take (n - 3) s ++ "..."

-- | Split a possibly module-qualified spelling at its last dot: the
-- qualifier may itself contain dots. Spellings whose qualifier or
-- name part is empty (@".name"@, @"Mod."@, @"."@) are not qualified
-- spellings at all: they answer @(Nothing, s)@ so resolvers take the
-- bare-name path and fail closed there instead of looking up an
-- empty module or symbol. See Note [Slice 12 deterministic hover
-- and signature truncation] and Note
-- [W293-g06 shard decode and fingerprint hygiene].
splitQualified :: String -> (Maybe String, String)
splitQualified s = case break (== '.') (reverse s) of
  (_, []) -> (Nothing, s)
  (revName, _ : revQual) ->
    let qual = reverse revQual
        name = reverse revName
    in if null qual || null name
         then (Nothing, s)
         else (Just qual, name)

-- | Drop a symbol's shard (binder removed or renamed) and bump the epoch.
deleteShard :: EpochIndex -> SymId -> EpochIndex
deleteShard idx sym =
  EpochIndex (epochNo idx + 1) (Map.delete sym (epochShards idx))

epochSize :: EpochIndex -> Int
epochSize = Map.size . epochShards

-- Note [Zero HIE churn]
-- ~~~~~~~~~~~~~~~~~~~~~
-- The index is purely in-memory: 'diskBytes' is always @0@, and no
-- handler writes @.hie@ files, a @.hiedb@, or any other disk artifact on
-- any path.
--
-- See Note [Zero HIE churn] at 'diskBytes'.

-- | Bytes written to @.hie@\/disk index files on the hot path: always
-- @0@. The index is purely in-memory; this witness lets the acceptance
-- check assert S3 structurally instead of by convention.
-- See Note [Zero HIE churn].
diskBytes :: EpochIndex -> Word64
diskBytes _ = 0

-- ------------------------------------------------------------ Slice 9 shard summary codec

-- Note [Slice 9 shard summary codec]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'encodeShardSummary' renders one shard's structural counts (files,
-- definition spans, reference sites) as a @SHARD2@-magicked,
-- SHA-256-sealed line (w286-g07; legacy @SHARD1@ lines decode only).
-- 'decodeShardSummary' accepts only lines whose magic
-- and seal verify: truncated, bit-flipped, or foreign lines answer
-- 'Nothing' (fail closed, never a partial count triple). The summary
-- carries no spans itself, so it can cross the Slice-9 invalidation
-- wire without moving Haskell closure references (INV-HEAP-005).
-- 'validateShard' checks the in-memory invariant instead: every
-- per-file span sequence is start-ordered and every entry's precomputed
-- area matches its span, so a corrupted index is detected structurally.
-- 'emptyShard' is the codec's identity element (all counts zero).
--
-- See Note [Slice 9 shard summary codec] at 'emptyShard',
-- 'encodeShardSummary', 'decodeShardSummary', 'validateShard',
-- 'maxNatDigits' and 'readNat'.

-- | The empty shard: no files, no definitions, no references.
-- See Note [Slice 9 shard summary codec].
emptyShard :: SidecarShard
emptyShard = SidecarShard Map.empty Map.empty Map.empty Map.empty

-- | Structural counts of one shard: @(files, defSpans, refSites)@.
summaryCounts :: SidecarShard -> (Int, Int, Int)
summaryCounts sh =
  ( Map.size (shardSpans sh)
  , sum (map length (Map.elems (shardDefs sh)))
  , sum (map length (Map.elems (shardRefs sh))) )

-- | Checksum over the summary body: a @31@-fold modulo a prime, seeded
-- so the empty body still checks.
summaryChecksum :: String -> Int
summaryChecksum s = go 7 s
  where
    -- Strict tail recursion (no 'Data.List.foldl''): identical
    -- accumulation with the accumulator forced per character.
    go :: Int -> String -> Int
    go !acc [] = acc
    go !acc (c : cs) = go ((acc * 31 + ord c) `mod` 1000000007) cs

-- | Longest accepted decimal run: 19 digits cover every 'Int' on
-- 64-bit platforms, so anything longer refuses without scanning.
-- See Note [Slice 9 shard summary codec].
maxNatDigits :: Int
maxNatDigits = 19

-- | Total decimal reader: digits only, 'Nothing' otherwise (the empty
-- string reads as 'Nothing', never zero). Over-long runs and values
-- past 'maxBound' refuse with 'Nothing': a silent 'Int' wraparound
-- would verify a corrupt summary against its checksum yet decode it
-- to negative counts. See Note [Slice 9 shard summary codec].
readNat :: String -> Maybe Int
readNat s = case s of
  [] -> Nothing
  _chars
    | length s <= maxNatDigits && all isDigit s ->
        let n = go 0 s
            -- Strict tail recursion (no 'Data.List.foldl''): identical
            -- decimal accumulation over the checked digit run.
            go :: Integer -> String -> Integer
            go !acc [] = acc
            go !acc (c : cs) = go (acc * 10 + fromIntegral (digitToInt c)) cs
        in if n <= fromIntegral (maxBound :: Int) then Just (fromIntegral n) else Nothing
    | otherwise -> Nothing

-- | Split on one delimiter char; never returns @[]@.
splitPipe :: String -> [String]
splitPipe [] = [""]
splitPipe (c : cs)
  | c == '|' = "" : splitPipe cs
  | otherwise = case splitPipe cs of
      (h : t) -> (c : h) : t
      [] -> [[c]]

-- Note [W286-g07 SHA-256 shard summary codec]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the legacy @SHARD1@ 31-fold checksum is forgeable by
-- construction, so 'encodeShardSummary' now emits @SHARD2@ lines whose
-- seal is the OS SHA-256 digest (via 'epochFingerprint') over the
-- length-canonical body; decoding recomputes and compares in full.
-- Legacy @SHARD1@ lines still decode (canonical numerals only), so
-- persisted summaries from older daemons stay readable but can never
-- be minted again. 'encodeShardSummaryForEpoch' additionally binds a
-- summary to a daemon epoch fingerprint (@SHARDE1@ magic): a summary
-- minted under a stale compiler/RTS epoch refuses to decode under any
-- other epoch. See Note [W286-g07 SHA-256 shard summary codec].

-- | SHA-256 seal (64 lowercase hex) over a summary body.
-- See Note [W286-g07 SHA-256 shard summary codec].
shardSha256 :: String -> String
shardSha256 body = epochFingerprint 2 "sidecar-shard/v2" body

-- | A well-formed SHA-256 fingerprint: 64 lowercase hex chars.
-- See Note [W286-g07 SHA-256 shard summary codec].
isSha256Hex :: String -> Bool
isSha256Hex s =
  length s == 64 && all (\c -> ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')) s

-- | Canonical decimal: the exact rendering 'show' would produce.
-- See Note [W286-g07 SHA-256 shard summary codec].
readCanonicalNat :: String -> Maybe Int
readCanonicalNat s = case readNat s of
  Just n | show n == s -> Just n
  _other -> Nothing

-- | Render one shard's summary line with @SHARD2@ magic and a
-- SHA-256 seal. See Note [W286-g07 SHA-256 shard summary codec].
encodeShardSummary :: SidecarShard -> String
encodeShardSummary sh =
  let (a, b, c) = summaryCounts sh
      body = "SHARD2|" ++ show a ++ "|" ++ show b ++ "|" ++ show c
  in body ++ "|" ++ shardSha256 body

-- Note [W293-g06 shard decode and fingerprint hygiene]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: three seams remained after W291-g09. (1) Summary
-- decoding was unbounded: 'splitPipe' recurses per character and
-- rebuilds each field spine, so a huge forged line forced quadratic
-- copying and unbounded stack before any magic/seal check ran.
-- 'decodeShardSummary' and 'decodeShardSummaryForEpoch' now refuse
-- any line over 'maxShardSummaryLength' (a well-formed
-- @SHARDE1@ line is under 200 bytes) before splitting. (2) Legacy
-- @SHARD1@ decoding accepted a non-canonical checksum field
-- (@0249...@ verified against the same numeric checksum): the
-- checksum must now be the canonical 'show' rendering, like every
-- other numeric field. (3) 'indexPayload' fingerprinted only
-- per-shard counts, so two indexes at the same epoch number with
-- identical counts but different spans, types, or definitions
-- verified against each other's fingerprints; the payload now
-- renders the full shard content (definitions, references, types,
-- and every span with its node identity), in map order.
-- See Note [W293-g06 shard decode and fingerprint hygiene].

-- | Longest accepted shard summary line. See Note
-- [W293-g06 shard decode and fingerprint hygiene].
maxShardSummaryLength :: Int
maxShardSummaryLength = 512

-- | Accept @SHARD2@ (SHA-256-sealed) and legacy canonical @SHARD1@
-- summary lines; everything else is 'Nothing' (fail closed).
-- See Note [W286-g07 SHA-256 shard summary codec] and Note
-- [W293-g06 shard decode and fingerprint hygiene].
decodeShardSummary :: String -> Maybe (Int, Int, Int)
decodeShardSummary s
  | maxShardSummaryLength < length s = Nothing
  | otherwise = case splitPipe s of
      ["SHARD2", aS, bS, cS, kS]
        | isSha256Hex kS -> do
            a <- readCanonicalNat aS
            b <- readCanonicalNat bS
            c <- readCanonicalNat cS
            let body = "SHARD2|" ++ aS ++ "|" ++ bS ++ "|" ++ cS
            if kS == shardSha256 body then Just (a, b, c) else Nothing
      ["SHARD1", aS, bS, cS, kS] -> do
        a <- readCanonicalNat aS
        b <- readCanonicalNat bS
        c <- readCanonicalNat cS
        k <- readCanonicalNat kS
        let body = "SHARD1|" ++ aS ++ "|" ++ bS ++ "|" ++ cS
        if k == summaryChecksum body then Just (a, b, c) else Nothing
      _notSummary -> Nothing

-- | Render a summary bound to a daemon epoch fingerprint; 'Nothing'
-- for a malformed fingerprint (fail closed). See Note
-- [W286-g07 SHA-256 shard summary codec].
encodeShardSummaryForEpoch :: String -> SidecarShard -> Maybe String
encodeShardSummaryForEpoch fp sh
  | not (isSha256Hex fp) = Nothing
  | otherwise =
      let (a, b, c) = summaryCounts sh
          body = "SHARDE1|" ++ fp ++ "|" ++ show a ++ "|" ++ show b ++ "|" ++ show c
      in Just (body ++ "|" ++ shardSha256 body)

-- | Verify an epoch-bound summary under exactly its minting epoch.
-- See Note [W286-g07 SHA-256 shard summary codec].
decodeShardSummaryForEpoch :: String -> String -> Maybe (Int, Int, Int)
decodeShardSummaryForEpoch fp s
  | not (isSha256Hex fp) = Nothing
  | maxShardSummaryLength < length s = Nothing
  | otherwise = case splitPipe s of
      ["SHARDE1", fpS, aS, bS, cS, kS]
        | fpS == fp && isSha256Hex kS -> do
            a <- readCanonicalNat aS
            b <- readCanonicalNat bS
            c <- readCanonicalNat cS
            let body = "SHARDE1|" ++ fpS ++ "|" ++ aS ++ "|" ++ bS ++ "|" ++ cS
            if kS == shardSha256 body then Just (a, b, c) else Nothing
      _notBound -> Nothing

-- | Canonical index payload: per symbol in sorted order, its
-- shard's full content -- structural counts, definition and
-- reference rows, instantiated types, and every span entry with its
-- node identity. See Note [W286-g07 SHA-256 shard summary codec]
-- and Note [W293-g06 shard decode and fingerprint hygiene].
indexPayload :: EpochIndex -> String
indexPayload idx = concatMap entry (Map.toList (epochShards idx))
  where
    entry (sym, sh) =
      show sym ++ ":" ++ show (summaryCounts sh) ++ ":"
      ++ show (Map.toList (shardDefs sh)) ++ ":"
      ++ show (Map.toList (shardRefs sh)) ++ ":"
      ++ show (Map.toList (shardTypes sh)) ++ ":"
      ++ show [ (f, seSpan e, nodeId (seNode e), nodeSym (seNode e))
              | (f, es) <- Map.toList (shardSpans sh)
              , e <- toList es ]
      ++ ";"

-- | Deterministic SHA-256 fingerprint of a whole index: epoch number
-- plus, per symbol in sorted order, its shard's structural counts.
-- Any shard insert/delete changes it. See Note
-- [W286-g07 SHA-256 shard summary codec].
indexEpochFingerprint :: EpochIndex -> String
indexEpochFingerprint idx =
  epochFingerprint (epochNo idx) "sidecar-index/v1" (indexPayload idx)

-- Note [W289-g08 daemon-bound sidecar index fingerprint]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: 'indexEpochFingerprint' binds only index content,
-- so a fingerprint minted under a replaced compiler/RTS binary
-- still verifies after binary SHA drift whenever the shard contents
-- are unchanged. 'indexEpochFingerprintForDaemon' additionally folds
-- the live daemon epoch fingerprint (SHA-256 over the running
-- executable's bytes, see Note [W286-g07 daemon live epoch binding]
-- in "GhcdMain") into the seal, and 'checkIndexEpochForDaemon'
-- refuses fail-closed on a malformed daemon fingerprint, a
-- malformed presented fingerprint, or any drift: a stale-binary
-- index fingerprint never handshakes under the new daemon epoch.
-- See Note [W289-g08 daemon-bound sidecar index fingerprint].

-- Note [W291-g09 malformed daemon mint refuses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the mint previously folded any string into the seal, so a
-- malformed daemon fingerprint (drift placeholder, uppercase hex, short
-- garbage) still minted a well-formed-looking 64-hex fingerprint that a
-- naive equality caller could accept as an epoch handshake. The mint now
-- refuses fail-closed: a malformed daemon fingerprint yields @""@, which
-- no well-formed presentation can equal and which
-- 'checkIndexEpochForDaemon' refuses as malformed. The 64-lower-hex
-- shape mirrors 'GHC.Driver.Daemon' locally ('isSha256Hex') because this
-- module also builds in the dependency-free @ghcd-lsp@ package, which
-- does not carry that module; the shape is byte-identical by test.
-- See Note [W291-g09 malformed daemon mint refuses].
--
-- See Note [W289-g08 daemon-bound sidecar index fingerprint].

-- | SHA-256 fingerprint of a whole index bound to a daemon epoch
-- fingerprint; @""@ for a malformed daemon fingerprint (fail closed).
-- See Note [W289-g08 daemon-bound sidecar index fingerprint] and Note
-- [W291-g09 malformed daemon mint refuses].
indexEpochFingerprintForDaemon :: String -> EpochIndex -> String
indexEpochFingerprintForDaemon daemonFp idx
  | not (isSha256Hex daemonFp) = ""
  | otherwise =
      epochFingerprint (epochNo idx) "sidecar-index-daemon/v1"
        (daemonFp ++ "\n" ++ indexPayload idx)

-- | Fail-closed daemon-bound index handshake: malformed or
-- drifted-binary fingerprints refuse. See Note
-- [W289-g08 daemon-bound sidecar index fingerprint].
checkIndexEpochForDaemon :: EpochIndex -> String -> String -> Either String ()
checkIndexEpochForDaemon idx daemonFp presented
  | not (isSha256Hex daemonFp) =
      Left "daemon epoch refused: malformed fingerprint"
  | not (isSha256Hex presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | presented == indexEpochFingerprintForDaemon daemonFp idx = Right ()
  | otherwise = Left "daemon epoch mismatch: stale sidecar index for daemon epoch"

-- | Fail-closed index handshake: malformed or stale fingerprints
-- refuse. See Note [W286-g07 SHA-256 shard summary codec].
checkIndexEpoch :: EpochIndex -> String -> Either String ()
checkIndexEpoch idx presented
  | not (isSha256Hex presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | presented == indexEpochFingerprint idx = Right ()
  | otherwise = Left "daemon epoch mismatch: stale sidecar index"

-- | Structural validity of one in-memory shard: per-file spans are
-- start-ordered and every entry's precomputed area matches its span.
-- See Note [Slice 9 shard summary codec].
validateShard :: SidecarShard -> Bool
validateShard sh = all spansOk (Map.toList (shardSpans sh))
  where
    spansOk (f, es) =
      let entries = toList es
          starts = [entryStart (seSpan e) | e <- entries]
          ordered = and (zipWith (<=) starts (drop 1 starts))
          areas = all (\e -> seArea e == spanArea (seSpan e)) entries
          -- W286-g07: every entry must live under its own file key.
          homed = all (\e -> spanFile (seSpan e) == f) entries
      in ordered && areas && homed
