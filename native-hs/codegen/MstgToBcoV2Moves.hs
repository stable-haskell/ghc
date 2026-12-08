-- SPDX-License-Identifier: Apache-2.0
-- | Standard parallel-copy move resolver for the BCOv2 register compiler.
--
-- Argument and result transfers in @BCOv2@ have parallel-copy semantics
-- when source and destination windows overlap (GIP @2.5@): sources stay
-- rooted until every destination reference is installed, and only then
-- may obsolete sources be cleared. A naive sequential emission of
-- @dst := src@ copies is wrong for permutations and cycles
-- (@x, y := y, x@).
--
-- 'resolveSlotMoves' sequentializes one bank of parallel copies with at
-- most one temporary slot (cycle-break with a single temp). The temp is
-- chosen deterministically as one past the highest slot mentioned, so
-- callers never need to reserve it and no precondition is required.
module MstgToBcoV2Moves
  ( SlotMove (..)
  , resolveSlotMoves
  -- * B3 O(N log N) single-pass resolver (See Note [B3 BcoV2 Arm32 Perf]).
  , resolveSlotMovesB3
  , dedupB3
  , maxSlotB3
  , tmpSlotB3
  , popReadyB3
  , extractCycleB3
  , orderCycleB3
  , emitCycleB3
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

-- | One sequential copy @dst := src@ within a single register bank.
data SlotMove = SlotMove
  { smDst :: Int
  , smSrc :: Int
  } deriving (Eq, Show)

-- | Sequentialize parallel copies @[(dst, src)]@ using at most one temp.
--
-- * Identity copies are dropped.
-- * Duplicate writers to one slot keep the last occurrence.
-- * A copy whose source is not written by any remaining copy is emitted
--   directly (Sethi-Ullman ready rule).
-- * Otherwise the pending copies contain a directed cycle; one cycle is
--   extracted and rotated through the temp (@tmp := s0@, reversed chain,
--   @d0 := tmp@), then resolution continues with the remainder.
-- * The temp is @1 +@ the highest slot mentioned (1 when empty),
--   hence distinct from every source and destination.
resolveSlotMoves :: [(Int, Int)] -> [SlotMove]
resolveSlotMoves moves = go (dedup moves)
  where
    tmp = 1 + maxSlotB3 (concatMap (\(d, s) -> [d, s]) moves)
    go [] = []
    go pending = case popReady pending of
      Just (m, rest) -> toMove m : go rest
      Nothing -> case extractCycle pending of
        ([], _) -> map toMove pending
        (cyc, rest) -> emitCycle tmp cyc ++ go rest
    toMove (d, s) = SlotMove d s

-- | Drop identities and earlier duplicate writers (last occurrence wins).
dedup :: [(Int, Int)] -> [(Int, Int)]
dedup ms = reverse (insertAll [] (reverse ms))
  where
    insertAll _ [] = []
    insertAll seen ((d, s) : rest)
      | d == s = insertAll seen rest
      | any ((== d) . fst) seen = insertAll seen rest
      | otherwise = (d, s) : insertAll ((d, s) : seen) rest

-- | Pop a ready copy: one whose source no remaining copy writes.
popReady :: [(Int, Int)] -> Maybe ((Int, Int), [(Int, Int)])
popReady ms = seek ms []
  where
    dsts = map fst ms
    seek [] _ = Nothing
    seek ((d, s) : rest) acc
      | s `notElem` dsts = Just ((d, s), acc ++ rest)
      | otherwise = seek rest ((d, s) : acc)

-- | Pop the first copy writing the wanted slot.
popDst :: Int -> [(Int, Int)] -> Maybe ((Int, Int), [(Int, Int)])
popDst _ [] = Nothing
popDst want ((d, s) : ms)
  | d == want = Just ((d, s), ms)
  | otherwise = case popDst want ms of
      Nothing -> Nothing
      Just (m, rest) -> Just (m, (d, s) : rest)

-- | Pop the first copy reading the wanted slot.
popSrc :: Int -> [(Int, Int)] -> Maybe ((Int, Int), [(Int, Int)])
popSrc _ [] = Nothing
popSrc want ((d, s) : ms)
  | s == want = Just ((d, s), ms)
  | otherwise = case popSrc want ms of
      Nothing -> Nothing
      Just (m, rest) -> Just (m, (d, s) : rest)

-- | Split off one directed cycle. Precondition: no identity copies and
-- no ready copy (every source is also a destination). The @Nothing@
-- fallback is unreachable under that precondition; it returns the input
-- untouched so the function stays total.
extractCycle :: [(Int, Int)] -> ([(Int, Int)], [(Int, Int)])
extractCycle [] = ([], [])
extractCycle (m0@(_d0, s0) : rest) = seek s0 [m0] rest [fst m0]
  where
    seek want acc rs trail
      | want `elem` trail = splitCycle want acc rs
      | otherwise = case popDst want rs of
          Just (m@(_d, s), rsNext) -> seek s (m : acc) rsNext (fst m : trail)
          Nothing -> ([], m0 : rest)

-- | Divide the predecessor chain at the repeated slot: moves whose
-- destination closes the loop form the cycle, the rest stays pending.
splitCycle :: Int -> [(Int, Int)] -> [(Int, Int)] -> ([(Int, Int)], [(Int, Int)])
splitCycle want acc rs =
  let cycDsts = want : takeWhile (/= want) (map fst acc)
      isCyc (d, _) = d `elem` cycDsts
  in (filter isCyc acc, rs ++ filter (not . isCyc) acc)

-- | Order a cycle head-first: each element reads the previous
-- destination. The @Nothing@ fallback ends the chain early (best
-- effort on malformed input, which keeps the function total).
orderCycle :: [(Int, Int)] -> [(Int, Int)]
orderCycle [] = []
orderCycle (m0@(_d0, _) : rest) = m0 : follow (fst m0) rest
  where
    follow _ [] = []
    follow cur ms = case popSrc cur ms of
      Just ((d, s), msNext) -> (d, s) : follow d msNext
      Nothing -> []

-- | Rotate one ordered cycle through the temp. For
-- @[(d0,s0),(d1,d0),..,(dk,d{k-1})]@ with @s0 == dk@ this emits
-- @tmp := s0@, @dk := d{k-1}@ down to @d1 := d0@, then @d0 := tmp@,
-- so every destination is written only after its old value is consumed.
emitCycle :: Int -> [(Int, Int)] -> [SlotMove]
emitCycle tmp cyc = case orderCycle cyc of
  [] -> []
  ((d0, s0) : restChain) ->
    SlotMove tmp s0
      : [SlotMove d s | (d, s) <- reverse restChain]
      ++ [SlotMove d0 tmp]

-- ---------------------------------------------------------------------------
-- B3 O(N log N) single-pass resolver.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy resolver above is quadratic in the number of pending
-- copies: 'dedup' scans the kept list per copy (@any ... seen@),
-- 'popReady' rebuilds the destination list and appends (@acc ++ rest@)
-- per emitted copy, and cycle extraction walks association lists with
-- 'popDst'\/'popSrc'. Lowering large join continuations and call-site
-- transfers (thousands of parallel copies) therefore degrades
-- superlinearly.
--
-- The @B3@ entry points below keep deterministic, semantically
-- identical emission: applied to distinct symbolic inputs, the
-- 'resolveSlotMovesB3' sequence leaves every slot holding the same
-- value as the 'resolveSlotMoves' sequence (pinned by
-- @PerfNativeBcov2Arm32B3Check@, which checks exact equality on
-- targeted fixtures plus a symbolic simulation on a broader corpus,
-- including scaled permutations). Independent moves may be emitted
-- in a different order than the legacy driver, but every destination
-- is written exactly once and only after its old value is consumed,
-- so downstream code is unaffected.
--
-- The @B3@ driver runs in @O(N log N)@: de-duplication indexes
-- writers in a strict 'Map.Map' (last occurrence wins, order restored
-- by a single traversal of the kept index), and the worklist keeps a
-- ready queue plus a source waiters index ('Map.Map'), so each
-- destination is emitted exactly once and each becoming-ready edge is
-- processed once. Cycles are extracted by following 'Map.Map' links.
-- No new flags, no benchmark-name special-casing (INV-QUAL-006);
-- output is deterministic across runs and platforms (maps are
-- traversed with 'Map.toAscList'; the queue order is a pure function
-- of the input). See Note [B3 BcoV2 Arm32 Perf].
--
-- Totality (INV-QUAL-004, w247): slot maxima are explicit strict
-- tail recursion ('maxSlotB3', forced at every step, @0@ on @[]@),
-- identical to the retired lazy folds on every input.
resolveSlotMovesB3 :: [(Int, Int)] -> [SlotMove]
resolveSlotMovesB3 moves =
  let deduped = dedupB3 moves
      dstMap = Map.fromList deduped
      waiters0 = Map.fromListWith (++) [(s, [d]) | (d, s) <- deduped]
      waiters = Map.map reverse waiters0
      ready = Seq.fromList [d | (d, s) <- deduped, not (Map.member s dstMap)]
  in go dstMap waiters ready []
  where
    tmp = tmpSlotB3 moves
    go dstMap waiters ready acc = case Seq.viewl ready of
      d Seq.:< q -> case Map.lookup d dstMap of
        -- Already emitted (a duplicate queue entry): skip.
        Nothing -> go dstMap waiters q acc
        Just s ->
          let dstMapNext = Map.delete d dstMap
              newly =
                Seq.fromList
                  [ w
                  | w <- Map.findWithDefault [] d waiters
                  , Map.member w dstMapNext
                  ]
              -- Each destination enters the queue at most twice (once
              -- initially, once via its source's emission), so the
              -- total queue traffic is @O(N)@ dequeues/enqueues.
          in go dstMapNext waiters (q Seq.>< newly) (SlotMove d s : acc)
      Seq.EmptyL -> case Map.minViewWithKey dstMap of
        Nothing -> reverse acc
        Just ((d0, _), _) ->
          let (cyc, dstMapNext) = extractCycleB3 d0 dstMap
          in if null cyc
               -- Unreachable when the ready queue is empty (every
               -- remaining source is then a destination, so the walk
               -- must close a cycle); kept total like the legacy
               -- fallback, emitting the remainder directly.
               then reverse acc ++ [SlotMove d s | (d, s) <- Map.toAscList dstMap]
               else
                 let movesNext = emitCycleB3 tmp cyc
                     accNext = reverse movesNext ++ acc
                     newly =
                       Seq.fromList
                         [ w
                         | c <- map fst cyc
                         , w <- Map.findWithDefault [] c waiters
                         , Map.member w dstMapNext
                         ]
                 in go dstMapNext waiters newly accNext

-- | De-duplicate parallel copies in @O(N log N)@: drop identities,
-- keep the last occurrence of each destination, restore input order
-- by the kept occurrence index. Agrees with 'dedup' exactly.
dedupB3 :: [(Int, Int)] -> [(Int, Int)]
dedupB3 moves = [mv | (_, mv) <- Map.toAscList byIdx]
  where
    -- Index by destination for last-wins combining, then reindex by
    -- the kept occurrence index so the output order is the input
    -- order of last occurrences (exactly like 'dedup').
    byIdx :: Map.Map Int (Int, Int)
    byIdx = Map.fromList (Map.elems keepLast)
    keepLast :: Map.Map Int (Int, (Int, Int))
    keepLast = Map.fromListWith pickLast
      [(d, (i, (d, s))) | (i, (d, s)) <- zip [0 :: Int ..] moves, d /= s]
    pickLast new _old = new

-- | Total maximum slot mentioned (@0@ on @[]@): explicit strict
-- tail recursion (identical maxima to the retired lazy folds on
-- every input). See Note [B3 BcoV2 Arm32 Perf].
maxSlotB3 :: [Int] -> Int
maxSlotB3 = goMaxB3 0
  where
    goMaxB3 m [] = m
    goMaxB3 m (x : xs) = let m' = max m x in m' `seq` goMaxB3 m' xs

-- | Temporary slot: one past the highest slot mentioned (1 when
-- empty). Factored so both resolvers share the choice. Agrees with
-- the legacy @tmp@ binding.
tmpSlotB3 :: [(Int, Int)] -> Int
tmpSlotB3 moves =
  1 + maxSlotB3 [x | (d, s) <- moves, x <- [d, s]]

-- | Pop the first ready destination from a work queue: one whose
-- source is not written by any remaining copy. The writer set is
-- passed in (computed once by the caller) instead of being rebuilt
-- per copy as in 'popReady'. Returns the move, the remaining queue,
-- and the writer set with the emitted destination removed.
popReadyB3
  :: Set.Set Int -> [(Int, Int)] -> Maybe ((Int, Int), [(Int, Int)], Set.Set Int)
popReadyB3 writers queue = seek queue []
  where
    seek [] _ = Nothing
    seek ((d, s) : rest) acc
      | Set.notMember s writers =
          Just ((d, s), reverse acc ++ rest, Set.delete d writers)
      | otherwise = seek rest ((d, s) : acc)

-- | Split off one directed cycle starting from the given destination
-- by following 'Map.Map' links, in @O(k log N)@ for a @k@-cycle.
-- Returns the cycle head-first (each element reads the previous
-- destination) plus the remaining map. The @Nothing@ fallback keeps
-- the function total on inputs with a ready copy (unreachable from
-- 'resolveSlotMovesB3', which only calls this when the ready queue is
-- empty).
extractCycleB3 :: Int -> Map.Map Int Int -> ([(Int, Int)], Map.Map Int Int)
extractCycleB3 d0 dstMap = walk d0 Map.empty []
  where
    walk cur trail order = case Map.lookup cur dstMap of
      Nothing -> ([], dstMap)
      Just src
        | Map.member cur trail ->
            let k = trail Map.! cur
                visited = reverse order
                cyc = drop k visited
                pairs = [(d, dstMap Map.! d) | d <- cyc]
            in (orderCycleB3 pairs, foldr Map.delete dstMap cyc)
        | Map.member src dstMap ->
            walk src (Map.insert cur (length order) trail) (cur : order)
        | otherwise -> ([], dstMap)

-- | Order an unordered cycle set head-first: each element reads the
-- previous destination. Indexed by a strict 'Map.Map' instead of the
-- linear 'popSrc' walk. Agrees with 'orderCycle' on true cycles
-- (unique destinations and sources, as produced by 'extractCycleB3').
orderCycleB3 :: [(Int, Int)] -> [(Int, Int)]
orderCycleB3 [] = []
orderCycleB3 cyc@(m0 : _) =
  let byDst = Map.fromList cyc
      bySrc = Map.fromList [(s, d) | (d, s) <- cyc]
      (d0, _) = m0
  in follow d0 byDst bySrc (length cyc)
  where
    follow _ _ _ 0 = []
    follow cur byDst bySrc n = case Map.lookup cur byDst of
      Nothing -> []
      Just s ->
        (cur, s)
          : (case Map.lookup cur bySrc of
               Nothing -> []
               Just nxt -> follow nxt byDst bySrc (n - 1))

-- | Rotate one head-first ordered cycle through the temp. Agrees with
-- 'emitCycle' on ordered cycles.
emitCycleB3 :: Int -> [(Int, Int)] -> [SlotMove]
emitCycleB3 _ [] = []
emitCycleB3 tmp ((d0, s0) : restChain) =
  SlotMove tmp s0
    : [SlotMove d s | (d, s) <- reverse restChain]
    ++ [SlotMove d0 tmp]
