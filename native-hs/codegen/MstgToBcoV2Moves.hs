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
  ) where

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
    tmp = 1 + foldl max 0 (concatMap (\(d, s) -> [d, s]) moves)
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
