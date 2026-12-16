-- SPDX-License-Identifier: Apache-2.0
-- | Total list indexing and digit helpers for the MSTG backend family.
--
-- Every helper is total: out-of-range or malformed input yields
-- 'Nothing' (or a benign fallback documented at the use site) instead
-- of throwing a 'Prelude' partial-function exception. Use sites keep
-- their existing range guards where present, so reachable behavior is
-- bit-identical and the 'Nothing'/'Left' branches are fail-closed
-- backstops for unreachable indexes.
module MstgTotal
  ( indexList
  , lastMay
  , snocView
  , headMay
  , zipExactMay
  , zipExactOrRemainder
  , hexDigitChar
  , hexNibbleValue
  , decodeHexByte
  , decodeHexBytes
  , parseNatBounded
  , padHexLeft
  , hasDuplicate
  ) where

import Data.List (sort)

-- Note [Total indexing over guarded lists]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- MSTG lowering, codec, and pipeline code historically used the partial
-- operators '(!!)', 'last', 'init', and 'read' behind range guards
-- ('idx < length xs', non-empty matches, 'validDigits'-checked text).
-- The guards made every crash unreachable in practice but left crash
-- primitives in production code (INV-QUAL-004). Repairs in this
-- directory replace each guarded partial with the total helper here
-- and handle 'Nothing' fail-closed ('Left', 'throwE', 'usage', or a
-- local error value), preserving the exact reachable behavior.
-- New code must use these helpers (or an explicit 'case') instead of
-- reintroducing '(!!)' / 'last' / 'init' / 'read'.
--
-- B3 audit (See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'): every
-- helper here is already total and single-pass ('drop' walks the
-- prefix once, 'snocView' carries one accumulator, 'hexDigitChar' is
-- one range-free case split), so no rewrite was needed.

-- | Total list index: 'Nothing' for negative or past-the-end indexes.
indexList :: [a] -> Int -> Maybe a
indexList xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (y : _) -> Just y
      [] -> Nothing

-- | Total 'last': 'Nothing' on the empty list.
lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay (x : xs) = Just (go x xs)
  where
    go y [] = y
    go _ (y : ys) = go y ys

-- | Total 'init'/'last' pair: 'Nothing' on the empty list.
snocView :: [a] -> Maybe ([a], a)
snocView [] = Nothing
snocView (x : xs) = Just (go [] x xs)
  where
    go acc l [] = (reverse acc, l)
    go acc l (y : ys) = go (l : acc) y ys

-- | Total 'head': 'Nothing' on the empty list.
headMay :: [a] -> Maybe a
headMay [] = Nothing
headMay (x : _) = Just x

-- Note [Exact pairing or refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'zip' and 'zipWith' silently truncate to the shorter list. That
-- truncation is a latent miscompilation whenever two lists must pair
-- one-to-one (let binders with their RHSs in 'StgToMstg', binders with
-- their registered renamer identities in 'StgToMstgDriver'): a length
-- drift introduced by a later edit would drop a binding without any
-- diagnostic. 'zipExactMay' makes the pairing exact or refused:
-- 'Nothing' on any length mismatch, and callers handle 'Nothing'
-- fail-closed (a recorded translation error, never a dropped binder).
-- On equal-length inputs, which every current call site constructs by
-- mapping over one list, the result is identical to 'zip'.

-- | Total exact zip: 'Nothing' unless both lists have the same length.
zipExactMay :: [a] -> [b] -> Maybe [(a, b)]
zipExactMay [] [] = Just []
zipExactMay (x : xs) (y : ys) = ((x, y) :) <$> zipExactMay xs ys
zipExactMay _ _ = Nothing

-- | Total hex digit: 'Just' for 0..15, 'Nothing' otherwise.
hexDigitChar :: Int -> Maybe Char
hexDigitChar 0 = Just '0'
hexDigitChar 1 = Just '1'
hexDigitChar 2 = Just '2'
hexDigitChar 3 = Just '3'
hexDigitChar 4 = Just '4'
hexDigitChar 5 = Just '5'
hexDigitChar 6 = Just '6'
hexDigitChar 7 = Just '7'
hexDigitChar 8 = Just '8'
hexDigitChar 9 = Just '9'
hexDigitChar 10 = Just 'a'
hexDigitChar 11 = Just 'b'
hexDigitChar 12 = Just 'c'
hexDigitChar 13 = Just 'd'
hexDigitChar 14 = Just 'e'
hexDigitChar 15 = Just 'f'
hexDigitChar _ = Nothing

-- Note [Total hex padding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'StgToMstg.hexN' and the key renderer's two-digit escape padded with
-- @replicate (width - length h) '0' ++ h@. That expression was only
-- defined by accident: 'replicate' of a negative count yields @[]@, so
-- an over-wide hex string (or a negative width from a future caller)
-- silently changed meaning instead of failing an obvious precondition.
-- 'padHexLeft' makes the contract explicit and total: a non-positive
-- width, or a string already at least @width@ long, is returned
-- unchanged (never truncated, so a value can never lose digits);
-- otherwise @'0'@s pad on the left to exactly @width@. On every input
-- the old call sites actually reached (byte hex, 32/64-bit float bits,
-- control-character escapes: all at most @width@ digits) the result is
-- byte-identical.

-- | Total left zero-padding to a minimum width; never truncates.
padHexLeft :: Int -> String -> String
padHexLeft width s = replicate (max 0 (width - length s)) '0' ++ s

-- Note [Non-truncating exact pairing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'zipExactMay' refuses a length mismatch but discards both leftover
-- tails, which forced callers that must stay total without a failure
-- channel (the pure local renamer in "StgToMstgDriver") to fall back to
-- truncating 'zip'. 'zipExactOrRemainder' pairs the common prefix and
-- returns the unpaired remainders explicitly, so no caller ever has to
-- choose between dropping an element and crashing: a caller with an
-- error channel records the mismatch and refuses; a pure caller
-- processes the grouped pairs and then the explicit leftovers. On
-- equal-length inputs the pairs are exactly 'zip' and both remainders
-- are empty, so reachable behavior is unchanged.

-- | Pair the common prefix exactly; unpaired tails are returned, never
-- dropped. Both remainders empty iff the inputs had equal length.
zipExactOrRemainder :: [a] -> [b] -> ([(a, b)], [a], [b])
zipExactOrRemainder (x : xs) (y : ys) =
  let (pairs, leftA, leftB) = zipExactOrRemainder xs ys
   in ((x, y) : pairs, leftA, leftB)
zipExactOrRemainder xs ys = ([], xs, ys)

-- Note [Total hex and decimal decoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'hexDigitChar' renders one nibble; the inverse direction previously
-- had no total form in this module, so readers resorted to 'read' or
-- hand-rolled digit scans behind distant guards. 'hexNibbleValue' is
-- the exact inverse on @0..15@ (both cases accepted), 'decodeHexByte'
-- admits exactly two hex digits, 'decodeHexBytes' admits exactly a
-- sequence of such pairs, and 'parseNatBounded' parses a non-empty
-- ASCII decimal numeral by a checked fold (no 'read', no overflow:
-- the accumulator is an 'Integer' compared against the bound at every
-- step, and any non-digit, empty input, negative bound, or
-- over-bound value is 'Nothing'). Every refusal is a value the caller
-- handles fail-closed; on valid input the decoders round-trip the
-- encoders above ('hexDigitChar'/'padHexLeft' byte rendering and the
-- @-O<n>@ digit spelling the driver records).

-- | Total hex nibble value: @Just@ for @0-9@/@a-f@/@A-F@, else 'Nothing'.
hexNibbleValue :: Char -> Maybe Int
hexNibbleValue c
  | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
  | c >= 'a' && c <= 'f' = Just (10 + fromEnum c - fromEnum 'a')
  | c >= 'A' && c <= 'F' = Just (10 + fromEnum c - fromEnum 'A')
  | otherwise = Nothing

-- | Total two-digit hex byte: 'Nothing' unless exactly two hex digits.
decodeHexByte :: String -> Maybe Int
decodeHexByte [hi, lo] = do
  h <- hexNibbleValue hi
  l <- hexNibbleValue lo
  pure (16 * h + l)
decodeHexByte _ = Nothing

-- | Total hex byte string: 'Nothing' on odd length or any non-hex digit.
decodeHexBytes :: String -> Maybe [Int]
decodeHexBytes [] = Just []
decodeHexBytes (a : b : rest) = do
  byte <- decodeHexByte [a, b]
  (byte :) <$> decodeHexBytes rest
decodeHexBytes _ = Nothing

-- Note [Duplicate detection is a total helper]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgLint' refused some duplicate-declaration shapes with its own
-- private 'Set' pass but let duplicate case-alternative heads (two
-- 'MLitAlt's of one literal, two 'MDataAlt's of one constructor, two
-- DEFAULTs) through unchecked: the second head is dead IR a backend
-- may match first, silently shadowing the intended alternative.
-- 'hasDuplicate' is the shared total form (sort-based, base-only, so
-- this module stays dependency-free): 'True' iff some value occurs
-- at least twice. On duplicate-free input (every GHC-produced case)
-- it is 'False' by construction, so the lint refusal it feeds can
-- never fire on real compiler output.

-- | Total duplicate test: 'True' iff any element repeats.
hasDuplicate :: Ord a => [a] -> Bool
hasDuplicate xs = go (sort xs)
  where
    go (a : b : rest) = a == b || go (b : rest)
    go _ = False

-- | Total bounded decimal numeral: 'Nothing' for a negative bound,
-- empty or non-digit input, or a value above the bound.
parseNatBounded :: Int -> String -> Maybe Int
parseNatBounded bound digits
  | bound < 0 = Nothing
  | otherwise = case foldDigits digits of
      Nothing -> Nothing
      Just value
        | value <= toInteger bound -> Just (fromInteger value)
        | otherwise -> Nothing
  where
    foldDigits [] = Nothing
    foldDigits (c : cs) = go (toInteger <$> digitValue c) cs
    go Nothing _ = Nothing
    go (Just acc) [] = Just acc
    go (Just acc) (c : cs)
      | acc > toInteger bound = Nothing
      | otherwise = go (plusDigit acc c) cs
    plusDigit acc c = case digitValue c of
      Nothing -> Nothing
      Just d -> Just (10 * acc + toInteger d)
    digitValue c
      | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
      | otherwise = Nothing
