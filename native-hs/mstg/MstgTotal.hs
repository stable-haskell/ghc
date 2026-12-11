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
  , hexDigitChar
  , padHexLeft
  ) where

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
