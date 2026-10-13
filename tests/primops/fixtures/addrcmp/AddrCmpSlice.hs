-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- W2-R1 ADDR-ORD slice: lt/le/gt/ge/neAddr# over nullAddr#-derived
-- addresses (small non-negative offsets, so signed and unsigned order
-- agree natively and the observations are pure-pointer arithmetic with
-- no dereference). Native compile with pinned GHC -O0 and -O1; export
-- with ghc-jvm-frontend --jstg-out DIR -O1 -no-link AddrCmpSlice.hs.
-- The NOINLINE wrappers keep the primops (NoEffect but link-time
-- operands GHC cannot fold through the opaque address builder) visible
-- at -O0 and -O1; the tests assert the primops survived in the emitted
-- JSTG. Entry selects by its Int# argument (0-15); any other argument
-- reads -1. Entries 14-15 discriminate unsigned order: at (-1#) is the
-- all-bits-set word, above at 0# unsigned but below it signed.
module AddrCmpSlice (entry) where

import GHC.Exts

{-# NOINLINE at #-}
at :: Int# -> Addr#
at i = plusAddr# nullAddr# i

{-# NOINLINE ltPair #-}
ltPair :: Addr# -> Addr# -> Int#
ltPair a b = ltAddr# a b

{-# NOINLINE lePair #-}
lePair :: Addr# -> Addr# -> Int#
lePair a b = leAddr# a b

{-# NOINLINE gtPair #-}
gtPair :: Addr# -> Addr# -> Int#
gtPair a b = gtAddr# a b

{-# NOINLINE gePair #-}
gePair :: Addr# -> Addr# -> Int#
gePair a b = geAddr# a b

{-# NOINLINE nePair #-}
nePair :: Addr# -> Addr# -> Int#
nePair a b = neAddr# a b

entry :: Int# -> Int#
entry n = case n of
  0# -> ltPair (at 0#) (at 1#) -- LT: below -> 1
  1# -> ltPair (at 1#) (at 0#) -- LT: above -> 0
  2# -> ltPair (at 5#) (at 5#) -- LT: equal -> 0
  3# -> lePair (at 5#) (at 5#) -- LE: equal -> 1
  4# -> lePair (at 6#) (at 5#) -- LE: above -> 0
  5# -> lePair (at 4#) (at 5#) -- LE: below -> 1
  6# -> gtPair (at 1#) (at 0#) -- GT: above -> 1
  7# -> gtPair (at 4#) (at 4#) -- GT: equal -> 0
  8# -> gtPair (at 3#) (at 4#) -- GT: below -> 0
  9# -> gePair (at 4#) (at 4#) -- GE: equal -> 1
  10# -> gePair (at 3#) (at 4#) -- GE: below -> 0
  11# -> gePair (at 5#) (at 4#) -- GE: above -> 1
  12# -> nePair (at 2#) (at 3#) -- NE: distinct -> 1
  13# -> nePair (at 7#) (at 7#) -- NE: equal -> 0
  14# -> ltPair (at 0#) (at -1#) -- LT unsigned: 0 < MAX -> 1
  15# -> ltPair (at -1#) (at 0#) -- LT unsigned: MAX < 0 -> 0
  _ -> -1#
