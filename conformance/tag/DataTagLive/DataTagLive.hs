-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: non-tail dataToTag# with live variables saved across the
-- ENTER (reviewer probe TQ2Live shape, DT-4). tagL scrutinises y and w
-- after the primop, so words a/b and the ref w are live across the ENTER
-- while x is a thunk whose evaluation recurses 20000 levels deep.
-- Expected value: t +# a *# 100# +# b *# 10000# = 7 + 300 + 50000 = 50307.
-- Every scrutinee is built from the entry Int# through NOINLINE helpers so
-- STG cannot constant-fold the primop (Int16Mul precedent).
module DataTagLive (entry, Eight(..)) where

import GHC.Exts

data Eight = E0 | E1 | E2 | E3 | E4 | E5 | E6 | E7

{-# NOINLINE mkA #-}
mkA :: Int# -> Int
mkA n = case n of
  0# -> I# 3#
  _ -> I# 9#

{-# NOINLINE mkB #-}
mkB :: Int# -> Int
mkB n = case n of
  0# -> I# 5#
  _ -> I# 7#

{-# NOINLINE mkW #-}
mkW :: Int# -> Bool
mkW n = case n of
  0# -> True
  _ -> False

{-# NOINLINE deep #-}
deep :: Int# -> Eight
deep n = case n of
  0# -> go 20000#
  _ -> go 19999#
  where
    go :: Int# -> Eight
    go m = case m of
      0# -> E7
      _ -> case go (m -# 1#) of
        E7 -> E7
        _ -> E0

{-# NOINLINE tagL #-}
tagL :: Int -> Eight -> Int -> Bool -> Int#
tagL (I# a) x y w =
  case dataToTag# x of
    t -> case y of
      I# b -> case w of
        True -> t +# a *# 100# +# b *# 10000#
        False -> t +# a *# 100# +# b *# 10000#

entry :: Int# -> Int#
entry n = tagL (mkA n) (deep n) (mkB n) (mkW n)
