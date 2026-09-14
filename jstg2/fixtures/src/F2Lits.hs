{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Fixture source: literal kinds, unboxed-sum construction, a record field,
-- a polymorphic case, and sized integers.

module F2Lits
  ( R (..)
  , chr
  , flt
  , dbl
  , str
  , nul
  , wrd
  , i8
  , w8
  , mkSum
  , mkSumL
  , forceIt
  , big
  ) where

import GHC.Exts
import GHC.Ptr (Ptr (..))

data R = R { fldA :: Int, fldB :: !Int }

chr :: Char# -> Int#
chr c = case c of
  'x'# -> 1#
  _ -> 0#

flt :: Float# -> Float#
flt f = plusFloat# f 1.5#

dbl :: Double# -> Double#
dbl d = d +## 2.5##

{-# NOINLINE str #-}
str :: Int -> Ptr ()
str _ = Ptr "hello"#

{-# NOINLINE nul #-}
nul :: Int -> Ptr ()
nul _ = Ptr nullAddr#

wrd :: Word# -> Word#
wrd w = plusWord# w 3##

i8 :: Int8# -> Int8#
i8 x = plusInt8# x (intToInt8# 5#)

w8 :: Word8# -> Word8#
w8 x = plusWord8# x (wordToWord8# 250##)

{-# NOINLINE mkSum #-}
mkSum :: Int# -> (# Int# | Double# #)
mkSum i = (# i | #)

{-# NOINLINE mkSumL #-}
mkSumL :: Int# -> (# Int# | Int #)
mkSumL i = (# i | #)

forceIt :: a -> b -> b
forceIt x y = x `seq` y

big :: Integer
big = 123456789012345678901234567890
