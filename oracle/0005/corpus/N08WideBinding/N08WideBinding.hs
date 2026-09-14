-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | One binding takes more word arguments than a lane has registers.
module N08WideBinding (entry) where

import GHC.Exts

wide :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
wide a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16 a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29 a30 a31 a32 = a0 +# a1 +# a2 +# a3 +# a4 +# a5 +# a6 +# a7 +# a8 +# a9 +# a10 +# a11 +# a12 +# a13 +# a14 +# a15 +# a16 +# a17 +# a18 +# a19 +# a20 +# a21 +# a22 +# a23 +# a24 +# a25 +# a26 +# a27 +# a28 +# a29 +# a30 +# a31 +# a32
{-# NOINLINE wide #-}

entry :: Int# -> Int#
entry n = wide (n +# 0#) (n +# 1#) (n +# 2#) (n +# 3#) (n +# 4#) (n +# 5#) (n +# 6#) (n +# 7#) (n +# 8#) (n +# 9#) (n +# 10#) (n +# 11#) (n +# 12#) (n +# 13#) (n +# 14#) (n +# 15#) (n +# 16#) (n +# 17#) (n +# 18#) (n +# 19#) (n +# 20#) (n +# 21#) (n +# 22#) (n +# 23#) (n +# 24#) (n +# 25#) (n +# 26#) (n +# 27#) (n +# 28#) (n +# 29#) (n +# 30#) (n +# 31#) (n +# 32#)
