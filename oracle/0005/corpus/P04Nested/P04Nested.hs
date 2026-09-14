-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P04Nested (entry) where

import GHC.Exts

code :: Int# -> Int#
code k = case k <# 10# of
  1# -> case k of
    0# -> 5#
    _ -> 6#
  _ -> case remInt# k 2# of
    0# -> 7#
    _ -> 8#

-- With ARGS 12 the four arguments take all four alternatives in one run.
entry :: Int# -> Int#
entry n = code (n -# 12#) +# 10# *# code (n -# 9#) +# 100# *# code n +# 1000# *# code (n +# 1#)
