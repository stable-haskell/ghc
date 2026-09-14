-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P04AlgDefault (entry) where

import GHC.Exts

data Color = Red | Green | Blue

pick :: Int# -> Color
pick k = case k of
  0# -> Red
  1# -> Green
  _ -> Blue
{-# NOINLINE pick #-}

code :: Int# -> Int#
code k = case pick (remInt# k 3#) of
  Red -> 1#
  _ -> 2#

-- Three consecutive arguments reach Red, Green and Blue in one run.
entry :: Int# -> Int#
entry n = code n +# 10# *# code (n +# 1#) +# 100# *# code (n +# 2#)
