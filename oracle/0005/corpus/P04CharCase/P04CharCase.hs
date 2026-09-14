-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P04CharCase (entry) where

import GHC.Exts

code :: Int# -> Int#
code k = case chr# (remInt# k 3# +# 120#) of
  'x'# -> 1#
  'y'# -> 2#
  _ -> 3#

-- Three consecutive arguments take all three alternatives in one run.
entry :: Int# -> Int#
entry n = code n +# 10# *# code (n +# 1#) +# 100# *# code (n +# 2#)
