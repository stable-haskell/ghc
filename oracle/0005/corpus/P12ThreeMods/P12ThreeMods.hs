-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P12ThreeMods (entry) where

import GHC.Exts

import P12ThreeModsB

-- With ARGS 4 the second call's argument is 1, derived from n: a constant call
-- floats to a CAF at -O1.
entry :: Int# -> Int#
entry n = midB n +# midB (n -# 3#)
