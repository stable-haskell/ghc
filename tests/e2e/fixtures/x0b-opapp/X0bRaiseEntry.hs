-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | X0b entry side: instantiates the polymorphic raise at @Int#@ on a dead
-- branch and computes concretely otherwise. Neither the JVM nor the native
-- run takes the @0#@ branch for the test argument.
module X0bRaiseEntry (entry) where

import GHC.Exts
import X0bRaiseLib

entry :: Int# -> Int#
entry n = case n of
  0# -> myErrorNoTrace []
  _ -> n *# 6#
