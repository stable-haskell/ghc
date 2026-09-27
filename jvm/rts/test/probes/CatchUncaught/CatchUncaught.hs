-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | CP-6 reproducer: raiseIO# with no handler.
-- Parent runtime: "ghc-jvm: fault: uncaught user", exit 4.
-- After the top handler: exit 1 and a "Uncaught exception" line.
-- Not a conformance case: a bare Int is not a SomeException, so native GHC
-- does not print a top-handler message (the threaded RTS aborts).
module CatchUncaught (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ = case runRW# (\s -> raiseIO# (I# 1#) s) of
  (# _, I# r #) -> r
