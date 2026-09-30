-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 handler-runs-once probe (VD-4d): the inner catch# handler bumps a
-- MutVar and rethrows; the outer handler returns the count. Fingerprint 1
-- proves the inner handler ran exactly once (0 = skipped, 2 = re-run) and
-- the outer handler ran (uncaught = exit 1).
module CatchHandlerOnce (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ = case runRW# (\s0 ->
  case newMutVar# (I# 0#) s0 of
    (# s1, m #) ->
      catch#
        (\s -> catch#
          (\s' -> raiseIO# (I# 5#) s')
          (\_ s' -> case readMutVar# m s' of
            (# s'', I# c #) -> case writeMutVar# m (I# (c +# 1#)) s'' of
              s''' -> raiseIO# (I# 50#) s''')
          s)
        (\_ s -> case readMutVar# m s of
          (# s', I# c #) -> (# s', I# c #))
        s1) of
  (# _, I# r #) -> r
