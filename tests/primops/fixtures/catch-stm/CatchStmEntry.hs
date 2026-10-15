-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module CatchStmEntry
  ( entrySuccess, entryHandlerDiscards, entryHandlerWrites, entryRetryBypass
  ) where

import GHC.Exts

-- Entry-style catchSTM# workers. Every entry takes a dummy Int# plus the
-- state token and answers an Int# combining its observables, so the
-- acceptance run compares plain rows. Primop applications stay saturated
-- positionally (no unsaturated primop values). NOINLINE keeps the sites
-- visible at -O0/-O1.
--
-- Scope (deterministic single-threaded only): nested-commit merge,
-- handler abort (child writes discarded, handler writes committed),
-- retry bypass of the handler. Concurrent validation races, async bypass,
-- read-retention internals, and the no-mask-transition property are pinned
-- by the RTS check (CatchStmCheck), not here: at Haskell level the
-- CATCH_STM frame's own non-restore of the mask is unobservable (mask
-- frames balance on every unwind path; GHC Note [Update async masking
-- state on unwind]), and mask-code encodings differ across runtimes.

-- A handler that must never run: firing it raises out of the entry, which
-- fails the acceptance run loudly instead of returning a row.
{-# NOINLINE bomb #-}
bomb :: a -> State# RealWorld -> (# State# RealWorld, Int #)
bomb e s = case (raise# e :: Int) of I# n -> (# s, I# n #)

-- Success: the protected write commits and the handler never runs.
-- Row: 7 * 100 + 7 = 707.
{-# NOINLINE entrySuccess #-}
entrySuccess :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entrySuccess _ s0 = case newTVar# (I# 0#) s0 of
  (# s1, tv #) -> case atomically# (successProtected tv) s1 of
    (# s2, I# r #) -> case readTVarIO# tv s2 of
      (# s3, I# c #) -> (# s3, r *# 100# +# c #)

{-# NOINLINE successProtected #-}
successProtected :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
successProtected tv s = case catchSTM# (successBody tv) bomb s of
  (# s', r #) -> (# s', r #)

{-# NOINLINE successBody #-}
successBody :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
successBody tv s0 = case writeTVar# tv (I# 7#) s0 of
  s1 -> (# s1, I# 7# #)

-- Handler abort: the child writes 99 then raises; the handler echoes the
-- payload (42) and writes nothing, so the TVar keeps its initial 0.
-- Row: 42 * 100 + 0 = 4200. A merged child write would print 4299.
{-# NOINLINE entryHandlerDiscards #-}
entryHandlerDiscards :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryHandlerDiscards _ s0 = case newTVar# (I# 0#) s0 of
  (# s1, tv #) -> case atomically# (discardProtected tv) s1 of
    (# s2, I# r #) -> case readTVarIO# tv s2 of
      (# s3, I# c #) -> (# s3, r *# 100# +# c #)

{-# NOINLINE discardProtected #-}
discardProtected :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
discardProtected tv s = case catchSTM# (discardBody tv) discardHandler s of
  (# s', r #) -> (# s', r #)

{-# NOINLINE discardBody #-}
discardBody :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
discardBody tv s0 = case writeTVar# tv (I# 99#) s0 of
  s1 -> case (raise# (I# 42#) :: Int) of I# n -> (# s1, I# n #)

{-# NOINLINE discardHandler #-}
discardHandler :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
discardHandler (I# n) s = (# s, I# n #)

-- Handler writes: as above, but the handler also writes 7 in the parent
-- transaction, so the committed TVar reads 7.
-- Row: 42 * 100 + 7 = 4207.
{-# NOINLINE entryHandlerWrites #-}
entryHandlerWrites :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryHandlerWrites _ s0 = case newTVar# (I# 0#) s0 of
  (# s1, tv #) -> case atomically# (writeProtected tv) s1 of
    (# s2, I# r #) -> case readTVarIO# tv s2 of
      (# s3, I# c #) -> (# s3, r *# 100# +# c #)

{-# NOINLINE writeProtected #-}
writeProtected :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
writeProtected tv s = case catchSTM# (discardBody tv) (writeHandler tv) s of
  (# s', r #) -> (# s', r #)

{-# NOINLINE writeHandler #-}
writeHandler :: TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
writeHandler tv (I# n) s0 = case writeTVar# tv (I# 7#) s0 of
  s1 -> (# s1, I# n #)

-- Retry bypass: the left branch retries inside catchSTM#, which must NOT
-- run the handler (bomb); orElse falls through to the right branch.
-- Row: 11. Deterministic: the right branch never retries, so nothing parks.
{-# NOINLINE entryRetryBypass #-}
entryRetryBypass :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryRetryBypass _ s0 = case atomically# bypassProtected s0 of
  (# s1, I# r #) -> (# s1, r #)

{-# NOINLINE bypassProtected #-}
bypassProtected :: State# RealWorld -> (# State# RealWorld, Int #)
bypassProtected s = case catchRetry# bypassLeft bypassRight s of
  (# s', r #) -> (# s', r #)

{-# NOINLINE bypassLeft #-}
bypassLeft :: State# RealWorld -> (# State# RealWorld, Int #)
bypassLeft s = case catchSTM# retryBody bomb s of
  (# s', r #) -> (# s', r #)

{-# NOINLINE retryBody #-}
retryBody :: State# RealWorld -> (# State# RealWorld, Int #)
retryBody s = retry# s

{-# NOINLINE bypassRight #-}
bypassRight :: State# RealWorld -> (# State# RealWorld, Int #)
bypassRight s = (# s, I# 11# #)
