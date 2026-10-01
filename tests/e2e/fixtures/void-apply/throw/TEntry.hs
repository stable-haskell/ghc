-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY throw fixture entry: call the raising THUNK with the
-- state token twice, each under catch#. entry n = 2000 (both catches run
-- the handler; n is ignored). At -O0 io keeps StgApp getT [void#]; at -O1
-- GHC eta-collapses io to a bare getT alias (known io [void#] call plus a
-- nullary enter), so only -O0 exercises the void lowering (see the test).
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module TEntry (entry) where
import GHC.Exts
import TLib (getT)
io :: State# RealWorld -> (# State# RealWorld, Int #)
io s = case getT s of r -> (# s, I# r #)
{-# NOINLINE io #-}
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# 1000# #)
{-# NOINLINE handler #-}
entry :: Int# -> Int#
entry _ = case runRW# (\s0 ->
  case catch# io handler s0 of
    (# s1, I# r1 #) ->
      case catch# io handler s1 of
        (# s2, I# r2 #) -> (# s2, I# (r1 +# r2) #)) of
  (# _, I# r #) -> r
