-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module AnnotateStackEntry
  ( entryPlain, entryNested, entryWord, entryCaught
  ) where

import GHC.Exts

-- Entry-style annotateStack# workers (primops row 713, out_of_line).
-- annotateStack# wraps an IO action with a stack annotation frame that
-- backtraces can report; the frame pops on normal return and on
-- exceptions, and the inner a_reppoly result passes through unchanged.
-- Every entry takes a dummy Int# plus the state token and answers a
-- plain Int# row. Primop applications stay saturated positionally (no
-- unsaturated primop values). NOINLINE keeps the sites visible at
-- -O0/-O1.

-- Plain: the annotation changes nothing observable; the inner Int
-- result passes through. Row: 42.
{-# NOINLINE entryPlain #-}
entryPlain :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryPlain _ s0 = case annotateStack# (I# 7#) plainBody s0 of
  (# s1, I# r #) -> (# s1, r #)

{-# NOINLINE plainBody #-}
plainBody :: State# RealWorld -> (# State# RealWorld, Int #)
plainBody s = (# s, I# 42# #)

-- Nested: two annotation frames around one body; both pop and the
-- result still passes through. Row: 42.
{-# NOINLINE entryNested #-}
entryNested :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryNested _ s0 = case annotateStack# (I# 1#) outerBody s0 of
  (# s1, I# r #) -> (# s1, r #)

{-# NOINLINE outerBody #-}
outerBody :: State# RealWorld -> (# State# RealWorld, Int #)
outerBody s0 = case annotateStack# (I# 2#) plainBody s0 of
  (# s1, r #) -> (# s1, r #)

-- Unboxed result: a_reppoly instantiated at Word# passes through
-- unchanged. Row: 9.
{-# NOINLINE entryWord #-}
entryWord :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryWord _ s0 = case annotateStack# (I# 5#) wordBody s0 of
  (# s1, r #) -> (# s1, word2Int# r #)

{-# NOINLINE wordBody #-}
wordBody :: State# RealWorld -> (# State# RealWorld, Word# #)
wordBody s = (# s, int2Word# 9# #)

-- Exception: the body raises under an annotation frame; the outer
-- catch# still runs and observes the payload, so the frame popped on
-- the unwind path. Row: 11 * 100 + 3 = 1103.
{-# NOINLINE entryCaught #-}
entryCaught :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryCaught _ s0 = case catch# raiseBody handler s0 of
  (# s1, I# r #) -> (# s1, r #)

{-# NOINLINE raiseBody #-}
raiseBody :: State# RealWorld -> (# State# RealWorld, Int #)
raiseBody s0 = case annotateStack# (I# 9#) bomb s0 of
  (# s1, r #) -> (# s1, r #)

{-# NOINLINE bomb #-}
bomb :: State# RealWorld -> (# State# RealWorld, Int #)
bomb s = case (raise# (I# 11#) :: Int) of I# n -> (# s, I# n #)

{-# NOINLINE handler #-}
handler :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
handler (I# n) s = (# s, I# (n *# 100# +# 3#) #)
