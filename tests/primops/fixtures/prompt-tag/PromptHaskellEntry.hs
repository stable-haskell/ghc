-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module PromptHaskellEntry (entry) where

import GHC.Exts

{-# NOINLINE newTag #-}
newTag :: State# RealWorld -> (# State# RealWorld, PromptTag# Int #)
newTag s = newPromptTag# s

{-# NOINLINE boxed #-}
boxed :: Int# -> Int
boxed n = I# n

{-# NOINLINE sameBox #-}
sameBox :: Int -> Int -> Int#
sameBox a b = reallyUnsafePtrEquality# a b

{-# NOINLINE returnBox #-}
returnBox :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
returnBox value s = (# s, value #)

{-# NOINLINE yieldBox #-}
yieldBox :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
yieldBox value s = case yield# s of
  s' -> (# s', value #)

{-# NOINLINE throwBox #-}
throwBox :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
throwBox value s = raiseIO# value s

{-# NOINLINE handleBox #-}
handleBox :: Int -> State# RealWorld -> (# State# RealWorld, Int #)
handleBox value s = (# s, value #)

{-# NOINLINE runPrompt #-}
runPrompt :: PromptTag# Int
          -> (State# RealWorld -> (# State# RealWorld, Int #))
          -> State# RealWorld -> (# State# RealWorld, Int #)
runPrompt tag action s = prompt# tag action s

-- Source-predeclared observations, not captured native expectations:
-- 0 -> 40; 1 -> 1 (same lifted object after a yield); 2 -> 43
-- (yielded result + post-prompt continuation); 3 -> 44 (caught exception
-- through the prompt + continuation); ordinary/negative defaults -> 77.
-- No Main/IO dependency belongs to the target closure.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = runRW# (\s0 ->
  case newTag s0 of
    (# s1, tag #) -> case selector of
      0# -> case runPrompt tag (returnBox (boxed 40#)) s1 of
        (# _, I# n #) -> n
      1# -> case boxed 41# of
        value@(I# _) -> case runPrompt tag (yieldBox value) s1 of
          (# _, result@(I# _) #) -> sameBox value result
      2# -> case runPrompt tag (yieldBox (boxed 42#)) s1 of
        (# _, I# n #) -> n +# 1#
      3# -> case catch# (runPrompt tag (throwBox (boxed 43#))) handleBox s1 of
        (# _, I# n #) -> n +# 1#
      _ -> case runPrompt tag (returnBox (boxed 77#)) s1 of
        (# _, I# n #) -> n)
