-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module ContinuationEntry (entry) where

import GHC.Exts

type Action a = State# RealWorld -> (# State# RealWorld, a #)
type K = Action Int -> Action Int
type ZeroAction = State# RealWorld -> (# State# RealWorld, (# #) #)
type MixedAction = State# RealWorld -> (# State# RealWorld, (# Int#, Double#, Int #) #)

{-# NOINLINE newTag #-}
newTag :: State# RealWorld -> (# State# RealWorld, PromptTag# Int #)
newTag s = newPromptTag# s

{-# NOINLINE boxed #-}
boxed :: Int# -> Int
boxed n = I# n

{-# NOINLINE sameBox #-}
sameBox :: Int -> Int -> Int#
sameBox a b = reallyUnsafePtrEquality# a b

{-# NOINLINE ret #-}
ret :: Int -> Action Int
ret value s = (# s, value #)

{-# NOINLINE throwBox #-}
throwBox :: Int -> Action Int
throwBox value s = raiseIO# value s

{-# NOINLINE captureInt #-}
captureInt :: PromptTag# Int -> (K -> Action Int) -> Action Int
captureInt tag handler s = control0# tag handler s

{-# NOINLINE tick #-}
tick :: MutVar# RealWorld Int -> State# RealWorld -> State# RealWorld
tick cell s = case readMutVar# cell s of
  (# s1, I# n #) -> writeMutVar# cell (I# (n +# 1#)) s1

{-# NOINLINE effect #-}
effect :: MutVar# RealWorld Int -> Int# -> Action Int
effect cell n s = case readMutVar# cell s of
  (# s1, I# before #) -> case writeMutVar# cell (I# (before *# 10# +# n)) s1 of
    s2 -> (# s2, I# n #)

{-# NOINLINE multiHandler #-}
multiHandler :: MutVar# RealWorld Int -> K -> Action Int
multiHandler logCell k s = case k (effect logCell 3#) s of
  (# s1, I# a #) -> case k (effect logCell 7#) s1 of
    (# s2, I# b #) -> (# s2, I# (a +# b) #)

{-# NOINLINE multiBody #-}
multiBody :: PromptTag# Int -> MutVar# RealWorld Int -> MutVar# RealWorld Int -> Action Int
multiBody tag logCell visits s = case captureInt tag (multiHandler logCell) s of
  (# s1, I# n #) -> case tick visits s1 of
    s2 -> (# s2, I# (n *# 10#) #)

{-# NOINLINE multi #-}
multi :: Int# -> Action Int
multi observation s = case newTag s of
  (# s1, tag #) -> case newMutVar# (I# 0#) s1 of
    (# s2, logCell #) -> case newMutVar# (I# 0#) s2 of
      (# s3, visits #) -> case prompt# tag (multiBody tag logCell visits) s3 of
        (# s4, result #) -> case readMutVar# logCell s4 of
          (# s5, logValue #) -> case readMutVar# visits s5 of
            (# s6, count #) -> case observation of
              0# -> (# s6, result #)
              1# -> (# s6, logValue #)
              _ -> (# s6, count #)

{-# NOINLINE nearHandler #-}
nearHandler :: Int# -> K -> Action Int
nearHandler resume k s = case resume of
  0# -> ret (I# 5#) s
  _ -> k (ret (I# 5#)) s

{-# NOINLINE nested #-}
nested :: PromptTag# Int -> PromptTag# Int -> Int# -> Action Int
nested outer inner resume s = prompt# outer outerBody s
  where
    outerBody s0 = case prompt# inner innerBody s0 of
      (# s1, I# n #) -> (# s1, I# (n +# 10#) #)
    innerBody s0 = case captureInt outer (nearHandler resume) s0 of
      (# s1, I# n #) -> (# s1, I# (n +# 1#) #)

{-# NOINLINE nearest #-}
nearest :: Int# -> Action Int
nearest mode s = case newTag s of
  (# s1, a #) -> case newTag s1 of
    (# s2, b #) -> case mode of
      0# -> nested a a 0# s2
      1# -> nested a b 0# s2
      _ -> nested a b 1# s2

{-# NOINLINE catchControl #-}
catchControl :: K -> Action Int
catchControl k s = case k (ret (I# 4#)) s of
  (# s1, I# normal #) -> case k (throwBox (I# 9#)) s1 of
    (# s2, I# caught #) -> (# s2, I# (normal +# caught) #)

{-# NOINLINE caughtBody #-}
caughtBody :: PromptTag# Int -> Action Int
caughtBody tag s = case captureInt tag catchControl s of
  (# s1, I# n #) -> (# s1, I# (n +# 1#) #)

{-# NOINLINE caughtHandler #-}
caughtHandler :: MutVar# RealWorld Int -> Int -> Action Int
caughtHandler cell exception s = case tick cell s of
  s1 -> (# s1, exception #)

{-# NOINLINE catches #-}
catches :: Int# -> Action Int
catches observation s = case newTag s of
  (# s1, tag #) -> case newMutVar# (I# 0#) s1 of
    (# s2, cell #) -> case prompt# tag (catch# (caughtBody tag) (caughtHandler cell)) s2 of
      (# s3, result #) -> case readMutVar# cell s3 of
        (# s4, count #) -> case observation of
          0# -> (# s4, result #)
          _ -> (# s4, count #)

{-# NOINLINE dropControl #-}
dropControl :: K -> Action Int
dropControl _ s = (# s, I# 55# #)

{-# NOINLINE abandonedBody #-}
abandonedBody :: PromptTag# Int -> MutVar# RealWorld Int -> Action Int
abandonedBody tag cell s = case captureInt tag dropControl s of
  (# s1, result #) -> case tick cell s1 of
    s2 -> (# s2, result #)

{-# NOINLINE abandonment #-}
abandonment :: Int# -> Action Int
abandonment observation s = case newTag s of
  (# s1, tag #) -> case newMutVar# (I# 0#) s1 of
    (# s2, cell #) -> case prompt# tag
      (catch# (abandonedBody tag cell) (caughtHandler cell)) s2 of
        (# s3, result #) -> case readMutVar# cell s3 of
          (# s4, count #) -> case observation of
            0# -> (# s4, result #)
            _ -> (# s4, count #)

{-# NOINLINE maskState #-}
maskState :: Action Int
maskState s = case getMaskingState# s of
  (# s1, mask #) -> (# s1, I# mask #)

{-# NOINLINE maskInvoke #-}
maskInvoke :: K -> Int# -> Action Int
maskInvoke k abortMask s = case k maskState s of
  (# s1, I# resumedMask #) -> case getMaskingState# s1 of
    (# s2, afterMask #) -> (# s2, I# (abortMask *# 100# +# resumedMask *# 10# +# afterMask) #)

{-# NOINLINE maskControl #-}
maskControl :: K -> Action Int
maskControl k s = case getMaskingState# s of
  (# s1, abortMask #) -> unmaskAsyncExceptions# (maskInvoke k abortMask) s1

{-# NOINLINE masks #-}
masks :: Action Int
masks s = case newTag s of
  (# s1, tag #) -> maskUninterruptible#
    (\s2 -> prompt# tag
      (unmaskAsyncExceptions# (maskAsyncExceptions# (captureInt tag maskControl))) s2) s1

{-# NOINLINE noMaskInvoke #-}
noMaskInvoke :: K -> Action Int
noMaskInvoke k s = case k maskState s of
  (# s1, I# during #) -> case getMaskingState# s1 of
    (# s2, after #) -> (# s2, I# (during *# 10# +# after) #)

{-# NOINLINE noMaskControl #-}
noMaskControl :: K -> Action Int
noMaskControl k s = maskUninterruptible# (noMaskInvoke k) s

{-# NOINLINE noMasks #-}
noMasks :: Action Int
noMasks s = case newTag s of
  (# s1, tag #) -> prompt# tag (captureInt tag noMaskControl) s1

-- Concrete control0# result shapes only. Neither result passes through the
-- single-machine-word-limited catch#/mask*/keepAlive# paths (#21868).
{-# NOINLINE zeroAction #-}
zeroAction :: ZeroAction
zeroAction s = (# s, (# #) #)

{-# NOINLINE zeroControl #-}
zeroControl :: (ZeroAction -> Action Int) -> Action Int
zeroControl k s = k zeroAction s

{-# NOINLINE zeroResult #-}
zeroResult :: Action Int
zeroResult s = case newTag s of
  (# s1, tag #) -> prompt# tag (\s2 -> case control0# tag zeroControl s2 of
    (# s3, (# #) #) -> (# s3, I# 61# #)) s1

{-# NOINLINE mixedAction #-}
mixedAction :: Int -> MixedAction
mixedAction value s = (# s, (# 7#, castWord64ToDouble# (wordToWord64# 0x8000000000000000##), value #) #)

{-# NOINLINE mixedControl #-}
mixedControl :: Int -> (MixedAction -> Action Int) -> Action Int
mixedControl value k s = k (mixedAction value) s

{-# NOINLINE mixedResult #-}
mixedResult :: Int# -> Action Int
mixedResult observation s = case newTag s of
  (# s1, tag #) -> case boxed 93# of
    original@(I# _) -> prompt# tag (\s2 -> case control0# tag (mixedControl original) s2 of
      (# s3, (# n, d, returned #) #) -> case returned of
        result@(I# _) -> case observation of
          0# -> (# s3, I# n #)
          1# -> (# s3, I# (word2Int# (word64ToWord# (castDoubleToWord64# d))) #)
          _ -> (# s3, I# (sameBox original result) #)) s1

-- T23513 shape: save a continuation containing catch# while masked, then
-- invoke outside that mask. Observe action/handler/after separately in each
-- current invocation context. No capture-time catch word is rebased here.
{-# NOINLINE missingContinuation #-}
missingContinuation :: K
missingContinuation _ s = raiseIO# (I# 23513#) s

{-# NOINLINE storeContinuation #-}
storeContinuation :: MutVar# RealWorld K -> K -> Action Int
storeContinuation saved k s = case writeMutVar# saved k s of
  s1 -> (# s1, I# 0# #)

{-# NOINLINE catchMaskHandler #-}
catchMaskHandler :: MutVar# RealWorld Int -> Int -> Action Int
catchMaskHandler cell _ s = case getMaskingState# s of
  (# s1, mask #) -> case writeMutVar# cell (I# mask) s1 of
    s2 -> (# s2, I# 0# #)

{-# NOINLINE observeMaskThenThrow #-}
observeMaskThenThrow :: MutVar# RealWorld Int -> Action Int
observeMaskThenThrow cell s = case getMaskingState# s of
  (# s1, mask #) -> case writeMutVar# cell (I# mask) s1 of
    s2 -> throwBox (I# 23513#) s2

{-# NOINLINE catchMaskInvoke #-}
catchMaskInvoke :: K -> MutVar# RealWorld Int -> MutVar# RealWorld Int -> Action Int
catchMaskInvoke k actionCell afterCell s = case k (observeMaskThenThrow actionCell) s of
  (# s1, _ #) -> case getMaskingState# s1 of
    (# s2, mask #) -> case writeMutVar# afterCell (I# mask) s2 of
      s3 -> (# s3, I# 0# #)

{-# NOINLINE invokeCatchInContext #-}
invokeCatchInContext :: Int# -> K -> MutVar# RealWorld Int -> MutVar# RealWorld Int -> Action Int
invokeCatchInContext context k actionCell afterCell s = case context of
  0# -> catchMaskInvoke k actionCell afterCell s
  1# -> maskAsyncExceptions# (catchMaskInvoke k actionCell afterCell) s
  _ -> maskUninterruptible# (catchMaskInvoke k actionCell afterCell) s

{-# NOINLINE selectCatchMask #-}
selectCatchMask :: Int# -> MutVar# RealWorld Int -> MutVar# RealWorld Int
                -> MutVar# RealWorld Int -> Action Int
selectCatchMask observation actionCell handlerCell afterCell s = case observation of
  0# -> readMutVar# actionCell s
  1# -> readMutVar# handlerCell s
  _ -> readMutVar# afterCell s

{-# NOINLINE catchMasks #-}
catchMasks :: Int# -> Int# -> Action Int
catchMasks context observation s = case newTag s of
  (# s1, tag #) -> case newMutVar# missingContinuation s1 of
    (# s2, saved #) -> case newMutVar# (I# (-1#)) s2 of
      (# s3, actionCell #) -> case newMutVar# (I# (-1#)) s3 of
        (# s4, handlerCell #) -> case newMutVar# (I# (-1#)) s4 of
          (# s5, afterCell #) -> case maskAsyncExceptions#
            (\s6 -> prompt# tag
              (catch# (captureInt tag (storeContinuation saved)) (catchMaskHandler handlerCell)) s6) s5 of
                (# s7, _ #) -> case readMutVar# saved s7 of
                  (# s8, k #) -> case invokeCatchInContext context k actionCell afterCell s8 of
                    (# s9, _ #) -> selectCatchMask observation actionCell handlerCell afterCell s9

{-# NOINLINE run #-}
run :: Action Int -> Int#
run action = case runRW# action of
  (# _, I# n #) -> n

-- Fixed before execution: value/effects, tag discrimination, catches,
-- abandonment, lifted masks, concrete VOID/mixed control0 results, defaults.
-- This is actual primitive source, not a model or a captured expectation.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = case selector of
  0# -> run (multi 0#)
  1# -> run (multi 1#)
  2# -> run (multi 2#)
  3# -> run (nearest 0#)
  4# -> run (nearest 1#)
  5# -> run (nearest 2#)
  6# -> run (catches 0#)
  7# -> run (catches 1#)
  8# -> run (abandonment 0#)
  9# -> run (abandonment 1#)
  10# -> run masks
  11# -> run noMasks
  12# -> run zeroResult
  13# -> run (mixedResult 0#)
  14# -> run (mixedResult 1#)
  15# -> run (mixedResult 2#)
  17# -> run (catchMasks 0# 0#)
  18# -> run (catchMasks 0# 1#)
  19# -> run (catchMasks 0# 2#)
  20# -> run (catchMasks 1# 0#)
  21# -> run (catchMasks 1# 1#)
  22# -> run (catchMasks 1# 2#)
  23# -> run (catchMasks 2# 0#)
  24# -> run (catchMasks 2# 1#)
  25# -> run (catchMasks 2# 2#)
  _ -> 77#
