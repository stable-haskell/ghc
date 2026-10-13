-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module MutVarAtomicSlice
  ( Rec(..)
  , Strict1(..)
  , c1
  , c2lazy
  , c2strict
  , c3lazy
  , c3strict
  , c4
  , c5err
  , c5inc
  , c5swap
  , c5box
  , c6rec
  , c6solo
  , c6strict
  ) where

import Data.Tuple (Solo(..))
import GHC.Exts
import GHC.Internal.IO (IO (..))

-- Single-threaded atomic-MutVar corpus (pinned atomic-MutVar contract, proposed
-- cases 1-6; concurrency/deep-chain cases 7-8 excluded, coordinator scope).
--
-- Every case threads its own MutVar# and uses the raw primops directly, so the
-- slice depends only on GHC.Exts/Data.Tuple. The "public/strict wrapper"
-- cases mirror base's IORef wrappers explicitly (force the pair after install;
-- strict forces the new value inside the wrapper and the result after)
-- instead of importing them, keeping the captured STG self-contained.
-- Each entry is NOINLINE so the primop survives into JSTG.

-- Case 1: raw 2#, f = error. Old reads fine; z and the cell throw on force.
{-# NOINLINE c1 #-}
c1 :: IO (Int, (Int, Int), IO Int)
c1 = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv f1 s1 of
        (# s2, old, z #) ->
          let forceRef :: IO Int
              forceRef = IO $ \s ->
                case readMutVar# mv s of
                  (# s', v #) -> (# s', v #)
          in (# s2, (old, z, forceRef) #)
  where
    f1 :: Int -> (Int, Int)
    f1 _ = error "F"

-- Case 2 lazy (public atomicModifyIORef mirror): pair forced after install,
-- components not. f = \x -> (x+1, error R).
{-# NOINLINE c2lazy #-}
c2lazy :: IO (Int, Int, IO Int)
c2lazy = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv f2 s1 of
        (# s2, _, z #) ->
          case z of
            (new, b) ->
              let forceRef :: IO Int
                  forceRef = IO $ \s ->
                    case readMutVar# mv s of
                      (# s', v #) -> case v of I# n -> (# s', I# n #)
              in (# s2, (new, b, forceRef) #)
  where
    f2 :: Int -> (Int, Int)
    f2 (I# x) = (I# (x +# 1#), error "R")

-- Case 2 strict (atomicModifyIORef' mirror): new forced inside the wrapper,
-- result forced after install.
{-# NOINLINE c2strict #-}
c2strict :: IO (IO Int, IO Int)
c2strict = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv f2s s1 of
        (# s2, _, z #) ->
          let forceResult :: IO Int
              forceResult = case z of
                (_, b) -> case b of I# n -> IO $ \s -> (# s, I# n #)
              forceRef :: IO Int
              forceRef = IO $ \s ->
                case readMutVar# mv s of
                  (# s', v #) -> case v of I# n -> (# s', I# n #)
          in (# s2, (forceResult, forceRef) #)
  where
    f2s :: Int -> (Int, Int)
    f2s (I# x) = case I# (x +# 1#) of I# n -> (I# n, error "R")

-- Case 3 lazy: f = \x -> (error N, x). Old reads fine; the cell is poisoned.
{-# NOINLINE c3lazy #-}
c3lazy :: IO (Int, IO Int)
c3lazy = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv f3 s1 of
        (# s2, old, _ #) ->
          let forceRef :: IO Int
              forceRef = IO $ \s ->
                case readMutVar# mv s of
                  (# s', v #) -> case v of I# n -> (# s', I# n #)
          in (# s2, (old, forceRef) #)
  where
    f3 :: Int -> (Int, Int)
    f3 x = (error "N", x)

-- Case 3 strict: forcing the result throws during the forcing IO; ref poisoned.
{-# NOINLINE c3strict #-}
c3strict :: IO (IO Int, IO Int)
c3strict = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv f3s s1 of
        (# s2, _, z #) ->
          let forceResult :: IO Int
              forceResult = case z of
                (_, b) -> case b of I# n -> IO $ \s -> (# s, I# n #)
              forceRef :: IO Int
              forceRef = IO $ \s ->
                case readMutVar# mv s of
                  (# s', v #) -> case v of I# n -> (# s', I# n #)
          in (# s2, (forceResult, forceRef) #)
  where
    f3s :: Int -> (Int, Int)
    f3s x = case (error "N" :: Int) of I# n -> (I# n, x)

-- Case 4: first raw 2# installs bottom (discarded z, bottom old); second raw
-- 2# ignores old entirely. A forced cell of 7 proves neither the first update
-- ran nor old was forced (both would throw).
{-# NOINLINE c4 #-}
c4 :: IO (IO Int)
c4 = IO $ \s0 ->
  case newMutVar# (error "OLD" :: Int) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv (\_ -> error "F1" :: (Int, Int)) s1 of
        (# s2, _, _ #) ->
          case atomicModifyMutVar2# mv (\_ -> (I# 7#, I# 8#)) s2 of
            (# s3, _, _ #) ->
              let forceRef :: IO Int
                  forceRef = IO $ \s ->
                    case readMutVar# mv s of
                      (# s', v #) -> case v of I# n -> (# s', I# n #)
              in (# s3, forceRef #)

-- Case 5 direct _#: f = error. Old reads fine; new and the cell throw.
{-# NOINLINE c5err #-}
c5err :: IO (Int, IO Int, IO Int)
c5err = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar_# mv (\_ -> error "N") s1 of
        (# s2, old, new #) ->
          let forceNew :: IO Int
              forceNew = IO $ \s -> case new of I# n -> (# s, I# n #)
              forceRef :: IO Int
              forceRef = IO $ \s ->
                case readMutVar# mv s of
                  (# s', v #) -> case v of I# n -> (# s', I# n #)
          in (# s2, (old, forceNew, forceRef) #)

-- Case 5 direct _#: f = (+1). Old/new/ref agree.
{-# NOINLINE c5inc #-}
c5inc :: IO (Int, Int, Int)
c5inc = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar_# mv (\(I# x) -> I# (x +# 1#)) s1 of
        (# s2, I# o, I# n #) ->
          case readMutVar# mv s2 of
            (# s3, I# r #) -> (# s3, (I# o, I# n, I# r) #)

-- Case 5 swap: bottom swapped in then out, both unforced at install.
{-# NOINLINE c5swap #-}
c5swap :: IO (Int, Int, IO Int)
c5swap = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicSwapMutVar# mv (error "IN" :: Int) s1 of
        (# s2, I# o #) ->
          case atomicSwapMutVar# mv (I# 20#) s2 of
            (# s3, oldBottom #) ->
              case readMutVar# mv s3 of
                (# s4, I# r #) ->
                  let forceOut :: IO Int
                      forceOut = IO $ \s -> case oldBottom of I# n -> (# s, I# n #)
                  in (# s4, (I# o, I# r, forceOut) #)

-- Case 5 swap, boxed unlifted payload: MutVar# cells exchanged through an
-- outer cell. newMutVar#/readMutVar#/atomicSwapMutVar# are levity-polymorphic
-- (primops.txt.pp NewMutVarOp/ReadMutVarOp/AtomicSwapMutVarOp).
{-# NOINLINE c5box #-}
c5box :: IO Int
c5box = IO $ \s0 ->
  case newMutVar# (I# 1#) s0 of
    (# s1, inner1 #) ->
      case newMutVar# (I# 2#) s1 of
        (# s2, inner2 #) ->
          case newMutVar# inner1 s2 of
            (# s3, outer #) ->
              case atomicSwapMutVar# outer inner2 s3 of
                (# s4, oldInner #) ->
                  case readMutVar# oldInner s4 of
                    (# s5, I# n #) -> (# s5, I# n #)

-- Case 6 records: first field lifted, not unpacked.
data Rec = Rec Int Int# Int

data Strict1 = MkStrict1 {-# NOUNPACK #-} !Int !Int

-- Case 6 Rec: whole record and ref first field agree; later fields intact.
{-# NOINLINE c6rec #-}
c6rec :: IO (Int, Int, Int, Int)
c6rec = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv (\(I# x) -> Rec (I# (x +# 1#)) 5# (I# 42#)) s1 of
        (# s2, _, z #) ->
          case z of
            Rec (I# a) w (I# b) ->
              case readMutVar# mv s2 of
                (# s3, v #) ->
                  case v of
                    I# r -> (# s3, (I# a, I# (word2Int# (int2Word# w)), I# b, I# r) #)

-- Case 6 Solo: single lifted field.
{-# NOINLINE c6solo #-}
c6solo :: IO (Int, Int)
c6solo = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv (\(I# x) -> Solo (I# (x +# 1#))) s1 of
        (# s2, _, z #) ->
          case z of
            Solo (I# a) ->
              case readMutVar# mv s2 of
                (# s3, v #) -> case v of I# r -> (# s3, (I# a, I# r) #)

-- Case 6 strict-first record: NOUNPACK keeps the first field a lifted pointer,
-- as the primop contract requires for monomorphic strict first fields.
{-# NOINLINE c6strict #-}
c6strict :: IO (Int, Int, Int)
c6strict = IO $ \s0 ->
  case newMutVar# (I# 10#) s0 of
    (# s1, mv #) ->
      case atomicModifyMutVar2# mv (\(I# x) -> MkStrict1 (I# (x +# 1#)) (I# 7#)) s1 of
        (# s2, _, z #) ->
          case z of
            MkStrict1 (I# a) (I# b) ->
              case readMutVar# mv s2 of
                (# s3, v #) -> case v of I# r -> (# s3, (I# a, I# b, I# r) #)
