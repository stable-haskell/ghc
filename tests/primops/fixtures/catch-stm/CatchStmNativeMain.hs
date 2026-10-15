-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import CatchStmEntry (entryHandlerDiscards, entryHandlerWrites, entryRetryBypass, entrySuccess)
import GHC.Exts (Int (I#), Int#, RealWorld, State#)
import GHC.Types (IO (..))

{-# NOINLINE runSuccess #-}
runSuccess :: Int -> IO Int
runSuccess (I# dummy) = IO $ \s0 -> case entrySuccess dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runDiscards #-}
runDiscards :: Int -> IO Int
runDiscards (I# dummy) = IO $ \s0 -> case entryHandlerDiscards dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runWrites #-}
runWrites :: Int -> IO Int
runWrites (I# dummy) = IO $ \s0 -> case entryHandlerWrites dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runBypass #-}
runBypass :: Int -> IO Int
runBypass (I# dummy) = IO $ \s0 -> case entryRetryBypass dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

main :: IO ()
main = do
  success <- runSuccess 0
  discards <- runDiscards 0
  writes <- runWrites 0
  bypass <- runBypass 0
  mapM_ putStrLn
    [ "success " ++ show success
    , "handler-discards " ++ show discards
    , "handler-writes " ++ show writes
    , "retry-bypass " ++ show bypass
    ]
