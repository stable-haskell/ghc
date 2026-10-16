-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import AnnotateStackEntry (entryCaught, entryNested, entryPlain, entryWord)
import GHC.Exts (Int (I#), Int#, RealWorld, State#)
import GHC.Types (IO (..))

{-# NOINLINE runPlain #-}
runPlain :: Int -> IO Int
runPlain (I# dummy) = IO $ \s0 -> case entryPlain dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runNested #-}
runNested :: Int -> IO Int
runNested (I# dummy) = IO $ \s0 -> case entryNested dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runWord #-}
runWord :: Int -> IO Int
runWord (I# dummy) = IO $ \s0 -> case entryWord dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runCaught #-}
runCaught :: Int -> IO Int
runCaught (I# dummy) = IO $ \s0 -> case entryCaught dummy s0 of
  (# s1, result #) -> (# s1, I# result #)

main :: IO ()
main = do
  plain <- runPlain 0
  nested <- runNested 0
  word <- runWord 0
  caught <- runCaught 0
  mapM_ putStrLn
    [ "plain " ++ show plain
    , "nested " ++ show nested
    , "word " ++ show word
    , "caught " ++ show caught
    ]
