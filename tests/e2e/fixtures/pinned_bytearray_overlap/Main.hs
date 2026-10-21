-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import Control.Monad (unless)
import GHC.Exts
  ( Addr#, Int#, MutableByteArray#, State#, copyMutableByteArray#
  , mutableByteArrayContents#, newPinnedByteArray#, readWord8Array#
  , readWord8OffAddr#, touch#, word2Int#, word8ToWord#, wordToWord8#
  , writeWord8OffAddr#, (+#)
  )
import GHC.Types (IO(..), Int(..))
import System.Exit (exitFailure)

initial :: [Int]
initial = [1, 2, 3, 4]

-- The source slice is copied before replacement, independently expressing
-- the specified overlap semantics as a pure list operation.
modelCopy :: [Int] -> Int -> Int -> Int -> [Int]
modelCopy bytes src dst count =
  take dst bytes ++ take count (drop src bytes) ++ drop (dst + count) bytes

readBoth
  :: MutableByteArray# s -> Addr# -> Int# -> State# s
  -> (# State# s, ([Int], [Int]) #)
readBoth array addr i# state = case i# of
  4# -> (# state, ([], []) #)
  _ -> case readWord8Array# array i# state of
    (# s1, fromArray# #) -> case readWord8OffAddr# addr i# s1 of
      (# s2, fromAddr# #) -> case readBoth array addr (i# +# 1#) s2 of
        (# s3, (arrayTail, addrTail) #) ->
          (# s3
           , ( I# (word2Int# (word8ToWord# fromArray#)) : arrayTail
             , I# (word2Int# (word8ToWord# fromAddr#)) : addrTail
             )
          #)

-- Allocate pinned storage, initialize it through the real Addr# view, run
-- the requested same-array copy, then retain both array and address reads in
-- the result. touch# keeps the source array alive through the last Addr# read.
{-# NOINLINE copyOne #-}
copyOne :: Int# -> Int# -> Int# -> IO ([Int], [Int])
copyOne src# dst# count# = IO $ \s0 ->
  case newPinnedByteArray# 4# s0 of
    (# s1, array #) -> case mutableByteArrayContents# array of
      addr -> case writeWord8OffAddr# addr 0# (wordToWord8# 1##) s1 of
        s2 -> case writeWord8OffAddr# addr 1# (wordToWord8# 2##) s2 of
          s3 -> case writeWord8OffAddr# addr 2# (wordToWord8# 3##) s3 of
            s4 -> case writeWord8OffAddr# addr 3# (wordToWord8# 4##) s4 of
              s5 -> case copyMutableByteArray# array src# array dst# count# s5 of
                s6 -> case readBoth array addr 0# s6 of
                  (# s7, result #) -> case touch# array s7 of
                    s8 -> (# s8, result #)

checkCopy :: String -> Int# -> Int# -> Int# -> Int -> Int -> Int -> IO Bool
checkCopy label src# dst# count# src dst count = do
  (fromArray, fromAddr) <- copyOne src# dst# count#
  let expected = modelCopy initial src dst count
  let passed = fromArray == expected && fromAddr == expected
  putStrLn ((if passed then "ok " else "FAIL ") ++ label)
  pure passed

main :: IO ()
main = do
  checks <- sequence
    [ checkCopy "pinned forward overlap uses memmove semantics" 0# 1# 3# 0 1 3
    , checkCopy "pinned backward overlap uses memmove semantics" 1# 0# 3# 1 0 3
    , checkCopy "pinned whole self-copy preserves bytes" 0# 0# 4# 0 0 4
    , checkCopy "pinned zero-length end copy preserves bytes" 4# 4# 0# 4 4 0
    ]
  unless (and checks) exitFailure
