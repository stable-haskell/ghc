-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Control.Monad (unless)
import Data.IORef (newIORef)
import Foreign.C.Types (CInt, CChar)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import GHC.Exts (Int (I#))
import GHC.IO (IO (IO))
import StrerrorEntry (strerrorEntry)
import System.Mem.StableName (eqStableName, makeStableName)

callEntry :: CInt -> Ptr CChar -> live -> Int -> IO (live, Int, Int)
callEntry errno buffer live (I# value) =
  IO $ \state0 -> case strerrorEntry errno buffer live value state0 of
    (# state1, returned, word, status #) ->
      (# state1, (returned, I# word, I# status) #)

emit :: String -> Int -> IO ()
emit name value = putStrLn (name ++ "=" ++ show value)

require :: String -> Bool -> IO ()
require message condition = unless condition (ioError (userError message))

runOne :: String -> Int -> Int -> Int -> IO ()
runOne label errno input expectedStatus = allocaBytes 512 $ \buffer -> do
  -- Poison the whole destination so a terminator/nonempty observation comes
  -- from strerror_r rather than the allocator's initial contents.
  fillBytes buffer 0xa5 512
  live <- newIORef (input :: Int)
  before <- makeStableName live
  (returned, word, status) <- callEntry (fromIntegral errno) buffer live input
  after <- makeStableName returned
  bytes <- peekArray 512 buffer
  terminated <- seekNul buffer 0
  let sameReference = eqStableName before after
      nonempty = case bytes of
        first : _ -> first /= 0
        [] -> False
  emit (label ++ ".status") status
  emit (label ++ ".ref") (if sameReference then 1 else 0)
  emit (label ++ ".word") word
  require (label ++ ": status") (status == expectedStatus)
  require (label ++ ": returned reference identity") sameReference
  require (label ++ ": word continuation") (word == input + 7)
  if expectedStatus == 0
    then do
      emit (label ++ ".buffer-nonempty") (if nonempty then 1 else 0)
      emit (label ++ ".buffer-terminated") (if terminated then 1 else 0)
      require (label ++ ": successful strerror_r wrote a message") nonempty
      require (label ++ ": successful strerror_r terminated within 512 bytes") terminated
    else pure ()

seekNul :: Ptr CChar -> Int -> IO Bool
seekNul _ 512 = pure False
seekNul buffer offset = do
  byte <- peekElemOff buffer offset
  if byte == 0 then pure True else seekNul buffer (offset + 1)

main :: IO ()
main = do
  -- Darwin's strerror_r returns EINVAL (22) for an out-of-range errno.
  runOne "enoent" 2 4099 0
  runOne "invalid" 2147483647 (-1003) 22
