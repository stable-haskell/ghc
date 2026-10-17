-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Word (Word8)
import Foreign.C.Types (CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, pokeArray)
import Foreign.Ptr (Ptr, castPtr)
import System.IO (hSetEncoding, stdout, utf8)

-- Exact mirror of the pinned GHC declaration in
-- libraries/ghc-internal/src/GHC/Internal/IO/Handle/Text.hs:1181:
--   foreign import ccall unsafe "memcpy"
--      memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())
-- (GHC.Internal.Event.Array:324 declares the same symbol as
-- "string.h memcpy" returning Ptr a.)
foreign import ccall unsafe "memcpy"
  memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())

-- Keep the copy dynamic at the foreign operation so the compiler cannot
-- fold the fixed-length copy away.
{-# NOINLINE copyFive #-}
copyFive :: Ptr Word8 -> Ptr Word8 -> IO ()
copyFive dst src = do
  _ <- memcpy (castPtr dst) (castPtr src) 5
  return ()

main :: IO ()
main = do
  hSetEncoding stdout utf8
  allocaBytes 5 $ \dst ->
    allocaBytes 5 $ \src -> do
      -- Spell "hello" as explicit numeric bytes; primitive buffers are
      -- byte-valued, never raw non-ASCII.
      pokeArray src [104, 101, 108, 108, 111 :: Word8]
      copyFive dst src
      bytes <- peekArray 5 dst
      -- These Handle/Text IO writes route through the same C memcpy
      -- (Handle copyToRawBuffer) on native GHC.
      putStrLn (map (toEnum . fromIntegral) bytes)
      print (sum (map fromIntegral bytes :: [Int]))
  putStrLn "memcpy-ok"
