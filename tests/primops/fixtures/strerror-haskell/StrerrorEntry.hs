-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module StrerrorEntry (strerrorEntry) where

import Foreign.C.Types (CChar, CInt (CInt), CSize (CSize))
import Foreign.Ptr (Ptr)
import GHC.Exts (Int#, RealWorld, State#, int32ToInt#, (+#))
import GHC.Int (Int32 (I32#))
import GHC.IO (IO (IO))

-- Match ghc-internal's base_strerror_r ABI and fixed 512-byte destination.
-- The explicit safe call returns before the live reference and word are
-- observed, so this is a non-tail continuation probe rather than a leaf
-- wrapper around the foreign result.
foreign import ccall safe "base_strerror_r"
  c_strerror_r :: CInt -> Ptr CChar -> CSize -> IO CInt

{-# NOINLINE strerrorEntry #-}
strerrorEntry
  :: CInt
  -> Ptr CChar
  -> live
  -> Int#
  -> State# RealWorld
  -> (# State# RealWorld, live, Int#, Int# #)
strerrorEntry errno buffer live value state0 =
  case c_strerror_r errno buffer (CSize 512) of
    IO call -> case call state0 of
      (# state1, CInt (I32# status) #) ->
        (# state1, live, value +# 7#, int32ToInt# status #)
