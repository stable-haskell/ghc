-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module IconvEntry (convertEntry) where

import Foreign.C.Types (CLong (CLong), CSize (CSize))
import Foreign.C.String (CString)
import GHC.Ptr (Ptr (Ptr))
import GHC.Exts
  ( Addr#, Int#, RealWorld, State#, Word64#, minusAddr#,
    readAddrOffAddr#, readWordOffAddr#, word64ToWord#, wordToWord64#,
    writeAddrOffAddr#, writeWordOffAddr# )
import GHC.Int (Int64 (I64#))
import GHC.IO (IO (IO))
import GHC.Word (Word64 (W64#))

-- Match ghc-internal's iconv ABI: IConv is CLong and both size_t cells are
-- machine words on the pinned 64-bit target.
foreign import ccall unsafe "hs_iconv"
  c_hs_iconv :: CLong -> Ptr CString -> Ptr CSize -> Ptr CString -> Ptr CSize -> IO CSize

-- The caller owns all six spans. Set the C pointer/count cells, perform the
-- exact pinned hs_iconv call, then observe its updated cells and byte advances.
{-# NOINLINE convertEntry #-}
convertEntry
  :: CLong -> Addr# -> Addr# -> Addr# -> Addr# -> Addr# -> Addr#
  -> Word64# -> Word64# -> State# RealWorld
  -> (# State# RealWorld, Word64#, Word64#, Word64#, Int#, Int# #)
convertEntry (CLong (I64# handle#)) inPtrCell# inLeftCell# outPtrCell# outLeftCell#
    input# output# inputLen# outputCap# state0 =
  case writeAddrOffAddr# inPtrCell# 0# input# state0 of
    state1 -> case writeWordOffAddr# inLeftCell# 0# (word64ToWord# inputLen#) state1 of
      state2 -> case writeAddrOffAddr# outPtrCell# 0# output# state2 of
        state3 -> case writeWordOffAddr# outLeftCell# 0# (word64ToWord# outputCap#) state3 of
          state4 -> case c_hs_iconv (CLong (I64# handle#))
              (Ptr inPtrCell#) (Ptr inLeftCell#) (Ptr outPtrCell#) (Ptr outLeftCell#) of
            IO call -> case call state4 of
              (# state5, CSize (W64# status#) #) ->
                case readAddrOffAddr# inPtrCell# 0# state5 of
                  (# state6, inAfter# #) -> case readWordOffAddr# inLeftCell# 0# state6 of
                    (# state7, inLeft# #) -> case readAddrOffAddr# outPtrCell# 0# state7 of
                      (# state8, outAfter# #) -> case readWordOffAddr# outLeftCell# 0# state8 of
                        (# state9, outLeft# #) ->
                          (# state9, status#, wordToWord64# inLeft#, wordToWord64# outLeft#,
                             minusAddr# inAfter# input#, minusAddr# outAfter# output# #)
