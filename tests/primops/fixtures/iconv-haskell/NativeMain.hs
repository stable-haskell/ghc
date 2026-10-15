-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import Control.Exception (finally)
import Control.Monad (unless)
import Data.Word (Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CChar, CInt (CInt), CLong (CLong), CSize)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (castPtr, minusPtr, plusPtr)
import GHC.Ptr (Ptr (Ptr))
import Foreign.Storable (peek, poke)
import GHC.Exts (Int (I#))
import GHC.IO (IO (IO))
import GHC.Word (Word64 (W64#))
import Numeric (showHex)
import IconvEntry (convertEntry)

foreign import ccall unsafe "hs_iconv_open"
  c_iconv_open :: CString -> CString -> IO CLong
foreign import ccall unsafe "hs_iconv_close"
  c_iconv_close :: CLong -> IO CInt

invoke
  :: CLong -> Ptr CString -> Ptr CSize -> Ptr CString -> Ptr CSize
  -> Ptr CChar -> Ptr CChar -> Word64 -> Word64
  -> IO (Word64, Word64, Word64, Int, Int)
invoke handle inPtrCell inLeftCell outPtrCell outLeftCell input output (W64# inLen#) (W64# outCap#) =
  case (inPtrCell, inLeftCell, outPtrCell, outLeftCell, input, output) of
    (Ptr inPtrCell#, Ptr inLeftCell#, Ptr outPtrCell#, Ptr outLeftCell#, Ptr input#, Ptr output#) ->
      IO $ \state0 -> case convertEntry handle inPtrCell# inLeftCell# outPtrCell# outLeftCell#
          input# output# inLen# outCap# state0 of
        (# state1, status#, inLeft#, outLeft#, inAdvance#, outAdvance# #) ->
          (# state1, (W64# status#, W64# inLeft#, W64# outLeft#,
             I# inAdvance#, I# outAdvance#) #)

require :: String -> Bool -> IO ()
require message ok = unless ok (ioError (userError message))

hexBytes :: [Word8] -> String
hexBytes = concatMap $ \byte -> let digits = showHex byte "" in if length digits == 1 then '0' : digits else digits

withDescriptor :: (CLong -> IO a) -> IO a
withDescriptor action = withCString "UTF-16LE" $ \toName -> withCString "UTF-8" $ \fromName -> do
  handle <- c_iconv_open toName fromName
  require "iconv_open failed" (handle /= -1)
  action handle `finally` closeDescriptor handle

closeDescriptor :: CLong -> IO ()
closeDescriptor handle = do
  closeStatus <- c_iconv_close handle
  require "iconv_close failed" (closeStatus == 0)

runCase
  :: String -> [Word8] -> Int -> Word64 -> Word64 -> Word64 -> Int -> Int -> String -> IO ()
runCase label inputBytes outputCapacity wantStatus wantInLeft wantOutLeft wantInAdvance wantOutAdvance wantHex =
  withDescriptor $ \handle ->
    allocaBytes (length inputBytes) $ \inputBuffer ->
      allocaBytes outputCapacity $ \outputBuffer -> do
        fillBytes inputBuffer 0 (length inputBytes)
        fillBytes outputBuffer 0xa5 outputCapacity
        pokeArrayBytes (castPtr inputBuffer) inputBytes
        alloca $ \inPtrCell ->
          alloca $ \inLeftCell ->
            alloca $ \outPtrCell ->
              alloca $ \outLeftCell -> do
                poke inPtrCell (castPtr inputBuffer :: CString)
                poke outPtrCell (castPtr outputBuffer :: CString)
                poke inLeftCell (fromIntegral (length inputBytes))
                poke outLeftCell (fromIntegral outputCapacity)
                (status, inLeft, outLeft, inAdvance, outAdvance) <- invoke handle
                  inPtrCell inLeftCell outPtrCell outLeftCell inputBuffer outputBuffer
                  (fromIntegral (length inputBytes)) (fromIntegral outputCapacity)
                newInput <- peek inPtrCell
                newOutput <- peek outPtrCell
                cellInLeft <- fromIntegral <$> peek inLeftCell
                cellOutLeft <- fromIntegral <$> peek outLeftCell
                let pointerInAdvance = minusPtr newInput (castPtr inputBuffer)
                    pointerOutAdvance = minusPtr newOutput (castPtr outputBuffer)
                require (label ++ " updated input cell") (inLeft == cellInLeft && inLeft == wantInLeft)
                require (label ++ " updated output cell") (outLeft == cellOutLeft && outLeft == wantOutLeft)
                require (label ++ " input pointer") (inAdvance == pointerInAdvance && inAdvance == wantInAdvance)
                require (label ++ " output pointer") (outAdvance == pointerOutAdvance && outAdvance == wantOutAdvance)
                require (label ++ " status") (status == wantStatus)
                written <- peekArray outAdvance outputBuffer
                let actualHex = hexBytes (map fromIntegral written)
                require (label ++ " output bytes") (actualHex == wantHex)
                mapM_ putStrLn
                  [ label ++ ".status=" ++ show status
                  , label ++ ".in-left=" ++ show inLeft
                  , label ++ ".out-left=" ++ show outLeft
                  , label ++ ".in-advanced=" ++ show inAdvance
                  , label ++ ".out-advanced=" ++ show outAdvance
                  , label ++ ".out-hex=" ++ actualHex
                  ]

pokeArrayBytes :: Ptr Word8 -> [Word8] -> IO ()
pokeArrayBytes _ [] = pure ()
pokeArrayBytes ptr (byte : rest) = do
  poke ptr byte
  pokeArrayBytes (ptr `plusPtr` 1) rest

main :: IO ()
main = do
  let bad = maxBound :: Word64
  runCase "complete" [0x41, 0xc3, 0xa9] 8 0 0 4 3 4 "4100e900"
  runCase "partial" [0x41, 0xc3, 0xa9] 2 bad 2 0 1 2 "4100"
  runCase "invalid" [0xff] 8 bad 1 8 0 0 ""
