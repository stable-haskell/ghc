-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types (CChar(..), CInt(..))

foreign import ccall unsafe "putchar"
  c_putchar :: CChar -> IO CInt

main :: IO ()
main = do
  result <- c_putchar (-1)
  if result == 255
    then pure ()
    else ioError (userError "putchar did not return unsigned byte 255")
