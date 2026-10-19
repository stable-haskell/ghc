-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types (CChar(..), CInt(..))
import System.Exit (ExitCode (ExitFailure), exitWith)

foreign import ccall unsafe "putchar"
  c_putchar :: CChar -> IO CInt

main :: IO ()
main = do
  result <- c_putchar 65
  if result == 65
    then exitWith (ExitFailure 7)
    else ioError (userError "putchar did not return the emitted byte")
