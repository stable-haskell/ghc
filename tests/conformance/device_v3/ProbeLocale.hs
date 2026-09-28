-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
-- Device v3 native probe: localeEncoding C string under a controlled
-- locale environment.
module Main where

import Foreign.C.String (CString, peekCString)

foreign import ccall unsafe "localeEncoding" c_localeEncoding :: IO CString

main :: IO ()
main = do
  cs <- c_localeEncoding
  s <- peekCString cs
  putStrLn ("codeset=" ++ s)
