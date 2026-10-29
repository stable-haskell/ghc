-- SPDX-License-Identifier: Apache-2.0
module Main where

import System.IO.Error (ioError, userError)

main :: IO ()
main = ioError (userError "native-exit-boom")
