-- SPDX-License-Identifier: Apache-2.0
-- Device v3 native probe: rtsSupportsBoundThreads under the threaded
-- oracle RTS.
module Main where

foreign import ccall unsafe "rtsSupportsBoundThreads" threaded :: Bool

main :: IO ()
main = putStrLn ("boundThreads=" ++ show threaded)
