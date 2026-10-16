{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar Hello fixture: prints EXACTLY 10 bytes, no newline.
module Main (main) where

import System.IO (IO, putStr)

main :: IO ()
main = putStr "Hello JVM!"
