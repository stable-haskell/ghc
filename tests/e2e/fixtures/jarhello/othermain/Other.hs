{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar -main-is fixture: alternate entry Other.start with a
-- DISTINCT exact output (12 bytes, no newline). Discriminates
-- declaring-module routing: the launcher must route via
-- META-INF/ghcjvm/entry.json declaring_module, never by
-- numbered-binding inference.
module Other (start) where

import System.IO (IO, putStr)

start :: IO ()
start = putStr "Other start!"
