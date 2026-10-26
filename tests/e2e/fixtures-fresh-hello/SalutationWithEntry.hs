-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: helper-with-ordinary-main fixture.
-- A helper module that ALSO defines an (unexported) `main`: staged as
-- Salutation.hs alongside MainWithHelper.hs staged as Main.hs. That
-- helper `main` is NOT the compiler `:Main.main` root, so the product
-- ACCEPTS the tree: exact `Hello Helper!` output (14 B), empty stderr,
-- exit 0. The shadow `main` below is dead code, never the entry.
module Salutation (greetAction) where
greeting :: String
greeting = "Hello Helper!"
{-# NOINLINE greetAction #-}
greetAction :: IO ()
greetAction = putStrLn greeting
main :: IO ()
main = putStrLn "shadow entry"
