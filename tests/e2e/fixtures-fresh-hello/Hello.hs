-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: base Hello fixture.
-- Staged (copied) to an owned tmp dir OUTSIDE the checkout as Main.hs
-- and built via the installed jvm-unknown-java25-ghc driver path.
-- NEVER compiled in place. Expected run: stdout `Hello JVM!\n`
-- (11 bytes), empty stderr, exit 0.
module Main where
main :: IO ()
main = putStrLn "Hello JVM!"
