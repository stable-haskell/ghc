-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: changed-greeting variant.
-- Staged over the base Main.hs copy; the REBUILT program must RUN with
-- the changed bytes. Expected run: stdout `Hello Again!\n`
-- (13 bytes), empty stderr, exit 0.
module Main where
main :: IO ()
main = putStrLn "Hello Again!"
