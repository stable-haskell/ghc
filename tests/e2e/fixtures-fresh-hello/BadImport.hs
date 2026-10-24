-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: failure shape (missing module import).
-- Staged over a previously GOOD Main.hs for the failed-rebuild leg.
-- This source MUST NOT compile: the rebuild must fail nonzero while the
-- previous successful artifact bytes are preserved and still run.
module Main where
import NoSuchModuleHere (nothingHere)
main :: IO ()
main = putStrLn "unreachable"
