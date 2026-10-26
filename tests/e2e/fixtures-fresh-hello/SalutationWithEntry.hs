-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: multiple-entries helper fixture.
-- A helper module that ALSO defines a program entry (`main`): staged as
-- Salutation.hs alongside MainWithHelper.hs, the helper document carries
-- a second entry, so the multi-envelope seam must refuse loudly
-- (multiple program entries): nonzero exit, no JAR, no staging partials,
-- and no owned-TMPDIR scratch. The refusal is the seam contract (helper
-- WITH an entry refuses as multiple-entry).
module Salutation (greetAction) where
greeting :: String
greeting = "Hello Helper!"
{-# NOINLINE greetAction #-}
greetAction :: IO ()
greetAction = putStrLn greeting
main :: IO ()
main = putStrLn "shadow entry"
