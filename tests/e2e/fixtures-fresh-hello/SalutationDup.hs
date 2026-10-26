-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: duplicate module identity fixture.
-- Declares the SAME module identity as Salutation.hs (`module Salutation`)
-- from a DIFFERENT file stem. Staged as SalutationDup.hs alongside
-- Salutation.hs and a Main importing both stems, the duplicate identity
-- is visible to the compiler, so the build must fail loudly (duplicate
-- module identities): nonzero exit, no JAR, no staging partials.
module Salutation (greetAction) where
greeting :: String
greeting = "Hello Duplicate!"
{-# NOINLINE greetAction #-}
greetAction :: IO ()
greetAction = putStrLn greeting
