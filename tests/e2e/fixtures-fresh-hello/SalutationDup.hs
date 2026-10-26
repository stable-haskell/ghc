-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: file/module mismatch fixture.
-- Declares `module Salutation` from the DIFFERENT file stem
-- SalutationDup.hs. Staged alongside Salutation.hs and an importing
-- Main, the GHC frontend file/module check fails BEFORE any identity
-- gate (file name does not match module name), so the build must fail
-- loudly: nonzero exit, no JAR, no staging partials. The diagnostic
-- names the offending stem with the mismatch wording, never the
-- duplicate-identity wording.
module Salutation (greetAction) where
greeting :: String
greeting = "Hello Duplicate!"
{-# NOINLINE greetAction #-}
greetAction :: IO ()
greetAction = putStrLn greeting
