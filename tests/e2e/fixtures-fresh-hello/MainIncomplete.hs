-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: incomplete-module fixture.
-- Declares the entry point type without its binding: the module
-- inventory is incomplete, so the build must refuse loudly (frontend
-- type error, distinct from the truncated-binding and missing-entry
-- shapes): nonzero exit, no JAR, no staging partials, and no
-- owned-TMPDIR scratch.
module Main where
main :: IO ()
