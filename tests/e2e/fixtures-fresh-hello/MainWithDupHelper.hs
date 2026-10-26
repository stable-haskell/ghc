-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: duplicate-identity entry fixture.
-- Staged as Main.hs together with Salutation.hs AND SalutationDup.hs
-- (both headed `module Salutation`); imports both file stems so the
-- duplicate module identity is visible to the compiler. The build must
-- fail loudly (duplicate module identities): nonzero exit, no JAR, no
-- staging partials, and no owned-TMPDIR scratch.
module Main where
import qualified Salutation as Hello
import qualified SalutationDup as Dup
main :: IO ()
main = do
  Hello.greetAction
  Dup.greetAction
