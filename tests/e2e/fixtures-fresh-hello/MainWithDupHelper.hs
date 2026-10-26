-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: file/module mismatch entry fixture.
-- Staged as Main.hs together with Salutation.hs AND SalutationDup.hs
-- (SalutationDup.hs is headed `module Salutation`, mismatching its file
-- stem); imports both file stems. The GHC frontend file/module check
-- fails BEFORE any identity gate, so the build must fail loudly with
-- the mismatch diagnostic naming SalutationDup: nonzero exit, no JAR,
-- no staging partials, and no owned-TMPDIR scratch.
module Main where
import qualified Salutation as Hello
import qualified SalutationDup as Dup
main :: IO ()
main = do
  Hello.greetAction
  Dup.greetAction
