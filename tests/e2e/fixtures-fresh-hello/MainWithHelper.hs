-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: local-import Main staged as Main.hs
-- together with Salutation.hs in the same owned work dir.
-- The helper module is used through a RENAMED qualifier and the
-- executed action carries a NOINLINE pragma in the helper.
-- Expected run: stdout `Hello Helper!\n` (14 bytes), empty stderr, exit 0.
module Main where
import qualified Salutation as Hello
main :: IO ()
main = Hello.greetAction
