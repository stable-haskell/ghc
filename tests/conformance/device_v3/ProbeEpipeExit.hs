-- SPDX-License-Identifier: Apache-2.0
-- Device v3 native oracle pin: a 200 KiB stdout write into a reader that
-- went away. GHC's TopHandler exits 0 silently on an EPIPE stdout error
-- (GHC/Internal/TopHandler.hs); anything else (e.g. EBADF) is reported
-- on stderr with exit 1. This is why the DeviceWrite row must map a
-- broken pipe to EPIPE. Native-only: no Java counterpart can run
-- Haskell until a reader admits the rows.
module Main where

import Prelude (IO, Char, Int, putStr, replicate)

main :: IO ()
main = putStr (replicate 200000 'x')
