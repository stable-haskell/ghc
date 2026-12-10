-- SPDX-License-Identifier: Apache-2.0
-- | Executable entry for the CLR resumable-IR driver
-- (@clr-unknown-net10-ghc --from-mstg=IN.bmstg --emit-dll=OUT.dll@);
-- all logic lives in "ClrFromMstg".
module ClrFromMstgMain (main) where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..))
import ClrFromMstg (clrFromMstgMain)

main :: IO ()
main = getArgs >>= clrFromMstgMain >>= \n -> exitWith (if n == 0 then ExitSuccess else ExitFailure n)
