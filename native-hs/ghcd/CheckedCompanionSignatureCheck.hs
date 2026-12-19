-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import Control.Monad (unless)
import GHC.Driver.CheckedCompanion (validSignature)
import System.Exit (die)

-- The driver validates every row before selecting a companion. An
-- unrecognized identity call used to block even the existing byte probes.
main :: IO ()
main = do
  let accept s = unless (validSignature s) (die ("rejected " ++ s))
      reject s = unless (not (validSignature s)) (die ("admitted " ++ s))
  accept "void**->uint8"
  mapM_ accept ["uint8*->uint8", "int32->int32", "int8,int64->void"]
  mapM_ reject ["void*->uint8", "void**->int8", "void**->void", "void**->uint8*",
                "void***->uint8", "void**,void**->uint8", "void** ->uint8",
                "uint8,void**->uint8", "void**->uint8\NUL"]
  putStrLn "CheckedCompanionSignatureCheck: ok"
