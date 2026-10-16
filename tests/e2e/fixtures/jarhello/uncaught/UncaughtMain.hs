{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar uncaught-exception fixture.
-- Expected packaged behavior (TopHandler contract): exit status 1,
-- stderr `<prog>: Uncaught exception ...` shape; exact bytes recorded
-- by the driver at integration, never invented here.
module Main (main) where

import Prelude (error, IO, String)

boom :: String
boom = "jar-uncaught-boom"

main :: IO ()
main = error boom
