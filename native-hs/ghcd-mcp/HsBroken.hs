-- SPDX-License-Identifier: Apache-2.0
-- | Real-GHC fixture for @ghcd --mcp@: a syntax error. Loading must
-- fail with GHC's own parse diagnostic (See Note [Diagnostic code
-- GHC-00013]).
module HsBroken where

broken :: Int -> Int
broken x = (x +
