-- SPDX-License-Identifier: Apache-2.0
-- Shared total helpers for Tier 5 workloads. GHC 9.14 -Wall enables
-- -Wx-partial, so Tier 5 code avoids Prelude partial functions entirely;
-- every helper below is total (impossible inputs raise a plain error).
module Tier5Util
  ( indexOf
  , readInt
  ) where

indexOf :: [a] -> Int -> a
indexOf xs i =
  case drop i xs of
    (x : _) -> x
    [] -> error "tier5: index out of range"

readInt :: String -> Int
readInt s =
  case reads s of
    ((n, _) : _) -> n
    [] -> error ("tier5: bad integer parameter: " ++ s)
