-- SPDX-License-Identifier: Apache-2.0

-- | X0b adjacent negative: an ill-typed module still fails to compile
-- (exit 1) with no document; the fix must not turn failures into success.
module X0bIllTyped (x) where

x :: Int
x = "not an int"
