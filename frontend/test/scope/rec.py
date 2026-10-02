# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: recursive local binding.

G28-R1: the original source was UNQUALIFIED -- GHC -O1 floated `go`
to top level (worker/wrapper `$wgo`), so no LOCAL rec group occurred.
The adjusted source keeps the recursion local with NOINLINE plus
-fno-full-laziness; `Integer` avoids worker/wrapper splitting so the
source name survives. The binder must stay visible inside its own RHS
(rec visibility preserved exactly by the save/restore fix) while its
parameters stay scoped to the closure body.

Pinned parent form: `count` body holds a local let-no-escape `go`
with itself free and applied in its own body.
"""

MODULE = "ScopeRec"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness #-}
module ScopeRec (count) where

count :: Integer -> Integer
count n = let go :: Integer -> Integer -> Integer
              {-# NOINLINE go #-}
              go i acc = if i <= 0 then acc else go (i - 1) (acc + 1)
          in go n 0
"""
