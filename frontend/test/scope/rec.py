# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: recursive local binding.

A self-recursive local closure: the binder must stay visible inside
its own RHS (rec visibility preserved exactly by the save/restore
fix) while its parameters stay scoped to the closure body. Checked
over the live frontend output (binder dominance plus the current
validator, zero V4.1).
"""

MODULE = "ScopeRec"

SOURCE = """module ScopeRec (count) where

count :: Int -> Int
count n = let go i acc = if i <= 0 then acc else go (i - 1) (acc + 1)
          in go n 0
"""
