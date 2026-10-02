# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: let-bound closure used in the body.

A let-bound closure applied in the body: the closure's parameters
scope over its body only and must not capture the body's uses of
outer binders. Checked over the live frontend output (binder
dominance plus the current validator, zero V4.1).
"""

MODULE = "ScopeLet"

SOURCE = """module ScopeLet (lett) where

lett :: Int -> Int
lett x = let k a = a + x in k 1 + k 2
"""
