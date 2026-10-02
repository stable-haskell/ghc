# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: join-point-shaped local (let-no-escape).

A local function used in tail positions on both case branches: GHC
typically floats this to a let-no-escape binding. Its parameters
scope over its body only; the LNE binders scope over the enclosing
body. Checked over the live frontend output (binder dominance plus
the current validator, zero V4.1), whatever binding form GHC emits.
"""

MODULE = "ScopeLne"

SOURCE = """module ScopeLne (lne) where

lne :: Int -> Bool -> Int
lne x y = let j z = z + x in if y then j 1 else j 2
"""
