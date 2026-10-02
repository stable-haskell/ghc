# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: non-recursive let chain.

Chained non-recursive lets: each binder scopes over the following
lets and the body, and RHS-local binders must not leak outward.
Checked over the live frontend output (binder dominance plus the
current validator, zero V4.1).
"""

MODULE = "ScopeNonrec"

SOURCE = """module ScopeNonrec (nrc) where

nrc :: Int -> Int
nrc x = let y = x * 2 in let z = y + 1 in z
"""
