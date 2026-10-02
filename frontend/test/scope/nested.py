# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: nested closures with shadowed binders.

An outer binder shadowed by a nested closure parameter. The inner
parameter must not capture uses in the outer scope: every local use in
the real export must be dominated by an in-scope binder with an
identical id (checked by the discovery bridge over the live frontend
output, plus the current validator with zero V4.1 findings).
"""

MODULE = "ScopeNested"

SOURCE = """module ScopeNested (outer) where

outer :: Int -> Int
outer x = let f x = x + 1 in f x + x
"""
