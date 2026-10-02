# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: sibling let bindings.

Two bindings in one let group plus a use in the body. Locals
introduced while emitting one sibling RHS must not leak into the
other sibling or resolve body uses. Checked over the live frontend
output (binder dominance plus the current validator, zero V4.1).
"""

MODULE = "ScopeSibling"

SOURCE = """module ScopeSibling (sib) where

sib :: Int -> Int
sib x = let a = x + 1
            b = x + 2
        in a + b
"""
