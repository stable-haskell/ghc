# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: sibling let bindings.

G28-R1: the original source was UNQUALIFIED -- GHC -O1 inlined both
siblings away, so no let group occurred. The adjusted source keeps
both bindings local with NOINLINE plus -fno-full-laziness; `Integer`
avoids strictness case-splitting and the tuple result keeps both
binders live. Observed parent rendering: GHC splits the source group
into nested single `let`s (outer `b`, inner `a`), both used in the
body -- the bridge pins that nested form, never 'any form'.
"""

MODULE = "ScopeSibling"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness #-}
module ScopeSibling (sib) where

sib :: Integer -> (Integer, Integer)
sib x = let a :: Integer
            {-# NOINLINE a #-}
            a = x + 1
            b :: Integer
            {-# NOINLINE b #-}
            b = x + 2
        in (a, b)
"""
