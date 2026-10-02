# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: non-recursive let chain.

G28-R1: the original source was UNQUALIFIED -- GHC -O1 inlined the
`Int` arithmetic chain away, so no lets occurred. The adjusted source
keeps a two-link chain of local functions with NOINLINE plus
-fno-full-laziness (blocks float-out) and -fno-float-in (keeps
source-order nesting instead of sinking `f` into `g`); `Integer`
avoids worker/wrapper splitting.

Pinned parent form: `let f` outside, let-no-escape `g` (with `f`
free) inside, `f` used in `g`'s RHS, `g` applied in the body,
neither self-referential.
"""

MODULE = "ScopeNonrec"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness -fno-float-in #-}
module ScopeNonrec (nrc) where

nrc :: Integer -> Integer
nrc x = let f :: Integer -> Integer
            {-# NOINLINE f #-}
            f y = y * 2
        in let g :: Integer -> Integer
               {-# NOINLINE g #-}
               g z = f z + 1
           in g x
"""
