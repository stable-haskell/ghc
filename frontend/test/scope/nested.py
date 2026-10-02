# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: nested closures with shadowed binders.

G28-R1: the original `Int` source was UNQUALIFIED -- GHC -O1 inlined
the nested closure away entirely, so no nested form occurred. The
adjusted source keeps the nested closure local with NOINLINE plus
-fno-full-laziness (which blocks float-out to top level); `Integer`
avoids worker/wrapper splitting so source names survive. The inner
parameter shadows the outer binder in source; GHC freshens
simplifier names, so the bridge pins the structure (nested closure
with its own parameter, applied in a body that also uses the outer
parameter) rather than name equality.

Pinned parent form: `outer` body is a real `let` binding `f` (one
arg), applied twice, plus a use of the outer `x`.
"""

MODULE = "ScopeNested"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness #-}
module ScopeNested (outer) where

outer :: Integer -> Integer
outer x = let f :: Integer -> Integer
              {-# NOINLINE f #-}
              f x = x + 1
          in f 1 + f 2 + x
"""
