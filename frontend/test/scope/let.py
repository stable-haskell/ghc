# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: let-bound closure used in the body.

G28-R1: the original source was UNQUALIFIED -- GHC -O1 floated `k`
out of `lett` into a top-level worker, so no local let occurred. The
adjusted source keeps the closure local with NOINLINE plus
-fno-full-laziness; `Integer` avoids worker/wrapper splitting. The
closure's parameters scope over its body only and must not capture
the body's uses of outer binders.

Pinned parent form: `lett` body is a real `let` binding `k` (one
arg, `x` free), applied twice in the body.
"""

MODULE = "ScopeLet"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness #-}
module ScopeLet (lett) where

lett :: Integer -> Integer
lett x = let k :: Integer -> Integer
             {-# NOINLINE k #-}
             k a = a + x
         in k 1 + k 2
"""
