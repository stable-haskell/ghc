# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: join-point-shaped local (let-no-escape).

G28-R1: the original source was UNQUALIFIED -- GHC -O1 inlined `j`
into both `if` branches, so no let-no-escape group occurred. The
adjusted source keeps the join point with NOINLINE plus
-fno-full-laziness; `Integer` avoids worker/wrapper splitting so the
source name survives. Its parameters scope over its body only; the
LNE binder scopes over the enclosing body.

Pinned parent form: `lne` body holds let-no-escape `j` (one arg,
`x` free), applied in both `if` branches.
"""

MODULE = "ScopeLne"

SOURCE = """{-# OPTIONS_GHC -fno-full-laziness #-}
module ScopeLne (lne) where

lne :: Integer -> Bool -> Integer
lne x y = let j :: Integer -> Integer
              {-# NOINLINE j #-}
              j z = z + x
          in if y then j 1 else j 2
"""
