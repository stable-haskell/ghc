-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture and regression pin for traditional entry spacing
-- (see Note [Traditional entry spacing]): arguments substitute as raw
-- text, and the reference tool pads them to keep the text lexically
-- separate.  A past spacing bug collapsed `((1)+( 2))` to `((1)+(2))`;
-- this corpus case pins the verbatim-space behaviour.  POSITIVE+ case.
#define ADD(a,b) ((a)+(b))
#define SUB(a) a-a
#define PLUS(a) a+a
#define DOTPRE(a) .a
#define DOTPOST(a) a.
#define SLASHPRE(a) /a
#define SLASHPOST(a) a/
r1 = ADD(1, 2)
r2 = SUB(10)
r3 = PLUS(10)
r4 = DOTPRE(10)
r5 = DOTPOST(10)
r6 = SLASHPRE(/x)
r7 = SLASHPRE(x)
r8 = SLASHPOST(x/)
r9 = SLASHPOST(x)
r10 = SUB(-5)
