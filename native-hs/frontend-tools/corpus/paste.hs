-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: traditional-mode token pasting and stringification stay
-- verbatim (no token gluing, no stringizing: @a ## b@ and @#x@ pass
-- through as written).  POSITIVE+ corpus case.
#define PASTE(a,b) a ## b
#define STR(x) #x
#define CAT3(a,b,c) a ## b ## c
#define ID(x) x
r1 = PASTE(foo,bar)
r2 = STR(hello)
r3 = CAT3(a,b,c)
r4 = ID(hello)
s1 = STR(hello world)
