-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: Haskell lexical life.  Strings and character literals
-- shield their contents from macro expansion; -- comments are ordinary
-- text (macros still expand inside, exactly as the reference tool does);
-- a lone tick never starts a literal.  POSITIVE+ corpus case.
#define FOO 42
#define WRAP(x) [x]
s1 = "FOO stays here"
s2 = "escaped \" quote FOO stays"
c1 = 'a'
c2 = '\n'
tick x = x
f' y = y
g'' z = z
-- FOO expands even in a -- comment
x1 = WRAP("a,b")
x2 = WRAP((1,2))
x3 = WRAP(hello world)
dont = 1
w1 = 'q'
