-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: basic directives, object and function macros,
-- conditional nesting, and verbatim traditional argument spacing.
-- This is a POSITIVE+ corpus case: well-formed input whose output must
-- match `clang -E -undef -traditional` byte for byte.
#define FOO 42
#define ADD(a,b) ((a)+(b))
#define ID(x) x
#define TWICE 2
foo = FOO
bar = ADD(1, 2)
nested = ID(TWICE)
selfref = SELFREF
#define SELFREF SELFREF
after = SELFREF
#ifdef FOO
yes_ifdef = 1
#else
no_ifdef = 0
#endif
#ifndef DOES_NOT_EXIST_ZZ
yes_ifndef = 1
#endif
#if FOO == 42
yes_if = 1
#elif FOO == 43
mid_if = 1
#else
no_if = 0
#endif
#if defined(FOO) && !defined(DOES_NOT_EXIST_ZZ)
yes_defined = 1
#endif
#if defined FOO
yes_defined_bare = 1
#endif
#define OUTER(x) [x]
#define INNER deep
before_def = OUTER(INNER)
#define INNER2 deeper
after_def = OUTER(INNER2)
#undef FOO
after_undef = FOO
#define FOO 42
after_redef = FOO
