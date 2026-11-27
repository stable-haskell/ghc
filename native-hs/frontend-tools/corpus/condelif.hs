-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: @#elif@ chains and @#ifdef@\/@#ifndef@ interplay with
-- @defined()@ guards.  POSITIVE+ corpus case.
#define LEVEL 2
#if LEVEL == 1
v1 = 1
#elif LEVEL == 2
v2 = 1
#elif LEVEL == 3
v3 = 1
#else
vOther = 1
#endif
#ifdef LEVEL
has_level = 1
#else
no_level = 1
#endif
#ifndef DOES_NOT_EXIST_ZZ
has_nothing = 0
#else
has_something = 1
#endif
#if defined(LEVEL) && LEVEL == 2
both = 1
#elif defined(DOES_NOT_EXIST_ZZ) || LEVEL == 1
either = 1
#else
neither = 1
#endif
#if 0
dead0 = 1
#elif 0
dead1 = 1
#elif 1
alive = 1
#else
dead2 = 1
#endif
