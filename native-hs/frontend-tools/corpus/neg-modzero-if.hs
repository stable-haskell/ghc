-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: remainder by zero in #if.
#if 1 % 0
x = 1
#endif
