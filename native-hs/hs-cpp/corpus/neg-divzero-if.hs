-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: division by zero in #if.  Both sides refuse.
#if 1 / 0
x = 1
#else
x = 0
#endif
