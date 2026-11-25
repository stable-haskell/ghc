-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: MIN_VERSION_*-style command-line function macros and
-- nested #if conditionals.  The MIN_VERSION_base macro arrives via -D
-- (see manifest.txt); -U can remove it again.
-- POSITIVE+ corpus case.
module MinVer where
#if MIN_VERSION_base(4,18,0)
new_enough = 1
#else
new_enough = 0
#endif
#if MIN_VERSION_base(4,18,0)
#if MIN_VERSION_base(4,20,0)
nested_both = 1
#else
nested_outer_only = 1
#endif
#else
nested_neither = 1
#endif
#if MIN_VERSION_base(4,18,0) && MIN_VERSION_base(4,17,0)
nested_and = 1
#else
nested_and_no = 1
#endif
version_sum = MIN_VERSION_base(4,18,0)
