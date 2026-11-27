-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- Parity fixture: standard predefined macros that survive -undef.
-- POSITIVE+ corpus case.
#ifdef __STDC_HOSTED__
hosted = 1
#else
hosted = 0
#endif
#ifdef __STDC__
stdc_defined = 1
#else
stdc_defined = 0
#endif
#if __STDC_VERSION__ >= 201710L
stdc_version_ok = 1
#else
stdc_version_ok = 0
#endif
plain_line = __LINE__
plain_file = __FILE__
