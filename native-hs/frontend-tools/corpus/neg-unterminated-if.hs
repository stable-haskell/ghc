-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
-- NEGATIVE- refusal case: unterminated #if.  Both the reference tool
-- and NativeHsCpp must refuse (nonzero exit / Left); output bytes are
-- not compared for refusal cases.
#if 1
x = 1
