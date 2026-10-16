-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -tmpdir . #-}
module JstgOnlyCppTmpdir where

#define ANSWER 1

value :: Int
value = ANSWER
