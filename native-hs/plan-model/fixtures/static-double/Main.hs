-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Source acceptance input. Fresh pinned capture and JVM execution are UNRUN.
module Main (main) where

import GHC.Exts (Double (D#))

main :: IO ()
main = print (D# 1.5##)
