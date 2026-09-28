-- SPDX-License-Identifier: Apache-2.0
-- CX-2 share probe (CAF-XMOD review): X imports A then B (Y imports B then
-- A) and evaluates bumpA before bumpB, combining a*1000+b: 7014 on a shared
-- cell, 7007 on two cells.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module X (entry) where
import GHC.Exts
import A (bumpA)
import B (bumpB)
entry :: Int# -> Int#
entry n = case bumpA n of a -> case bumpB n of b -> (a *# 1000#) +# b
