-- SPDX-License-Identifier: Apache-2.0
-- CX-2 share probe (CAF-XMOD review): Y imports B then A (X imports A then
-- B) and references B first, so the manifest lists B before A: a genuine
-- link-order permutation of X. It evaluates bumpB before bumpA and combines
-- b*1000+a, printing 7014 on a shared cell (7007 on two cells).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module Y (entry) where
import GHC.Exts
import B (bumpB)
import A (bumpA)
entry :: Int# -> Int#
entry n = case bumpB n of b -> case bumpA n of a -> (b *# 1000#) +# a
