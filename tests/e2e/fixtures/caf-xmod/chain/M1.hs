-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD adjacent case (chain): middle module; re-exports M0 and adds
-- a function the entry calls, so the link mixes an import edge and a CAF edge.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module M1 (module M0, bump) where
import GHC.Exts
import M0
bump :: Int# -> Int#
bump x = x +# 1000#
