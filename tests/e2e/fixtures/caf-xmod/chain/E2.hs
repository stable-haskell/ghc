-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD adjacent case (chain): entry uses M0's CAF k two modules away.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E2 (entry) where
import GHC.Exts
import M1
entry :: Int# -> Int#
entry n = case k of I v -> bump (v +# n)
