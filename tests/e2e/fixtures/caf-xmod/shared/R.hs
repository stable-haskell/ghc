-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD adjacent case (shared): entry uses L's CAF directly and through
-- the owner's local user.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module R (entry) where
import GHC.Exts
import L
entry :: Int# -> Int#
entry n = case k of I v -> (v +# n) +# useLocal n
