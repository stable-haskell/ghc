-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK positive fixture entry: calls the CotLib THUNKs.
-- entry n = (n + 41) + (n + 100 + 1000) = 2*n + 1141.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module CotEntry (entry) where
import GHC.Exts
import CotLib (addK, addK2)
entry :: Int# -> Int#
entry n = addK n +# addK2 n 100#
