-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY single fixture entry: tail call of the THUNK on the
-- state token. entry n = 43 (the launcher argument is ignored). At -O1 GHC
-- floats the argument-ignoring call into an entry1 worker CAF (see test).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module VEntry (entry) where
import GHC.Exts
import VLib (getV)
entry :: Int# -> Int#
entry _ = getV realWorld#
