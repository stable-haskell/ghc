-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- | Mixed recursive let: thunk free of fun-value (R-1). Result is n+5.
module RecMix (entry) where

import GHC.Exts

data B = B Int#

entry :: Int# -> Int#
entry n =
  let t = g (B 0#)
      g b = case b of
              B x -> case x of
                       0# -> B n
                       _  -> case t of B y -> B (y +# x)
  in case g (B 5#) of B r -> r
