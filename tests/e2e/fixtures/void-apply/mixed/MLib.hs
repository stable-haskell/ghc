-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY mixed negative fixture: getM is a top-level THUNK whose
-- value takes a state token AND a boxed reference. Only the single-void
-- shape lowers; a mixed void+reference call keeps refusing loudly.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module MLib (getM, MBox(..)) where
import GHC.Exts
data MBox = MBox (State# RealWorld -> Int -> Int#)
mkMBox :: MBox
mkMBox = MBox (\s (I# x) -> 44# +# x)
{-# NOINLINE mkMBox #-}
getM :: State# RealWorld -> Int -> Int#
getM = case mkMBox of MBox f -> f
{-# NOINLINE getM #-}
