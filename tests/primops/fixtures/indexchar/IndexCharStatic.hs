-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module IndexCharStatic (entry) where

import GHC.Exts (Int#, indexCharOffAddr#, ord#)

-- The runtime index keeps the literal read visible to the frontend.
-- "Az" supplies two payload bytes; GHC supplies its terminating NUL.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry index = ord# (indexCharOffAddr# "Az"# index)
