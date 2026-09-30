-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case xs of { C (Dict g) rest -> case rest of { C (Dict h) _ -> g n +# h n; N -> n }; N -> n }
