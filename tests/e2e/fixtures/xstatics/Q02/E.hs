{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case box of B (I# v) -> v +# n
