-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.CString (cstringLength#)
import GHC.Exts (Addr#, Int(I#), plusAddr#)

-- Keep the Addr# dynamic at the foreign operation: GHC folds direct literal
-- applications of cstringLength# to constants.
{-# NOINLINE byteLength #-}
byteLength :: Addr# -> Int
byteLength p = I# (cstringLength# p)

main :: IO ()
main = mapM_ print
  [ byteLength ""#
  , byteLength "hello"#
  -- Spell UTF-8 as explicit bytes; primitive string literals are byte-valued.
  , byteLength "\xC3\xA9"#
  , byteLength "\xF0\x9F\x98\x80"#
  , byteLength "a\0b"#
  , byteLength (plusAddr# "xabc"# 1#)
  ]
