-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Source-only probe for 64-bit Addr# wrap restoration on the pinned
-- 64-bit machine profile. It never accesses memory through an intermediate
-- displaced address; each indexed read computes an effective address that
-- should be the valid start of the literal under machine-word addition.
module Main (main) where

import Data.Char (ord)
import GHC.Exts
import Prelude

{-# NOINLINE restoreTwice #-}
restoreTwice :: Addr# -> Int# -> Addr#
restoreTwice address delta = plusAddr# (plusAddr# address delta) delta

{-# NOINLINE readAfterSinglePlus #-}
readAfterSinglePlus :: Addr# -> Int# -> Char
readAfterSinglePlus address delta =
  C# (indexCharOffAddr# (plusAddr# address delta) delta)

main :: IO ()
main = case (minBound :: Int) of
  I# minOffset# -> do
    let literal = "AB"#
        restored = restoreTwice literal minOffset#
        chainEqual = I# (eqAddr# restored literal)
        chainRead = ord (C# (indexCharOffAddr# restored 0#))
        offsetRead = ord (readAfterSinglePlus literal minOffset#)
        zeroControl = ord (C# (indexCharOffAddr# literal 0#))
        oneControl = ord (C# (indexCharOffAddr# literal 1#))
        negativeInSpanControl =
          ord (C# (indexCharOffAddr# (plusAddr# literal 1#) (-1#)))
    print
      ( chainEqual
      , chainRead
      , offsetRead
      , zeroControl
      , oneControl
      , negativeInSpanControl
      )
