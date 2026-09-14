-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12R2ShapeLib (Shape (..), grow) where

import GHC.Exts

data Shape = Circle Int# | Rect Int# Int# | Empty

grow :: Shape -> Shape
grow s = case s of
  Circle r -> Circle (r +# 1#)
  Rect a b -> Rect (a +# 1#) (b +# 2#)
  Empty -> Circle 1#
{-# NOINLINE grow #-}
