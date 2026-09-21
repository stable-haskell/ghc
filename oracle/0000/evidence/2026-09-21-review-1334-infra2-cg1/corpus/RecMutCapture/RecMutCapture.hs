-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RecMutCapture (entry) where
import GHC.Exts

apply1 :: (Int# -> Int#) -> Int# -> Int#
apply1 f x = f x
{-# NOINLINE apply1 #-}

-- Mutual recursion; result depends on captured {@code n}, not the apply
-- argument. ARGS=3 with apply argument 5 must print 3 (capture), never 5.
entry :: Int# -> Int#
entry n =
  let f x = case x of { 0# -> n ; _ -> g (x -# 1#) }
      g y = case y of { 0# -> n ; _ -> f (y -# 1#) }
  in apply1 f 5#
