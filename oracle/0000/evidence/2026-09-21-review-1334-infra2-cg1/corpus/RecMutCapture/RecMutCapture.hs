-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RecMutCapture (entry) where
import GHC.Exts

apply1 :: (Int# -> Int#) -> Int# -> Int#
apply1 f x = f x
{-# NOINLINE apply1 #-}

-- Mutual recursion; result depends on captured {@code n}, not the apply
-- argument. ARGS=3 with apply argument 5 yields n; scaled so the printed
-- value cannot equal ARGS by inspection (I2-5): 3 *# 7# +# 1# = 22.
entry :: Int# -> Int#
entry n =
  let f x = case x of { 0# -> n ; _ -> g (x -# 1#) }
      g y = case y of { 0# -> n ; _ -> f (y -# 1#) }
  in apply1 f 5# *# 7# +# 1#
