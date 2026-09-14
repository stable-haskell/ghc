-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | A local known function whose lifted free variables outnumber the registers.
module N08LocalOverflow (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let
      v0 = n *# 2#
      v1 = n *# 3#
      v2 = n *# 4#
      v3 = n *# 5#
      v4 = n *# 6#
      v5 = n *# 7#
      v6 = n *# 8#
      v7 = n *# 9#
      v8 = n *# 10#
      v9 = n *# 11#
      v10 = n *# 12#
      v11 = n *# 13#
      v12 = n *# 14#
      v13 = n *# 15#
      v14 = n *# 16#
      v15 = n *# 17#
      v16 = n *# 18#
      v17 = n *# 19#
      v18 = n *# 20#
      v19 = n *# 21#
      v20 = n *# 22#
      v21 = n *# 23#
      v22 = n *# 24#
      v23 = n *# 25#
      v24 = n *# 26#
      v25 = n *# 27#
      v26 = n *# 28#
      v27 = n *# 29#
      v28 = n *# 30#
      v29 = n *# 31#
      v30 = n *# 32#
      v31 = n *# 33#
      v32 = n *# 34#
      go :: Int# -> Int#
      go 0# = v0 +# v1 +# v2 +# v3 +# v4 +# v5 +# v6 +# v7 +# v8 +# v9 +# v10 +# v11 +# v12 +# v13 +# v14 +# v15 +# v16 +# v17 +# v18 +# v19 +# v20 +# v21 +# v22 +# v23 +# v24 +# v25 +# v26 +# v27 +# v28 +# v29 +# v30 +# v31 +# v32
      go k = 1# +# go (k -# 1#)
   in go (remInt# n 50#)
