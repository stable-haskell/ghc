-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | A join point whose free word variables outnumber the registers (F4): each
-- variable is the result of a separate call, so none can be duplicated into it.
module N08JoinOverflow (entry) where

import GHC.Exts

mix :: Int# -> Int# -> Int#
mix a b = xorI# (a *# 31#) b
{-# NOINLINE mix #-}

pick :: Int# -> Int#
pick k = remInt# k 3#
{-# NOINLINE pick #-}

-- Explicit braces, so layout does not constrain the nesting.
entry :: Int# -> Int#
entry n = case mix n 0# of { v0 -> case mix n 1# of { v1 -> case mix n 2# of { v2 -> case mix n 3# of { v3 -> case mix n 4# of { v4 -> case mix n 5# of { v5 -> case mix n 6# of { v6 -> case mix n 7# of { v7 -> case mix n 8# of { v8 -> case mix n 9# of { v9 -> case mix n 10# of { v10 -> case mix n 11# of { v11 -> case mix n 12# of { v12 -> case mix n 13# of { v13 -> case mix n 14# of { v14 -> case mix n 15# of { v15 -> case mix n 16# of { v16 -> case mix n 17# of { v17 -> case mix n 18# of { v18 -> case mix n 19# of { v19 -> case mix n 20# of { v20 -> case mix n 21# of { v21 -> case mix n 22# of { v22 -> case mix n 23# of { v23 -> case mix n 24# of { v24 -> case mix n 25# of { v25 -> case mix n 26# of { v26 -> case mix n 27# of { v27 -> case mix n 28# of { v28 -> case mix n 29# of { v29 -> case mix n 30# of { v30 -> case mix n 31# of { v31 -> case mix n 32# of { v32 -> let { finish :: Int# -> Int#; finish x = x +# v0 +# v1 +# v2 +# v3 +# v4 +# v5 +# v6 +# v7 +# v8 +# v9 +# v10 +# v11 +# v12 +# v13 +# v14 +# v15 +# v16 +# v17 +# v18 +# v19 +# v20 +# v21 +# v22 +# v23 +# v24 +# v25 +# v26 +# v27 +# v28 +# v29 +# v30 +# v31 +# v32 } in case pick n of { 0# -> finish 1#; 1# -> finish 2#; _ -> finish 3# } } } } } } } } } } } } } } } } } } } } } } } } } } } } } } } } } }
