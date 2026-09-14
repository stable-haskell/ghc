-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | Built cleanly, then every manifest claims another RTS ABI.
module N09OtherAbi (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = xorI# n 12345#
