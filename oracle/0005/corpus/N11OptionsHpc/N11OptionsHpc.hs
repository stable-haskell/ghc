-- SPDX-License-Identifier: Apache-2.0
{-# OPTIONS_GHC -fhpc #-}
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | A flag the frontend refuses, set per module.
module N11OptionsHpc (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = n +# 1#
