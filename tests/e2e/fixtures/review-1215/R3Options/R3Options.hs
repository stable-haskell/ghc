-- SPDX-License-Identifier: Apache-2.0
-- Review 1215 finding R3: an OPTIONS_GHC pragma changes the module's effective
-- flags. The document header must record those, not the command line's.
{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module R3Options (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = n +# 1#
