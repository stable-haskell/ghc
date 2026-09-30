-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | HELLO-NULLADDR fixture source: static-position nullAddr# (top-level
-- Ptr nullAddr#, the census nullPtr shape). The linker cannot
-- materialize a PURE address, so admission keeps refusing this with the
-- census diagnostic verbatim; the test pins that refusal. Regenerate
-- the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O0 -no-link NullPtrStatic.hs
-- then store the document compact (the Java reader rejects whitespace).
module NullPtrStatic (x) where

import GHC.Exts (nullAddr#)
import GHC.Internal.Ptr (Ptr (..))

x :: Ptr a
x = Ptr nullAddr#
