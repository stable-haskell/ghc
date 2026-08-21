-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/libraries/ghc-bignum/Dummy.hs lines 1-6
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
{-# LANGUAGE NoImplicitPrelude #-}
module Dummy where

import GHC.Internal.Bignum.Integer ()
  -- See Note [Tracking dependencies on primitives] in GHC.Internal.Base
