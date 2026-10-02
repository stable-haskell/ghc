{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Lane1 SCOPE-PTRREQ characterization candidate: bare levity-polymorphic
-- primop alias. Mirrors GHC.Internal.Prim.PtrEq bindings[2] shape
-- (Haskell-level alias of reallyUnsafePtrEquality#): an outer eta pair
-- plus a saturated inner alias whose etas GHC gives the SAME uniques,
-- so the exporter's flat unique-keyed stLocal overwrites the outer
-- scope entries (Export.hs :121/:319) and outer uses resolve to the
-- inner identities (V4.1 out-of-scope at eta#2/eta#3).
module ReproAlias (eqAlias, useAlias) where

import GHC.Exts (Int#, reallyUnsafePtrEquality#)

eqAlias :: a -> a -> Int#
eqAlias = reallyUnsafePtrEquality#

useAlias :: a -> a -> Int#
useAlias x y = eqAlias x y
