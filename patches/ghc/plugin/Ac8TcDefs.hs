{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
-- SPDX-License-Identifier: Apache-2.0
-- Type family the typechecker plugin rewrites. Instance is 0 so the
-- target compiles without the plugin; the plugin rewrites to 434343.
module Ac8TcDefs (Ac8Fam) where

import GHC.TypeNats (Nat)

type family Ac8Fam :: Nat
type instance Ac8Fam = 0
