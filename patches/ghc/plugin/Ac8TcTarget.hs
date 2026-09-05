{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
-- SPDX-License-Identifier: Apache-2.0
-- Without the plugin, Ac8Fam is 0 so ac8TcMarker is 0.
-- With Ac8TcPlugin, Ac8Fam rewrites to 434343.
module Ac8TcTarget (ac8TcMarker) where

import Ac8TcDefs (Ac8Fam)
import Data.Proxy (Proxy(..))
import GHC.TypeNats (natVal)

ac8TcMarker :: Int
ac8TcMarker = fromIntegral (natVal (Proxy @Ac8Fam))
