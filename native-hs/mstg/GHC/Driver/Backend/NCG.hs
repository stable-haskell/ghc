-- SPDX-License-Identifier: Apache-2.0
-- | The @NCG@ native code generator leg of the unified backend graph.
--
-- Total constants describing the native @NCG@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
module GHC.Driver.Backend.NCG
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  ) where

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "ncg"

-- | Canonical emission target label for the native leg.
backendTriple :: String
backendTriple = "aarch64-apple-darwin"

-- | 'False': the native leg has a genuine C\/assembly product.
backendManaged :: Bool
backendManaged = False

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "native code generator (NCG)"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False
