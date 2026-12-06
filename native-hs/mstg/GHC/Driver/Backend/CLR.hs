-- SPDX-License-Identifier: Apache-2.0
-- | The @CLR@ bytecode leg of the unified backend graph.
--
-- Total constants describing the @CLR@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- The @.dll@ emitter it describes is linked-in Haskell
-- ('MstgToCilDll'); no external subprocess is ever spawned.
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
module GHC.Driver.Backend.CLR
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  ) where

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "clr"

-- | Canonical emission target label for the @CLR@ leg.
backendTriple :: String
backendTriple = "clr-unknown-net10"

-- | 'True': the managed leg has no C or assembly product.
backendManaged :: Bool
backendManaged = True

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "CLR bytecode generator (ECMA-335)"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False
