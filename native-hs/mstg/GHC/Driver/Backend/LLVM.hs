-- SPDX-License-Identifier: Apache-2.0
-- | The @LLVM@ code generator leg of the unified backend graph.
--
-- Total constants describing the @LLVM@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
module GHC.Driver.Backend.LLVM
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  ) where

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "llvm"

-- | Canonical emission target label for the @LLVM@ leg.
backendTriple :: String
backendTriple = "llvm-bitcode"

-- | 'False': the @LLVM@ leg has a genuine assembly product.
backendManaged :: Bool
backendManaged = False

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "LLVM code generator"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False
