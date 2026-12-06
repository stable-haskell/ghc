-- SPDX-License-Identifier: Apache-2.0
-- | The @JVM@ bytecode leg of the unified backend graph.
--
-- Total constants describing the @JVM@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- The @.class@\/@.jar@ emitter it describes is linked-in Haskell
-- ('MstgToJvmClass'); no external Java compiler subprocess is ever
-- spawned (@INV-COMP-006@).
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
module GHC.Driver.Backend.JVM
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  ) where

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "jvm"

-- | Canonical emission target label for the @JVM@ leg.
backendTriple :: String
backendTriple = "jvm-unknown-java25"

-- | 'True': the managed leg has no C or assembly product.
backendManaged :: Bool
backendManaged = True

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "JVM bytecode generator (ClassFile v69)"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False
