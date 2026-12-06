-- SPDX-License-Identifier: Apache-2.0
-- | The @WasmGC@ leg of the unified backend graph.
--
-- Total constants describing the @WasmGC@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- The @.wasm@ emitter it describes is linked-in Haskell
-- ('MstgToWasmGc'); no external subprocess is ever spawned.
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
module GHC.Driver.Backend.WasmGC
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  ) where

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "wasmgc"

-- | Canonical emission target label for the @WasmGC@ leg.
backendTriple :: String
backendTriple = "wasm32-wasi-wasmgc"

-- | 'True': the managed leg has no C or assembly product.
backendManaged :: Bool
backendManaged = True

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "WasmGC generator"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False
