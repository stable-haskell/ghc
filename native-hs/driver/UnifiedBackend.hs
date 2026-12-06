-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Backend selection stubs for the unified @ghc@ driver.
--
-- The five @-f@ spellings below select the linked-in codegen leg of the
-- single-binary compiler in-process; selection is pure and total and
-- performs no process spawn and reads no files. Leg lowering itself
-- arrives with the backend pipeline (Phase B); this module owns only the
-- spelling, the default, and the fail-closed conflict refusal.
-- See Note [Unified backend stubs].
module UnifiedBackend
  ( UnifiedBackend (..)
  , allBackends
  , backendName
  , backendFlag
  , defaultBackend
  , parseBackendFlag
  , selectBackend
  , BackendTarget (..)
  , describeBackendTarget
  , backendTargetOf
  , BackendCapability (..)
  , backendCapabilities
  , supportsCapability
  ) where

-- Note [Unified backend stubs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One registry owns the five Phase-A2 backend spellings (@-fjvm@,
-- @-fllvm@, @-fasm@ for the native assembler leg, @-fclr@, @-fwasmgc@)
-- so the upstream-built unified @ghc@ (INV-COMP-007) resolves every
-- compilation to exactly one linked-in leg. 'parseBackendFlag' matches
-- only these five exact spellings; every other @-f@ flag (notably
-- @-fno-code@ and friends) is an ordinary compiler flag and answers
-- 'Nothing', never a silent backend. 'selectBackend' scans the whole
-- argv once: no flag selects 'defaultBackend' (the JVM leg, the
-- project's primary target), one distinct flag selects its leg, and a
-- repeated identical flag stays idempotent, while two distinct backend
-- flags refuse fail-closed with a 'Left' naming both spellings. The
-- scan keeps the first-seen spelling first in the diagnostic so the
-- refusal is deterministic. No leg spawns a subprocess: lowering stays
-- in-process Haskell (INV-COMP-006), structurally, since this module
-- imports nothing that can spawn.

-- | The five codegen legs selectable through the unified driver, in
-- stable alphabetical order.
-- See Note [Unified backend stubs].
data UnifiedBackend
  = BackendAsm
  | BackendClr
  | BackendJvm
  | BackendLlvm
  | BackendWasmGc
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every leg, in stable emission order.
allBackends :: [UnifiedBackend]
allBackends = [minBound .. maxBound]

-- | Canonical lowercase backend name (the @--backend=@ spelling of the
-- future in-tree driver shares these names).
-- See Note [Unified backend stubs].
backendName :: UnifiedBackend -> String
backendName backend = case backend of
  BackendAsm -> "asm"
  BackendClr -> "clr"
  BackendJvm -> "jvm"
  BackendLlvm -> "llvm"
  BackendWasmGc -> "wasmgc"

-- | The exact argv flag selecting the leg.
-- See Note [Unified backend stubs].
backendFlag :: UnifiedBackend -> String
backendFlag backend = "-f" ++ backendName backend

-- | The leg selected when argv carries no backend flag: the JVM leg,
-- the project's primary emission target.
-- See Note [Unified backend stubs].
defaultBackend :: UnifiedBackend
defaultBackend = BackendJvm

-- | Match one exact backend flag spelling; 'Nothing' for every other
-- token, including other @-f@ flags, which stay ordinary compiler
-- flags. Total: no shape throws.
-- See Note [Unified backend stubs].
parseBackendFlag :: String -> Maybe UnifiedBackend
parseBackendFlag flag = case flag of
  "-fjvm" -> Just BackendJvm
  "-fllvm" -> Just BackendLlvm
  "-fasm" -> Just BackendAsm
  "-fclr" -> Just BackendClr
  "-fwasmgc" -> Just BackendWasmGc
  _other -> Nothing

-- | Resolve the backend for whole argv in one left-to-right pass: the
-- default with no flag, the single distinct leg, or a fail-closed
-- 'Left' naming both spellings on conflict. A repeated identical flag
-- is idempotent, never a conflict.
-- See Note [Unified backend stubs].
selectBackend :: [String] -> Either String UnifiedBackend
selectBackend args = go args Nothing
  where
    go :: [String] -> Maybe UnifiedBackend -> Either String UnifiedBackend
    go [] chosen = Right (case chosen of
      Nothing -> defaultBackend
      Just backend -> backend)
    go (token : rest) chosen = case parseBackendFlag token of
      Nothing -> go rest chosen
      Just backend -> case chosen of
        Nothing -> go rest (Just backend)
        Just first
          | backend == first -> go rest chosen
          | otherwise ->
              Left ("conflicting backends: " ++ backendFlag first ++ " and " ++ backendFlag backend)

-- | Backend target descriptor: the emission contract one leg of the
-- single binary serves. Driver entrypoints ('UnifiedCli',
-- @driver/Main.hs@, @native-cli/JarMain.hs@) inspect the selected
-- leg through 'describeBackendTarget' instead of matching flag
-- spellings ad hoc, so every surface names the same flag, object
-- format, and capability set.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
data BackendTarget = BackendTarget
  { btBackend :: !UnifiedBackend
  , btName :: !String
  , btFlag :: !String
  , btObjectFormat :: !String
  , btDescription :: !String
  } deriving (Eq, Ord, Show)

-- | Describe one leg: name, flag, object format, and what the leg
-- emits. Total: every leg answers.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
describeBackendTarget :: UnifiedBackend -> BackendTarget
describeBackendTarget backend = case backend of
  BackendAsm ->
    BackendTarget backend "asm" "-fasm" "native object via NCG (.o)"
      "Assembler leg: native objects through the NCG code generator."
  BackendClr ->
    BackendTarget backend "clr" "-fclr" "CLR assembly (.dll)"
      "CLR leg: managed assemblies for the .NET runtime."
  BackendJvm ->
    BackendTarget backend "jvm" "-fjvm" "JVM bytecode in .jar"
      "JVM leg: the project's primary emission target."
  BackendLlvm ->
    BackendTarget backend "llvm" "-fllvm" "native object via LLVM (.o)"
      "LLVM leg: native objects through the LLVM code generator."
  BackendWasmGc ->
    BackendTarget backend "wasmgc" "-fwasmgc" "WasmGC module (.wasm)"
      "WasmGC leg: WebAssembly modules with garbage collection."

-- | Resolve one exact backend flag spelling to its target
-- descriptor; 'Nothing' for every other token, including other @-f@
-- flags, which stay ordinary compiler flags. Total: no shape throws.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
backendTargetOf :: String -> Maybe BackendTarget
backendTargetOf flag = describeBackendTarget <$> parseBackendFlag flag

-- | Structural capabilities one backend leg serves. Every leg lowers
-- in-process ('CapInProcessLowering': no process spawn, no Python
-- interpreter per INV-COMP-006); the emission capability names the
-- object contract the leg produces.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
data BackendCapability
  = CapNativeObject
  | CapJvmBytecode
  | CapClrAssembly
  | CapWasmModule
  | CapInProcessLowering
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Capabilities of one leg. Total: every leg answers.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
backendCapabilities :: UnifiedBackend -> [BackendCapability]
backendCapabilities backend = case backend of
  BackendAsm -> [CapNativeObject, CapInProcessLowering]
  BackendClr -> [CapClrAssembly, CapInProcessLowering]
  BackendJvm -> [CapJvmBytecode, CapInProcessLowering]
  BackendLlvm -> [CapNativeObject, CapInProcessLowering]
  BackendWasmGc -> [CapWasmModule, CapInProcessLowering]

-- | Whether one leg serves one capability. Total: no shape throws.
-- See Note [Unified backend handoff] in 'UnifiedCli'.
supportsCapability :: UnifiedBackend -> BackendCapability -> Bool
supportsCapability backend capability = capability `elem` backendCapabilities backend
