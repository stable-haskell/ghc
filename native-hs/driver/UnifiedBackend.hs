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
