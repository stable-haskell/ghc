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
--
-- Phase B3 adds fail-closed capability validation and the compile-half
-- plan descriptor over the same registry ('validateBackendSelection',
-- 'emissionCapabilityOf', 'backendCapabilityName',
-- 'describeDriverSelection'); selection itself is unchanged.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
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
  , explicitBackendOf
  , hasNoCodeFlag
  , validateBackendSelection
  , emissionCapabilityOf
  , backendCapabilityName
  , describeDriverSelection
  , backendTargetSpelling
  , checkBackendTargetAgreement
  , checkDuplicateBackendFlags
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
    -- Scanning stops at the @--@ end-of-options marker: tokens after
    -- it are operands, never backend flags.
    go :: [String] -> Maybe UnifiedBackend -> Either String UnifiedBackend
    go [] chosen = finish chosen
    go ("--" : _rest) chosen = finish chosen
    go (token : rest) chosen = case parseBackendFlag token of
      Nothing -> go rest chosen
      Just backend -> case chosen of
        Nothing -> go rest (Just backend)
        Just first
          | backend == first -> go rest chosen
          | otherwise ->
              Left ("conflicting backends: " ++ backendFlag first ++ " and " ++ backendFlag backend)
    finish :: Maybe UnifiedBackend -> Either String UnifiedBackend
    finish chosen = Right (case chosen of
      Nothing -> defaultBackend
      Just backend -> backend)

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

-- | First explicitly spelled backend flag in argv when every spelled
-- flag agrees; 'Nothing' when argv carries no backend flag or when
-- two distinct spellings disagree (the conflict itself is reported by
-- 'selectBackend', which stays the single conflict oracle). Repeated
-- identical spellings stay idempotent. Total: no shape throws.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
explicitBackendOf :: [String] -> Maybe UnifiedBackend
explicitBackendOf args = go args Nothing
  where
    go :: [String] -> Maybe UnifiedBackend -> Maybe UnifiedBackend
    go [] chosen = chosen
    go ("--" : _rest) chosen = chosen
    go (token : rest) chosen = case parseBackendFlag token of
      Nothing -> go rest chosen
      Just backend -> case chosen of
        Nothing -> go rest (Just backend)
        Just first
          | backend == first -> go rest chosen
          | otherwise -> Nothing

-- | True when argv carries the exact @-fno-code@ spelling: the real
-- frontend then performs no code generation, so an explicitly
-- selected emission leg has no emission to serve. Any other @-f@
-- token (including backend spellings) answers 'False'. The scan is a
-- strict 'Data.List.foldl'' (qualified spelling, so GHC 9.8.4 and
-- 9.14 agree). Total: no shape throws.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
hasNoCodeFlag :: [String] -> Bool
hasNoCodeFlag = goFlag False
  where
    goFlag :: Bool -> [String] -> Bool
    goFlag found [] = found
    goFlag found ("--" : _rest) = found
    goFlag found (token : rest) =
      let found' = found || token == "-fno-code"
      in found' `seq` goFlag found' rest

-- | Fail-closed capability validation for a resolved backend against
-- the raw argv it was resolved from: @-fno-code@ (no code
-- generation) contradicts an explicitly selected emission leg, which
-- answers 'Left' naming the no-code flag and the selected leg; a
-- conflicting pair of backend spellings in argv, or an explicitly
-- selected leg that disagrees with the resolved backend, likewise
-- answers 'Left' naming both spellings (never a silent 'Right' for
-- a foreign leg); every other shape answers 'Right' with the
-- backend unchanged. The default leg beside @-fno-code@ stays an
-- ordinary no-code compilation (never a refusal). Total: no shape throws and
-- no refusal exits here.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
validateBackendSelection :: UnifiedBackend -> [String] -> Either String UnifiedBackend
validateBackendSelection backend args = case selectBackend args of
  Left conflict -> Left conflict
  Right _resolved -> case explicitBackendOf args of
    Nothing -> Right backend
    Just selected
      | selected /= backend ->
          Left ("conflicting backends: " ++ backendFlag selected ++ " and " ++ backendFlag backend)
      | hasNoCodeFlag args ->
          Left ("conflicting options: -fno-code requests no code generation, but " ++ backendFlag backend ++ " selects the " ++ backendName backend ++ " emission leg; drop either flag")
      | otherwise -> Right backend

-- | The emission capability one leg serves: the object contract the
-- leg produces in-process. Every leg additionally serves
-- 'CapInProcessLowering' (see 'backendCapabilities'); this projection
-- names the emission half the execution plan reports. Total: every
-- leg answers.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
emissionCapabilityOf :: UnifiedBackend -> BackendCapability
emissionCapabilityOf backend = case backend of
  BackendAsm -> CapNativeObject
  BackendClr -> CapClrAssembly
  BackendJvm -> CapJvmBytecode
  BackendLlvm -> CapNativeObject
  BackendWasmGc -> CapWasmModule

-- | Canonical lowercase capability name shared by plan rendering and
-- the capability refusal diagnostic: one spelling per capability, so
-- every surface names the same contract. Total: every capability
-- answers.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
backendCapabilityName :: BackendCapability -> String
backendCapabilityName capability = case capability of
  CapNativeObject -> "native-object"
  CapJvmBytecode -> "jvm-bytecode"
  CapClrAssembly -> "clr-assembly"
  CapWasmModule -> "wasm-module"
  CapInProcessLowering -> "in-process-lowering"

-- | One-line validated execution plan for the compile half of the
-- unified driver: the 'selectBackend' conflict naming both spellings,
-- the 'validateBackendSelection' capability refusal, or the compile
-- plan naming the selected flag, its object format, and its emission
-- capability. Daemon-shaped argv is owned by the unified entrypoints
-- through 'UnifiedCli'; this line only resolves the shared backend
-- registry, so every surface spells the same legs. Total: no shape
-- throws.
-- See Note [Unified driver end-to-end] in 'UnifiedCli'.
describeDriverSelection :: [String] -> String
-- Note [W199 Backend Target Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B1 binds each backend leg to its managed-target spelling
-- fail-closed: 'backendTargetSpelling' names the canonical MSTG
-- target each leg lowers, 'checkBackendTargetAgreement' refuses a
-- leg paired with a foreign target spelling (no silent fallback to
-- another profile), and 'checkDuplicateBackendFlags' refuses argv
-- carrying two distinct backend spellings where 'selectBackend' is
-- not the oracle. Strict scans use @Data.List.foldl'@ (qualified
-- spelling, so GHC 9.8.4 and 9.14 agree); every function is total.

-- | Canonical managed-target spelling each leg lowers.
-- See Note [W199 Backend Target Binding].
backendTargetSpelling :: UnifiedBackend -> String
backendTargetSpelling backend = case backend of
  BackendAsm -> "native-asm"
  BackendClr -> "clr10"
  BackendJvm -> "jvm25"
  BackendLlvm -> "llvm-phaseB"
  BackendWasmGc -> "wasmgc"

-- | Refuse a backend leg paired with a foreign target spelling
-- fail-closed: unknown and mismatched spellings never lower another
-- profile silently. Total: no shape throws.
-- See Note [W199 Backend Target Binding].
checkBackendTargetAgreement :: UnifiedBackend -> String -> Either String ()
checkBackendTargetAgreement backend target
  | target == backendTargetSpelling backend = Right ()
  | otherwise =
      Left
        ( "target: leg "
            ++ backendFlag backend
            ++ " disagrees with target "
            ++ target
            ++ " (want "
            ++ backendTargetSpelling backend
            ++ ", refusing rather than lowering a foreign profile)"
        )

-- | Refuse argv carrying two distinct backend spellings fail-closed,
-- naming both in first-seen order (mirrors 'selectBackend').
-- A repeated identical spelling stays idempotent. Total.
-- See Note [W199 Backend Target Binding].
checkDuplicateBackendFlags :: [String] -> Either String ()
checkDuplicateBackendFlags args = case spelled of
  [] -> Right ()
  [_single] -> Right ()
  (first : second : _) ->
    Left ("conflicting backends: " ++ first ++ " and " ++ second)
  where
    spelled = goSpelled [] args
    goSpelled :: [String] -> [String] -> [String]
    goSpelled acc [] = acc
    goSpelled acc ("--" : _rest) = acc
    goSpelled acc (token : rest) = case parseBackendFlag token of
      Nothing -> goSpelled acc rest
      Just backend
        | backendFlag backend `elem` acc -> goSpelled acc rest
        | otherwise ->
            let acc' = acc ++ [backendFlag backend]
            in acc' `seq` goSpelled acc' rest

describeDriverSelection args = case selectBackend args of
  Left conflict -> "plan: refuse: " ++ conflict
  Right backend -> case validateBackendSelection backend args of
    Left refusal -> "plan: refuse: " ++ refusal
    Right _resolved ->
      "plan: compile " ++ backendFlag backend
        ++ " (" ++ btObjectFormat (describeBackendTarget backend) ++ ")"
        ++ " [" ++ backendCapabilityName (emissionCapabilityOf backend) ++ "]"
