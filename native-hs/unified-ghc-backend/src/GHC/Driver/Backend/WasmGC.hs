-- SPDX-License-Identifier: Apache-2.0
-- | The @WasmGC@ leg descriptor of the Hadrian-free unified backend
-- (Goal 0037 Phase B2a, @INV-COMP-007@).
--
-- 'WasmGCBackendConfig' carries the validated @WasmGC@-leg
-- configuration (WasmGC\/WASI); 'emitWasmGCModuleArtifact' renders
-- the deterministic @.wasm@ module manifest from validated Wasm
-- module artifacts; 'checkWasmGCValidateArgv' is the
-- strict-validation gate every boot @.wasm@ argv must pass.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this leg. The closed
-- leg enumeration ('BackendKind') stays owned by
-- 'GHC.Driver.Backend.JVM'; this module only refuses a foreign leg
-- rather than emitting one leg's object under another leg's ABI.
--
-- See Note [WasmGC Backend Hook].
module GHC.Driver.Backend.WasmGC
  ( WasmGCBackendConfig (..)
  , defaultWasmGCBackendConfig
  , supportedWasmGCABIs
  , validateWasmGCBackendConfig
  , WasmGCModuleArtifact (..)
  , validateWasmGCModuleArtifact
  , renderWasmGCManifest
  , emitWasmGCModuleArtifact
  , strictWasmGCValidateFlags
  , forbiddenWasmGCValidateFlags
  , checkWasmGCValidateArgv
  ) where

import Data.Char (isAlpha, isAlphaNum)
import Data.List (isSuffixOf, sortOn)
import GHC.Driver.Backend.JVM (BackendKind (..), backendKindName)

-- | Validated configuration of the @WasmGC@ emission leg.
-- See Note [WasmGC Backend Hook].
data WasmGCBackendConfig = WasmGCBackendConfig
  { wasmgcConfigBackend :: BackendKind
  , wasmgcConfigModuleName :: String
  , wasmgcConfigTargetABI :: String
  , wasmgcConfigStrictValidate :: Bool
  }
  deriving (Eq, Show)

-- | Default @WasmGC@-leg configuration: the @WasmGC@ backend, the
-- @main@ component, the pinned @wasi0.2@ ABI, strict validation on.
-- See Note [WasmGC Backend Hook].
defaultWasmGCBackendConfig :: WasmGCBackendConfig
defaultWasmGCBackendConfig =
  WasmGCBackendConfig
    { wasmgcConfigBackend = WasmGC
    , wasmgcConfigModuleName = "main"
    , wasmgcConfigTargetABI = "wasi0.2"
    , wasmgcConfigStrictValidate = True
    }

-- | Target ABIs the @WasmGC@ leg may emit: exactly the pinned WASI
-- profile (@INV-COMP-003@).
-- See Note [WasmGC Backend Hook].
supportedWasmGCABIs :: [String]
supportedWasmGCABIs = ["wasi0.2"]

-- | 'True' for a Wasm component-name start character.
-- See Note [WasmGC Backend Hook].
isWasmStart :: Char -> Bool
isWasmStart c = isAlpha c || c == '_' || c == '$'

-- | 'True' for a Wasm component-name continuation character.
-- See Note [WasmGC Backend Hook].
isWasmPart :: Char -> Bool
isWasmPart c = isAlphaNum c || c == '_' || c == '$'

-- | Split a dotted component name into its parts. Total on any
-- string.
-- See Note [WasmGC Backend Hook].
splitComponentParts :: String -> [String]
splitComponentParts text = case break (== '.') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitComponentParts rest

-- | 'True' for a single component-name identifier (empty text is
-- never one).
-- See Note [WasmGC Backend Hook].
isWasmIdentifier :: String -> Bool
isWasmIdentifier [] = False
isWasmIdentifier (first : rest) = isWasmStart first && all isWasmPart rest

-- | 'True' for a dotted component name whose every part is a Wasm
-- identifier. Empty text, empty parts, and leading digits all fail.
-- See Note [WasmGC Backend Hook].
validWasmComponentName :: String -> Bool
validWasmComponentName name = all isWasmIdentifier (splitComponentParts name)

-- | Validate a @WasmGC@-leg configuration: the backend must be the
-- @WasmGC@ leg (a foreign leg is refused rather than emitting one
-- leg's object under another leg's ABI), the component name must be
-- dotted Wasm identifiers, and the ABI must be pinned.
-- See Note [WasmGC Backend Hook].
validateWasmGCBackendConfig :: WasmGCBackendConfig -> Either String WasmGCBackendConfig
validateWasmGCBackendConfig cfg
  | wasmgcConfigBackend cfg /= WasmGC =
      Left
        ( "config: backend " ++ backendKindName (wasmgcConfigBackend cfg)
            ++ " cannot drive WasmGC emission (refusing rather than emitting one leg's object under another leg's ABI)"
        )
  | not (validWasmComponentName (wasmgcConfigModuleName cfg)) =
      Left
        ("config: invalid component name: " ++ show (wasmgcConfigModuleName cfg))
  | wasmgcConfigTargetABI cfg `notElem` supportedWasmGCABIs =
      Left
        ( "config: unsupported target ABI: "
            ++ show (wasmgcConfigTargetABI cfg)
            ++ " (want "
            ++ show supportedWasmGCABIs
            ++ ")"
        )
  | otherwise = Right cfg

-- | One validated Wasm module entering the @.wasm@ manifest: its
-- bundle-relative @.wasm@ path and its SHA-256 content digest.
-- See Note [WasmGC Backend Hook].
data WasmGCModuleArtifact = WasmGCModuleArtifact
  { wasmgcArtifactPath :: String
  , wasmgcArtifactDigest :: String
  }
  deriving (Eq, Show)

-- | 'True' for a lowercase hexadecimal digit.
-- See Note [WasmGC Backend Hook].
isHexLower :: Char -> Bool
isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | Split a bundle path into its segments. Total on any string.
-- See Note [WasmGC Backend Hook].
splitPathParts :: String -> [String]
splitPathParts text = case break (== '/') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitPathParts rest

-- | Validate one Wasm module artifact: the path must be a relative
-- @.wasm@ path with no parent reference or backslash, and the
-- digest must be exactly 64 lowercase hexadecimal characters.
-- See Note [WasmGC Backend Hook].
validateWasmGCModuleArtifact :: WasmGCModuleArtifact -> Either String WasmGCModuleArtifact
validateWasmGCModuleArtifact art
  | null path = Left "artifact: empty module path"
  | startsSlash =
      Left ("artifact: absolute module path refused: " ++ show path)
  | '\\' `elem` path =
      Left ("artifact: backslash in module path refused: " ++ show path)
  | ".." `elem` splitPathParts path =
      Left ("artifact: parent reference in module path refused: " ++ show path)
  | not (".wasm" `isSuffixOf` path) =
      Left ("artifact: module path must end in .wasm: " ++ show path)
  | length digest /= 64 || not (all isHexLower digest) =
      Left ("artifact: digest must be 64 lowercase hex chars: " ++ show digest)
  | otherwise = Right art
  where
    path = wasmgcArtifactPath art
    digest = wasmgcArtifactDigest art
    startsSlash = case path of
      ('/' : _) -> True
      _ -> False

-- | Render one manifest row: @\<path\>  \<digest\>@.
-- See Note [WasmGC Backend Hook].
renderArtifactRow :: WasmGCModuleArtifact -> String
renderArtifactRow art = wasmgcArtifactPath art ++ "  " ++ wasmgcArtifactDigest art

-- | Find the first duplicated entry of a sorted path list, if any.
-- See Note [WasmGC Backend Hook].
findDuplicatePath :: [String] -> Maybe String
findDuplicatePath [] = Nothing
findDuplicatePath [_] = Nothing
findDuplicatePath (first : rest@(second : _))
  | first == second = Just first
  | otherwise = findDuplicatePath rest

-- | Render the deterministic Wasm module manifest: every artifact is
-- validated, entries sort by path, and a duplicated path fails
-- closed, so the manifest bytes depend only on the artifact set and
-- never on lane completion order.
-- See Note [WasmGC Backend Hook].
renderWasmGCManifest :: [WasmGCModuleArtifact] -> Either String String
renderWasmGCManifest [] =
  Left "manifest: no module artifacts (refusing to emit an empty manifest)"
renderWasmGCManifest arts = do
  valid <- mapM validateWasmGCModuleArtifact arts
  let ordered = sortOn wasmgcArtifactPath valid
      paths = map wasmgcArtifactPath ordered
  case findDuplicatePath paths of
    Just dup -> Left ("manifest: duplicate module path: " ++ show dup)
    Nothing -> Right (unlines (map renderArtifactRow ordered))

-- | Render the strict-validation flag value of a manifest header.
-- See Note [WasmGC Backend Hook].
renderStrictValidate :: Bool -> String
renderStrictValidate True = "true"
renderStrictValidate False = "false"

-- | Emit the deterministic @.wasm@ module manifest for a validated
-- configuration: fixed header field order plus the sorted module
-- manifest. A non-@WasmGC@ backend, an invalid configuration, and an
-- empty or invalid module set all fail closed before any byte is
-- described.
-- See Note [WasmGC Backend Hook].
emitWasmGCModuleArtifact :: WasmGCBackendConfig -> [WasmGCModuleArtifact] -> Either String String
emitWasmGCModuleArtifact cfg arts = do
  valid <- validateWasmGCBackendConfig cfg
  body <- renderWasmGCManifest arts
  Right
    ( unlines
        [ "wasmgc-module-manifest-version: 1"
        , "component: " ++ wasmgcConfigModuleName valid
        , "backend: " ++ backendKindName (wasmgcConfigBackend valid)
        , "target-abi: " ++ wasmgcConfigTargetABI valid
        , "strict-validate: " ++ renderStrictValidate (wasmgcConfigStrictValidate valid)
        , "module-count: " ++ show (length arts)
        , "modules:"
        ]
        ++ body
    )

-- | Validation flags every boot-@.wasm@ acceptance must carry on the
-- runtime argv: every loaded module is strictly validated.
-- See Note [WasmGC Backend Hook].
strictWasmGCValidateFlags :: [String]
strictWasmGCValidateFlags = ["--validate"]

-- | Validation flags that fail a boot-@.wasm@ acceptance wherever
-- they appear on the runtime argv: validation must never be
-- disabled.
-- See Note [WasmGC Backend Hook].
forbiddenWasmGCValidateFlags :: [String]
forbiddenWasmGCValidateFlags = ["--no-validate"]

-- | Gate one runtime argv for boot-@.wasm@ acceptance: every strict
-- flag must be present and no forbidden flag may appear. Fails
-- closed with the offending policy named.
-- See Note [WasmGC Backend Hook].
checkWasmGCValidateArgv :: [String] -> Either String ()
checkWasmGCValidateArgv argv
  | any (`elem` forbiddenWasmGCValidateFlags) argv =
      Left "wasmgc-validate: --no-validate is forbidden (strict validation cannot be disabled)"
  | all (`elem` argv) strictWasmGCValidateFlags = Right ()
  | otherwise =
      Left "wasmgc-validate: argv lacks --validate (every loaded module must be strictly validated)"

-- Note [WasmGC Backend Hook]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- One module owns the three facts the single binary needs for the
-- @WasmGC@ leg beyond backend selection (whose closed enumeration
-- 'BackendKind' stays owned by 'GHC.Driver.Backend.JVM'): the
-- validated @WasmGC@-leg configuration ('WasmGCBackendConfig'), the
-- deterministic @.wasm@ module manifest
-- ('emitWasmGCModuleArtifact'), and the strict @--validate@
-- acceptance gate ('checkWasmGCValidateArgv'). Every entry point is
-- total and fail-closed: cross-leg pairings, invalid configurations,
-- empty or duplicated module sets, and lax validation argv are
-- 'Left', never a silent default or a misrouted emission. Sorting
-- ('sortOn') makes manifest bytes independent of lane completion
-- order.
-- See Note [WasmGC Backend Hook].
