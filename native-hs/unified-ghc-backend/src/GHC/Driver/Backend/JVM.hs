-- SPDX-License-Identifier: Apache-2.0
-- | The @JVM@ leg descriptor of the Hadrian-free unified backend
-- (Goal 0037 Phase B1, @INV-COMP-007@).
--
-- 'BackendKind' enumerates every codegen leg of the unified single
-- binary (@NCG@ | @LLVM@ | @JVM@ | @CLR@ | @WasmGC@); 'JvmBackendConfig'
-- carries the validated @JVM@-leg configuration; 'emitJvmModuleArtifact'
-- renders the deterministic @.jar@ module manifest from validated
-- class artifacts; 'checkJvmVerifyArgv' is the strict-verification
-- gate every boot @.jar@ argv must pass.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by any leg
-- ('backendKindEmitsSubprocess', 'backendUsesHadrian').
--
-- See Note [Jvm Backend Hook].
module GHC.Driver.Backend.JVM
  ( BackendKind (..)
  , parseBackendKind
  , parseBackendTarget
  , dispatchBackends
  , renderBackendDispatch
  , backendKindName
  , backendKindTriple
  , backendKindIsManaged
  , backendKindEmitsSubprocess
  , backendUsesHadrian
  , JvmBackendConfig (..)
  , defaultJvmBackendConfig
  , supportedJvmReleases
  , validateJvmBackendConfig
  , JvmClassArtifact (..)
  , validateJvmClassArtifact
  , renderJvmManifest
  , emitJvmModuleArtifact
  , strictJvmVerifyFlags
  , forbiddenJvmVerifyFlags
  , checkJvmVerifyArgv
  ) where

import Data.Char (isAlpha, isAlphaNum)
import Data.List (isSuffixOf, nub, sort, sortOn)

-- | Every codegen leg of the unified single binary.
-- See Note [Jvm Backend Hook].
data BackendKind
  = NCG
  | LLVM
  | JVM
  | CLR
  | WasmGC
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical @--backend@ name of a leg. Total over 'BackendKind'.
-- See Note [Jvm Backend Hook].
backendKindName :: BackendKind -> String
backendKindName NCG = "ncg"
backendKindName LLVM = "llvm"
backendKindName JVM = "jvm"
backendKindName CLR = "clr"
backendKindName WasmGC = "wasmgc"

-- | Canonical emission target label of a leg: the target profile each
-- compatibility claim names (@INV-COMP-003@).
-- See Note [Jvm Backend Hook].
backendKindTriple :: BackendKind -> String
backendKindTriple NCG = "aarch64-apple-darwin"
backendKindTriple LLVM = "llvm-bitcode"
backendKindTriple JVM = "jvm-unknown-java25"
backendKindTriple CLR = "clr-unknown-clr10"
backendKindTriple WasmGC = "wasm32-unknown-wasmgc"

-- | 'True' for legs with no C or assembly product: they assemble
-- their image in linked-in Haskell.
-- See Note [Jvm Backend Hook].
backendKindIsManaged :: BackendKind -> Bool
backendKindIsManaged NCG = False
backendKindIsManaged LLVM = False
backendKindIsManaged JVM = True
backendKindIsManaged CLR = True
backendKindIsManaged WasmGC = True

-- | 'False' for every leg: emission lowers in-process, never in a
-- toolchain subprocess (@INV-COMP-006@).
-- See Note [Jvm Backend Hook].
backendKindEmitsSubprocess :: BackendKind -> Bool
backendKindEmitsSubprocess NCG = False
backendKindEmitsSubprocess LLVM = False
backendKindEmitsSubprocess JVM = False
backendKindEmitsSubprocess CLR = False
backendKindEmitsSubprocess WasmGC = False

-- | 'False' for every leg: Phase B1 wires backends in-process with
-- no build-description evaluation at dispatch time.
-- See Note [Jvm Backend Hook].
backendUsesHadrian :: BackendKind -> Bool
backendUsesHadrian NCG = False
backendUsesHadrian LLVM = False
backendUsesHadrian JVM = False
backendUsesHadrian CLR = False
backendUsesHadrian WasmGC = False

-- | Resolve a @--backend@ name to its leg. Anything else fails
-- closed; there is no silent default leg.
-- See Note [Jvm Backend Hook].
parseBackendKind :: String -> Either String BackendKind
parseBackendKind name = case name of
  "ncg" -> Right NCG
  "llvm" -> Right LLVM
  "jvm" -> Right JVM
  "clr" -> Right CLR
  "wasmgc" -> Right WasmGC
  other ->
    Left
      ( "unknown backend: " ++ show other
          ++ " (want ncg|llvm|jvm|clr|wasmgc)"
      )

-- | Resolve an in-tree @--target@ spelling to its leg. The short
-- @"ncg"@ and @"wasmgc"@ aliases resolve through both spellings;
-- anything else fails closed.
-- See Note [Jvm Backend Hook].
parseBackendTarget :: String -> Either String BackendKind
parseBackendTarget spelling = case spelling of
  "ncg" -> Right NCG
  "llvm-phaseB" -> Right LLVM
  "jvm25" -> Right JVM
  "clr10" -> Right CLR
  "wasmgc" -> Right WasmGC
  other ->
    Left
      ( "unknown target spelling: " ++ show other
          ++ " (want ncg|llvm-phaseB|jvm25|clr10|wasmgc)"
      )

-- | Resolve one dispatch item: a @--backend@ name first, then an
-- in-tree @--target@ spelling. Empty and unknown items fail closed.
-- See Note [Jvm Backend Hook].
resolveBackendItem :: String -> Either String BackendKind
resolveBackendItem "" =
  Left
    "dispatch: empty backend spelling (want ncg|llvm|jvm|clr|wasmgc or a --target spelling)"
resolveBackendItem item = case parseBackendKind item of
  Right leg -> Right leg
  Left _ -> parseBackendTarget item

-- | Refuse the same leg entered twice: aliases of one leg
-- (@"jvm"@ with @"jvm25"@) count as duplicates, so one leg's object
-- is never emitted twice under one dispatch.
-- See Note [Jvm Backend Hook].
checkNoDuplicates :: [BackendKind] -> Either String ()
checkNoDuplicates legs = goDup (sort legs)
  where
    goDup [] = Right ()
    goDup [_] = Right ()
    goDup (first : rest@(second : _))
      | first == second =
          Left ("dispatch: duplicate backend: " ++ backendKindName first)
      | otherwise = goDup rest

-- | Strictly validate a multi-backend dispatch request: every item is
-- a @--backend@ name or a @--target@ spelling, and the result is
-- canonical registry order ('sort' over 'BackendKind') so parallel
-- lane completion order can never change dispatch bytes.
-- See Note [Jvm Backend Hook].
dispatchBackends :: [String] -> Either String [BackendKind]
dispatchBackends [] =
  Left
    "dispatch: missing backends (want one of ncg|llvm|jvm|clr|wasmgc or a --target spelling)"
dispatchBackends items = do
  legs <- mapM resolveBackendItem items
  checkNoDuplicates legs
  Right (sort (nub legs))

-- | Emission artifact label of a leg. The native leg lowers through
-- upstream NCG directly and has no in-tree artifact, so it renders
-- @native@ rather than being misrouted to a managed extension.
-- See Note [Jvm Backend Hook].
backendArtifactLabel :: BackendKind -> String
backendArtifactLabel JVM = "jar"
backendArtifactLabel CLR = "dll"
backendArtifactLabel WasmGC = "wasm"
backendArtifactLabel LLVM = "bc"
backendArtifactLabel NCG = "native"

-- | Deterministic one-row-per-leg dispatch rendering (@\<name\>
-- \<triple\> \<artifact\>@ lines in canonical registry order), so the
-- rendered bytes are identical regardless of the lane completion
-- order that produced the request.
-- See Note [Jvm Backend Hook].
renderBackendDispatch :: [BackendKind] -> String
renderBackendDispatch legs =
  unlines
    [ backendKindName leg
        ++ "  "
        ++ backendKindTriple leg
        ++ "  "
        ++ backendArtifactLabel leg
    | leg <- sort (nub legs)
    ]

-- | Validated configuration of the @JVM@ emission leg.
-- See Note [Jvm Backend Hook].
data JvmBackendConfig = JvmBackendConfig
  { jvmConfigBackend :: BackendKind
  , jvmConfigModuleName :: String
  , jvmConfigTargetRelease :: String
  , jvmConfigStrictVerify :: Bool
  }
  deriving (Eq, Show)

-- | Default @JVM@-leg configuration: the @JVM@ backend, the @Main@
-- module, the pinned @25@ release, strict verification on.
-- See Note [Jvm Backend Hook].
defaultJvmBackendConfig :: JvmBackendConfig
defaultJvmBackendConfig =
  JvmBackendConfig
    { jvmConfigBackend = JVM
    , jvmConfigModuleName = "Main"
    , jvmConfigTargetRelease = "25"
    , jvmConfigStrictVerify = True
    }

-- | Target releases the @JVM@ leg may emit: exactly the pinned
-- release profile (@INV-COMP-003@).
-- See Note [Jvm Backend Hook].
supportedJvmReleases :: [String]
supportedJvmReleases = ["25"]

-- | 'True' for a Java identifier start character.
-- See Note [Jvm Backend Hook].
isJavaStart :: Char -> Bool
isJavaStart c = isAlpha c || c == '_' || c == '$'

-- | 'True' for a Java identifier continuation character.
-- See Note [Jvm Backend Hook].
isJavaPart :: Char -> Bool
isJavaPart c = isAlphaNum c || c == '_' || c == '$'

-- | Split a dotted module name into its parts. Total on any string.
-- See Note [Jvm Backend Hook].
splitModuleParts :: String -> [String]
splitModuleParts text = case break (== '.') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitModuleParts rest

-- | 'True' for a single Java identifier (empty text is never one).
-- See Note [Jvm Backend Hook].
isJavaIdentifier :: String -> Bool
isJavaIdentifier [] = False
isJavaIdentifier (first : rest) = isJavaStart first && all isJavaPart rest

-- | 'True' for a dotted module name whose every part is a Java
-- identifier. Empty text, empty parts, and leading digits all fail.
-- See Note [Jvm Backend Hook].
validJavaModuleName :: String -> Bool
validJavaModuleName name = all isJavaIdentifier (splitModuleParts name)

-- | Validate a @JVM@-leg configuration: the backend must be the @JVM@
-- leg (a foreign leg is refused rather than emitting one leg's
-- object under another leg's ABI), the module name must be dotted
-- Java identifiers, and the release must be pinned.
-- See Note [Jvm Backend Hook].
validateJvmBackendConfig :: JvmBackendConfig -> Either String JvmBackendConfig
validateJvmBackendConfig cfg
  | jvmConfigBackend cfg /= JVM =
      Left
        ( "config: backend " ++ backendKindName (jvmConfigBackend cfg)
            ++ " cannot drive JVM emission (refusing rather than emitting one leg's object under another leg's ABI)"
        )
  | not (validJavaModuleName (jvmConfigModuleName cfg)) =
      Left
        ("config: invalid module name: " ++ show (jvmConfigModuleName cfg))
  | jvmConfigTargetRelease cfg `notElem` supportedJvmReleases =
      Left
        ( "config: unsupported target release: "
            ++ show (jvmConfigTargetRelease cfg)
            ++ " (want "
            ++ show supportedJvmReleases
            ++ ")"
        )
  | otherwise = Right cfg

-- | One validated classfile entering the @.jar@ manifest: its
-- archive-relative @.class@ path and its SHA-256 content digest.
-- See Note [Jvm Backend Hook].
data JvmClassArtifact = JvmClassArtifact
  { artifactPath :: String
  , artifactDigest :: String
  }
  deriving (Eq, Show)

-- | 'True' for a lowercase hexadecimal digit.
-- See Note [Jvm Backend Hook].
isHexLower :: Char -> Bool
isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | Split an archive path into its segments. Total on any string.
-- See Note [Jvm Backend Hook].
splitPathParts :: String -> [String]
splitPathParts text = case break (== '/') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitPathParts rest

-- | Validate one class artifact: the path must be a relative
-- @.class@ path with no parent reference or backslash, and the
-- digest must be exactly 64 lowercase hexadecimal characters.
-- See Note [Jvm Backend Hook].
validateJvmClassArtifact :: JvmClassArtifact -> Either String JvmClassArtifact
validateJvmClassArtifact art
  | null path = Left "artifact: empty class path"
  | startsSlash =
      Left ("artifact: absolute class path refused: " ++ show path)
  | '\\' `elem` path =
      Left ("artifact: backslash in class path refused: " ++ show path)
  | ".." `elem` splitPathParts path =
      Left ("artifact: parent reference in class path refused: " ++ show path)
  | not (".class" `isSuffixOf` path) =
      Left ("artifact: class path must end in .class: " ++ show path)
  | length digest /= 64 || not (all isHexLower digest) =
      Left ("artifact: digest must be 64 lowercase hex chars: " ++ show digest)
  | otherwise = Right art
  where
    path = artifactPath art
    digest = artifactDigest art
    startsSlash = case path of
      ('/' : _) -> True
      _ -> False

-- | Render one manifest row: @\<path\>  \<digest\>@.
-- See Note [Jvm Backend Hook].
renderArtifactRow :: JvmClassArtifact -> String
renderArtifactRow art = artifactPath art ++ "  " ++ artifactDigest art

-- | Find the first duplicated entry of a sorted path list, if any.
-- See Note [Jvm Backend Hook].
findDuplicatePath :: [String] -> Maybe String
findDuplicatePath [] = Nothing
findDuplicatePath [_] = Nothing
findDuplicatePath (first : rest@(second : _))
  | first == second = Just first
  | otherwise = findDuplicatePath rest

-- | Render the deterministic classfile manifest: every artifact is
-- validated, entries sort by path, and a duplicated path fails
-- closed, so the manifest bytes depend only on the artifact set and
-- never on lane completion order.
-- See Note [Jvm Backend Hook].
renderJvmManifest :: [JvmClassArtifact] -> Either String String
renderJvmManifest [] =
  Left "manifest: no class artifacts (refusing to emit an empty manifest)"
renderJvmManifest arts = do
  valid <- mapM validateJvmClassArtifact arts
  let ordered = sortOn artifactPath valid
      paths = map artifactPath ordered
  case findDuplicatePath paths of
    Just dup -> Left ("manifest: duplicate class path: " ++ show dup)
    Nothing -> Right (unlines (map renderArtifactRow ordered))

-- | Render the strict-verification flag value of a manifest header.
-- See Note [Jvm Backend Hook].
renderStrictVerify :: Bool -> String
renderStrictVerify True = "true"
renderStrictVerify False = "false"

-- | Emit the deterministic @.jar@ module manifest for a validated
-- configuration: fixed header field order plus the sorted classfile
-- manifest. A non-@JVM@ backend, an invalid configuration, and an
-- empty or invalid class set all fail closed before any byte is
-- described.
-- See Note [Jvm Backend Hook].
emitJvmModuleArtifact :: JvmBackendConfig -> [JvmClassArtifact] -> Either String String
emitJvmModuleArtifact cfg arts = do
  valid <- validateJvmBackendConfig cfg
  body <- renderJvmManifest arts
  Right
    ( unlines
        [ "jvm-module-manifest-version: 1"
        , "module: " ++ jvmConfigModuleName valid
        , "backend: " ++ backendKindName (jvmConfigBackend valid)
        , "target-release: " ++ jvmConfigTargetRelease valid
        , "strict-verify: " ++ renderStrictVerify (jvmConfigStrictVerify valid)
        , "class-count: " ++ show (length arts)
        , "classes:"
        ]
        ++ body
    )

-- | Verifier flags every boot-@.jar@ acceptance must carry on the
-- @java@ argv: every loaded class is strictly verified.
-- See Note [Jvm Backend Hook].
strictJvmVerifyFlags :: [String]
strictJvmVerifyFlags = ["-Xverify:all"]

-- | Verifier flags that fail a boot-@.jar@ acceptance wherever they
-- appear on the @java@ argv: verification must never be disabled.
-- See Note [Jvm Backend Hook].
forbiddenJvmVerifyFlags :: [String]
forbiddenJvmVerifyFlags = ["-Xverify:none"]

-- | Gate one @java@ argv for boot-@.jar@ acceptance: every strict
-- flag must be present and no forbidden flag may appear. Fails
-- closed with the offending policy named.
-- See Note [Jvm Backend Hook].
checkJvmVerifyArgv :: [String] -> Either String ()
checkJvmVerifyArgv argv
  | any (`elem` forbiddenJvmVerifyFlags) argv =
      Left "boot-verify: -Xverify:none is forbidden (strict verification cannot be disabled)"
  | all (`elem` argv) strictJvmVerifyFlags = Right ()
  | otherwise =
      Left "boot-verify: argv lacks -Xverify:all (every loaded class must be strictly verified)"

-- Note [Jvm Backend Hook]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- One module owns the four facts the single binary needs beyond
-- backend selection: the closed leg enumeration ('BackendKind' with
-- its names, target spellings, and managed\/subprocess character),
-- the validated @JVM@-leg configuration ('JvmBackendConfig'), the
-- deterministic @.jar@ module manifest ('emitJvmModuleArtifact'), and
-- the strict @-Xverify@ acceptance gate ('checkJvmVerifyArgv').
-- Every entry point is total and fail-closed: unknown names,
-- cross-leg pairings, invalid configurations, empty or duplicated
-- class sets, and lax verifier argv are 'Left', never a silent
-- default or a misrouted emission. Sorting ('sort', 'sortOn') makes
-- dispatch and manifest bytes independent of lane completion order.
-- See Note [Jvm Backend Hook].
