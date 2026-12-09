-- SPDX-License-Identifier: Apache-2.0
-- | The @CLR@ leg descriptor of the Hadrian-free unified backend
-- (Goal 0037 Phase B2a, @INV-COMP-007@).
--
-- 'ClrBackendConfig' carries the validated @CLR@-leg configuration
-- (CoreCLR 10); 'emitClrModuleArtifact' renders the deterministic
-- @.dll@ module manifest from validated IL artifacts;
-- 'checkClrVerifyArgv' is the strict-verification gate every boot
-- @.dll@ argv must pass.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this leg. The closed
-- leg enumeration ('BackendKind') stays owned by
-- 'GHC.Driver.Backend.JVM'; this module only refuses a foreign leg
-- rather than emitting one leg's object under another leg's ABI.
--
-- See Note [Clr Backend Hook].
module GHC.Driver.Backend.CLR
  ( ClrBackendConfig (..)
  , defaultClrBackendConfig
  , supportedClrRuntimes
  , validateClrBackendConfig
  , ClrILArtifact (..)
  , validateClrILArtifact
  , renderClrManifest
  , emitClrModuleArtifact
  , strictClrVerifyFlags
  , forbiddenClrVerifyFlags
  , checkClrVerifyArgv
  ) where

import Data.Char (isAlpha, isAlphaNum)
import Data.List (isSuffixOf, sortOn)
import GHC.Driver.Backend.JVM (BackendKind (..), backendKindName)

-- | Validated configuration of the @CLR@ emission leg.
-- See Note [Clr Backend Hook].
data ClrBackendConfig = ClrBackendConfig
  { clrConfigBackend :: BackendKind
  , clrConfigAssemblyName :: String
  , clrConfigTargetRuntime :: String
  , clrConfigStrictVerify :: Bool
  }
  deriving (Eq, Show)

-- | Default @CLR@-leg configuration: the @CLR@ backend, the @Main@
-- assembly, the pinned @net10.0@ runtime, strict verification on.
-- See Note [Clr Backend Hook].
defaultClrBackendConfig :: ClrBackendConfig
defaultClrBackendConfig =
  ClrBackendConfig
    { clrConfigBackend = CLR
    , clrConfigAssemblyName = "Main"
    , clrConfigTargetRuntime = "net10.0"
    , clrConfigStrictVerify = True
    }

-- | Runtimes the @CLR@ leg may emit: exactly the pinned CoreCLR 10
-- profile (@INV-COMP-003@).
-- See Note [Clr Backend Hook].
supportedClrRuntimes :: [String]
supportedClrRuntimes = ["net10.0"]

-- | 'True' for a CLR assembly-name start character.
-- See Note [Clr Backend Hook].
isClrStart :: Char -> Bool
isClrStart c = isAlpha c || c == '_' || c == '$'

-- | 'True' for a CLR assembly-name continuation character.
-- See Note [Clr Backend Hook].
isClrPart :: Char -> Bool
isClrPart c = isAlphaNum c || c == '_' || c == '$'

-- | Split a dotted assembly name into its parts. Total on any string.
-- See Note [Clr Backend Hook].
splitAssemblyParts :: String -> [String]
splitAssemblyParts text = case break (== '.') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitAssemblyParts rest

-- | 'True' for a single assembly-name identifier (empty text is never
-- one).
-- See Note [Clr Backend Hook].
isClrIdentifier :: String -> Bool
isClrIdentifier [] = False
isClrIdentifier (first : rest) = isClrStart first && all isClrPart rest

-- | 'True' for a dotted assembly name whose every part is a CLR
-- identifier. Empty text, empty parts, and leading digits all fail.
-- See Note [Clr Backend Hook].
validClrAssemblyName :: String -> Bool
validClrAssemblyName name = all isClrIdentifier (splitAssemblyParts name)

-- | Validate a @CLR@-leg configuration: the backend must be the @CLR@
-- leg (a foreign leg is refused rather than emitting one leg's
-- object under another leg's ABI), the assembly name must be dotted
-- CLR identifiers, and the runtime must be pinned.
-- See Note [Clr Backend Hook].
validateClrBackendConfig :: ClrBackendConfig -> Either String ClrBackendConfig
validateClrBackendConfig cfg
  | clrConfigBackend cfg /= CLR =
      Left
        ( "config: backend " ++ backendKindName (clrConfigBackend cfg)
            ++ " cannot drive CLR emission (refusing rather than emitting one leg's object under another leg's ABI)"
        )
  | not (validClrAssemblyName (clrConfigAssemblyName cfg)) =
      Left
        ("config: invalid assembly name: " ++ show (clrConfigAssemblyName cfg))
  | clrConfigTargetRuntime cfg `notElem` supportedClrRuntimes =
      Left
        ( "config: unsupported target runtime: "
            ++ show (clrConfigTargetRuntime cfg)
            ++ " (want "
            ++ show supportedClrRuntimes
            ++ ")"
        )
  | otherwise = Right cfg

-- | One validated IL file entering the @.dll@ manifest: its
-- assembly-relative @.il@ path and its SHA-256 content digest.
-- See Note [Clr Backend Hook].
data ClrILArtifact = ClrILArtifact
  { clrArtifactPath :: String
  , clrArtifactDigest :: String
  }
  deriving (Eq, Show)

-- | 'True' for a lowercase hexadecimal digit.
-- See Note [Clr Backend Hook].
isHexLower :: Char -> Bool
isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | Split an archive path into its segments. Total on any string.
-- See Note [Clr Backend Hook].
splitPathParts :: String -> [String]
splitPathParts text = case break (== '/') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitPathParts rest

-- | Validate one IL artifact: the path must be a relative @.il@
-- path with no parent reference or backslash, and the digest must be
-- exactly 64 lowercase hexadecimal characters.
-- See Note [Clr Backend Hook].
validateClrILArtifact :: ClrILArtifact -> Either String ClrILArtifact
validateClrILArtifact art
  | null path = Left "artifact: empty IL path"
  | startsSlash =
      Left ("artifact: absolute IL path refused: " ++ show path)
  | '\\' `elem` path =
      Left ("artifact: backslash in IL path refused: " ++ show path)
  | ".." `elem` splitPathParts path =
      Left ("artifact: parent reference in IL path refused: " ++ show path)
  | not (".il" `isSuffixOf` path) =
      Left ("artifact: IL path must end in .il: " ++ show path)
  | length digest /= 64 || not (all isHexLower digest) =
      Left ("artifact: digest must be 64 lowercase hex chars: " ++ show digest)
  | otherwise = Right art
  where
    path = clrArtifactPath art
    digest = clrArtifactDigest art
    startsSlash = case path of
      ('/' : _) -> True
      _ -> False

-- | Render one manifest row: @\<path\>  \<digest\>@.
-- See Note [Clr Backend Hook].
renderArtifactRow :: ClrILArtifact -> String
renderArtifactRow art = clrArtifactPath art ++ "  " ++ clrArtifactDigest art

-- | Find the first duplicated entry of a sorted path list, if any.
-- See Note [Clr Backend Hook].
findDuplicatePath :: [String] -> Maybe String
findDuplicatePath [] = Nothing
findDuplicatePath [_] = Nothing
findDuplicatePath (first : rest@(second : _))
  | first == second = Just first
  | otherwise = findDuplicatePath rest

-- | Render the deterministic IL manifest: every artifact is
-- validated, entries sort by path, and a duplicated path fails
-- closed, so the manifest bytes depend only on the artifact set and
-- never on lane completion order.
-- See Note [Clr Backend Hook].
renderClrManifest :: [ClrILArtifact] -> Either String String
renderClrManifest [] =
  Left "manifest: no IL artifacts (refusing to emit an empty manifest)"
renderClrManifest arts = do
  valid <- mapM validateClrILArtifact arts
  let ordered = sortOn clrArtifactPath valid
      paths = map clrArtifactPath ordered
  case findDuplicatePath paths of
    Just dup -> Left ("manifest: duplicate IL path: " ++ show dup)
    Nothing -> Right (unlines (map renderArtifactRow ordered))

-- | Render the strict-verification flag value of a manifest header.
-- See Note [Clr Backend Hook].
renderStrictVerify :: Bool -> String
renderStrictVerify True = "true"
renderStrictVerify False = "false"

-- | Emit the deterministic @.dll@ module manifest for a validated
-- configuration: fixed header field order plus the sorted IL
-- manifest. A non-@CLR@ backend, an invalid configuration, and an
-- empty or invalid IL set all fail closed before any byte is
-- described.
-- See Note [Clr Backend Hook].
emitClrModuleArtifact :: ClrBackendConfig -> [ClrILArtifact] -> Either String String
emitClrModuleArtifact cfg arts = do
  valid <- validateClrBackendConfig cfg
  body <- renderClrManifest arts
  Right
    ( unlines
        [ "clr-module-manifest-version: 1"
        , "assembly: " ++ clrConfigAssemblyName valid
        , "backend: " ++ backendKindName (clrConfigBackend valid)
        , "target-runtime: " ++ clrConfigTargetRuntime valid
        , "strict-verify: " ++ renderStrictVerify (clrConfigStrictVerify valid)
        , "il-count: " ++ show (length arts)
        , "il-files:"
        ]
        ++ body
    )

-- | Verifier flags every boot-@.dll@ acceptance must carry on the
-- runner argv: every loaded IL body is strictly verified.
-- See Note [Clr Backend Hook].
strictClrVerifyFlags :: [String]
strictClrVerifyFlags = ["--verify:all"]

-- | Verifier flags that fail a boot-@.dll@ acceptance wherever they
-- appear on the runner argv: verification must never be disabled.
-- See Note [Clr Backend Hook].
forbiddenClrVerifyFlags :: [String]
forbiddenClrVerifyFlags = ["--verify:none"]

-- | Gate one runner argv for boot-@.dll@ acceptance: every strict
-- flag must be present and no forbidden flag may appear. Fails
-- closed with the offending policy named.
-- See Note [Clr Backend Hook].
checkClrVerifyArgv :: [String] -> Either String ()
checkClrVerifyArgv argv
  | any (`elem` forbiddenClrVerifyFlags) argv =
      Left "clr-verify: --verify:none is forbidden (strict verification cannot be disabled)"
  | all (`elem` argv) strictClrVerifyFlags = Right ()
  | otherwise =
      Left "clr-verify: argv lacks --verify:all (every loaded IL body must be strictly verified)"

-- Note [Clr Backend Hook]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- One module owns the three facts the single binary needs for the
-- @CLR@ leg beyond backend selection (whose closed enumeration
-- 'BackendKind' stays owned by 'GHC.Driver.Backend.JVM'): the
-- validated @CLR@-leg configuration ('ClrBackendConfig'), the
-- deterministic @.dll@ module manifest ('emitClrModuleArtifact'),
-- and the strict @--verify@ acceptance gate ('checkClrVerifyArgv').
-- Every entry point is total and fail-closed: cross-leg pairings,
-- invalid configurations, empty or duplicated IL sets, and lax
-- verifier argv are 'Left', never a silent default or a misrouted
-- emission. Sorting ('sortOn') makes manifest bytes independent of
-- lane completion order.
-- See Note [Clr Backend Hook].
