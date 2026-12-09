-- SPDX-License-Identifier: Apache-2.0
-- | The @LLVM@ leg descriptor of the Hadrian-free unified backend
-- (Goal 0037 Phase B2b, @INV-COMP-007@).
--
-- 'LlvmOptLevel' is the closed optimisation level set;
-- 'LlvmBackendConfig' carries the validated @LLVM@-leg configuration;
-- 'renderLlvmPipeline' renders the deterministic pipeline description;
-- 'checkLlvmArgv' is the strict @-fllvm@ acceptance gate.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this leg
-- ('llvmUsesHadrian').
--
-- See Note [LLVM Backend Leg].
module GHC.Driver.Backend.LLVM
  ( LlvmOptLevel (..)
  , parseLlvmOptLevel
  , renderLlvmOptLevel
  , LlvmBackendConfig (..)
  , defaultLlvmBackendConfig
  , supportedLlvmArchs
  , supportedLlvmOptFlags
  , validateLlvmBackendConfig
  , renderLlvmPipeline
  , requiredLlvmFlags
  , forbiddenLlvmFlags
  , checkLlvmArgv
  , llvmUsesHadrian
  ) where

-- | Closed @LLVM@ optimisation levels.
-- See Note [LLVM Backend Leg].
data LlvmOptLevel
  = LlvmO0
  | LlvmO1
  | LlvmO2
  | LlvmO3
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Resolve an optimisation flag spelling to its level. Anything else
-- fails closed; there is no silent level default.
-- See Note [LLVM Backend Leg].
parseLlvmOptLevel :: String -> Either String LlvmOptLevel
parseLlvmOptLevel level = case level of
  "0" -> Right LlvmO0
  "1" -> Right LlvmO1
  "2" -> Right LlvmO2
  "3" -> Right LlvmO3
  other ->
    Left
      ( "llvm-config: unknown opt level: " ++ show other
          ++ " (want 0|1|2|3)"
      )

-- | Canonical spelling of an optimisation level. Total over
-- 'LlvmOptLevel'.
-- See Note [LLVM Backend Leg].
renderLlvmOptLevel :: LlvmOptLevel -> String
renderLlvmOptLevel LlvmO0 = "0"
renderLlvmOptLevel LlvmO1 = "1"
renderLlvmOptLevel LlvmO2 = "2"
renderLlvmOptLevel LlvmO3 = "3"

-- | Validated configuration of the @LLVM@ emission leg.
-- See Note [LLVM Backend Leg].
data LlvmBackendConfig = LlvmBackendConfig
  { llvmConfigOptLevel :: LlvmOptLevel
  , llvmConfigTriple :: String
  , llvmConfigPic :: Bool
  }
  deriving (Eq, Show)

-- | Default @LLVM@-leg configuration: @-O2@, the pinned
-- @aarch64-apple-darwin@ triple, position-independent code on.
-- See Note [LLVM Backend Leg].
defaultLlvmBackendConfig :: LlvmBackendConfig
defaultLlvmBackendConfig =
  LlvmBackendConfig
    { llvmConfigOptLevel = LlvmO2
    , llvmConfigTriple = "aarch64-apple-darwin"
    , llvmConfigPic = True
    }

-- | Architectures the @LLVM@ leg lowers in Phase B2b: the closed set
-- the registry negotiates against.
-- See Note [LLVM Backend Leg].
supportedLlvmArchs :: [String]
supportedLlvmArchs = ["aarch64", "armv7", "x86_64", "wasm32"]

-- | Canonical optimisation flag spellings, in level order.
-- See Note [LLVM Backend Leg].
supportedLlvmOptFlags :: [String]
supportedLlvmOptFlags = map renderLlvmOptLevel [LlvmO0, LlvmO1, LlvmO2, LlvmO3]

-- | Leading triple segment: the target architecture.
-- See Note [LLVM Backend Leg].
tripleArchOf :: String -> String
tripleArchOf = takeWhile (/= '-')

-- | Validate an @LLVM@-leg configuration: the triple must be
-- non-empty, carry no whitespace, and open with a supported
-- architecture. Anything else fails closed before any byte is
-- described.
-- See Note [LLVM Backend Leg].
validateLlvmBackendConfig :: LlvmBackendConfig -> Either String LlvmBackendConfig
validateLlvmBackendConfig cfg
  | null triple =
      Left "llvm-config: empty target triple (refusing to emit without a target)"
  | ' ' `elem` triple =
      Left ("llvm-config: whitespace in target triple refused: " ++ show triple)
  | arch `notElem` supportedLlvmArchs =
      Left
        ( "llvm-config: unsupported arch "
            ++ show arch
            ++ " (want one of "
            ++ show supportedLlvmArchs
            ++ ")"
        )
  | otherwise = Right cfg
  where
    triple = llvmConfigTriple cfg
    arch = tripleArchOf triple

-- | Render a 'Bool' pipeline field.
-- See Note [LLVM Backend Leg].
renderPipelineBool :: Bool -> String
renderPipelineBool True = "true"
renderPipelineBool False = "false"

-- | Render the deterministic @LLVM@ pipeline description for a
-- validated configuration: fixed field order, so the bytes depend
-- only on the configuration and never on lane completion order. A
-- non-validated configuration fails closed before any byte is
-- described.
-- See Note [LLVM Backend Leg].
renderLlvmPipeline :: LlvmBackendConfig -> Either String String
renderLlvmPipeline cfg = do
  valid <- validateLlvmBackendConfig cfg
  Right
    ( "llvm-pipeline opt="
        ++ renderLlvmOptLevel (llvmConfigOptLevel valid)
        ++ " triple="
        ++ llvmConfigTriple valid
        ++ " pic="
        ++ renderPipelineBool (llvmConfigPic valid)
    )

-- | Codegen selector every @LLVM@-leg acceptance must carry: the
-- @LLVM@ pipeline must be selected.
-- See Note [LLVM Backend Leg].
requiredLlvmFlags :: [String]
requiredLlvmFlags = ["-fllvm"]

-- | Codegen selectors that fail an @LLVM@-leg acceptance wherever
-- they appear: a foreign leg's pipeline must never be selected under
-- the @LLVM@ leg.
-- See Note [LLVM Backend Leg].
forbiddenLlvmFlags :: [String]
forbiddenLlvmFlags = ["-fasm", "-fvia-C"]

-- | Gate one codegen argv for @LLVM@-leg acceptance: a foreign
-- codegen selector fails closed with the offending flag named, then
-- every required flag must be present. Fails closed with the policy
-- named.
-- See Note [LLVM Backend Leg].
checkLlvmArgv :: [String] -> Either String ()
checkLlvmArgv argv = case [flag | flag <- argv, flag `elem` forbiddenLlvmFlags] of
  (bad : _) ->
    Left
      ( "llvm-argv: "
          ++ bad
          ++ " is a foreign codegen selector and is forbidden under -fllvm"
          ++ " (refusing rather than misrouting one leg's object under another leg's pipeline)"
      )
  []
    | all (`elem` argv) requiredLlvmFlags -> Right ()
    | otherwise ->
        Left
          "llvm-argv: argv lacks -fllvm (every LLVM-leg acceptance must select the LLVM pipeline)"

-- | 'False': the @LLVM@ leg lowers in-process with no
-- build-description evaluation at dispatch time.
-- See Note [LLVM Backend Leg].
llvmUsesHadrian :: Bool
llvmUsesHadrian = False

-- Note [LLVM Backend Leg]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- One module owns the three facts the single binary needs beyond
-- backend selection for the @LLVM@ leg: the closed optimisation level
-- set ('LlvmOptLevel' with its spellings), the validated leg
-- configuration ('LlvmBackendConfig' with its arch-prefix triplet
-- check), the deterministic pipeline rendering
-- ('renderLlvmPipeline'), and the strict @-fllvm@ acceptance gate
-- ('checkLlvmArgv'). Every entry point is total and fail-closed:
-- unknown levels, empty or whitespace-carrying triples, triples
-- opening with an unsupported architecture, foreign codegen
-- selectors, and lax argv are 'Left', never a silent default or a
-- misrouted emission. See Note [LLVM Backend Leg].
