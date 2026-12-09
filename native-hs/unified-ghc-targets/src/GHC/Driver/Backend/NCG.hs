-- SPDX-License-Identifier: Apache-2.0
-- | The @NCG@ (@-fasm@) leg descriptor of the Hadrian-free unified
-- backend (Goal 0037 Phase B2b, @INV-COMP-007@).
--
-- 'NcgArch' is the closed native architecture set; 'NcgBackendConfig'
-- carries the validated @NCG@-leg configuration with its
-- architecture/triplet agreement check; 'renderNcgPipeline' renders
-- the deterministic pipeline description; 'checkNcgArgv' is the
-- strict @-fasm@ acceptance gate.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this leg
-- ('ncgUsesHadrian').
--
-- See Note [NCG Backend Leg].
module GHC.Driver.Backend.NCG
  ( NcgArch (..)
  , parseNcgArch
  , ncgArchName
  , NcgBackendConfig (..)
  , defaultNcgBackendConfig
  , supportedNcgArchs
  , validateNcgBackendConfig
  , renderNcgPipeline
  , requiredNcgFlags
  , forbiddenNcgFlags
  , checkNcgArgv
  , ncgUsesHadrian
  ) where

-- | Closed native architectures the @NCG@ leg assembles in Phase B2b.
-- See Note [NCG Backend Leg].
data NcgArch
  = NcgAArch64
  | NcgX86_64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical architecture name of a native leg member. Total over
-- 'NcgArch'.
-- See Note [NCG Backend Leg].
ncgArchName :: NcgArch -> String
ncgArchName NcgAArch64 = "aarch64"
ncgArchName NcgX86_64 = "x86_64"

-- | Resolve an architecture spelling to its native leg member.
-- Anything else fails closed; there is no silent native fallback.
-- See Note [NCG Backend Leg].
parseNcgArch :: String -> Either String NcgArch
parseNcgArch name = case name of
  "aarch64" -> Right NcgAArch64
  "x86_64" -> Right NcgX86_64
  other ->
    Left
      ( "ncg-config: unknown native arch: " ++ show other
          ++ " (want aarch64|x86_64)"
      )

-- | Canonical native architecture spellings, in leg order.
-- See Note [NCG Backend Leg].
supportedNcgArchs :: [String]
supportedNcgArchs = map ncgArchName [NcgAArch64, NcgX86_64]

-- | Validated configuration of the @NCG@ emission leg.
-- See Note [NCG Backend Leg].
data NcgBackendConfig = NcgBackendConfig
  { ncgConfigArch :: NcgArch
  , ncgConfigTriple :: String
  , ncgConfigPic :: Bool
  , ncgConfigSmp :: Bool
  }
  deriving (Eq, Show)

-- | Default @NCG@-leg configuration: @aarch64@, the pinned
-- @aarch64-apple-darwin@ triple, position-independent code on,
-- SMP on.
-- See Note [NCG Backend Leg].
defaultNcgBackendConfig :: NcgBackendConfig
defaultNcgBackendConfig =
  NcgBackendConfig
    { ncgConfigArch = NcgAArch64
    , ncgConfigTriple = "aarch64-apple-darwin"
    , ncgConfigPic = True
    , ncgConfigSmp = True
    }

-- | Leading triple segment: the target architecture.
-- See Note [NCG Backend Leg].
ncgTripleArchOf :: String -> String
ncgTripleArchOf = takeWhile (/= '-')

-- | Validate an @NCG@-leg configuration: the triple must be
-- non-empty, carry no whitespace, and open with exactly the
-- configured architecture. A triple/arch mismatch fails closed
-- rather than assembling one architecture's object under another
-- architecture's triple.
-- See Note [NCG Backend Leg].
validateNcgBackendConfig :: NcgBackendConfig -> Either String NcgBackendConfig
validateNcgBackendConfig cfg
  | null triple =
      Left "ncg-config: empty target triple (refusing to emit without a target)"
  | ' ' `elem` triple =
      Left ("ncg-config: whitespace in target triple refused: " ++ show triple)
  | archOf /= ncgArchName (ncgConfigArch cfg) =
      Left
        ( "ncg-config: triple arch "
            ++ show archOf
            ++ " disagrees with configured arch "
            ++ show (ncgArchName (ncgConfigArch cfg))
            ++ " (refusing rather than assembling one arch's object under another arch's triple)"
        )
  | otherwise = Right cfg
  where
    triple = ncgConfigTriple cfg
    archOf = ncgTripleArchOf triple

-- | Render a 'Bool' pipeline field.
-- See Note [NCG Backend Leg].
renderNcgBool :: Bool -> String
renderNcgBool True = "true"
renderNcgBool False = "false"

-- | Render the deterministic @NCG@ pipeline description for a
-- validated configuration: fixed field order, so the bytes depend
-- only on the configuration and never on lane completion order. A
-- non-validated configuration fails closed before any byte is
-- described.
-- See Note [NCG Backend Leg].
renderNcgPipeline :: NcgBackendConfig -> Either String String
renderNcgPipeline cfg = do
  valid <- validateNcgBackendConfig cfg
  Right
    ( "ncg-pipeline arch="
        ++ ncgArchName (ncgConfigArch valid)
        ++ " triple="
        ++ ncgConfigTriple valid
        ++ " pic="
        ++ renderNcgBool (ncgConfigPic valid)
        ++ " smp="
        ++ renderNcgBool (ncgConfigSmp valid)
    )

-- | Codegen selector every @NCG@-leg acceptance must carry: the
-- native code generator must be selected.
-- See Note [NCG Backend Leg].
requiredNcgFlags :: [String]
requiredNcgFlags = ["-fasm"]

-- | Codegen selectors that fail an @NCG@-leg acceptance wherever
-- they appear: a foreign leg's pipeline must never be selected under
-- the native leg.
-- See Note [NCG Backend Leg].
forbiddenNcgFlags :: [String]
forbiddenNcgFlags = ["-fllvm", "-fvia-C"]

-- | Gate one codegen argv for @NCG@-leg acceptance: a foreign
-- codegen selector fails closed with the offending flag named, then
-- every required flag must be present. Fails closed with the policy
-- named.
-- See Note [NCG Backend Leg].
checkNcgArgv :: [String] -> Either String ()
checkNcgArgv argv = case [flag | flag <- argv, flag `elem` forbiddenNcgFlags] of
  (bad : _) ->
    Left
      ( "ncg-argv: "
          ++ bad
          ++ " is a foreign codegen selector and is forbidden under -fasm"
          ++ " (refusing rather than misrouting one leg's object under another leg's pipeline)"
      )
  []
    | all (`elem` argv) requiredNcgFlags -> Right ()
    | otherwise ->
        Left
          "ncg-argv: argv lacks -fasm (every NCG-leg acceptance must select the native code generator)"

-- | 'False': the @NCG@ leg lowers in-process with no
-- build-description evaluation at dispatch time.
-- See Note [NCG Backend Leg].
ncgUsesHadrian :: Bool
ncgUsesHadrian = False

-- Note [NCG Backend Leg]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- One module owns the three facts the single binary needs beyond
-- backend selection for the @NCG@ leg: the closed native architecture
-- set ('NcgArch' with its spellings), the validated leg
-- configuration ('NcgBackendConfig' with its triple/arch agreement
-- check), the deterministic pipeline rendering ('renderNcgPipeline'),
-- and the strict @-fasm@ acceptance gate ('checkNcgArgv'). Every
-- entry point is total and fail-closed: unknown architectures, empty
-- or whitespace-carrying triples, triple/arch mismatches, foreign
-- codegen selectors, and lax argv are 'Left', never a silent default
-- or a misrouted emission. See Note [NCG Backend Leg].
