-- SPDX-License-Identifier: Apache-2.0
-- | Goal 0031 S0 preparation: typed profile-descriptor helper.
--
-- SOURCE PREP ONLY, UNRUN. This module introduces no service or runtime
-- implementation, freezes nothing, and is wired into no producer path:
-- 'Main.hs'/'Export.hs' wiring stays Muse-owned and lands only after
-- review. It describes two profile descriptors:
--
-- * 'nativeProfile': the current native-compatible default. Its profile
--   renderer output must stay byte-identical to the existing 'profileJ'
--   document in "GhcJvm.Frontend.Export" (same five keys, same values);
--   its empty feature minimum preserves exactly the caller-computed features.
-- * 'hostedJdk25v1': the PROPOSAL-ONLY hosted candidate
--   (@hosted-jdk25-v1@ over source profile @stable-ghc-9.14@,
--   @jvm64@\/word 64, adding @managed-snapshot-v1@ to computed features).
--   The candidate name is not an adopted profile.
--
-- The closed feature vocabulary ('knownFeatures') is the sorted unique
-- union of the features the producer computes today (mirrored from the
-- 'feature' call sites in "GhcJvm.Frontend.Export": @bignat@, @ffi@,
-- @prim-call@, @profiling@, @rubbish@, @ticks@, @vec@) plus the hosted
-- minimum (@managed-snapshot-v1@).
--
-- Unknown profile ids and unknown feature names are refused
-- ('Left'): the validators never default, coerce, or fall back.
module GhcJvm.Frontend.S0Profile
  ( S0Profile (..)
  , S0ProfileError (..)
  , nativeProfile
  , hostedJdk25v1
  , knownProfileIds
  , knownFeatures
  , renderS0Profile
  , composeS0Requires
  , renderS0Requires
  , parseProfileId
  , checkFeature
  , checkRequires
  ) where

import Data.List (nub, sort)

import GhcJvm.Frontend.Json (J (..), obj)

-- | A JSTG profile descriptor: the closed profile-object keys plus a
-- feature minimum to combine with the producer's computed @requires@.
data S0Profile = S0Profile
  { s0ProfileId :: String
  -- ^ Value of the @profile_id@ key. Never relabels an existing profile.
  , s0SourceProfile :: String
  -- ^ Value of the @source_profile@ key.
  , s0JstgAbi :: String
  -- ^ Value of the @jstg_abi@ key.
  , s0MachineModel :: String
  -- ^ Value of the @machine_model@ key.
  , s0WordBits :: Int
  -- ^ Value of the @word_bits@ key.
  , s0Requires :: [String]
  -- ^ Profile minimum, not the producer's computed features. Composition
  -- validates both lists and sorts/deduplicates their union.
  } deriving (Eq, Show)

-- | Fail-closed refusal of an unknown profile id or feature name.
data S0ProfileError
  = UnknownProfileId String
  | UnknownFeature String
  deriving (Eq, Show)

-- | The current native-compatible default. 'renderS0Profile' output must
-- equal the existing @profileJ@ document byte for byte.
nativeProfile :: S0Profile
nativeProfile = S0Profile
  { s0ProfileId = "stable-ghc-9.14"
  , s0SourceProfile = "stable-ghc-9.14"
  , s0JstgAbi = "jstg-2.2-draft"
  , s0MachineModel = "jvm64"
  , s0WordBits = 64
  , s0Requires = []
  }

-- | PROPOSAL ONLY, not adopted: the hosted @hosted-jdk25-v1@ candidate
-- over source profile @stable-ghc-9.14@, adding @managed-snapshot-v1@.
-- Foreign operations supply @ffi@ through the computed list.
hostedJdk25v1 :: S0Profile
hostedJdk25v1 = S0Profile
  { s0ProfileId = "hosted-jdk25-v1"
  , s0SourceProfile = "stable-ghc-9.14"
  , s0JstgAbi = "jstg-2.2-draft"
  , s0MachineModel = "jvm64"
  , s0WordBits = 64
  , s0Requires = ["managed-snapshot-v1"]
  }

-- | Every profile id this source preparation admits. Anything else is
-- refused by 'parseProfileId'.
knownProfileIds :: [String]
knownProfileIds = [s0ProfileId nativeProfile, s0ProfileId hostedJdk25v1]

-- | Features the producer computes today, mirrored from the 'feature'
-- call sites in "GhcJvm.Frontend.Export" and the spec V2.4 closed set.
-- A literal list: this preparation never depends on producer wiring,
-- which stays Muse-owned.
computedFeatures :: [String]
computedFeatures =
  ["bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec"]

-- | The hosted minimum over the computed set: @managed-snapshot-v1@,
-- travelling through @requires@.
hostedMinimumFeatures :: [String]
hostedMinimumFeatures = ["managed-snapshot-v1"]

-- | Every feature name this source preparation admits: the sorted unique
-- union of the computed features and the hosted minimum. Anything else
-- is refused by 'checkFeature'/'checkRequires'; the vocabulary stays
-- closed, it only covers both the native and the hosted cases now.
knownFeatures :: [String]
knownFeatures = sortUniq (computedFeatures ++ hostedMinimumFeatures)

-- | Sort with duplicates removed.
sortUniq :: [String] -> [String]
sortUniq = nub . sort

-- | Render the profile object with exactly the @profileJ@ key shape:
-- @profile_id@, @source_profile@, @jstg_abi@, @machine_model@,
-- @word_bits@. The @requires@ list is separate (see 'renderS0Requires'),
-- matching how the document carries it outside the profile object.
renderS0Profile :: S0Profile -> J
renderS0Profile p =
  obj
    [ ("profile_id", JStr (s0ProfileId p))
    , ("source_profile", JStr (s0SourceProfile p))
    , ("jstg_abi", JStr (s0JstgAbi p))
    , ("machine_model", JStr (s0MachineModel p))
    , ("word_bits", JNum (s0WordBits p))
    ]

-- | Validate and combine caller-computed features with the profile minimum.
-- The native minimum is empty, so it neither inserts @ffi@ nor drops any
-- computed feature. Hosted adds @managed-snapshot-v1@. No unknown feature
-- in either input may reach the renderer.
composeS0Requires :: S0Profile -> [String] -> Either String [String]
composeS0Requires p computed =
  case checkRequires (computed ++ s0Requires p) of
    Left err -> Left (show err)
    Right features -> Right (sortUniq features)

-- | Render the validated, sorted unique union as the document's separate
-- @requires@ array. A refusal renders no JSON value.
renderS0Requires :: S0Profile -> [String] -> Either String J
renderS0Requires p computed =
  JArr . map JStr <$> composeS0Requires p computed

-- | Admit exactly the known profile ids; refuse anything else.
parseProfileId :: String -> Either S0ProfileError S0Profile
parseProfileId s
  | s == s0ProfileId nativeProfile = Right nativeProfile
  | s == s0ProfileId hostedJdk25v1 = Right hostedJdk25v1
  | otherwise = Left (UnknownProfileId s)

-- | Admit exactly the known feature names; refuse anything else.
checkFeature :: String -> Either S0ProfileError String
checkFeature f
  | f `elem` knownFeatures = Right f
  | otherwise = Left (UnknownFeature f)

-- | Admit a requires list only when every entry is known: every
-- computed feature and the hosted minimum pass, anything else is
-- refused with 'UnknownFeature'.
checkRequires :: [String] -> Either S0ProfileError [String]
checkRequires = mapM checkFeature
