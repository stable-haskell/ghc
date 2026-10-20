-- SPDX-License-Identifier: Apache-2.0
-- | Goal 0031 S0 preparation: typed profile-descriptor helper.
--
-- SOURCE PREP ONLY, UNRUN. This module introduces no service or runtime
-- implementation, freezes nothing, and is wired into no producer path:
-- 'Main.hs'/'Export.hs' wiring stays Muse-owned and lands only after
-- review. It describes two profile descriptors:
--
-- * 'nativeProfile': the current native-compatible default. Its renderer
--   output must stay byte-identical to the existing 'profileJ' document
--   in "GhcJvm.Frontend.Export" (same five keys, same values).
-- * 'hostedJdk25v1': the PROPOSAL-ONLY hosted candidate
--   (@hosted-jdk25-v1@ over source profile @stable-ghc-9.14@,
--   @jvm64@\/word 64, requiring @managed-snapshot-v1@). The candidate
--   name is not an adopted profile.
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
  , renderS0Requires
  , parseProfileId
  , checkFeature
  , checkRequires
  ) where

import GhcJvm.Frontend.Json (J (..), obj)

-- | A JSTG profile descriptor: the closed profile-object keys plus the
-- required-feature list that the document carries under @requires@.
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
  -- ^ Features the document must list under @requires@.
  } deriving (Eq, Show)

-- | Fail-closed refusal of an unknown profile id or feature name.
data S0ProfileError
  = UnknownProfileId String
  | UnknownFeature String
  deriving (Eq, Show)

-- | The current native-compatible default. Renderer output must equal
-- the existing @profileJ@ document byte for byte.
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
-- over source profile @stable-ghc-9.14@, requiring @managed-snapshot-v1@.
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

-- | Every feature name this source preparation admits. Anything else is
-- refused by 'checkFeature'/'checkRequires'.
knownFeatures :: [String]
knownFeatures = ["managed-snapshot-v1"]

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

-- | Render the profile's required-feature list as a JSON array.
renderS0Requires :: S0Profile -> J
renderS0Requires p = JArr (map JStr (s0Requires p))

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

-- | Admit a requires list only when every entry is known.
checkRequires :: [String] -> Either S0ProfileError [String]
checkRequires = mapM checkFeature
