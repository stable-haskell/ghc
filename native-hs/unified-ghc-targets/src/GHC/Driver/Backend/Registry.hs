-- SPDX-License-Identifier: Apache-2.0
-- | The target registry unifying the five legs of the Hadrian-free
-- unified backend (Goal 0037 Phase B2b, @INV-COMP-007@).
--
-- 'BackendLeg' enumerates every leg the single binary negotiates
-- (@NCG@ | @LLVM@ | @JVM@ | @CLR@ | @WasmGC@); 'BackendTriple' is the
-- validated @arch-vendor-os@ cross-compiler triple; 'TargetFeature'
-- is the closed negotiable feature set; 'negotiateTargets' resolves
-- one host triple, leg list, target triple, and feature list into a
-- 'NegotiatedTarget' or a fail-closed refusal; 'renderNegotiatedTarget'
-- renders the deterministic plan bytes.
--
-- Negotiation is fail-closed throughout: unknown legs, empty or
-- duplicated leg lists, malformed triples, legs asked to lower an
-- architecture outside their closed set, and features a leg does not
-- support are 'Left', never a silent drop or a misrouted emission.
-- A feature that is meaningless for a leg (position independence for
-- a self-contained managed image) is refused rather than silently
-- ignored, so the plan bytes always mean exactly what was accepted.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time
-- ('registryUsesHadrian').
--
-- See Note [Backend Registry].
module GHC.Driver.Backend.Registry
  ( BackendLeg (..)
  , parseBackendLeg
  , backendLegName
  , backendLegIsManaged
  , BackendTriple (..)
  , parseBackendTriple
  , renderBackendTriple
  , TargetFeature (..)
  , parseTargetFeature
  , renderTargetFeature
  , legSupportsArch
  , legSupportsFeature
  , NegotiatedTarget (..)
  , negotiateTargets
  , renderNegotiatedTarget
  , registryUsesHadrian
  ) where

import Data.List (intercalate, nub, sort)
import GHC.Driver.Backend.LLVM (supportedLlvmArchs)
import GHC.Driver.Backend.NCG (supportedNcgArchs)

-- | Every leg the registry negotiates.
-- See Note [Backend Registry].
data BackendLeg
  = NcgLeg
  | LlvmLeg
  | JvmLeg
  | ClrLeg
  | WasmGcLeg
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical registry name of a leg. Total over 'BackendLeg'.
-- See Note [Backend Registry].
backendLegName :: BackendLeg -> String
backendLegName NcgLeg = "ncg"
backendLegName LlvmLeg = "llvm"
backendLegName JvmLeg = "jvm"
backendLegName ClrLeg = "clr"
backendLegName WasmGcLeg = "wasmgc"

-- | Resolve a canonical registry name to its leg. Anything else fails
-- closed; there is no silent default leg. In-tree target spellings
-- belong to the per-leg descriptors, not to the registry.
-- See Note [Backend Registry].
parseBackendLeg :: String -> Either String BackendLeg
parseBackendLeg name = case name of
  "ncg" -> Right NcgLeg
  "llvm" -> Right LlvmLeg
  "jvm" -> Right JvmLeg
  "clr" -> Right ClrLeg
  "wasmgc" -> Right WasmGcLeg
  other ->
    Left
      ( "registry: unknown backend leg: " ++ show other
          ++ " (want ncg|llvm|jvm|clr|wasmgc)"
      )

-- | 'True' for legs emitting a self-contained managed image: they
-- record the triple for the compatibility claim but lower no native
-- code through it.
-- See Note [Backend Registry].
backendLegIsManaged :: BackendLeg -> Bool
backendLegIsManaged NcgLeg = False
backendLegIsManaged LlvmLeg = False
backendLegIsManaged JvmLeg = True
backendLegIsManaged ClrLeg = True
backendLegIsManaged WasmGcLeg = True

-- | A validated @arch-vendor-os@ cross-compiler triple. The @os@
-- segment keeps any further dashes (@x86_64-pc-linux-gnu@ parses
-- with @os = "linux-gnu"@) so rendering round-trips.
-- See Note [Backend Registry].
data BackendTriple = BackendTriple
  { tripleArch :: String
  , tripleVendor :: String
  , tripleOs :: String
  }
  deriving (Eq, Show)

-- | Split a triple spelling on dashes. Total on any string.
-- See Note [Backend Registry].
splitTripleParts :: String -> [String]
splitTripleParts text = case break (== '-') text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitTripleParts rest

-- | Parse an @arch-vendor-os@ triple spelling. Empty segments and
-- spellings with fewer than three segments fail closed.
-- See Note [Backend Registry].
parseBackendTriple :: String -> Either String BackendTriple
parseBackendTriple text = case splitTripleParts text of
  (arch : vendor : osParts)
    | null arch ->
        Left ("triple: empty arch segment refused: " ++ show text)
    | null vendor ->
        Left ("triple: empty vendor segment refused: " ++ show text)
    | null osParts || any null osParts ->
        Left ("triple: empty os segment refused: " ++ show text)
    | otherwise -> Right (BackendTriple arch vendor (intercalate "-" osParts))
  _ ->
    Left ("triple: want arch-vendor-os, got: " ++ show text)

-- | Render a triple back to its canonical spelling. Total over
-- 'BackendTriple', and a left inverse of 'parseBackendTriple' on
-- well-formed spellings.
-- See Note [Backend Registry].
renderBackendTriple :: BackendTriple -> String
renderBackendTriple triple =
  tripleArch triple ++ "-" ++ tripleVendor triple ++ "-" ++ tripleOs triple

-- | Closed negotiable target features.
-- See Note [Backend Registry].
data TargetFeature
  = FeatSMP
  | FeatProfiling
  | FeatDynamic
  | FeatPIC
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Resolve a feature spelling. Anything else fails closed; unknown
-- features are never silently dropped.
-- See Note [Backend Registry].
parseTargetFeature :: String -> Either String TargetFeature
parseTargetFeature name = case name of
  "smp" -> Right FeatSMP
  "profiling" -> Right FeatProfiling
  "dynamic" -> Right FeatDynamic
  "pic" -> Right FeatPIC
  other ->
    Left
      ( "registry: unknown target feature: " ++ show other
          ++ " (want smp|profiling|dynamic|pic)"
      )

-- | Canonical spelling of a feature. Total over 'TargetFeature'.
-- See Note [Backend Registry].
renderTargetFeature :: TargetFeature -> String
renderTargetFeature FeatSMP = "smp"
renderTargetFeature FeatProfiling = "profiling"
renderTargetFeature FeatDynamic = "dynamic"
renderTargetFeature FeatPIC = "pic"

-- | 'True' when a leg lowers the named architecture. Native legs
-- check their closed arch sets; managed legs record any well-formed
-- triple without lowering native code through it.
-- See Note [Backend Registry].
legSupportsArch :: BackendLeg -> String -> Bool
legSupportsArch NcgLeg arch = arch `elem` supportedNcgArchs
legSupportsArch LlvmLeg arch = arch `elem` supportedLlvmArchs
legSupportsArch JvmLeg _ = True
legSupportsArch ClrLeg _ = True
legSupportsArch WasmGcLeg _ = True

-- | 'True' when a leg supports a feature in Phase B2b. Native legs
-- support the full set. Managed images are self-contained, so
-- dynamic objects and position independence are refused rather than
-- silently ignored; profiling and threading land per leg for the
-- Phase B2b scope documented below.
--
-- [@JVM@] refuses @dynamic@ and @pic@ (self-contained image);
-- supports @smp@ and @profiling@.
--
-- [@CLR@] refuses @dynamic@ and @pic@ (self-contained image) and
-- @profiling@ (no profiler Magee support wired in Phase B2b);
-- supports @smp@.
--
-- [@WasmGC@] ships single-threaded with no dynamic objects,
-- position independence, or profiling in Phase B2b, so it refuses
-- @smp@, @dynamic@, @pic@, and @profiling@.
-- See Note [Backend Registry].
legSupportsFeature :: BackendLeg -> TargetFeature -> Bool
legSupportsFeature NcgLeg _ = True
legSupportsFeature LlvmLeg _ = True
legSupportsFeature JvmLeg FeatDynamic = False
legSupportsFeature JvmLeg FeatPIC = False
legSupportsFeature JvmLeg FeatSMP = True
legSupportsFeature JvmLeg FeatProfiling = True
legSupportsFeature ClrLeg FeatDynamic = False
legSupportsFeature ClrLeg FeatPIC = False
legSupportsFeature ClrLeg FeatProfiling = False
legSupportsFeature ClrLeg FeatSMP = True
legSupportsFeature WasmGcLeg FeatSMP = False
legSupportsFeature WasmGcLeg FeatDynamic = False
legSupportsFeature WasmGcLeg FeatPIC = False
legSupportsFeature WasmGcLeg FeatProfiling = False

-- | One accepted negotiation: canonical legs, validated triple,
-- accepted features, and whether host and target differ.
-- See Note [Backend Registry].
data NegotiatedTarget = NegotiatedTarget
  { negotiatedLegs :: [BackendLeg]
  , negotiatedTriple :: BackendTriple
  , negotiatedFeatures :: [TargetFeature]
  , negotiatedCross :: Bool
  }
  deriving (Eq, Show)

-- | Prefix a negotiation error with its input side.
-- See Note [Backend Registry].
prefixNegotiationError :: String -> Either String value -> Either String value
prefixNegotiationError _ (Right val) = Right val
prefixNegotiationError side (Left err) = Left (side ++ err)

-- | Refuse a duplicated leg: one leg's image is never negotiated
-- twice under one plan.
-- See Note [Backend Registry].
checkNoDuplicateLegs :: [BackendLeg] -> Either String ()
checkNoDuplicateLegs legs = goDup (sort legs)
  where
    goDup [] = Right ()
    goDup [_] = Right ()
    goDup (first : rest@(second : _))
      | first == second =
          Left ("registry: duplicate backend leg: " ++ backendLegName first)
      | otherwise = goDup rest

-- | Resolve the requested leg names to canonical registry order.
-- Empty and duplicated requests fail closed; per-leg target
-- spellings are refused here and belong to the leg descriptors.
-- See Note [Backend Registry].
parseLegList :: [String] -> Either String [BackendLeg]
parseLegList [] =
  Left "registry: missing backends (want one of ncg|llvm|jvm|clr|wasmgc)"
parseLegList names = do
  legs <- mapM parseBackendLeg names
  checkNoDuplicateLegs legs
  Right (sort legs)

-- | Resolve the requested feature spellings to canonical order. An
-- empty feature list is a valid bare target; duplicates collapse to
-- one acceptance each.
-- See Note [Backend Registry].
parseFeatureList :: [String] -> Either String [TargetFeature]
parseFeatureList names = do
  feats <- mapM parseTargetFeature names
  Right (sort (nub feats))

-- | Refuse every leg asked to lower an architecture outside its
-- closed set, naming the first offender.
-- See Note [Backend Registry].
checkLegArchitectures :: [BackendLeg] -> BackendTriple -> Either String ()
checkLegArchitectures [] _ = Right ()
checkLegArchitectures (leg : rest) target
  | legSupportsArch leg (tripleArch target) = checkLegArchitectures rest target
  | otherwise =
      Left
        ( "registry: leg "
            ++ backendLegName leg
            ++ " does not support arch "
            ++ show (tripleArch target)
            ++ " of "
            ++ renderBackendTriple target
        )

-- | Refuse every feature a requested leg does not support, naming
-- the first offender pair.
-- See Note [Backend Registry].
checkLegFeatures :: [BackendLeg] -> [TargetFeature] -> Either String ()
checkLegFeatures [] _ = Right ()
checkLegFeatures (leg : rest) feats = do
  mapM_ (checkOneFeature leg) feats
  checkLegFeatures rest feats

-- | Refuse one leg/feature pair the leg does not support.
-- See Note [Backend Registry].
checkOneFeature :: BackendLeg -> TargetFeature -> Either String ()
checkOneFeature leg feat
  | legSupportsFeature leg feat = Right ()
  | otherwise =
      Left
        ( "registry: leg "
            ++ backendLegName leg
            ++ " does not support feature "
            ++ renderTargetFeature feat
            ++ " (refusing rather than silently dropping the request)"
        )

-- | Negotiate one host triple, leg list, target triple, and feature
-- list into an accepted plan. Host and target triples are validated
-- independently so a malformed side is blamed by name; differing
-- host and target triples mark the plan cross-compiled.
-- See Note [Backend Registry].
negotiateTargets :: String -> [String] -> String -> [String] -> Either String NegotiatedTarget
negotiateTargets hostRaw legNames targetRaw featNames = do
  host <- prefixNegotiationError "host " (parseBackendTriple hostRaw)
  target <- prefixNegotiationError "target " (parseBackendTriple targetRaw)
  legs <- parseLegList legNames
  feats <- parseFeatureList featNames
  checkLegArchitectures legs target
  checkLegFeatures legs feats
  Right
    ( NegotiatedTarget
        { negotiatedLegs = legs
        , negotiatedTriple = target
        , negotiatedFeatures = feats
        , negotiatedCross = host /= target
        }
    )

-- | Render a 'Bool' plan field.
-- See Note [Backend Registry].
renderPlanBool :: Bool -> String
renderPlanBool True = "true"
renderPlanBool False = "false"

-- | Render the feature row suffix: @none@ for a bare target, else
-- the accepted features in canonical order.
-- See Note [Backend Registry].
renderFeatureSuffix :: [TargetFeature] -> String
renderFeatureSuffix [] = " none"
renderFeatureSuffix feats = " " ++ unwords (map renderTargetFeature feats)

-- | Render the deterministic plan bytes: fixed field order with
-- canonical leg and feature order, so the bytes depend only on the
-- accepted plan and never on lane completion order.
-- See Note [Backend Registry].
renderNegotiatedTarget :: NegotiatedTarget -> String
renderNegotiatedTarget plan =
  unlines
    [ "target-registry-version: 1"
    , "legs: " ++ unwords (map backendLegName (negotiatedLegs plan))
    , "triple: " ++ renderBackendTriple (negotiatedTriple plan)
    , "cross: " ++ renderPlanBool (negotiatedCross plan)
    , "features:" ++ renderFeatureSuffix (negotiatedFeatures plan)
    ]

-- | 'False': the registry negotiates in-process with no
-- build-description evaluation at dispatch time.
-- See Note [Backend Registry].
registryUsesHadrian :: Bool
registryUsesHadrian = False

-- Note [Backend Registry]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- One module unifies the five facts the single binary needs beyond
-- backend selection: the closed leg enumeration ('BackendLeg' with
-- its canonical names and managed character), the validated
-- @arch-vendor-os@ triple ('BackendTriple'), the closed feature set
-- ('TargetFeature'), the per-leg capability matrix
-- ('legSupportsArch' over the LLVM/NCG closed arch sets,
-- 'legSupportsFeature' with the Phase B2b managed-leg refusals), and
-- the negotiation itself ('negotiateTargets' with its deterministic
-- 'renderNegotiatedTarget' bytes). Every entry point is total and
-- fail-closed: unknown or duplicated legs, malformed triples on
-- either side, out-of-set architectures, unknown features, and
-- unsupported leg/feature pairs are 'Left', never a silent default,
-- a silent drop, or a misrouted emission. Sorting ('sort', 'nub')
-- makes plan bytes independent of lane completion order.
-- See Note [Backend Registry].
