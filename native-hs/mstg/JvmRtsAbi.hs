-- SPDX-License-Identifier: Apache-2.0
-- | One canonical JVM RTS ABI for the MSTG 3.0 backend bridge.
--
-- The bridge historically carried its own forked runtime (@bridge\/rt@:
-- @Fun@, @Thunk@, @Pap@, @ConData@, ... from 'JvmPureRtsGen') while the
-- production RTS (@ghcjvm.rts.*@, owned by @ClassFileWriter@) evolved
-- separately: a dual-RTS split with two class-name universes, two
-- closure protocols, and two verification stories. This module ends
-- the split at the decision point: a single 'RtsAbi' selector plus the
-- pinned canonical production contract (@ghcjvm.rts.*@ owners), so
-- every driver layer names the same ABI and production jars never
-- embed (or reference) the toy @bridge\/rt@ classes.
--
-- * 'RtsAbiBridge' is the legacy self-contained mode: workload classes
--   plus the embedded @bridge\/rt@ support classes from
--   'JvmPureRtsGen' run on a plain JRE with no production RTS present.
-- * 'RtsAbiProduction' is the canonical mode: workload classes extend
--   @ghcjvm.rts.Code@ and reference only @ghcjvm.rts.*@ plus @java.*@
--   (see 'JvmProductionLower'); no runtime classes are embedded
--   because the production RTS ships in @ghc-jvm-rts.jar@. Linking a
--   production jar without that jar on the class path is a loud load
--   refusal, never a silent fallback to the toy runtime.
--
-- Only @base@, @bytestring@ and @containers@ are used: no @java@ at
-- compile time ('INV-COMP-006').
module JvmRtsAbi
  ( RtsAbi (..)
  , parseRtsAbi
  , renderRtsAbi
  , defaultRtsAbi
  , knownRtsAbis
  , rtsAbiDescription
  -- * Canonical production contract
  , productionRtsOwners
  , productionRtsOwnerNames
  , productionOwnerFor
  -- * Embedding and gates
  , rtsAbiEmbeddedClasses
  , isBridgeRtClass
  , assertNoBridgeRt
  , rtsAbiNeedsProductionJar
  -- * Cross-module worker surface (Loader parity, Track H Slice 2)
  , directWorkerSuffixes
  , isDirectWorkerName
  , isFiberLedDescriptor
  , isDirectWorkerRef
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified JvmPureRtsGen as Pure (pureRtsClasses)

-- | Single-pass prefix test over the raw characters: no length pass
-- and no prefix-sized copy (was @take (length prefix)@ per site).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'.
hasPrefix :: String -> String -> Bool
hasPrefix [] _ = True
hasPrefix _ [] = False
hasPrefix (x : xs) (y : ys) = x == y && hasPrefix xs ys

-- ---------------------------------------------------------------------------
-- Selector
-- ---------------------------------------------------------------------------

-- | Which JVM RTS ABI one compilation targets. 'RtsAbiBridge' keeps the
-- legacy self-contained toy runtime; 'RtsAbiProduction' targets the
-- canonical @ghcjvm.rts.*@ ABI (the production RTS in
-- @ghc-jvm-rts.jar@).
data RtsAbi
  = RtsAbiBridge
  | RtsAbiProduction
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Parse @--rts-abi=@ values. Only the two spelled modes are
-- admitted; anything else (including the empty string) is refused
-- with the Want list.
parseRtsAbi :: String -> Either String RtsAbi
parseRtsAbi "bridge" = Right RtsAbiBridge
parseRtsAbi "production" = Right RtsAbiProduction
parseRtsAbi other =
  Left ("unknown --rts-abi: " ++ other ++ " (want bridge|production)")

-- | Canonical spelling of a selector (round-trips through
-- 'parseRtsAbi').
renderRtsAbi :: RtsAbi -> String
renderRtsAbi RtsAbiBridge = "bridge"
renderRtsAbi RtsAbiProduction = "production"

-- | Default keeps the legacy behavior: the self-contained toy jar.
-- Production is opt-in via @--rts-abi=production@ until the
-- @MSTG -> ghcjvm.rts.Code@ lowerer covers the full expression
-- grammar (see 'JvmProductionLower' for the current coverage).
defaultRtsAbi :: RtsAbi
defaultRtsAbi = RtsAbiBridge

-- | Admitted spellings, for diagnostics and shell completions.
knownRtsAbis :: [String]
knownRtsAbis = ["bridge", "production"]

-- | One-line meaning of a selector, for @--help@ topics.
rtsAbiDescription :: RtsAbi -> String
rtsAbiDescription RtsAbiBridge =
  "self-contained jar with the embedded bridge/rt toy runtime (no production RTS needed)"
rtsAbiDescription RtsAbiProduction =
  "canonical jar against ghcjvm.rts.* (runs on ghc-jvm-rts.jar; zero bridge/rt classes)"

-- ---------------------------------------------------------------------------
-- Canonical production contract
-- ---------------------------------------------------------------------------

-- | Canonical production RTS contract: @(role, binary-name)@ with @/@
-- separators. These are the exact @ghcjvm.rts.*@ owners the
-- production emitter ('ClassFileWriter' and 'JvmProductionLower')
-- references; the bootstrap owners additionally match the
-- 'ModuleFastPathMethods' single source of truth
-- (@applyBootstrapOwner@, @importBootstrapOwner@), which the
-- canonical-RTS check asserts.
productionRtsOwners :: [(String, String)]
productionRtsOwners =
  [ ("closure", "ghcjvm/rts/Closure")
  , ("con", "ghcjvm/rts/Con")
  , ("thunk", "ghcjvm/rts/Thunk")
  , ("pap", "ghcjvm/rts/Pap")
  , ("info", "ghcjvm/rts/Info")
  , ("fiber", "ghcjvm/rts/Fiber")
  , ("capability", "ghcjvm/rts/Capability")
  , ("dispatcher", "ghcjvm/rts/Dispatcher")
  , ("abi", "ghcjvm/rts/Abi")
  , ("apply-bootstrap", "ghcjvm/rts/ApplyBootstrap")
  , ("import-bootstrap", "ghcjvm/rts/ImportBootstrap")
  , ("code", "ghcjvm/rts/Code")
  ]

-- | Binary names of the canonical production owners.
productionRtsOwnerNames :: [String]
productionRtsOwnerNames = [owner | (_, owner) <- productionRtsOwners]

-- | Canonical owners indexed once by role: one strict 'Map'
-- lookup per query (was a per-call linear 'lookup').
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'.
productionOwnerMap :: Map.Map String String
productionOwnerMap = Map.fromList productionRtsOwners

-- | Look up the canonical owner for a role.
productionOwnerFor :: String -> Either String String
productionOwnerFor role = case Map.lookup role productionOwnerMap of
  Just owner -> Right owner
  Nothing -> Left ("unknown production RTS role: " ++ role)

-- ---------------------------------------------------------------------------
-- Embedding and gates
-- ---------------------------------------------------------------------------

-- | Runtime support classes embedded in one linked jar. Bridge mode
-- embeds the toy @bridge\/rt@ classes; production mode embeds none:
-- the production RTS ships in @ghc-jvm-rts.jar@ and must never be
-- shadowed by forked bytes (this is what kills the dual-RTS split).
rtsAbiEmbeddedClasses :: RtsAbi -> [(String, BS.ByteString)]
rtsAbiEmbeddedClasses RtsAbiBridge = Pure.pureRtsClasses
rtsAbiEmbeddedClasses RtsAbiProduction = []

-- | True for the legacy toy-runtime namespace (binary names with @/@
-- separators, as carried by linked programs).
isBridgeRtClass :: String -> Bool
isBridgeRtClass name = hasPrefix "bridge/rt/" name

-- | Refuse a linked class set that still carries toy-runtime classes.
-- Production jars must reference only @ghcjvm.rts.*@ and @java.*@;
-- any surviving @bridge\/rt@ class is a split leak and fails closed
-- here, naming the first offender.
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': short-circuiting
-- walk (was a full-list comprehension evaluated for its head).
assertNoBridgeRt :: [(String, BS.ByteString)] -> Either String ()
assertNoBridgeRt [] = Right ()
assertNoBridgeRt ((name, _) : rest)
  | isBridgeRtClass name =
      Left ("canonical RTS: bridge/rt class in production jar: " ++ name)
  | otherwise = assertNoBridgeRt rest

-- | True when running the jar requires the production RTS jar on the
-- class path (@ghc-jvm-rts.jar@, plus @boot-archive.jar@ for real
-- boot-library code). Bridge jars are self-contained.
rtsAbiNeedsProductionJar :: RtsAbi -> Bool
rtsAbiNeedsProductionJar RtsAbiBridge = False
rtsAbiNeedsProductionJar RtsAbiProduction = True

-- ---------------------------------------------------------------------------
-- Cross-module worker surface (Loader parity, Track H Slice 2)
-- ---------------------------------------------------------------------------

-- | Admitted cross-module static worker suffixes, mirroring
-- @Loader.isDirectWorkerName@: the instance worker (@$direct@), the
-- in-class static forwarder (@$sdirect@, condy-loaded and
-- @invokevirtual@-delegating, same module so no smuggling rule), the
-- scalar clones (@$pure@, @$pureRec@), the multi-result sibling
-- (@$unboxed@, 'UnboxedRet' carriers) and the speculative leaf worker
-- (@$jvmDirect@). 'ModuleFastPathMethods' admits the same set minus
-- the in-class @$sdirect@ forwarder (its scope is the direct-entry
-- shapes, not the forwarder); the 'Loader' is the authority and this
-- list matches it exactly.
directWorkerSuffixes :: [String]
directWorkerSuffixes =
  ["$direct", "$sdirect", "$pure", "$pureRec", "$unboxed", "$jvmDirect"]

-- | Admitted cross-module static worker suffixes as one shared set:
-- one 'Set' membership test per name (was 'any' over @(==)@).
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'.
directWorkerSuffixSet :: Set.Set String
directWorkerSuffixSet = Set.fromList directWorkerSuffixes

-- | True for @b\<N\>$worker@ names the 'Loader' accepts: a @b@ prefix,
-- a nonempty decimal label, and one of 'directWorkerSuffixes'.
-- Mirrors @Loader.isDirectWorkerName@ character for character.
isDirectWorkerName :: String -> Bool
isDirectWorkerName name = case stripBLabel name of
  Just rest -> Set.member rest directWorkerSuffixSet
  Nothing -> False
  where
    stripBLabel ('b' : digits) =
      let (ds, rest) = span isDigitChar digits
      in case rest of
        ('$' : _) | not (null ds) -> Just rest
        -- Remaining 'String' shapes ('[]' and non-@'$'@ heads, plus the
        -- empty-digit-label guard fallthrough) all refuse: the domain is
        -- unbounded, so the two list shapes are exhaustive here.
        [] -> Nothing
        (_ : _) -> Nothing
    stripBLabel [] = Nothing
    stripBLabel (_ : _) = Nothing
    isDigitChar c = c >= '0' && c <= '9'

-- | True for the Fibre-led worker descriptors the 'Loader' admits for
-- cross-module static calls: @(Lghcjvm\/rts\/Fiber;...@. Lane detail is
-- checked per site by 'ModuleFastPathMethods' ('isDirectDescriptor'
-- and friends); the class-prefix rule here mirrors
-- @Loader.isDirectWorkerRef@.
isFiberLedDescriptor :: String -> Bool
isFiberLedDescriptor desc = hasPrefix "(Lghcjvm/rts/Fiber;" desc

-- | True for @(owner, name, descriptor)@ triples the 'Loader' admits
-- as statically-bound cross-module worker calls: an @hs\/@ owner, an
-- admitted worker name, and a Fibre-led descriptor.
isDirectWorkerRef :: String -> String -> String -> Bool
isDirectWorkerRef owner name desc =
  hasPrefix "hs/" owner && isDirectWorkerName name && isFiberLedDescriptor desc
