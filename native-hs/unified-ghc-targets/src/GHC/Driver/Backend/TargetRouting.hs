-- SPDX-License-Identifier: Apache-2.0
-- | The unified target-lowering router of the Hadrian-free unified
-- backend (Goal 0037 Phase E3, @INV-COMP-007@).
--
-- 'routingTriple', 'routingObjectFormat', and 'routingLinkerHook'
-- pin the @INV-COMP-003@ profile of every registry leg;
-- 'parseRoutingTarget' resolves a @--target@ spelling
-- (@jvm|llvm|ncg|clr|wasmgc@); 'routeTargetLowering' agrees a
-- @--backend@ spelling with a @--target@ spelling and a target
-- triple into one 'RoutedLowering', refusing unknown spellings,
-- mismatched backend/target pairs, malformed triples, and arches
-- the leg cannot lower; 'renderRoutedLowering' renders the
-- deterministic lowering bytes; 'routingCompileTriple' with
-- 'routingFrontendTarget' and 'routeBackendCompile' agree a bare
-- @--backend@ spelling (plus an optional explicit triple) into one
-- routed lowering for the end-to-end compile path;
-- 'routeNcgAsmTarget' routes one @NCG@ assembly request at the real
-- emitter (@GHC.Driver.Backend.NcgEmitter@) triples and flavors.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this router
-- ('targetRoutingUsesHadrian').
--
-- See Note [Target Routing].
module GHC.Driver.Backend.TargetRouting
  ( RoutedLowering (..)
  , routingTriple
  , routingObjectFormat
  , routingLinkerHook
  , routingProfileRow
  , routingCompileTriple
  , routingFrontendTarget
  , routeBackendCompile
  , parseRoutingTarget
  , routeTargetLowering
  , renderRoutedLowering
  , routingNcgAsmTriples
  , routingNcgAsmFlavor
  , routeNcgAsmTarget
  , targetRoutingUsesHadrian
  ) where

import GHC.Driver.Backend.Registry
  ( BackendLeg (..)
  , BackendTriple (..)
  , backendLegName
  , legSupportsArch
  , parseBackendLeg
  , parseBackendTriple
  , renderBackendTriple
  )

-- | One routed lowering: the agreed leg with its validated target
-- triple. The object format and linker hook follow from the leg, so
-- the rendering always means exactly what was accepted.
-- See Note [Target Routing].
data RoutedLowering = RoutedLowering
  { routedLeg :: BackendLeg
  , routedTriple :: BackendTriple
  }
  deriving (Eq, Show)

-- | Canonical @INV-COMP-003@ target triple of a leg: the triple the
-- compatibility claim names for that leg's objects.
-- See Note [Target Routing].
routingTriple :: BackendLeg -> String
routingTriple NcgLeg = "aarch64-apple-darwin"
routingTriple LlvmLeg = "llvm-bitcode"
routingTriple JvmLeg = "jvm-unknown-java25"
routingTriple ClrLeg = "clr-unknown-clr10"
routingTriple WasmGcLeg = "wasm32-unknown-wasmgc"

-- | Object file format emitted by a leg: the @INV-COMP-003@ format
-- the compatibility claim names beside the target triple.
-- See Note [Target Routing].
routingObjectFormat :: BackendLeg -> String
routingObjectFormat NcgLeg = "o"
routingObjectFormat LlvmLeg = "bc"
routingObjectFormat JvmLeg = "class"
routingObjectFormat ClrLeg = "il"
routingObjectFormat WasmGcLeg = "wasm"

-- | Linker hook consuming a leg's object: the in-process entry that
-- assembles the leg's image from its object files.
-- See Note [Target Routing].
routingLinkerHook :: BackendLeg -> String
routingLinkerHook NcgLeg = "cc"
routingLinkerHook LlvmLeg = "llvm-link"
routingLinkerHook JvmLeg = "jar"
routingLinkerHook ClrLeg = "ilasm"
routingLinkerHook WasmGcLeg = "wasm-ld"

-- | Render one routing-profile row: @\<name\>  \<triple\>
-- \<object-format\>  \<linker-hook\>@.
-- See Note [Target Routing].
routingProfileRow :: BackendLeg -> String
routingProfileRow leg =
  backendLegName leg
    ++ "  "
    ++ routingTriple leg
    ++ "  "
    ++ routingObjectFormat leg
    ++ "  "
    ++ routingLinkerHook leg

-- | Resolve a @--target@ spelling to its leg. Only the five
-- canonical spellings resolve; anything else fails closed with no
-- silent default leg.
-- See Note [Target Routing].
parseRoutingTarget :: String -> Either String BackendLeg
parseRoutingTarget spelling = case spelling of
  "ncg" -> Right NcgLeg
  "llvm" -> Right LlvmLeg
  "jvm" -> Right JvmLeg
  "clr" -> Right ClrLeg
  "wasmgc" -> Right WasmGcLeg
  other ->
    Left
      ( "routing: unknown target: " ++ show other
          ++ " (want ncg|llvm|jvm|clr|wasmgc)"
      )

-- | Refuse a backend/target pair naming different legs: one leg's
-- object is never routed under another leg's lowering.
-- See Note [Target Routing].
checkRoutingAgreement :: BackendLeg -> BackendLeg -> Either String BackendLeg
checkRoutingAgreement backend target
  | backend == target = Right backend
  | otherwise =
      Left
        ( "routing: backend "
            ++ backendLegName backend
            ++ " cannot lower target "
            ++ backendLegName target
            ++ " (refusing rather than emitting one leg's object under another leg's ABI)"
        )

-- | Blame a malformed triple on the target side of the request.
-- See Note [Target Routing].
prefixTargetSide :: Either String value -> Either String value
prefixTargetSide (Right val) = Right val
prefixTargetSide (Left err) = Left ("target " ++ err)

-- | Refuse a leg asked to lower an architecture outside its closed
-- set, naming the offending arch.
-- See Note [Target Routing].
checkRoutingArch :: BackendLeg -> BackendTriple -> Either String ()
checkRoutingArch leg triple
  | legSupportsArch leg (tripleArch triple) = Right ()
  | otherwise =
      Left
        ( "routing: leg "
            ++ backendLegName leg
            ++ " does not support arch "
            ++ show (tripleArch triple)
            ++ " of "
            ++ renderBackendTriple triple
        )

-- | Agree a @--backend@ spelling with a @--target@ spelling and a
-- target triple into one routed lowering: both spellings parse and
-- name the same leg, the triple is well-formed, and the leg lowers
-- its arch. Anything else fails closed before any byte is
-- described.
-- See Note [Target Routing].
routeTargetLowering :: String -> String -> String -> Either String RoutedLowering
routeTargetLowering backendRaw targetRaw tripleRaw = do
  backend <- parseBackendLeg backendRaw
  target <- parseRoutingTarget targetRaw
  leg <- checkRoutingAgreement backend target
  triple <- prefixTargetSide (parseBackendTriple tripleRaw)
  checkRoutingArch leg triple
  Right (RoutedLowering leg triple)

-- | Render the deterministic lowering bytes for an agreed routing:
-- fixed field order, so the bytes depend only on the accepted
-- lowering and never on lane completion order.
-- See Note [Target Routing].
renderRoutedLowering :: RoutedLowering -> String
renderRoutedLowering routed =
  unlines
    [ "routed-target-version: 1"
    , "leg: " ++ backendLegName (routedLeg routed)
    , "triple: " ++ renderBackendTriple (routedTriple routed)
    , "object-format: " ++ routingObjectFormat (routedLeg routed)
    , "linker-hook: " ++ routingLinkerHook (routedLeg routed)
    ]

-- | Assembly triples the real @NCG@ emitter
-- (@GHC.Driver.Backend.NcgEmitter@) lowers: @aarch64-apple-darwin@
-- (Mach-O, AAPCS64) and @x86_64-unknown-linux@ (ELF, System V AMD64
-- ABI). In target order.
-- See Note [Target Routing].
routingNcgAsmTriples :: [String]
routingNcgAsmTriples = ["aarch64-apple-darwin", "x86_64-unknown-linux"]

-- | Object\/ABI flavor the real @NCG@ emitter produces for an
-- assembly triple: @macho-aapcs64@ for @aarch64-apple-darwin@ and
-- @elf-sysv@ for @x86_64-unknown-linux@. Anything else fails closed;
-- a managed triple is refused rather than routed at a native
-- emitter.
-- See Note [Target Routing].
routingNcgAsmFlavor :: String -> Either String String
routingNcgAsmFlavor triple = case triple of
  "aarch64-apple-darwin" -> Right "macho-aapcs64"
  "x86_64-unknown-linux" -> Right "elf-sysv"
  other ->
    Left
      ( "routing: no NCG assembly flavor for triple: " ++ show other
          ++ " (refusing; want aarch64-apple-darwin|x86_64-unknown-linux)"
      )

-- | Route one @NCG@ assembly request: the leg must be the @NCG@ leg
-- and the triple must name an assembly target the real emitter
-- lowers. A foreign leg, a managed triple, and an unknown triple
-- all fail closed before any byte is described, so one leg's object
-- is never routed at another leg's emitter.
-- See Note [Target Routing].
routeNcgAsmTarget :: BackendLeg -> String -> Either String String
routeNcgAsmTarget leg triple
  | leg /= NcgLeg =
      Left
        ( "routing: leg "
            ++ backendLegName leg
            ++ " cannot drive NCG assembly emission"
            ++ " (refusing rather than routing one leg's object at another leg's emitter)"
        )
  | otherwise = routingNcgAsmFlavor triple

-- | Canonical compile triple of a leg: a well-formed
-- @arch-vendor-os@ triple 'routeTargetLowering' accepts for the
-- leg. Native legs name their host assembly triple; managed legs
-- name their recorded compatibility triple. This is deliberately
-- distinct from 'routingTriple' (the @INV-COMP-003@ claim string,
-- @llvm-bitcode@ for the LLVM leg), which is not a parseable triple.
-- See Note [Target Routing].
routingCompileTriple :: BackendLeg -> String
routingCompileTriple NcgLeg = "aarch64-apple-darwin"
routingCompileTriple LlvmLeg = "aarch64-apple-darwin"
routingCompileTriple JvmLeg = "jvm-unknown-java25"
routingCompileTriple ClrLeg = "clr-unknown-clr10"
routingCompileTriple WasmGcLeg = "wasm32-unknown-wasmgc"

-- | In-process frontend target profile ('GHC.Driver.InProcFrontend'
-- @supportedTargets@) a leg lowers through: the managed legs map to
-- @jvm25@, @clr10@, @llvm-phase-b@, and @wasmgc@. The native @NCG@
-- leg has no MSTG profile (its lowering is native STG routed at the
-- assembly emitter), so it fails closed here rather than silently
-- borrowing a managed profile.
-- See Note [Target Routing].
routingFrontendTarget :: BackendLeg -> Either String String
routingFrontendTarget JvmLeg = Right "jvm25"
routingFrontendTarget ClrLeg = Right "clr10"
routingFrontendTarget LlvmLeg = Right "llvm-phase-b"
routingFrontendTarget WasmGcLeg = Right "wasmgc"
routingFrontendTarget NcgLeg =
  Left
    ( "routing: leg ncg has no MSTG frontend target"
        ++ " (refusing rather than lowering native STG under a managed profile)"
    )

-- | Agree a bare @--backend@ spelling, with an optional explicit
-- target triple, into one routed lowering: the spelling parses,
-- the target side names the same leg, and the triple (the leg's
-- 'routingCompileTriple' when none is supplied) is well-formed with
-- an arch the leg lowers. Unknown spellings, malformed triples, and
-- unsupported arches fail closed before any byte is described.
-- See Note [Target Routing].
routeBackendCompile :: String -> Maybe String -> Either String RoutedLowering
routeBackendCompile backendRaw tripleRaw =
  case parseBackendLeg backendRaw of
    Left err -> Left err
    Right leg ->
      case tripleRaw of
        Nothing ->
          routeTargetLowering
            backendRaw
            (backendLegName leg)
            (routingCompileTriple leg)
        Just triple ->
          routeTargetLowering backendRaw (backendLegName leg) triple

-- | 'False': the router negotiates in-process with no
-- build-description evaluation at dispatch time.
-- See Note [Target Routing].
targetRoutingUsesHadrian :: Bool
targetRoutingUsesHadrian = False

-- Note [Target Routing]
-- ~~~~~~~~~~~~~~~~~~~~~
-- One module owns the four facts the single binary needs to route
-- every leg through one lowering contract: the per-leg profile
-- ('routingTriple' with its object format and linker hook), the
-- canonical @--target@ selector ('parseRoutingTarget'), the
-- backend/target/triple agreement ('routeTargetLowering' with its
-- arch check against the registry capability matrix), and the
-- deterministic lowering bytes ('renderRoutedLowering'), and
-- the real-@NCG@ assembly wiring ('routingNcgAsmTriples' with
-- 'routingNcgAsmFlavor' and 'routeNcgAsmTarget', agreeing the
-- emitter's closed triple set with the @NCG@ leg). Every entry
-- point is total and fail-closed: unknown spellings, mismatched
-- pairs, malformed triples on either side, out-of-set arches, and
-- foreign legs or managed triples routed at the native emitter are
-- 'Left', never a silent default, a silent drop, or a misrouted
-- emission. The end-to-end compile helpers extend the same contract
-- to a bare @--backend@ spelling: 'routingCompileTriple' names a
-- parseable canonical triple per leg, 'routingFrontendTarget' names
-- the MSTG profile per managed leg (refusing the native leg, whose
-- lowering is STG at the assembly emitter), and 'routeBackendCompile'
-- agrees spelling, leg, and triple (canonical or explicit) through
-- 'routeTargetLowering' before any byte is described.
-- See Note [Target Routing].
