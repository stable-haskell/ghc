-- SPDX-License-Identifier: Apache-2.0
-- | Three-layer @-dynamic-too@ \/ @WayDyn@ abolition: legacy 'Way' erasure.
--
-- Upstream GHC distinguishes @WayDyn@ (dynamic) from vanilla and profiling
-- ways in @profileBuildTag@ and @checkNonStdWay@, forcing two codegen passes
-- and the @"mismatched interface file profile tag (wanted \"dyn\", got \"\")"@
-- failure mode. @jvm-ghc@ performs one unified single-pass PIC build
-- (@1x@ codegen everywhere, see @docs\/architecture\/PRD-ZERO-IO-PIPELINE-AND-MMAP-IFACE-PACKS.md@
-- \S4): every legacy way normalizes to 'UnifiedPicWay', profile tags are
-- always @\"\"@, and way compatibility always succeeds.
--
-- This module is pure (@base@ only): erasure is a total function over legacy
-- inputs, so no build step can observe a surviving 'WayDyn'.
module WayErasure
  ( LegacyWay (..)
  , UnifiedWay (..)
  , parseLegacyWay
  , renderLegacyWay
  , eraseWay
  , profileBuildTag
  , compilerWays
  , checkWayCompatible
  , acceptDynamicToo
  ) where

-- | A legacy GHC build way as it may still appear in unmodified Cabal or
-- Hadrian invocations (@-dynamic-too@, @--info@\/@--show-ways@ consumers).
data LegacyWay
  = WayVanilla
  | WayDyn
  | WayProf
  | WayThreaded
  | WayUnknown String
  deriving (Eq, Ord, Show)

-- | The single unified post-abolition way: position-independent
-- @CodeAtom@s that are simultaneously static-linkable and dynamically
-- loadable, so no second compilation pass exists.
data UnifiedWay = UnifiedPicWay deriving (Eq, Ord, Show)

-- | Parse a legacy way tag (@\"\"@\/@\"v\"@ vanilla, @\"dyn\"@ dynamic,
-- @\"p\"@ profiling, @\"thr\"@ threaded). Unknown tags are preserved as
-- 'WayUnknown' so unrecognized callers still erase cleanly below.
parseLegacyWay :: String -> LegacyWay
parseLegacyWay tag = case tag of
  "" -> WayVanilla
  "v" -> WayVanilla
  "dyn" -> WayDyn
  "dynamic" -> WayDyn
  "p" -> WayProf
  "prof" -> WayProf
  "thr" -> WayThreaded
  "threaded" -> WayThreaded
  other -> WayUnknown other

-- | Render a legacy way back to its tag (inverse of 'parseLegacyWay' on
-- known ways; unknown tags round-trip verbatim).
renderLegacyWay :: LegacyWay -> String
renderLegacyWay way = case way of
  WayVanilla -> ""
  WayDyn -> "dyn"
  WayProf -> "p"
  WayThreaded -> "thr"
  WayUnknown other -> other

-- | Erase any legacy way to the single unified PIC way. Total: every
-- input, including 'WayDyn' and future unknown tags, maps to
-- 'UnifiedPicWay', so no downstream comparison can distinguish ways.
eraseWay :: LegacyWay -> UnifiedWay
eraseWay _ = UnifiedPicWay

-- | Legacy profile build tag: always @\"\"@ (vanilla). The old
-- @\"dyn\"@ tag no longer exists, so the @"wanted \"dyn\", got \"\""@
-- mismatch is unrepresentable.
profileBuildTag :: LegacyWay -> String
profileBuildTag _ = ""

-- | The @--info@\/@--show-ways@ report: exactly one content-addressed way.
-- @\"cas\"@ names the unified single-pass pipeline (PRD \S4.4).
compilerWays :: [String]
compilerWays = ["cas"]

-- | Way compatibility between two compilation units: always succeeds.
-- Abolishing the check (rather than returning a mismatch for @WayDyn@)
-- is the fix: unified-PIC artifacts link regardless of which legacy way
-- the caller believed it requested.
checkWayCompatible :: LegacyWay -> LegacyWay -> Either String ()
checkWayCompatible _ _ = Right ()

-- | Accept @-dynamic-too@ (and @-dynload@) as documented zero-cost
-- compatibility no-ops: strip them from the argument list and report
-- whether any was seen (so the driver can emit its default-off
-- @-Wdynamic-too-deprecated@ note). Every other argument passes through
-- byte-identically, in order.
--
-- B3 audit (See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'): the
-- walk is already newest-first with one trailing reversal, so no
-- rewrite was needed.
acceptDynamicToo :: [String] -> ([String], Bool)
acceptDynamicToo args = go args [] False
  where
    go [] kept saw = (reverse kept, saw)
    go (flag : rest) kept saw
      | flag == "-dynamic-too" || flag == "-dynload" = go rest kept True
      | otherwise = go rest (flag : kept) saw
