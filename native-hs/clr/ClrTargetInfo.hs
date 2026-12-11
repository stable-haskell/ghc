-- SPDX-License-Identifier: Apache-2.0
-- | Configure-time identity for the @clr-unknown-net10-ghc@ family.
--
-- Bindist resolution is strictly by program name: a basename containing
-- @clr-unknown-net10-aot-ghc@ selects the NativeAOT variant, otherwise
-- the CoreCLR JIT variant. No @--target@ runtime switching exists.
--
-- Note [Tier9 B3 Target Probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice linearizes the configure-time probes behind the
-- exact legacy shapes (INV-QUAL-006: no benchmark-name special-casing
-- anywhere; these probes never inspect benchmark inputs at all):
--
-- * 'isInfixOfFoldCaseB9': single-pass case-insensitive needle
--   search with no lowered whole-string copy (the legacy 'map
--   toLower' reallocated the entire program name); 'isAotProgName'
--   delegates to it with the identical verdict;
-- * 'parseNatB9': one strict pass validates and accumulates the
--   @-fclr-target=N@ digits (the legacy 'all isDigit' plus lazy
--   'foldl' traversed the digits twice and built thunks);
--   'clrValidateTarget' delegates with identical values and messages,
--   including wraparound on overflowing digit strings.
--
-- Note [Tier11 B3 Target Probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice linearizes the remaining configure-time probes
-- behind the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere; these probes never inspect benchmark
-- inputs at all):
--
-- * 'clrLeakedHostMacrosB11': one explicit strict-recursion pass over the
--   definitions maintains one hit flag per hostile macro (the legacy
--   @filter (`elem` defs)@ re-scanned the definitions once per
--   hostile macro); emission stays in canonical hostile-macro
--   order, so 'clrLeakedHostMacros' delegates with a byte-identical
--   verdict;
-- * 'renderCppDefinesB11': single-pass 'ShowS' rendering of the
--   @-D@ block (no intermediate line list); applying it to the
--   empty output is exactly @unlines (clrCppDefines isAot)@.
module ClrTargetInfo
  ( clrTargetTriple
  , clrAotTriple
  , clrTargetTripleFor
  , clrValidateTriple
  , isAotProgName
  , isInfixOfFoldCaseB9
  , clrInfoFields
  , clrCppDefines
  , renderCppDefinesB11
  , renderCppDefinesB3
  , clrValidateTarget
  , clrMaxTargetVersion
  , parseNatBoundedW288
  , parseNatB9
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , clrLeakedHostMacrosB11
  , clrLeakedHostMacrosB3
  , hostileHostMacros
  ) where

import Data.Char (isDigit, toLower)
-- No Data.List fold import: the hostile-macro census below is a
-- total explicit strict recursion (INV-QUAL-004).
import System.FilePath (takeFileName)

-- | Canonical target triple for the CoreCLR JIT bindist.
clrTargetTriple :: String
clrTargetTriple = "clr-unknown-net10"

-- | Canonical target triple for the NativeAOT bindist.
clrAotTriple :: String
clrAotTriple = "clr-unknown-net10-aot"

-- | Bindist triple selector: the AOT program name selects the AOT
-- triple, every other program name the JIT triple. Total: unknown
-- inputs fall back to the JIT triple rather than refusing, since
-- triple selection itself must never fail a probe.
clrTargetTripleFor :: Bool -> String
clrTargetTripleFor isAot
  | isAot = clrAotTriple
  | otherwise = clrTargetTriple

-- | Fail-closed triple gate: @Right True@ for the AOT triple, @Right
-- False@ for the JIT triple, @Left@ for anything else (host triples
-- such as @x86_64-linux@ or @aarch64-darwin@, empty strings, and
-- near-miss spellings never pass as the CLR target).
clrValidateTriple :: String -> Either String Bool
clrValidateTriple raw
  | raw == clrAotTriple = Right True
  | raw == clrTargetTriple = Right False
  | otherwise = Left ("refusing non-CLR target triple: " ++ raw)

-- | True when the invoked program name selects the NativeAOT bindist.
-- (see Note [Tier9 B3 Target Probes]).
isAotProgName :: String -> Bool
isAotProgName argv0 =
  isInfixOfFoldCaseB9 "clr-unknown-net10-aot-ghc" (takeFileName argv0)

-- | Case-insensitive infix search in a single pass: the needle and
-- each haystack window are compared per character with 'toLower',
-- exactly as comparing against the lowered haystack would, but
-- without allocating the lowered copy. The empty needle matches
-- everywhere, as 'isInfixOf' does.
-- (see Note [Tier9 B3 Target Probes]).
isInfixOfFoldCaseB9 :: String -> String -> Bool
isInfixOfFoldCaseB9 needle hay
  | null needle = True
  | otherwise = go hay
  where
    go :: String -> Bool
    go [] = False
    go s@(_ : rest) = startsHere needle s || go rest
    startsHere :: String -> String -> Bool
    startsHere [] _ = True
    startsHere _ [] = False
    startsHere (n : ns) (h : hs) =
      toLower n == toLower h && startsHere ns hs

-- | Exact GHC-compatible @--info@ key-value list for the bindist.
-- The @Target platform@ field names the selected bindist triple via
-- 'clrTargetTripleFor', so the AOT bindist reports
-- @clr-unknown-net10-aot@ rather than the JIT triple.
clrInfoFields :: Bool -> [(String, String)]
clrInfoFields isAot =
  [ ("Target platform", clrTargetTripleFor isAot)
  , ("Target arch", "ArchCLR")
  , ("Target OS", "OSNet \"10\"")
  , ("Have native code generator", "YES")
  , ("Target word size", "8")
  ]

-- | Target CPP macros synthesised for one bindist. The AOT bindist
-- additionally defines @clr_aot_HOST_ABI=1@.
clrCppDefines :: Bool -> [String]
clrCppDefines isAot =
  [ "-Dclr_HOST_ARCH=1", "-Dnet10_HOST_OS=1" ]
  ++ [ "-Dclr_aot_HOST_ABI=1" | isAot ]

-- | Host macros that must never be defined on this target.
hostileHostMacros :: [String]
hostileHostMacros =
  [ "x86_64_HOST_ARCH"
  , "aarch64_HOST_ARCH"
  , "darwin_HOST_OS"
  , "linux_HOST_OS"
  , "mingw32_HOST_OS"
  ]

-- | Target CPP macros rendered as one @-D@-per-line block
-- (see Note [Tier11 B3 Target Probes]). Applying the builder to the
-- empty output is exactly @unlines (clrCppDefines isAot)@.
renderCppDefinesB11 :: Bool -> ShowS
renderCppDefinesB11 isAot =
  showString "-Dclr_HOST_ARCH=1\n-Dnet10_HOST_OS=1\n"
  . (if isAot then showString "-Dclr_aot_HOST_ABI=1\n" else id)

-- | From a list of @-D@ macro names, return those that leak host
-- identity, in canonical hostile-macro order: one strict pass over
-- the definitions maintains one hit flag per hostile macro, so the
-- definitions are traversed once no matter how many hostile macros
-- match (see Note [Tier11 B3 Target Probes]). The five comparisons
-- name the 'hostileHostMacros' entries one by one; the regression
-- gate pins the hostile list itself so the two cannot drift apart.
--
-- Each definition is matched under its macro name: an optional
-- @-D@ prefix and any @=value@ suffix (the exact emission shape of
-- 'clrCppDefines', e.g. @-Dlinux_HOST_OS=1@) are stripped before
-- comparison, so a hostile macro leaks a hit in every spelling a
-- caller can supply instead of only the bare-name spelling one
-- particular caller happens to pre-strip. Matching stays
-- case-sensitive: a near-miss spelling is a different macro.
clrLeakedHostMacrosB11 :: [String] -> [String]
clrLeakedHostMacrosB11 defs =
  [macro | (macro, hit) <- zip hostileHostMacros hits, hit]
  where
    hits :: [Bool]
    hits = foldDefs [False, False, False, False, False] defs
    -- Total: explicit strict recursion over the definitions replacing
    -- the former 'Data.List.foldl'' site (INV-QUAL-004).
    foldDefs :: [Bool] -> [String] -> [Bool]
    foldDefs acc [] = acc
    foldDefs acc (def : rest) =
      let acc' = mark acc def in acc' `seq` foldDefs acc' rest
    mark :: [Bool] -> String -> [Bool]
    mark [seenX86, seenAarch64, seenDarwin, seenLinux, seenMingw] def =
      let name = macroNameOf def
      in [ seenX86 || name == "x86_64_HOST_ARCH"
         , seenAarch64 || name == "aarch64_HOST_ARCH"
         , seenDarwin || name == "darwin_HOST_OS"
         , seenLinux || name == "linux_HOST_OS"
         , seenMingw || name == "mingw32_HOST_OS"
         ]
    mark seen _def = seen
    -- | The macro name carried by one definition token: drop an
    -- optional @-D@ prefix, then drop any @=value@ suffix. Total
    -- on every input, including @""@ and bare @-D@.
    macroNameOf :: String -> String
    macroNameOf def =
      takeWhile (/= '=') (dropD def)
      where
        dropD :: String -> String
        dropD ('-' : 'D' : rest) = rest
        dropD other = other

-- | From a list of @-D@ macro names, return those that leak host identity.
clrLeakedHostMacros :: [String] -> [String]
clrLeakedHostMacros = clrLeakedHostMacrosB11

-- ------------------------------------------------------------ B3 live driver
--
-- B3 target-probe entries behind the exact legacy shapes
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section; no path below inspects benchmark inputs at all).

-- | Target CPP macros rendered as one @-D@-per-line block (see Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'): applying the Tier-11
-- single-pass 'ShowS' builder to the empty output, exactly @unlines
-- (clrCppDefines isAot)@.
renderCppDefinesB3 :: Bool -> String
renderCppDefinesB3 isAot = renderCppDefinesB11 isAot ""

-- | From a list of @-D@ macro names, return those that leak host
-- identity, in canonical hostile-macro order (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly 'clrLeakedHostMacrosB11',
-- one strict pass over the definitions no matter how many hostile
-- macros match.
clrLeakedHostMacrosB3 :: [String] -> [String]
clrLeakedHostMacrosB3 = clrLeakedHostMacrosB11

-- | Largest @-fclr-target=N@ value accepted overflow-safely: the
-- signed 32-bit ceiling, so the parsed version is representable on
-- every supported @Int@ width and can never wrap.
clrMaxTargetVersion :: Int
clrMaxTargetVersion = 2147483647

-- | Outcome of the bounded target-version parse: a value, an
-- over-range digit string, or a non-digit\/empty input.
data TargetNatParse
  = TargetNatOk Int
  | TargetNatOverflow
  | TargetNatInvalid
  deriving (Eq, Show)

-- | Parse a digit string with a capped accumulator: unlike
-- 'parseNatB9' (whose documented wraparound on overflowing digit
-- strings can alias a huge version onto a small accepted one, e.g.
-- @18446744073709551626@ wrapping to @10@), any value above
-- 'clrMaxTargetVersion' is 'TargetNatOverflow' and the accumulation
-- stops there, so adversarial digit strings cost O(1) extra work
-- past the cap regardless of length.
parseTargetNatW288 :: String -> TargetNatParse
parseTargetNatW288 = go 0 False
  where
    go :: Int -> Bool -> String -> TargetNatParse
    go acc seen []
      | seen = TargetNatOk acc
      | otherwise = TargetNatInvalid
    go acc _ (c : cs)
      | isDigit c =
          let digitI = toInteger (fromEnum c - fromEnum '0')
              accNextI = toInteger acc * 10 + digitI
          in if accNextI > toInteger clrMaxTargetVersion
            then TargetNatOverflow
            else
              let accNext = fromInteger accNextI
              in accNext `seq` go accNext True cs
      | otherwise = TargetNatInvalid

-- | Parse a non-empty digit string overflow-safely: 'Just' the
-- value when it fits within 'clrMaxTargetVersion', 'Nothing' for
-- empty, non-digit, or over-range inputs (never a wrapped value).
parseNatBoundedW288 :: String -> Maybe Int
parseNatBoundedW288 raw = case parseTargetNatW288 raw of
  TargetNatOk n -> Just n
  TargetNatOverflow -> Nothing
  TargetNatInvalid -> Nothing

-- | Validate @-fclr-target=N@: digits only, within
-- 'clrMaxTargetVersion' (over-range digit strings refuse instead of
-- wrapping, see 'parseNatBoundedW288'), and @N >= 10@ (.NET 10
-- baseline). Sane inputs keep the exact legacy verdicts and
-- messages; only previously-wrapping corrupt inputs change.
-- (see Note [Tier9 B3 Target Probes]).
clrValidateTarget :: String -> Either String Int
clrValidateTarget raw = case parseTargetNatW288 raw of
  TargetNatOk n
    | n >= 10 -> Right n
    | otherwise ->
        Left ("-fclr-target=" ++ raw ++ " refused: need >= 10 (.NET 10 baseline)")
  TargetNatOverflow ->
    Left ("-fclr-target=" ++ raw
      ++ " refused: version exceeds maximum " ++ show clrMaxTargetVersion)
  TargetNatInvalid
    | null raw -> Left "-fclr-target wants a version number (want 10)"
    | otherwise -> Left ("-fclr-target wants a numeric version, got: " ++ raw)

-- | Parse a non-empty digit string in one strict pass: each digit is
-- validated and accumulated left to right, exactly as the legacy
-- 'all isDigit' guard plus 'foldl' did (same order, same 'Int'
-- wraparound on overflow). Anything else is 'Nothing'; the caller
-- distinguishes the empty input for its message.
-- (see Note [Tier9 B3 Target Probes]).
parseNatB9 :: String -> Maybe Int
parseNatB9 = go 0 False
  where
    go :: Int -> Bool -> String -> Maybe Int
    go acc seen [] = if seen then Just acc else Nothing
    go acc _ (c : cs)
      | isDigit c =
          let acc' = acc * 10 + fromEnum c - fromEnum '0'
          in acc' `seq` go acc' True cs
      | otherwise = Nothing

-- | 'IsFixedSingleCap' holds only on the AOT bindist with an explicit
-- @-with-rtsopts=-N1@, since NativeAOT has no JIT deopt.
clrIsFixedSingleCap :: Bool -> [String] -> Bool
clrIsFixedSingleCap isAot rtsOpts =
  isAot && any (== "-N1") rtsOpts
