-- SPDX-License-Identifier: Apache-2.0
-- | Line-preserving @.lhs@ unlitter (in-process, zero subprocess/zero temp).
--
-- Supports the two GHC literate-Haskell styles and fails closed on
-- ambiguous or truncated input:
--
-- * Bird-track: code lines start with @>@ (one optional space stripped);
--   every other line (including blanks) becomes a blank output line.
-- * @\\begin\{code\}@ ... @\\end\{code\}@: lines strictly inside the
--   block are kept verbatim; the markers and every outside line become
--   blank output lines.
--
-- A file containing markers of /both/ styles is rejected ('MixedBlocks'),
-- as is an unterminated or stray @\\end\{code\}@ block.  Output always has
-- exactly the same number of lines as the input, so downstream CPP
-- diagnostics keep their line numbers.
--
-- Pinned toolchain: GHC 9.14 (@-package base@ only).
module NativeUnlit
  ( -- * Entry point
    unlit
    -- * Errors
  , UnlitError (..)
  ) where

-- | Why unlittering failed.  All cases are fail-closed: no partial
-- output is produced.
data UnlitError
  = MixedBlocks !Int
    -- ^ Line number (1-based) where the second style was detected.
  | UnterminatedBegin !Int
    -- ^ Line number of the unmatched @\\begin\{code\}@.
  | StrayEnd !Int
    -- ^ Line number of a @\\end\{code\}@ with no open block.
  | NestedBegin !Int
    -- ^ Line number of a @\\begin\{code\}@ inside an open block.
  deriving (Eq, Show)

-- | Split into lines, dropping a single trailing newline the way 'lines'
-- does, so @unlines . splitLines == id@ on newline-terminated input.
splitLines :: String -> [String]
splitLines "" = []
splitLines s =
  case break (== '\n') s of
    (l, '\n' : rest) -> l : splitLines rest
    (l, _) -> [l]

-- | Strip one trailing carriage return (CRLF-tolerant marker matching;
-- output is LF-only).
stripCR :: String -> String
stripCR s = case reverse s of
  ('\r' : rest) -> reverse rest
  _ -> s

beginMarker :: String
beginMarker = "\\begin{code}"

endMarker :: String
endMarker = "\\end{code}"

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The old 'unlit' classified the document with three separate traversals
-- ('any' for markers, 'any' for bird lines, 'map stripCR' repeated per
-- probe) plus a second scan for the mixed-style line number, and
-- 'latexLines' rebuilt the output with right-nested ('++') appends, one
-- copy per remaining line (quadratic on large @.lhs@ files).  The new
-- shape strips each line once and classifies markers versus bird lines
-- in a single strict left fold ('classifyDoc'), and 'latexLines'
-- accumulates output lines on a reversed spine rendered once by
-- 'unlines' (linear time, constant extra stack).  Styles, markers,
-- kept bytes, refusal codes and line numbers are unchanged.
--
-- The same Note governs the sibling B3 linearizations in this slice:
-- 'NativeHsCpp' (difference-list text accumulation, fused single-pass
-- scanning, strict folds), 'HsCppCacheKey' (strict folds over the
-- N-dependent block loop), 'FrontendProducer' (sort-based O(N log N)
-- duplicate check), 'FrontendExecBinding' (single-pass shebang scan),
-- 'FrontendWrapperSupport'\/'FrontendLinkerSupport' (one 'lines' split
-- plus one fused site-collection pass), and the @native-hs\/jstg@
-- validators (sort-based O(N log N) duplicate\/order probes with
-- unchanged first-failure reporting).  All helpers stay @base@-only:
-- the @hs-cpp@ library and the @-hide-all-packages@ check builds admit
-- no @containers@ dependency, so ordered structures are sorted lists
-- rather than 'Set'\/'Map'.
data DocKind
  = DocNeither
  | DocBirdOnly
  | DocBeginOnly
  | DocBoth !Int
    -- ^ Both styles: the argument is the 1-based first bird line.
  deriving (Eq, Show)

-- | Single-pass document classification over already-stripped lines:
-- one traversal records whether a @\\begin\{code\}@ marker occurs and
-- the first bird-track line number.  See Note [B3 JSTG Frontend Perf].
classifyDoc :: [String] -> DocKind
classifyDoc = go (1 :: Int) False Nothing
  where
    go _ seenBegin firstBird [] =
      case (seenBegin, firstBird) of
        (True, Just b) -> DocBoth b
        (True, Nothing) -> DocBeginOnly
        (False, Just _) -> DocBirdOnly
        (False, Nothing) -> DocNeither
    go n seenBegin firstBird (l : ls) =
      let seenBegin' = seenBegin || l == beginMarker
          firstBird' = case firstBird of
            Just _ -> firstBird
            Nothing -> if isBird l then Just n else Nothing
      in seenBegin' `seq` firstBird' `seq` go (n + 1) seenBegin' firstBird' ls

-- | Unlit literate Haskell source, preserving line count.
-- Returns 'Left' on mixed styles or malformed blocks.
unlit :: String -> Either UnlitError String
unlit input =
  -- CRLF is normalized to LF (markers match; kept code is LF-clean).
  -- Each line is stripped exactly once; classification is one pass.
  -- See Note [B3 JSTG Frontend Perf].
  let lns = map stripCR (splitLines input)
  in case classifyDoc lns of
    DocBoth firstBird -> Left (MixedBlocks firstBird)
    DocBeginOnly -> latexLines lns
    DocBirdOnly -> Right (unlines (map birdLine lns))
    DocNeither -> Right (unlines (map (const "") lns))

isBird :: String -> Bool
isBird ('>' : _) = True
isBird _ = False

birdLine :: String -> String
birdLine ('>' : ' ' : rest) = rest
birdLine ('>' : rest) = rest
birdLine _ = ""

latexLines :: [String] -> Either UnlitError String
latexLines lns = go 1 False Nothing [] lns
  where
    -- Output lines accumulate on a reversed spine and render once via
    -- 'unlines' (linear); the old right-nested ('++') shape copied the
    -- whole suffix per line.  See Note [B3 JSTG Frontend Perf].
    go :: Int -> Bool -> Maybe Int -> [String] -> [String]
       -> Either UnlitError String
    go _ inside mbegin acc [] =
      case (inside, mbegin) of
        (True, Just b) -> Left (UnterminatedBegin b)
        _ -> Right (unlines (reverse acc))
    go n inside mbegin acc (l : ls)
      | l == beginMarker =
          if inside
            then Left (NestedBegin n)
            else go (n + 1) True (Just n) ("" : acc) ls
      | l == endMarker =
          if inside
            then go (n + 1) False Nothing ("" : acc) ls
            else Left (StrayEnd n)
      | inside = go (n + 1) True mbegin (l : acc) ls
      | otherwise = go (n + 1) False mbegin ("" : acc) ls
