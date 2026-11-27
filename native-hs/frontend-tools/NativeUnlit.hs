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

-- | Unlit literate Haskell source, preserving line count.
-- Returns 'Left' on mixed styles or malformed blocks.
unlit :: String -> Either UnlitError String
unlit input =
  -- CRLF is normalized to LF (markers match; kept code is LF-clean).
  let lns = map stripCR (splitLines input)
      hasBegin = any (== beginMarker) (map stripCR lns)
      hasBird = any isBird (map stripCR lns)
  in case (hasBegin, hasBird) of
    (True, True) ->
      Left (MixedBlocks (firstSecondStyle lns))
    (True, False) -> latexLines lns
    (False, True) -> Right (unlines (map birdLine lns))
    (False, False) -> Right (unlines (map (const "") lns))

-- | Line number (1-based) of the first bird line in a file that also
-- has a @\\begin\{code\}@ marker.
firstSecondStyle :: [String] -> Int
firstSecondStyle = go 1
  where
    go n [] = n
    go n (l : ls)
      | isBird (stripCR l) = n
      | otherwise = go (n + 1) ls

isBird :: String -> Bool
isBird ('>' : _) = True
isBird _ = False

birdLine :: String -> String
birdLine ('>' : ' ' : rest) = rest
birdLine ('>' : rest) = rest
birdLine _ = ""

latexLines :: [String] -> Either UnlitError String
latexLines = go 1 False Nothing
  where
    go _ inside mbegin [] =
      case (inside, mbegin) of
        (True, Just b) -> Left (UnterminatedBegin b)
        _ -> Right ""
    go n inside mbegin (l : ls)
      | stripped == beginMarker =
          if inside
            then Left (NestedBegin n)
            else do
              rest <- go (n + 1) True (Just n) ls
              return ("\n" ++ rest)
      | stripped == endMarker =
          if inside
            then do
              rest <- go (n + 1) False Nothing ls
              return ("\n" ++ rest)
            else Left (StrayEnd n)
      | inside = do
          rest <- go (n + 1) True mbegin ls
          return (stripCR l ++ "\n" ++ rest)
      | otherwise = do
          rest <- go (n + 1) False mbegin ls
          return ("\n" ++ rest)
      where stripped = stripCR l
