{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Deterministic Markdown subset parser for the Tier 5 document converter.
-- Block structure: ATX headings, pipe tables (header + separator + body),
-- footnote definitions, fenced code blocks, bullet lists, block quotes,
-- horizontal rules, paragraphs. Inline structure: emphasis, strong spans,
-- code spans, $...$ math, footnote references, [text](url) links.
module MarkdownParse
  ( parseDoc
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import PandocAST (Block (..), Doc (..), Inline (..))

parseDoc :: Text -> Doc
parseDoc = Doc . parseBlocks . T.lines

parseBlocks :: [Text] -> [Block]
parseBlocks [] = []
parseBlocks (l : ls)
  | T.null (T.strip l) = parseBlocks ls
  | Just (n, t) <- parseHeading l = Header n (T.strip t) : parseBlocks ls
  | T.stripPrefix "```" (T.stripStart l) /= Nothing =
      let (lang, rest) = parseFence l ls
       in CodeBlock lang rest : parseBlocks (dropFence ls)
  | isTableLine l =
      let (tbl, rest) = parseTable (l : ls)
       in tbl : parseBlocks rest
  | Just (fid, body) <- parseFootnoteDef l = FootnoteDef fid (parseInlines body) : parseBlocks ls
  | T.stripPrefix "- " (T.stripStart l) /= Nothing =
      let (items, rest) = parseList (l : ls)
       in BulletList items : parseBlocks rest
  | T.stripPrefix "> " (T.stripStart l) /= Nothing =
      let (q, rest) = parseQuote (l : ls)
       in BlockQuote q : parseBlocks rest
  | T.strip l == "---" = HRule : parseBlocks ls
  | otherwise =
      let (para, rest) = span isParaLine (l : ls)
       in Para (parseInlines (T.unwords (map T.strip para))) : parseBlocks rest

isParaLine :: Text -> Bool
isParaLine l =
  not (T.null (T.strip l))
    && parseHeading l == Nothing
    && T.stripPrefix "```" (T.stripStart l) == Nothing
    && not (isTableLine l)
    && parseFootnoteDef l == Nothing
    && T.stripPrefix "- " (T.stripStart l) == Nothing
    && T.stripPrefix "> " (T.stripStart l) == Nothing
    && T.strip l /= "---"

parseHeading :: Text -> Maybe (Int, Text)
parseHeading l =
  let (hashes, rest) = T.span (== '#') l
      n = T.length hashes
   in if n >= 1 && n <= 6 && T.take 1 rest == " "
        then Just (n, T.drop 1 rest)
        else Nothing

parseFence :: Text -> [Text] -> (Text, Text)
parseFence l ls =
  let lang = T.strip (T.drop 3 (T.stripStart l))
      body = T.unlines (takeWhile (\x -> T.strip x /= "```") ls)
   in (lang, body)

dropFence :: [Text] -> [Text]
dropFence ls = case dropWhile (\x -> T.strip x /= "```") ls of
  [] -> []
  (_ : rest) -> rest

isTableLine :: Text -> Bool
isTableLine l = T.take 1 (T.stripStart l) == "|"

splitRow :: Text -> [Text]
splitRow l =
  case T.splitOn "|" (T.strip l) of
    (_ : cs@(_ : _)) ->
      let rev = reverse cs
          trimmed = case rev of
            (lastCell : restRev) | T.null (T.strip lastCell) -> reverse restRev
            _ -> cs
       in map T.strip trimmed
    _ -> []

isSepRow :: [Text] -> Bool
isSepRow cells = not (null cells) && all (\c -> not (T.null c) && T.all (\x -> x == '-' || x == ':') c) cells

parseTable :: [Text] -> (Block, [Text])
parseTable (h : ls) =
  let header = splitRow h
   in case ls ++ [""] of
        (sep : rest) ->
          let sepCells = splitRow sep
              (bodyLines, remainder) = span isTableLine rest
              body = map splitRow bodyLines
           in if not (isSepRow sepCells) || length sepCells /= length header
                then error "pandoc-doc-convert: malformed table separator"
                else
                  if any (\r -> length r /= length header) body
                    then error "pandoc-doc-convert: ragged table body"
                    else (Table header body, remainder)
        [] -> error "pandoc-doc-convert: unreachable empty table tail"
parseTable [] = error "pandoc-doc-convert: empty table"

parseFootnoteDef :: Text -> Maybe (Text, Text)
parseFootnoteDef l =
  case T.stripPrefix "[^" (T.stripStart l) of
    Nothing -> Nothing
    Just r ->
      case T.breakOn "]:" r of
        (fid, rest)
          | not (T.null fid) && T.take 2 rest == "]:" -> Just (fid, T.strip (T.drop 2 rest))
          | otherwise -> Nothing

parseList :: [Text] -> ([[Inline]], [Text])
parseList ls =
  let (items, rest) = span (\x -> T.stripPrefix "- " (T.stripStart x) /= Nothing) ls
   in (map (parseInlines . T.strip . T.drop 2 . T.stripStart) items, rest)

parseQuote :: [Text] -> ([Block], [Text])
parseQuote ls =
  let (ql, rest) = span (\x -> T.stripPrefix "> " (T.stripStart x) /= Nothing) ls
      stripped = map (T.drop 2 . T.stripStart) ql
   in (parseBlocks stripped, rest)

-- Inline parser ---------------------------------------------------------------

parseInlines :: Text -> [Inline]
parseInlines t = go (T.unpack t)
  where
    go [] = []
    go ('*' : '*' : cs) = withCloser "**" Strong cs
    go ('*' : cs) = withCloser "*" Emph cs
    go ('`' : cs) = withCode cs
    go ('$' : cs) = withMath cs
    go ('[' : '^' : cs) = withFootRef cs
    go ('[' : cs) = withLink cs
    go cs =
      let (lit, rest) = break (`elem` ("`$[*" :: String)) cs
       in Str (T.pack lit) : go rest
    withCloser closer _ [] = [Str (T.pack closer)]
    withCloser closer ctor cs =
      let (inner, rest) = splitCloser closer cs
       in ctor (go inner) : go rest
    splitCloser closer cs = seek cs []
      where
        seek [] acc = (reverse acc, [])
        seek r@(c : more) acc
          | closer == "**" && take 2 r == "**" = (reverse acc, drop 2 r)
          | closer == "*" && c == '*' && take 2 r /= "**" = (reverse acc, more)
          | closer == "*" = seek more (c : acc)
          | otherwise = seek more (c : acc)
    withCode cs =
      let (inner, rest) = break (== '`') cs
       in CodeSpan (T.pack inner) : go (drop 1 rest)
    withMath cs =
      let (inner, rest) = break (== '$') cs
       in if null rest
            then [Str (T.pack ('$' : cs))]
            else Math (T.pack inner) : go (drop 1 rest)
    withFootRef cs =
      let (fid, rest) = break (== ']') cs
       in if null rest
            then [Str (T.pack ("[^" ++ cs))]
            else FootRef (T.pack fid) : go (drop 1 rest)
    withLink cs =
      case break (== ']') cs of
        (txt, ']' : '(' : r2) ->
          case break (== ')') r2 of
            (url, ')' : r3) -> Link (T.pack txt) (T.pack url) : go r3
            _ -> Str (T.pack ('[' : cs)) : []
        _ -> Str (T.pack ('[' : cs)) : []
