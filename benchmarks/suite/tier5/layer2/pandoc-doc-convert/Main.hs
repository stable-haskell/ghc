{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 7: pandoc-doc-convert (Layer 2) driver.
-- Generates a deterministic technical Markdown document (headings, pipe
-- tables, footnotes, fenced code, inline math, cross-references), parses
-- it to a Pandoc-style AST, renders HTML5 and LaTeX, and checks
-- structural and byte-count invariants.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import MarkdownParse (parseDoc)
import PandocAST (Block (..), Doc (..), Inline (..), countNodes, footnoteDefs, footnoteRefs, headingIds, slugify)
import Renderers (renderHtml, renderLatex)

titles :: [Text]
titles = ["Fibers", "Scheduler", "Collector", "Codegen", "Runtime", "Closure", "Thunk", "Heap"]

genSection :: Int -> Int -> Text
genSection seed i =
  T.unlines
    [ "# Chapter " <> T.pack (show i) <> " " <> title
    , ""
    , "The **" <> title <> "** subsystem schedules *fibers* across capabilities, computing $E = mc^2$ daily. See [the previous chapter](#" <> prevSlug <> ") and note [^fn-" <> num <> "] with `runFiber`."
    , ""
    , "## Background " <> num
    , ""
    , "| Name | Value | Delta |"
    , "| ---- | ----- | ----- |"
    , "| alpha" <> num <> " | " <> T.pack (show (i * 3)) <> " | +1 |"
    , "| beta" <> num <> " | " <> T.pack (show (i * 7)) <> " | -2 |"
    , "| gamma" <> num <> " | " <> T.pack (show (i * 11)) <> " | +3 |"
    , "| delta" <> num <> " | " <> T.pack (show (i * 13)) <> " | -4 |"
    , ""
    , "[^fn-" <> num <> "]: Footnote text for chapter " <> num <> " with *emphasis* and $x_{" <> num <> "}$."
    , ""
    , "```haskell"
    , "main = putStrLn \"hello " <> num <> "\""
    , "```"
    , ""
    , "> Quote line one for chapter " <> num <> "."
    , "> Quote line two with **bold**."
    , ""
    , "- item one with **bold** and `code`"
    , "- item two with $y^2$ and [cross](#" <> prevSlug <> ")"
    , ""
    , "---"
    , ""
    ]
  where
    title = titles !! ((seed + i) `mod` length titles)
    num = T.pack (show i)
    prevSlug
      | i == 0 = slugify ("Chapter 0 " <> titles !! (seed `mod` length titles))
      | otherwise = slugify ("Chapter " <> T.pack (show (i - 1)) <> " " <> (titles !! ((seed + i - 1) `mod` length titles)))

genDoc :: Int -> Int -> Text
genDoc targetBytes seed = go 0 []
  where
    go i acc =
      let sec = genSection seed i
          acc1 = sec : acc
          total = sum (map T.length acc1)
       in if total >= targetBytes then T.concat (reverse acc1) else go (i + 1) acc1

linkTargets :: Doc -> [Text]
linkTargets (Doc bs) = concatMap blockLinks bs
  where
    blockLinks (Para is) = concatMap inlineLinks is
    blockLinks (FootnoteDef _ is) = concatMap inlineLinks is
    blockLinks (BulletList items) = concatMap (concatMap inlineLinks) items
    blockLinks (BlockQuote inner) = concatMap blockLinks inner
    blockLinks _ = []
    inlineLinks (Link _ u) = [u]
    inlineLinks (Emph is) = concatMap inlineLinks is
    inlineLinks (Strong is) = concatMap inlineLinks is
    inlineLinks _ = []

tableWidthsOk :: Doc -> Bool
tableWidthsOk (Doc bs) = all ok bs
  where
    ok (Table h rows) = all (\r -> length r == length h) rows
    ok (BlockQuote inner) = all ok inner
    ok _ = True

kernel :: Int -> Int -> Int
kernel targetBytes seed =
  let doc = genDoc targetBytes seed
      ast = parseDoc doc
      ids = headingIds ast
      refs = footnoteRefs ast
      defs = footnoteDefs ast
      targets = [T.drop 1 u | u <- linkTargets ast, T.take 1 u == "#"]
      html = renderHtml ast
      latex = renderLatex ast
      nBytes = length html + length latex
      nNodes = countNodes ast
      digest = foldl' (\a c -> a * 33 + fromEnum c) 0 (html ++ take 4096 latex)
   in if any (`notElem` defs) refs
        then error "pandoc-doc-convert: dangling footnote reference"
        else
          if length ids /= length (foldl' (\acc x -> if x `elem` acc then acc else x : acc) [] ids)
            then error "pandoc-doc-convert: duplicate heading id"
            else
              if not (tableWidthsOk ast)
                then error "pandoc-doc-convert: ragged table in AST"
                else
                  if any (`notElem` ids) targets
                    then error "pandoc-doc-convert: dangling cross-reference"
                    else
                      if not ("<table" `isInfixOf` html && "\\begin{tabular}" `isInfixOf` latex && "<a href" `isInfixOf` html)
                        then error "pandoc-doc-convert: renderer output missing structural markers"
                        else fromIntegral (maskResult (mix (fromIntegral nBytes) (fromIntegral (digest `mod` 1000000007 + nNodes))))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let kb = getParam params "kilobytes" 1024 32
      !_ = kb
  pure (\seed -> pure $! kernel (kb * 1024) seed)

main :: IO ()
main = runBenchmark "pandoc-doc-convert" prepare
