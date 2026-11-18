{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Pandoc-style block/inline AST for the Tier 5 document converter.
module PandocAST
  ( Doc (..)
  , Block (..)
  , Inline (..)
  , countNodes
  , headingIds
  , footnoteRefs
  , footnoteDefs
  , slugify
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

newtype Doc = Doc [Block] deriving (Eq, Show)

data Block
  = Para ![Inline]
  | Header !Int !Text
  | Table ![Text] ![[Text]]
  | CodeBlock !Text !Text
  | FootnoteDef !Text ![Inline]
  | BulletList ![[Inline]]
  | BlockQuote ![Block]
  | HRule
  deriving (Eq, Show)

data Inline
  = Str !Text
  | Emph ![Inline]
  | Strong ![Inline]
  | CodeSpan !Text
  | Math !Text
  | FootRef !Text
  | Link !Text !Text
  deriving (Eq, Show)

countNodes :: Doc -> Int
countNodes (Doc bs) = sum (map countBlock bs)
  where
    countBlock (Para is) = 1 + sum (map countInline is)
    countBlock (Header _ _) = 1
    countBlock (Table h rows) = 2 + length h + sum (map length rows)
    countBlock (CodeBlock _ _) = 1
    countBlock (FootnoteDef _ is) = 1 + sum (map countInline is)
    countBlock (BulletList items) = 1 + sum (map (sum . map countInline) items)
    countBlock (BlockQuote inner) = 1 + sum (map countBlock inner)
    countBlock HRule = 1
    countInline (Str _) = 1
    countInline (Emph is) = 1 + sum (map countInline is)
    countInline (Strong is) = 1 + sum (map countInline is)
    countInline (CodeSpan _) = 1
    countInline (Math _) = 1
    countInline (FootRef _) = 1
    countInline (Link _ _) = 1

slugify :: Text -> Text
slugify = T.intercalate "-" . T.words . T.map repl . T.toLower
  where
    repl c
      | isAlphaNum c = c
      | c == ' ' || c == '-' || c == '_' = ' '
      | otherwise = ' '

headingIds :: Doc -> [Text]
headingIds (Doc bs) = [slugify t | Header _ t <- bs]

footnoteRefs :: Doc -> [Text]
footnoteRefs (Doc bs) = nub (concatMap refsBlock bs)
  where
    refsBlock (Para is) = concatMap refsInline is
    refsBlock (FootnoteDef _ is) = concatMap refsInline is
    refsBlock (BulletList items) = concatMap (concatMap refsInline) items
    refsBlock (BlockQuote inner) = concatMap refsBlock inner
    refsBlock _ = []
    refsInline (FootRef f) = [f]
    refsInline (Emph is) = concatMap refsInline is
    refsInline (Strong is) = concatMap refsInline is
    refsInline _ = []

footnoteDefs :: Doc -> [Text]
footnoteDefs (Doc bs) = [f | FootnoteDef f _ <- bs]
