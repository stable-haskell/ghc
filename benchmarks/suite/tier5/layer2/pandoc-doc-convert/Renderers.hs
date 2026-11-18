{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- HTML5 (xhtml) and LaTeX (PrettyPrint) renderers for the Tier 5
-- document converter.
module Renderers
  ( renderHtml
  , renderLatex
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import PandocAST (Block (..), Doc (..), Inline (..))
import Text.PrettyPrint (render, text, vcat, ($$))
import qualified Text.PrettyPrint as PP
import Text.XHtml (Html, anchor, blockquote, h1, h2, h3, h4, h5, h6, hr, li, p, pre, showHtml, table, tbody, td, th, thead, tr, tt, ulist, (!), (+++), (<<))
import qualified Text.XHtml as X

renderHtml :: Doc -> String
renderHtml (Doc bs) = showHtml (foldl (+++) X.noHtml (map htmlBlock bs))

htmlBlock :: Block -> Html
htmlBlock (Para is) = p << concatHtml (map htmlInline is)
htmlBlock (Header n t) = pick n << T.unpack t
  where
    pick 1 = h1
    pick 2 = h2
    pick 3 = h3
    pick 4 = h4
    pick 5 = h5
    pick _ = h6
htmlBlock (Table h rows) =
  table
    << ( thead << (tr << concatHtml (map (th <<) (map T.unpack h)))
           +++ tbody << concatHtml (map htmlRow rows)
       )
  where
    htmlRow r = tr << concatHtml (map (td <<) (map T.unpack r))
htmlBlock (CodeBlock lang code) = pre << (T.unpack lang ++ "\n" ++ T.unpack code)
htmlBlock (FootnoteDef f is) =
  p << concatHtml [X.stringToHtml ("note[" ++ T.unpack f ++ "]: "), concatHtml (map htmlInline is)]
htmlBlock (BulletList items) = ulist << concatHtml (map (li <<) (map (concatHtml . map htmlInline) items))
htmlBlock (BlockQuote inner) = blockquote << concatHtml (map htmlBlock inner)
htmlBlock HRule = hr

concatHtml :: [Html] -> Html
concatHtml = foldl (+++) X.noHtml

htmlInline :: Inline -> Html
htmlInline (Str t) = X.stringToHtml (T.unpack t)
htmlInline (Emph is) = X.emphasize << concatHtml (map htmlInline is)
htmlInline (Strong is) = X.strong << concatHtml (map htmlInline is)
htmlInline (CodeSpan t) = tt << T.unpack t
htmlInline (Math t) = X.tt << ("$" ++ T.unpack t ++ "$")
htmlInline (FootRef f) = X.sup << ("[" ++ T.unpack f ++ "]")
htmlInline (Link t u) = (anchor ! [X.href (T.unpack u)] << T.unpack t)

-- LaTeX rendering ---------------------------------------------------------------

latexEsc :: Text -> String
latexEsc = concatMap esc . T.unpack
  where
    esc '&' = "\\&"
    esc '%' = "\\%"
    esc '$' = "\\$"
    esc '#' = "\\#"
    esc '_' = "\\_"
    esc '{' = "\\{"
    esc '}' = "\\}"
    esc '~' = "\\textasciitilde{}"
    esc '^' = "\\textasciicircum{}"
    esc '\\' = "\\textbackslash{}"
    esc c = [c]

latexInline :: Inline -> PP.Doc
latexInline (Str t) = text (latexEsc t)
latexInline (Emph is) = text "\\textit{" PP.<> latexInlines is PP.<> text "}"
latexInline (Strong is) = text "\\textbf{" PP.<> latexInlines is PP.<> text "}"
latexInline (CodeSpan t) = text ("\\texttt{" ++ latexEsc t ++ "}")
latexInline (Math t) = text ("$" ++ T.unpack t ++ "$")
latexInline (FootRef f) = text ("\\footnote{" ++ latexEsc f ++ "}")
latexInline (Link t u) = text ("\\href{" ++ latexEsc u ++ "}{" ++ latexEsc t ++ "}")

latexInlines :: [Inline] -> PP.Doc
latexInlines = foldl (PP.<>) (text "") . map latexInline

latexBlock :: Block -> PP.Doc
latexBlock (Para is) = latexInlines is PP.$+$ text ""
latexBlock (Header n t) = text (cmd n ++ "{" ++ latexEsc t ++ "}") PP.$+$ text ""
  where
    cmd 1 = "\\section"
    cmd 2 = "\\subsection"
    cmd _ = "\\subsubsection"
latexBlock (Table h rows) =
  text ("\\begin{tabular}{" ++ replicate (length h) 'l' ++ "}")
    $$ text "\\hline"
    $$ vcat (map latexRow (h : rows))
    $$ text "\\hline"
    $$ text "\\end{tabular}"
  where
    latexRow r = text (concatMap (\(i, c) -> (if i == 0 then "" else " & ") ++ latexEsc c) (zip [0 :: Int ..] r) ++ " \\\\")
latexBlock (CodeBlock lang code) =
  text ("\\begin{verbatim}% " ++ latexEsc lang)
    $$ text (T.unpack code)
    $$ text "\\end{verbatim}"
latexBlock (FootnoteDef f is) = text ("% footnote " ++ latexEsc f) $$ latexInlines is
latexBlock (BulletList items) =
  text "\\begin{itemize}"
    $$ vcat (map (\is -> text "\\item " PP.<> latexInlines is) items)
    $$ text "\\end{itemize}"
latexBlock (BlockQuote inner) =
  text "\\begin{quote}" $$ vcat (map latexBlock inner) $$ text "\\end{quote}"
latexBlock HRule = text "\\hrule"

renderLatex :: Doc -> String
renderLatex (Doc bs) = render (vcat (map latexBlock bs))
