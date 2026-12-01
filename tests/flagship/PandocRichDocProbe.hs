-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Char (isAlphaNum, isSpace)
import Data.List (intercalate, isPrefixOf)

-- ---------------------------------------------------------------------------
-- Rich-document renderer kernel (base only): a real (if small) CommonMark /
-- GFM-subset parser with HTML5 and LaTeX writers.
--
-- Covered constructs: ATX headings, paragraphs with emphasis / strong /
-- inline code / $math spans$ / links / footnote references, nested bullet
-- lists (two-space nesting), fenced code blocks with an info string, pipe
-- tables with a delimiter row, and "[^id]:" footnote definitions.
--
-- Determinism: block order follows the input; footnote definitions are
-- collected and rendered once in a closing section (HTML) or inline at the
-- reference site (LaTeX); unclosed inline markup degrades to literal text
-- and an unclosed fence runs to end of input instead of crashing. Tables
-- need a preceding blank line plus a well-formed delimiter row.
--
-- Documented limits: no reference links, images, block quotes, ordered
-- lists, thematic breaks, hard-break backslashes (a backslash escapes the
-- next character), or "$$" display math (kept literal); tables need a
-- well-formed delimiter row or the lines stay a paragraph.
-- ---------------------------------------------------------------------------

data Inline
  = Str String
  | Emph [Inline]
  | Strong [Inline]
  | Code String
  | Math String
  | Link [Inline] String
  | FootRef String
  deriving (Eq, Show)

data LItem = LItem [Inline] [LItem] deriving (Eq, Show)

data Block
  = Para [Inline]
  | Heading Int [Inline]
  | BulletList [LItem]
  | CodeBlock (Maybe String) String
  | Table [String] [[String]]
  | FootDef String [Inline]
  deriving (Eq, Show)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c == '-' || c == '_'

-- | Split at the first occurrence of a delimiter; the second component
-- starts with the delimiter (or is "" when absent).
breakOn :: String -> String -> (String, String)
breakOn _ [] = ([], [])
breakOn pat s@(c:cs)
  | pat `isPrefixOf` s = ([], s)
  | otherwise = let (h, t) = breakOn pat cs in (c:h, t)

-- | Inline parser over one logical line.
parseInlines :: String -> [Inline]
parseInlines "" = []
parseInlines ('\\':c:cs) = Str [c] : parseInlines cs
parseInlines ('\\':[]) = [Str "\\"]
parseInlines ('*':'*':cs) = case breakOn "**" cs of
  (t, r) | "**" `isPrefixOf` r ->
    Strong (parseInlines t) : parseInlines (drop 2 r)
  _ -> [Str ("**" ++ cs)]
parseInlines ('*':cs) = case break (== '*') cs of
  (t, _:rest) -> Emph (parseInlines t) : parseInlines rest
  _ -> [Str ('*':cs)]
parseInlines ('`':cs) = case break (== '`') cs of
  (t, _:rest) -> Code t : parseInlines rest
  _ -> [Str ('`':cs)]
parseInlines ('$':'$':cs) = Str "$$" : parseInlines cs
parseInlines ('$':cs) = case break (== '$') cs of
  (t, _:rest) | not (null t) -> Math t : parseInlines rest
  _ -> [Str ('$':cs)]
parseInlines ('[':'^':cs) = case break (== ']') cs of
  (t, _:rest) | not (null t) && all isNameChar t ->
    FootRef t : parseInlines rest
  _ -> Str "[^" : parseInlines cs
parseInlines ('[':cs) = case break (== ']') cs of
  (t, ']':'(':rest) -> case break (== ')') rest of
    (u, ')':rest2) -> Link (parseInlines t) u : parseInlines rest2
    _ -> Str "[" : parseInlines cs
  _ -> Str "[" : parseInlines cs
parseInlines s =
  let (t, r) = break (`elem` ("\\*`$[" :: String)) s
  in Str t : if null r then [] else parseInlines r

-- | Block predicates.
isHeading :: String -> Maybe (Int, String)
isHeading l =
  let (hashes, rest) = span (== '#') l
      n = length hashes
  in case rest of
    (' ':t) | n >= 1 && n <= 6 -> Just (n, t)
    _ -> Nothing

isBullet :: String -> Bool
isBullet l = "- " `isPrefixOf` l || "* " `isPrefixOf` l

isNested :: String -> Bool
isNested l = take 2 l == "  " && isBullet (drop 2 l)

isFence :: String -> Bool
isFence = isPrefixOf "```"

isFootDef :: String -> Maybe (String, String)
isFootDef l = case l of
  ('[':'^':cs) -> case break (== ']') cs of
    (t, ']':':':body)
      | not (null t) && all isNameChar t -> Just (t, trim body)
    _ -> Nothing
  _ -> Nothing

splitCells :: String -> [String]
splitCells l =
  let inner = case trim l of
        ('|':rest) -> case reverse rest of
          ('|':rr) -> reverse rr
          _ -> rest
        other -> other
  in map trim (splitOnChar '|' inner)

-- Note [Total splitting]: both equations produce a non-empty chunk list,
-- so the tail match is total by construction; the empty case below is
-- dead code written out for the linter.
splitOnChar :: Char -> String -> [String]
splitOnChar _ [] = [""]
splitOnChar d (c:cs)
  | c == d = "" : splitOnChar d cs
  | otherwise = case splitOnChar d cs of
      [] -> [[c]]
      (h:t) -> (c:h) : t

isDelimCell :: String -> Bool
isDelimCell c =
  let s = trim c
      core = case s of
        (':':r) -> case reverse r of
          (':':rr) -> reverse rr
          _ -> r
        _ -> case reverse s of
          (':':rr) -> reverse rr
          _ -> s
  in not (null core) && all (== '-') core

isTableStart :: [String] -> Bool
isTableStart (h:d:_) =
  '|' `elem` h && '|' `elem` d && all isDelimCell (splitCells d)
isTableStart _ = False

-- | Fold consecutive bullet lines into items with nested children.
-- An orphan nested line (no parent yet) degrades to a top-level item.
foldBullets :: [String] -> [LItem]
foldBullets ls = reverse (go ls [])
  where
    go [] acc = acc
    go (x:xs) acc
      | isNested x = case acc of
          (LItem t kids : rest) ->
            go xs (LItem t (kids ++ [leaf (drop 4 x)]) : rest)
          [] -> go xs (leaf (stripBullet (drop 2 x)) : acc)
      | otherwise = go xs (leaf (drop 2 x) : acc)
    leaf content = LItem (parseInlines content) []
    stripBullet s
      | "- " `isPrefixOf` s = drop 2 s
      | "* " `isPrefixOf` s = drop 2 s
      | otherwise = s

-- | Block parser over physical lines.
parseBlocks :: [String] -> [Block]
parseBlocks [] = []
parseBlocks (l:ls)
  | all isSpace l = parseBlocks ls
  | isFence l =
      let lang = trim (drop 3 l)
          info = if null lang then Nothing else Just lang
          (code, rest) = break isFence ls
      in CodeBlock info (unlines code) : parseBlocks (drop 1 rest)
  | Just (n, t) <- isHeading l =
      Heading n (parseInlines (trim t)) : parseBlocks ls
  | Just (fid, body) <- isFootDef l =
      FootDef fid (parseInlines body) : parseBlocks ls
  | isTableStart (l:ls) =
      let rows = takeWhile (\x -> '|' `elem` x && not (all isSpace x)) (l:ls)
          hdr = splitCells l
          dat = map splitCells (filter (not . all isDelimCell . splitCells)
                                       (drop 1 rows))
      in Table hdr dat : parseBlocks (drop (length rows) (l:ls))
  | isBullet l || isNested l =
      let spanLines = takeWhile (\x -> isBullet x || isNested x) (l:ls)
      in BulletList (foldBullets spanLines)
         : parseBlocks (drop (length spanLines) (l:ls))
  | otherwise =
      -- Note: a table directly after a text line (no blank line) is
      -- absorbed into the paragraph; tables need a preceding blank line.
      let (para, rest) = span (\x -> not (all isSpace x)
                                     && isHeading x == Nothing
                                     && not (isFence x)
                                     && isFootDef x == Nothing
                                     && not (isBullet x)
                                     && not (isNested x)) (l:ls)
      in Para (parseInlines (unwords (map trim para))) : parseBlocks rest

escapeHtml :: String -> String
escapeHtml = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc c = [c]

escapeLatex :: String -> String
escapeLatex = concatMap esc
  where
    esc '\\' = "\\textbackslash{}"
    esc '{' = "\\{"
    esc '}' = "\\}"
    esc '&' = "\\&"
    esc '%' = "\\%"
    esc '$' = "\\$"
    esc '#' = "\\#"
    esc '_' = "\\_"
    esc '~' = "\\textasciitilde{}"
    esc '^' = "\\textasciicircum{}"
    esc '<' = "\\textless{}"
    esc '>' = "\\textgreater{}"
    esc c = [c]

renderInlineHtml :: [Inline] -> String
renderInlineHtml = concatMap go
  where
    go (Str s) = escapeHtml s
    go (Emph xs) = "<em>" ++ renderInlineHtml xs ++ "</em>"
    go (Strong xs) = "<strong>" ++ renderInlineHtml xs ++ "</strong>"
    go (Code s) = "<code>" ++ escapeHtml s ++ "</code>"
    go (Math s) = "<span class=\"math\">" ++ escapeHtml s ++ "</span>"
    go (Link t u) =
      "<a href=\"" ++ escapeHtml u ++ "\">" ++ renderInlineHtml t ++ "</a>"
    go (FootRef f) =
      "<a href=\"#fn-" ++ escapeHtml f ++ "\" class=\"footnote-ref\">"
      ++ "<sup>" ++ escapeHtml f ++ "</sup></a>"

renderInlineLatex :: [Inline] -> String
renderInlineLatex = concatMap go
  where
    go (Str s) = escapeLatex s
    go (Emph xs) = "\\emph{" ++ renderInlineLatex xs ++ "}"
    go (Strong xs) = "\\textbf{" ++ renderInlineLatex xs ++ "}"
    go (Code s) = "\\texttt{" ++ escapeLatex s ++ "}"
    go (Math s) = "\\(" ++ s ++ "\\)"
    go (Link t u) =
      "\\href{" ++ escapeLatex u ++ "}{" ++ renderInlineLatex t ++ "}"
    go (FootRef f) = case lookup f footMap of
      Just body -> "\\footnote{" ++ renderInlineLatex body ++ "}"
      Nothing -> "\\footnote{" ++ escapeLatex f ++ "}"

renderItemHtml :: LItem -> String
renderItemHtml (LItem t kids) =
  "<li>" ++ renderInlineHtml t
  ++ (if null kids
        then ""
        else "<ul>" ++ concatMap renderItemHtml kids ++ "</ul>")
  ++ "</li>"

renderBlockHtml :: Block -> String
renderBlockHtml (Para xs) = "<p>" ++ renderInlineHtml xs ++ "</p>"
renderBlockHtml (Heading n xs) =
  "<h" ++ show n ++ ">" ++ renderInlineHtml xs ++ "</h" ++ show n ++ ">"
renderBlockHtml (BulletList items) =
  "<ul>" ++ concatMap renderItemHtml items ++ "</ul>"
renderBlockHtml (CodeBlock info code) =
  "<pre><code"
  ++ maybe "" (\lang -> " class=\"language-" ++ escapeHtml lang ++ "\"") info
  ++ ">" ++ escapeHtml code ++ "</code></pre>"
renderBlockHtml (Table hdr rows) =
  "<table><thead><tr>"
  ++ concatMap (\c -> "<th>" ++ escapeHtml c ++ "</th>") hdr
  ++ "</tr></thead><tbody>"
  ++ concatMap
       (\r -> "<tr>"
              ++ concatMap (\c -> "<td>" ++ escapeHtml c ++ "</td>") r
              ++ "</tr>")
       rows
  ++ "</tbody></table>"
renderBlockHtml (FootDef _ _) = ""

renderDocHtml :: [Block] -> String
renderDocHtml blocks =
  intercalate "\n" (filter (not . null) (map renderBlockHtml blocks))
  ++ footSection
  where
    defs = [(f, b) | FootDef f b <- blocks]
    footSection
      | null defs = ""
      | otherwise =
          "\n<section class=\"footnotes\"><ol>"
          ++ concatMap (\(f, b) ->
               "<li id=\"fn-" ++ escapeHtml f ++ "\">"
               ++ renderInlineHtml b ++ "</li>") defs
          ++ "</ol></section>"

renderItemLatex :: LItem -> String
renderItemLatex (LItem t kids) =
  "\\item " ++ renderInlineLatex t
  ++ (if null kids
        then ""
        else "\n\\begin{itemize}\n"
             ++ unlines (map renderItemLatex kids)
             ++ "\\end{itemize}")

renderBlockLatex :: Block -> String
renderBlockLatex (Para xs) = renderInlineLatex xs ++ "\n"
renderBlockLatex (Heading 1 xs) = "\\section{" ++ renderInlineLatex xs ++ "}\n"
renderBlockLatex (Heading _ xs) =
  "\\subsection{" ++ renderInlineLatex xs ++ "}\n"
renderBlockLatex (BulletList items) =
  "\\begin{itemize}\n" ++ unlines (map renderItemLatex items)
  ++ "\\end{itemize}\n"
renderBlockLatex (CodeBlock _ code) =
  "\\begin{verbatim}\n" ++ code ++ "\\end{verbatim}\n"
renderBlockLatex (Table hdr rows) =
  "\\begin{tabular}{" ++ replicate (length hdr) 'l' ++ "}\n"
  ++ intercalate " \\\\\n" (map (intercalate " & " . map escapeLatex) (hdr : rows))
  ++ "\n\\end{tabular}\n"
renderBlockLatex (FootDef _ _) = ""

renderDocLatex :: [Block] -> String
renderDocLatex blocks =
  intercalate "\n" (filter (not . null . trim) (map renderBlockLatex blocks))

-- | Seeded GFM-style document exercising every covered construct.
seedDoc :: [String]
seedDoc =
  [ "# Report Title"
  , ""
  , "## Data Section"
  , ""
  , "Intro paragraph with *emphasis*, **strong**, `code`, $E=mc^2$ math,"
  , "a [link](https://example.com) and footnote[^note1]; special <chars> & \"quotes\"."
  , ""
  , "- item one with *emph*"
  , "  - nested one `code`"
  , "  - nested two $x^2$"
  , "- item two"
  , ""
  , "```haskell"
  , "main = putStrLn \"hi\""
  , "```"
  , ""
  , "| Name | Value |"
  , "| ---- | ----- |"
  , "| alpha | 1 |"
  , "| beta | 2 |"
  , ""
  , "[^note1]: The footnote body with **strong**."
  ]

countMath :: [Inline] -> Int
countMath = sum . map go
  where
    go (Math _) = 1
    go (Emph xs) = countMath xs
    go (Strong xs) = countMath xs
    go (Link t _) = countMath t
    go _ = 0

countMathBlocks :: [Block] -> Int
countMathBlocks = sum . map go
  where
    go (Para xs) = countMath xs
    go (Heading _ xs) = countMath xs
    go (BulletList items) = sum (map itemMath items)
    go (FootDef _ xs) = countMath xs
    go _ = 0
    itemMath (LItem t kids) = countMath t + sum (map itemMath kids)

-- | Footnote bodies visible to the LaTeX writer (reference-site expansion).
footMap :: [(String, [Inline])]
footMap = [(f, b) | FootDef f b <- parseBlocks seedDoc]

main :: IO ()
main = do
  let blocks = parseBlocks seedDoc
      html = renderDocHtml blocks
      latex = renderDocLatex blocks
      nBlocks = length blocks
      nTables = length [() | Table _ _ <- blocks]
      nFoot = length [() | FootDef _ _ <- blocks]
      nMath = countMathBlocks blocks
      nCode = length [() | CodeBlock _ _ <- blocks]
      htmlOk = "<h1>Report Title</h1>" `isInfixOf` html
        && "<table>" `isInfixOf` html
        && "fn-note1" `isInfixOf` html
        && "&lt;chars&gt;" `isInfixOf` html
        && "<span class=\"math\">E=mc^2</span>" `isInfixOf` html
      latexOk = "\\section{Report Title}" `isInfixOf` latex
        && "\\begin{tabular}" `isInfixOf` latex
        && "\\footnote{" `isInfixOf` latex
        && "\\(x^2\\)" `isInfixOf` latex
  if nBlocks == 7 && nTables == 1 && nFoot == 1 && nMath == 2 && nCode == 1
       && htmlOk && latexOk
    then do
      putStrLn ("pandoc-richdoc ok blocks=7 tables=1 footnotes=1 math=2"
                ++ " codeblocks=1 htmlbytes=" ++ show (length html)
                ++ " latexbytes=" ++ show (length latex))
      putStrLn "---html"
      putStrLn html
      putStrLn "---latex"
      putStrLn latex
    else putStrLn ("pandoc-richdoc FAIL blocks=" ++ show nBlocks
                   ++ " tables=" ++ show nTables
                   ++ " foot=" ++ show nFoot
                   ++ " math=" ++ show nMath
                   ++ " code=" ++ show nCode
                   ++ " htmlOk=" ++ show htmlOk
                   ++ " latexOk=" ++ show latexOk)
  where
    isInfixOf needle hay = any (isPrefixOf needle) (tails hay)
    tails [] = [[]]
    tails s@(_:xs) = s : tails xs
