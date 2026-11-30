-- SPDX-License-Identifier: Apache-2.0
module Main where

import Data.Bits ((.&.), shiftR)
import Data.Char (isAlpha, isAlphaNum)
import Data.List (intercalate, sortBy)
import Data.Ord (comparing)

-- ---------------------------------------------------------------------------
-- ShellCheck kernel probe (base only): shell lexer + lint rules + JSON.
--
-- A real (if small) shell-script lexer and linter kernel in the style of
-- ShellCheck, restricted to a documented subset:
--
-- * SC2086: unquoted $NAME / ${NAME} expansion in an argument word.
--   Expansions inside double quotes, on assignment right-hand sides,
--   and the non-name forms ($1, $?, $@, ...) are out of scope.
-- * SC2006: legacy `...` command substitution (with inner text rescanned).
-- * SC2034: plain NAME=value assignment never referenced as $NAME /
--   ${NAME} anywhere in the same script. `export NAME=...` and bare
--   `export NAME` count as external use.
-- * SC2164: `cd <dir>` with no `||` / `&&` guard later on the same line.
--   Bare `cd` (no arguments) is clean.
-- * SC1073: fail-closed syntax diagnostic for unterminated single /
--   double quotes, backticks, $(...), ${...}, or empty/invalid ${}.
--   The offending line is dropped after the first syntax error; a
--   pending `cd` on that line is dropped with it.
--
-- Other documented limits: no backslash escapes (a backslash is an
-- ordinary character), no recursion into $(...) beyond one rescan of
-- the raw inner text, no ${...} operator inspection past the name,
-- one physical line at a time (no backslash-newline joining), and no
-- SC2154-style undefined-variable checks. Diagnostics are sorted by
-- (file, line, column, code) and rendered as compact deterministic
-- JSON with fixed key order.
-- ---------------------------------------------------------------------------

data Diag = Diag
  { dFile :: String
  , dLine :: Int
  , dCol :: Int
  , dCode :: String
  , dLevel :: String
  , dMsg :: String
  } deriving (Eq, Show)

-- | Lexer events produced by the line/fragment scanner.
data Event
  = EvExpand String Int Bool -- name, column of '$', quoted?
  | EvBacktick Int -- column of opening backtick
  | EvAssign String Int Bool -- name, column, exported?
  | EvUse String -- bare `export NAME` counts as external use
  | EvCdBad Int -- column of unguarded `cd`
  | EvSyntax Int -- column of the failed construct
  deriving (Eq, Show)

data Q = QN | QS | QD deriving (Eq)

data St = St
  { stQ :: Q
  , stQOpen :: Int -- column where the current quote opened
  , stExpect :: Bool -- next word is in command position
  , stExport :: Bool -- saw export/local/readonly/declare/typeset
  , stWord :: Maybe (Int, String) -- start column, reversed chars
  , stPrev :: Char -- last consumed char (word-start test only)
  , stCd :: Maybe Int -- column of pending `cd`
  , stCdArgs :: Int
  , stCdGuard :: Bool
  }

initSt :: St
initSt = St QN 0 True False Nothing '\n' Nothing 0 False

isNameStart :: Char -> Bool
isNameStart c = isAlpha c || c == '_'

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c == '_'

validName :: String -> Bool
validName [] = False
validName (c:cs) = isNameStart c && all isNameChar cs

assignName :: String -> Maybe String
assignName w = case break (== '=') w of
  (nm, '=':_) | validName nm -> Just nm
  _ -> Nothing

keywords :: [String]
keywords =
  ["if","then","else","elif","fi","while","until","do","done"
  ,"for","in","case","esac"]

exporters :: [String]
exporters = ["export","local","readonly","declare","typeset"]

-- | Record one finished word.
endWordEv :: St -> String -> Int -> (St, [Event])
endWordEv st w wcol
  | stExpect st =
      if w `elem` keywords
        then (st, [])
        else if w `elem` exporters
          then (st { stExport = True }, [])
          else case assignName w of
            Just nm ->
              (st, [EvAssign nm wcol (stExport st)])
            Nothing
              | w == "cd" ->
                  (st { stExpect = False, stExport = False
                      , stCd = Just wcol, stCdArgs = 0
                      , stCdGuard = False }, [])
              | stExport st && validName w ->
                  (st { stExpect = False }, [EvUse w])
              | otherwise ->
                  (st { stExpect = False, stExport = False }, [])
  | otherwise =
      case stCd st of
        Just _ -> (st { stCdArgs = stCdArgs st + 1 }, [])
        Nothing -> (st, [])

-- | Emit SC2164 for a pending unguarded `cd` with arguments.
finalizeCd :: St -> (St, [Event])
finalizeCd st = case stCd st of
  Just c | stCdArgs st > 0 && not (stCdGuard st) ->
    (st { stCd = Nothing, stCdArgs = 0, stCdGuard = False }, [EvCdBad c])
  _ -> (st { stCd = Nothing, stCdArgs = 0, stCdGuard = False }, [])

-- | Split raw text at the first '`': inner body and the rest after it.
splitBacktick :: String -> Maybe (String, String)
splitBacktick s = case break (== '`') s of
  (_, []) -> Nothing
  (inner, _:rest) -> Just (inner, rest)

-- | Split raw text after '$(...' at the matching ')': body and rest.
-- Depth counting is raw (quotes inside are not special): deterministic
-- and mirrored exactly by the Python reference oracle.
splitParen :: String -> Int -> String -> Maybe (String, String)
splitParen _ _ [] = Nothing
splitParen acc depth (x:xs)
  | x == '(' = splitParen (x:acc) (depth + 1) xs
  | x == ')' =
      if depth == 1
        then Just (reverse acc, xs)
        else splitParen (x:acc) (depth - 1) xs
  | otherwise = splitParen (x:acc) depth xs

-- | Scan one line (or one inner fragment) for lexer events.
-- Stops at the first unterminated quote/substitution (fail-closed).
scanTop :: String -> Int -> String -> Int -> [Event]
scanTop file lineNo text baseCol = finish (go initSt text baseCol)
  where
    finish (st, evs) =
      let (_, cdEvs) = finalizeCd st
          termEvs = case stQ st of
            QN -> []
            _ -> [EvSyntax (stQOpen st)]
      in evs ++ cdEvs ++ termEvs
    startW :: St -> Int -> Char -> St
    startW st col c = case stWord st of
      Nothing -> st { stWord = Just (col, [c]), stPrev = 'a' }
      Just (sc, rev) -> st { stWord = Just (sc, c:rev), stPrev = 'a' }
    endW :: St -> (St, [Event])
    endW st = case stWord st of
      Nothing -> (st { stPrev = ' ' }, [])
      Just (sc, rev) ->
        let (st1, evs) = endWordEv (st { stWord = Nothing }) (reverse rev) sc
        in (st1 { stPrev = ' ' }, evs)
    endWOp :: St -> Char -> Bool -> (St, [Event])
    endWOp st c isGuard =
      let (st1, e1) = case stWord st of
            Nothing -> (st, [])
            Just (sc, rev) ->
              endWordEv (st { stWord = Nothing }) (reverse rev) sc
          (st2, e2) = case (isGuard, stCd st1) of
            (True, Just _) -> finalizeCd (st1 { stCdGuard = True })
            _ -> finalizeCd st1
      in ((st2 { stExpect = True, stExport = False, stPrev = c }) , e1 ++ e2)
    -- redirection target follows: not command position
    endWRedir :: St -> Char -> (St, [Event])
    endWRedir st c =
      let (st1, e1) = case stWord st of
            Nothing -> (st, [])
            Just (sc, rev) ->
              endWordEv (st { stWord = Nothing }) (reverse rev) sc
          (st2, e2) = finalizeCd st1
      in ((st2 { stExpect = False, stExport = False, stPrev = c }), e1 ++ e2)
    doBt :: St -> String -> Int -> (St, [Event])
    doBt st after col = case splitBacktick after of
      Nothing -> (st, [EvSyntax col])
      Just (inner, rest) ->
        let innerEvs = scanTop file lineNo inner (col + 1)
            st1 = startW st col '`'
            newCol = col + 1 + length inner + 1
            (st2, evs) = go (st1 { stPrev = '`' }) rest newCol
        in (st2, EvBacktick col : innerEvs ++ evs)
    doDol :: St -> String -> Int -> (St, [Event])
    doDol st (_:rest) col = case rest of
      ('(':rs) -> case splitParen [] 1 rs of
        Nothing -> (st, [EvSyntax col])
        Just (inner, rest2) ->
          let innerEvs = scanTop file lineNo inner (col + 2)
              newCol = col + 2 + length inner + 1
              st1 = startW st col '$'
              (st2, evs) = go (st1 { stPrev = ')' }) rest2 newCol
          in (st2, innerEvs ++ evs)
      ('{':rs) -> case rs of
        (d:_) | isNameStart d ->
          let (nm, afterNm) = span isNameChar rs
          in case break (== '}') afterNm of
            (_, []) -> (st, [EvSyntax col])
            (_, _:rest2) ->
              let skipped = length afterNm - 1 - length rest2
                  newCol = col + 2 + length nm + skipped + 1
                  ev = EvExpand nm col (stQ st == QD)
                  st1 = startW st col '$'
                  (st2, evs) = go (st1 { stPrev = '}' }) rest2 newCol
              in (st2, ev:evs)
        _ ->
          case break (== '}') rs of
            (_, []) -> (st, [EvSyntax col])
            (_, _:rest2) ->
              let skipped = length rs - 1 - length rest2
                  newCol = col + 2 + skipped + 1
                  st1 = startW st col '$'
                  (st2, evs) = go (st1 { stPrev = '}' }) rest2 newCol
              in (st2, EvSyntax col : evs)
      (d:_) | isNameStart d ->
        let (nm, rest2) = span isNameChar rest
            ev = EvExpand nm col (stQ st == QD)
            st1 = startW st col '$'
            (st2, evs) = go (st1 { stPrev = 'a' }) rest2 (col + 1 + length nm)
        in (st2, ev:evs)
      _ ->
        go (startW st col '$') rest (col + 1)
    doDol st [] _ = (st, [])
    go :: St -> String -> Int -> (St, [Event])
    go st [] _ = case stWord st of
      Nothing -> (st, [])
      Just (sc, rev) ->
        endWordEv (st { stWord = Nothing }) (reverse rev) sc
    go st (c:cs) col = case stQ st of
      QS ->
        if c == '\''
          then go (st { stQ = QN, stPrev = '\'' }) cs (col + 1)
          else go (startW st col c) cs (col + 1)
      QD -> case c of
        '"' -> go (st { stQ = QN, stPrev = '"' }) cs (col + 1)
        '`' -> doBt st cs col
        '$' -> doDol st (c:cs) col
        _ -> go (startW st col c) cs (col + 1)
      QN -> case c of
        '\'' ->
          go (startW (st { stQ = QS, stQOpen = col }) col c) cs (col + 1)
        '"' ->
          go (startW (st { stQ = QD, stQOpen = col }) col c) cs (col + 1)
        ' ' -> let (st1, evs) = endW st
               in prepend evs (go st1 cs (col + 1))
        '\t' -> let (st1, evs) = endW st
                in prepend evs (go st1 cs (col + 1))
        '#' ->
          if stWord st == Nothing && stPrev st `elem` " \t\n;()|&"
            then (st, [])
            else go (startW st col c) cs (col + 1)
        ';' -> let (st1, evs) = endWOp st c False
               in prepend evs (go st1 cs (col + 1))
        '&' -> case cs of
          ('&':cs2) ->
            let (st1, evs) = endWOp st c True
            in prepend evs (go st1 cs2 (col + 2))
          _ ->
            let (st1, evs) = endWOp st c False
            in prepend evs (go st1 cs (col + 1))
        '|' -> case cs of
          ('|':cs2) ->
            let (st1, evs) = endWOp st c True
            in prepend evs (go st1 cs2 (col + 2))
          _ ->
            let (st1, evs) = endWOp st c False
            in prepend evs (go st1 cs (col + 1))
        '(' ->
          let (st1, evs) = endWOp st c False
          in prepend evs (go st1 cs (col + 1))
        ')' ->
          let (st1, evs) = endWOp st c False
          in prepend evs (go st1 cs (col + 1))
        '<' ->
          let (st1, evs) = endWRedir st c
          in prepend evs (go st1 cs (col + 1))
        '>' ->
          let (st1, evs) = endWRedir st c
          in prepend evs (go st1 cs (col + 1))
        '`' -> doBt st cs col
        '$' -> doDol st (c:cs) col
        _ -> go (startW st col c) cs (col + 1)
    prepend :: [Event] -> (St, [Event]) -> (St, [Event])
    prepend evs (st, rest) = (st, evs ++ rest)

msg2086 :: String
msg2086 = "Double quote to prevent globbing and word splitting."

msg2006 :: String
msg2006 = "Use $(...) notation instead of legacy backticks."

msg2034 :: String -> String
msg2034 nm = nm ++ " appears unused. Verify use (or export if used externally)."

msg2164 :: String
msg2164 = "Use 'cd ... || exit' or 'cd ... || return' in case cd fails."

msg1073 :: String
msg1073 = "Couldn't parse this script (unterminated quote or substitution)."

-- | Lint one script: events to diagnostics, then per-script SC2034.
lintScript :: String -> String -> [Diag]
lintScript file content = diags ++ unusedDiags
  where
    numbered = zip [1..] (lines content)
    tagged = concatMap
      (\(ln, txt) -> map (\e -> (ln, e)) (scanTop file ln txt 1)) numbered
    diags = concatMap toDiag tagged
    toDiag (ln, EvExpand _ col quoted) =
      [Diag file ln col "SC2086" "warning" msg2086 | not quoted]
    toDiag (ln, EvBacktick col) =
      [Diag file ln col "SC2006" "style" msg2006]
    toDiag (ln, EvCdBad col) =
      [Diag file ln col "SC2164" "warning" msg2164]
    toDiag (ln, EvSyntax col) =
      [Diag file ln col "SC1073" "error" msg1073]
    toDiag (_, EvAssign _ _ _) = []
    toDiag (_, EvUse _) = []
    assigns = [(nm, ln, col, ex) | (ln, EvAssign nm col ex) <- tagged]
    used = [nm | (_, EvExpand nm _ _) <- tagged]
      ++ [nm | (_, EvUse nm) <- tagged]
    unusedDiags =
      [Diag file ln col "SC2034" "warning" (msg2034 nm)
      | (nm, ln, col, ex) <- assigns, not ex, not (nm `elem` used)]

-- | Seeded fixture scripts (filenames are part of the JSON identity).
scripts :: [(String, String)]
scripts =
  [ ("args.sh", unlines
      [ "#!/bin/sh"
      , "file=\"$1\""
      , "echo $file"
      ])
  , ("cd.sh", unlines
      [ "#!/bin/sh"
      , "dir=\"/tmp/work\""
      , "cd \"$dir\" || exit 1"
      , "cd /tmp/stage"
      , "make"
      ])
  , ("clean.sh", unlines
      [ "#!/bin/sh"
      , "name=\"world\""
      , "echo \"hello $name\""
      , "cd \"$HOME\" || exit 1"
      , "out=$(echo \"$name\")"
      , "echo \"$out\""
      , "mode=\"fast\""
      , "export mode"
      ])
  , ("legacy.sh", unlines
      [ "#!/bin/sh"
      , "who=\"$1\""
      , "rev=`echo $who`"
      , "echo \"$rev\""
      ])
  , ("syntax.sh", unlines
      [ "#!/bin/sh"
      , "echo \"unterminated"
      , "echo `unterminated"
      , "echo ${unterminated"
      , "echo ${}"
      ])
  , ("unused.sh", unlines
      [ "#!/bin/sh"
      , "used=\"yes\""
      , "unused=\"no\""
      , "exported=\"maybe\""
      , "export seen=\"also yes\""
      , "echo \"$used\""
      , "echo \"$seen\""
      ])
  ]

-- | All seeded diagnostics, sorted by (file, line, column, code).
lintAll :: [Diag]
lintAll = sortBy
  (comparing (\d -> (dFile d, dLine d, dCol d, dCode d)))
  (concatMap (uncurry lintScript) scripts)

hexDigit :: Int -> Char
hexDigit n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '?'

hex4 :: Int -> String
hex4 n =
  [ hexDigit ((n `shiftR` 12) .&. 15)
  , hexDigit ((n `shiftR` 8) .&. 15)
  , hexDigit ((n `shiftR` 4) .&. 15)
  , hexDigit (n .&. 15)
  ]

escJson :: String -> String
escJson = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
      | c < ' ' = "\\u" ++ hex4 (fromEnum c)
      | otherwise = [c]

diagJson :: Diag -> String
diagJson d =
  "{\"code\":" ++ js (dCode d)
  ++ ",\"file\":" ++ js (dFile d)
  ++ ",\"line\":" ++ show (dLine d)
  ++ ",\"col\":" ++ show (dCol d)
  ++ ",\"level\":" ++ js (dLevel d)
  ++ ",\"message\":" ++ js (dMsg d) ++ "}"
  where
    js s = "\"" ++ escJson s ++ "\""

jsonOf :: [Diag] -> String
jsonOf ds = "[" ++ intercalate "," (map diagJson ds) ++ "]"

-- | Pinned (file, line, column, code) identity of every seeded diagnostic.
expectedTuples :: [(String, Int, Int, String)]
expectedTuples =
  [ ("args.sh", 3, 6, "SC2086")
  , ("cd.sh", 4, 1, "SC2164")
  , ("legacy.sh", 3, 5, "SC2006")
  , ("legacy.sh", 3, 11, "SC2086")
  , ("syntax.sh", 2, 6, "SC1073")
  , ("syntax.sh", 3, 6, "SC1073")
  , ("syntax.sh", 4, 6, "SC1073")
  , ("syntax.sh", 5, 6, "SC1073")
  , ("unused.sh", 3, 1, "SC2034")
  , ("unused.sh", 4, 1, "SC2034")
  ]

countCode :: String -> [Diag] -> Int
countCode c = length . filter ((== c) . dCode)

main :: IO ()
main = do
  let diags = lintAll
      actual = map (\d -> (dFile d, dLine d, dCol d, dCode d)) diags
      okCounts = countCode "SC2086" diags == 2
        && countCode "SC2006" diags == 1
        && countCode "SC2034" diags == 2
        && countCode "SC2164" diags == 1
        && countCode "SC1073" diags == 4
  if actual == expectedTuples && okCounts
    then do
      putStrLn "shellcheck-lint ok scripts=6 diagnostics=10 sc2086=2 sc2006=1 sc2034=2 sc2164=1 syntax=4"
      putStrLn (jsonOf diags)
    else putStrLn ("shellcheck-lint FAIL got=" ++ show actual)
