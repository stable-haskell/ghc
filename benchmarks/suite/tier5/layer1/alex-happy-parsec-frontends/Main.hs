{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 5: alex-happy-parsec-frontends (Layer 1).
-- Lex and parse a deterministic generated .cabal-style corpus into
-- identical ASTs through two frontends selected by --variant:
--   table-driven : hand-written Array table-driven DFA lexer plus a
--                  runtime-constructed SLR(1) shift-reduce LR parser
--                  driven by ACTION/GOTO arrays;
--   parsec        : a Text.Parsec combinator frontend.
-- The runner verifies AST(table-driven) == AST(parsec) by comparing
-- checksums across variants for the same seed.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Data.Array (Array, array, (!))
import qualified Data.ByteString.Char8 as BSC
import Data.Char (ord)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Text.Parsec (Parsec, eof, many, many1, parse, try, (<|>))
import Text.Parsec.Char (alphaNum, char, newline, noneOf, oneOf, string)

-- Shared AST ----------------------------------------------------------------

data Pkg = Pkg
  { pkgName :: !String
  , pkgVersion :: !String
  , pkgStanzas :: ![Stanza]
  } deriving (Eq, Show)

data Stanza
  = SLib ![Field]
  | SExe !String ![Field]
  deriving (Eq, Show)

data Field = Field !String !String
  deriving (Eq, Show)

mkPkg :: [(String, String)] -> [Stanza] -> Pkg
mkPkg hs ss =
  Pkg
    { pkgName = maybe "" id (lookup "name" hs)
    , pkgVersion = maybe "" id (lookup "version" hs)
    , pkgStanzas = ss
    }

trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

digestPkg :: Pkg -> Int
digestPkg p = foldl' (\a c -> a * 31 + ord c) 0 (show p)

-- Deterministic corpus -------------------------------------------------------

exeNames :: [String]
exeNames = ["prog", "tool", "bench", "spec", "daemon"]

genSpec :: Int -> Int -> String
genSpec idx seed = unlines (top ++ lib ++ concatMap (mkExe idx seed) [0 .. 2])
  where
    top =
      [ "name: pkg-" ++ show idx
      , "version: 1." ++ show (seed `mod` 7) ++ "." ++ show (idx `mod` 13)
      ]
    depOn = "base >= 4 && < 5, containers >= 0.6, pkg-" ++ show ((idx + seed) `mod` (idx + 1)) ++ " >= 1.0"
    lib =
      [ "library"
      , "  build-depends: " ++ depOn
      , "  exposed-modules: " ++ mods
      , "  default-language: Haskell2010"
      ]
    mods = concatMap (\(i :: Int, m) -> (if i == 0 then "" else ", ") ++ m) (zip [0 ..] modList)
    modList = ["Pkg" ++ show idx ++ ".M" ++ show (j :: Int) | j <- [0 .. 7]]
    mkExe i s e =
      [ "executable " ++ exeNames !! (e `mod` length exeNames) ++ "-" ++ show i ++ "-" ++ show e
      , "  main-is: Main" ++ show e ++ ".hs"
      , "  hs-source-dirs: app-" ++ show ((i + e + s) `mod` 5)
      , "  build-depends: base >= 4 && < 5, pkg-" ++ show i ++ " >= 1." ++ show (s `mod` 7)
      ]

-- Table-driven DFA lexer -----------------------------------------------------
-- Char classes: 0 newline, 1 blank, 2 colon, 3 letter, 4 wordchar,
-- 5 restchar, 6 invalid. The transition table alone selects the next
-- state; the driver interprets (state, class) pairs to emit tokens.

classOf :: Char -> Int
classOf c
  | c == '\n' = 0
  | c == ' ' || c == '\t' = 1
  | c == ':' = 2
  | ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') = 3
  | ('0' <= c && c <= '9') || c `elem` ("-_.+/" :: String) = 4
  | ord c < 128 = 5
  | otherwise = 6

dfaTrans :: Array (Int, Int) Int
dfaTrans = array ((0, 0), (7, 6)) [((s, c), entry s c) | s <- [0 .. 7], c <- [0 .. 6]]
  where
    err = -1
    entry 0 0 = 0
    entry 0 1 = 1
    entry 0 3 = 2
    entry 0 _ = err
    entry 1 0 = 0
    entry 1 1 = 1
    entry 1 3 = 2
    entry 1 _ = err
    entry 2 2 = 3
    entry 2 1 = 4
    entry 2 0 = 0
    entry 2 3 = 2
    entry 2 4 = 2
    entry 2 _ = err
    entry 3 1 = 3
    entry 3 0 = err
    entry 3 _ = 5
    entry 4 0 = 0
    entry 4 1 = 4
    entry 4 2 = 3
    entry 4 3 = 6
    entry 4 4 = 6
    entry 4 _ = err
    entry 5 0 = 0
    entry 5 _ = 5
    entry 6 0 = 0
    entry 6 1 = 7
    entry 6 3 = 6
    entry 6 4 = 6
    entry 6 _ = err
    entry 7 0 = 0
    entry 7 1 = 7
    entry 7 _ = err
    entry _ _ = err

data Tok
  = TKName
  | TKVersion
  | TKLib
  | TKExe
  | TId !String
  | TRange !String
  | TNL
  | TInd
  | TEOF
  deriving (Eq, Show)

classifyWord :: Bool -> String -> Tok
classifyWord indented w
  | not indented =
      case w of
        "name" -> TKName
        "version" -> TKVersion
        "library" -> TKLib
        "executable" -> TKExe
        _ -> TId w
  | otherwise = TId w

-- Lexer driver state: DFA state, indent flag, pending word chars,
-- pending rest chars, emitted tokens (reversed).
lexDfa :: String -> [Tok]
lexDfa input = finish (go 0 False [] [] [] input)
  where
    go !st !ind !word !rest !toks cs =
      case cs of
        [] -> (st, ind, word, rest, toks)
        (c : more) ->
          let cls = classOf c
              nx = dfaTrans ! (st, cls)
           in if nx == -1
                then error ("table-driven: lexer stuck in state " ++ show st ++ " on " ++ show c)
                else case (st, cls) of
                       (0, 0) -> go nx False [] [] (TNL : toks) more
                       (0, 1) -> go nx False [] [] toks more
                       (0, 3) -> go nx False [c] [] toks more
                       (1, 0) -> go nx False [] [] (TNL : toks) more
                       (1, 1) -> go nx True [] [] toks more
                       (1, 3) -> go nx True [c] [] (TInd : toks) more
                       (2, 0) -> go nx False [] [] (TNL : classifyWord ind (reverse word) : toks) more
                       (2, 1) -> go nx ind [] [] (classifyWord ind (reverse word) : toks) more
                       (2, 2) -> go nx ind [] [] (classifyWord ind (reverse word) : toks) more
                       (2, _) -> go nx ind (c : word) [] toks more
                       (3, 1) -> go nx ind [] [] toks more
                       (3, _) -> go nx ind [] [c] toks more
                       (4, 0) -> go nx False [] [] (TNL : toks) more
                       (4, 1) -> go nx ind [] [] toks more
                       (4, 2) -> go nx ind [] [] toks more
                       (4, _) -> go nx ind [c] [] toks more
                       (5, 0) -> go nx False [] [] (TNL : TRange (trim (reverse rest)) : toks) more
                       (5, _) -> go nx ind [] (c : rest) toks more
                       (6, 0) -> go nx False [] [] (TNL : TId (reverse word) : toks) more
                       (6, 1) -> go nx ind [] [] (TId (reverse word) : toks) more
                       (6, _) -> go nx ind (c : word) [] toks more
                       (7, 0) -> go nx False [] [] (TNL : toks) more
                       (7, 1) -> go nx ind [] [] toks more
                       _ -> error ("table-driven: bad driver case " ++ show (st, cls))
    finish (st, ind, word, rest, toks) =
      case st of
        0 -> reverse (TEOF : toks)
        1 -> reverse (TEOF : TNL : toks)
        2 -> reverse (TEOF : TNL : classifyWord ind (reverse word) : toks)
        4 -> reverse (TEOF : TNL : toks)
        5 -> reverse (TEOF : TNL : TRange (trim (reverse rest)) : toks)
        6 -> reverse (TEOF : TNL : TId (reverse word) : toks)
        7 -> reverse (TEOF : TNL : toks)
        _ -> error ("table-driven: truncated input in state " ++ show st)

-- SLR(1) grammar ---------------------------------------------------------------
-- Terminals: 0 KName, 1 KVersion, 2 KLib, 3 KExe, 4 Ident, 5 VRange,
-- 6 Newline, 7 Indent, 8 EOF. Nonterminals: 0 File, 1 Heads, 2 Head,
-- 3 Stanzas, 4 Stanza, 5 Fields, 6 Field, 7 Aug(start).

type Term = Int
type NT = Int
type Sym = Either Term NT

grammar :: [(NT, [Sym])]
grammar =
  [ (0, [Right 1, Right 3])
  , (1, [Right 2])
  , (1, [Right 1, Right 2])
  , (2, [Left 0, Left 5, Left 6])
  , (2, [Left 1, Left 5, Left 6])
  , (3, [Right 4])
  , (3, [Right 3, Right 4])
  , (4, [Left 2, Left 6, Right 5])
  , (4, [Left 3, Left 4, Left 6, Right 5])
  , (5, [Right 6])
  , (5, [Right 5, Right 6])
  , (6, [Left 7, Left 4, Left 5, Left 6])
  , (7, [Right 0])
  ]

type Item = (Int, Int) -- (rule index, dot position)

closeItems :: [(NT, [Sym])] -> [Item] -> [Item]
closeItems rules = go . sort . nub
  where
    go items =
      let more =
            [ (r, 0)
            | (ri, dot) <- items
            , let rhs = snd (rules !! ri)
            , dot < length rhs
            , Right nt <- [rhs !! dot]
            , (r, _) <- zip [0 ..] rules
            , fst (rules !! r) == nt
            ]
          items1 = sort (nub (items ++ more))
       in if length items1 == length items then items else go items1

gotoItems :: [(NT, [Sym])] -> [Item] -> Sym -> [Item]
gotoItems rules items sym =
  closeItems rules [(ri, dot + 1) | (ri, dot) <- items, dot < length (snd (rules !! ri)), (snd (rules !! ri) !! dot) == sym]

allSyms :: [Sym]
allSyms = map Left [0 .. 8] ++ map Right [0 .. 7]

buildCollection :: [(NT, [Sym])] -> [[Item]]
buildCollection rules = go [start] Map.empty
  where
    start = closeItems rules [(length rules - 1, 0)]
    go states seen
      | length states == Map.size seen = states
      | otherwise =
          let current = states !! Map.size seen
              seen1 = Map.insert current (Map.size seen) seen
              nexts =
                [ g
                | sym <- allSyms
                , let g = gotoItems rules current sym
                , not (null g)
                , not (Map.member g seen1)
                ]
              states1 = states ++ filter (`notElem` states) nexts
           in go states1 seen1

firstOf :: [(NT, [Sym])] -> Sym -> [Term]
firstOf rules = go []
  where
    go _ (Left t) = [t]
    go vis (Right nt)
      | nt `elem` vis = []
      | otherwise = nub (concat [go (nt : vis) r0 | (lhs, r0 : _) <- rules, lhs == nt])

followSets :: [(NT, [Sym])] -> Map.Map NT [Term]
followSets rules = fixpoint initial
  where
    initial = Map.fromList [(nt, if nt == 7 then [8] else []) | nt <- [0 .. 7]]
    fixpoint m =
      let m1 = foldl' addRule m rules
          addRule acc (lhs, rhs) = foldl' (addPos lhs rhs) acc [0 .. length rhs - 1]
          addPos lhs rhs acc i =
            case rhs !! i of
              Left _ -> acc
              Right b ->
                let rest = drop (i + 1) rhs
                    firsts = nub (concatMap (firstOf rules) (take 1 rest))
                    acc1 = Map.insertWith (\nw old -> nub (nw ++ old)) b firsts acc
                 in if null rest
                      then Map.insertWith (\nw old -> nub (nw ++ old)) b (acc Map.! lhs) acc1
                      else acc1
       in if m1 == m then m else fixpoint m1

-- ACTION encoding: 0 error, positive s+1 shift to s, negative -(r+1)
-- reduce rule r, -1000 accept.
data Tables = Tables
  { actionArr :: !(Array (Int, Int) Int)
  , gotoArr :: !(Array (Int, Int) Int)
  }

buildTables :: Tables
buildTables = Tables action gotoA
  where
    rules = grammar
    coll = buildCollection rules
    stateOf items = case [i | (i, st) <- zip [0 ..] coll, st == items] of
      (i : _) -> i
      [] -> error "table-driven: state missing from collection"
    follows = followSets rules
    shifts =
      [ ((si, t), stateOf g + 1)
      | (si, st) <- zip [0 ..] coll
      , t <- [0 .. 8]
      , let g = gotoItems rules st (Left t)
      , not (null g)
      ]
    reduces =
      [ ((si, t), -(ri + 1))
      | (si, st) <- zip [0 ..] coll
      , (ri, dot) <- st
      , ri /= length rules - 1
      , dot == length (snd (rules !! ri))
      , t <- follows Map.! fst (rules !! ri)
      ]
    accepts =
      [ ((si, 8), -1000)
      | (si, st) <- zip [0 ..] coll
      , (length rules - 1, 1) `elem` st
      ]
    checkConflicts =
      let keys = map fst (shifts ++ reduces ++ accepts)
       in if length keys /= length (nub keys)
            then error "table-driven: ACTION conflict; grammar is not SLR(1)"
            else ()
    action =
      checkConflicts `seq`
        array
        ((0, 0), (length coll - 1, 8))
        ([((s, t), 0) | s <- [0 .. length coll - 1], t <- [0 .. 8]] ++ shifts ++ reduces ++ accepts)
    gotoA =
      array
        ((0, 0), (length coll - 1, 7))
        [((si, nt), maybe (-1) id (lookupGoto si nt)) | si <- [0 .. length coll - 1], nt <- [0 .. 7]]
    lookupGoto si nt =
      let g = gotoItems rules (coll !! si) (Right nt)
       in if null g then Nothing else Just (stateOf g)

data AVal
  = AStr !String
  | AHead !(String, String)
  | AHeads ![(String, String)]
  | AField !Field
  | AFields ![Field]
  | AStanza !Stanza
  | AStanzas ![Stanza]
  | AFile !Pkg

tokTerm :: Tok -> (Term, String)
tokTerm TKName = (0, "")
tokTerm TKVersion = (1, "")
tokTerm TKLib = (2, "")
tokTerm TKExe = (3, "")
tokTerm (TId s) = (4, s)
tokTerm (TRange s) = (5, s)
tokTerm TNL = (6, "")
tokTerm TInd = (7, "")
tokTerm TEOF = (8, "")

applyRule :: Int -> [AVal] -> AVal
applyRule 0 [AHeads hs, AStanzas ss] = AFile (mkPkg hs ss)
applyRule 1 [AHead h] = AHeads [h]
applyRule 2 [AHeads hs, AHead h] = AHeads (hs ++ [h])
applyRule 3 [_, AStr v, _] = AHead ("name", v)
applyRule 4 [_, AStr v, _] = AHead ("version", v)
applyRule 5 [AStanza s] = AStanzas [s]
applyRule 6 [AStanzas ss, AStanza s] = AStanzas (ss ++ [s])
applyRule 7 [_, _, AFields fs] = AStanza (SLib fs)
applyRule 8 [_, AStr nm, _, AFields fs] = AStanza (SExe nm fs)
applyRule 9 [AField f] = AFields [f]
applyRule 10 [AFields fs, AField f] = AFields (fs ++ [f])
applyRule 11 [_, AStr fn, AStr v, _] = AField (Field fn v)
applyRule 12 [AFile p] = AFile p
applyRule r _ = error ("table-driven: bad reduce " ++ show r)

parseTable :: Tables -> [Tok] -> Pkg
parseTable tabs = go [0] [] . map tokTerm
  where
    go (st : sts) vals ((t, s) : more) =
      let a = actionArr tabs ! (st, t)
       in if a == -1000
            then case (vals, more) of
                   ([AFile p], []) -> p
                   _ -> error "table-driven: accept with bad stack"
            else
              if a > 0
                then go (a - 1 : st : sts) (AStr s : vals) more
                else
                  if a == 0
                    then error ("table-driven: parse error in state " ++ show st ++ " on terminal " ++ show t)
                    else
                      let r = -a - 1
                          k = length (snd (grammar !! r))
                          popped = take k vals
                          rest = drop k vals
                          node = applyRule r (reverse popped)
                          sts1 = drop k (st : sts)
                       in case sts1 of
                            [] -> error "table-driven: empty state stack"
                            (stTop : _) ->
                              let next = gotoArr tabs ! (stTop, fst (grammar !! r))
                               in if next < 0
                                    then error "table-driven: missing goto"
                                    else go (next : sts1) (node : rest) ((t, s) : more)
    go _ _ _ = error "table-driven: stack underflow"

-- Parsec combinator frontend ---------------------------------------------------

type P = Parsec String ()

pIdent :: P String
pIdent = many1 (alphaNum <|> oneOf "-_.")

pRestOfLine :: P String
pRestOfLine = trim <$> many (noneOf "\n") <* newline

pHead :: P (String, String)
pHead = do
  k <- try (string "name" >> return "name") <|> (string "version" >> return "version")
  _ <- char ':'
  _ <- many (char ' ')
  v <- pRestOfLine
  return (k, v)

pField :: P Field
pField = do
  _ <- many1 (char ' ')
  fn <- pIdent
  _ <- many (char ' ')
  _ <- char ':'
  _ <- many (char ' ')
  v <- pRestOfLine
  return (Field fn v)

pStanza :: P Stanza
pStanza =
  (try (string "library" >> newline) >> (SLib <$> many1 pField))
    <|> ( do
            _ <- string "executable"
            _ <- char ' '
            nm <- pIdent
            _ <- newline
            fs <- many1 pField
            return (SExe nm fs)
        )

pPkg :: P Pkg
pPkg = do
  hs <- many1 (try pHead)
  ss <- many1 pStanza
  _ <- eof
  return (mkPkg hs ss)

parseParsec :: String -> Pkg
parseParsec s =
  case parse pPkg "" s of
    Left e -> error ("parsec: parse failed: " ++ show e)
    Right p -> p

-- Kernel ----------------------------------------------------------------------

parseOneTable :: Tables -> String -> Pkg
parseOneTable tabs spec = parseTable tabs (lexDfa (BSC.unpack (BSC.pack spec)))

kernel :: Tables -> Int -> String -> Int -> Int
kernel tabs nFiles variant seed =
  let specs = [genSpec i seed | i <- [0 .. nFiles - 1]]
      pkgs =
        case variant of
          "parsec" -> map parseParsec specs
          _ -> map (parseOneTable tabs) specs
      namesOk = length (filter (not . null . pkgName) pkgs) == nFiles
      digest = foldl' (\a p -> mix a (digestPkg p)) 0 pkgs
   in if not namesOk || length pkgs /= nFiles
        then error "frontends: package count mismatch"
        else fromIntegral (maskResult digest)

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nFiles = getParam params "files" 200 10
      variant = maybe "table-driven" id (lookup "variant" (pExtra params))
      !_ = (nFiles, variant)
      tabs = buildTables
  pure (\seed -> pure $! kernel tabs nFiles variant seed)

main :: IO ()
main = runBenchmark "alex-happy-parsec-frontends" prepare
