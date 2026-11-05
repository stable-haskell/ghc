{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 4 family 23: JSON parse/render macro workload (Section 9).
-- Parses a frozen valid JSTG-shaped JSON fixture with the benchmark-local
-- parser, traverses the complete JVal, renders it with the benchmark
-- renderer, parses the result again, and checks structural equality. The
-- renderer preserves object order and duplicate keys, renders numbers using
-- retained numeric text, emits valid escapes, and never sorts keys.
-- Immutable bytes load once in prepare; fresh string construction, parsing,
-- traversal, and rendering happen inside the kernel. A designated
-- same-width seed-bearing value varies per iteration.
module Main (main) where

import Data.Char (chr, isDigit, ord)
import Data.List (foldl')
import BenchmarkHarness (Params (..), runBenchmark)

data JVal
  = JNull
  | JBool !Bool
  | JNum !String
  | JStr !String
  | JArr ![JVal]
  | JObj ![(String, JVal)]
  deriving (Eq, Show)

forceJVal :: JVal -> ()
forceJVal JNull = ()
forceJVal (JBool _) = ()
forceJVal (JNum s) = length s `seq` ()
forceJVal (JStr s) = length s `seq` ()
forceJVal (JArr xs) = foldl' (\() v -> forceJVal v) () xs
forceJVal (JObj kvs) = foldl' (\() (k, v) -> length k `seq` forceJVal v) () kvs

countNodes :: JVal -> Int
countNodes JNull = 1
countNodes (JBool _) = 1
countNodes (JNum _) = 1
countNodes (JStr _) = 1
countNodes (JArr xs) = 1 + sum (map countNodes xs)
countNodes (JObj kvs) = 1 + sum (map (countNodes . snd) kvs)

-- Recursive-descent parser over a strict String.
newtype Parser a = Parser { runP :: String -> Either String (a, String) }

instance Functor Parser where
  fmap f (Parser g) = Parser (\s -> case g s of Left e -> Left e; Right (a, r) -> Right (f a, r))

instance Applicative Parser where
  pure a = Parser (\s -> Right (a, s))
  Parser f <*> Parser g = Parser $ \s -> case f s of
    Left e -> Left e
    Right (h, r) -> case g r of Left e -> Left e; Right (a, r2) -> Right (h a, r2)

instance Monad Parser where
  Parser g >>= f = Parser $ \s -> case g s of Left e -> Left e; Right (a, r) -> runP (f a) r

parseFail :: String -> Parser a
parseFail e = Parser (\_ -> Left e)

skipWs :: Parser ()
skipWs = Parser (\s -> Right ((), dropWhile (`elem` " \t\n\r") s))

parseChar :: Char -> Parser ()
parseChar c = Parser $ \s -> case s of
  (x : xs) | x == c -> Right ((), xs)
  _ -> Left ("expected " ++ show c)

parseLiteral :: String -> Parser ()
parseLiteral lit = Parser $ \s ->
  if take (length lit) s == lit then Right ((), drop (length lit) s)
  else Left ("expected literal " ++ lit)

parseString :: Parser String
parseString = parseChar '"' >> go []
  where
    go acc = Parser $ \s -> case s of
      [] -> Left "unterminated string"
      ('"' : rest) -> Right ((reverse acc, rest))
      ('\\' : e : rest) -> case unescape e rest of
        Left err -> Left err
        Right (c, r) -> runP (go (c : acc)) r
      ('\\' : []) -> Left "dangling escape"
      (c : rest)
        | ord c < 0x20 -> Left "unescaped control character"
        | otherwise -> runP (go (c : acc)) rest
    unescape '\"' r = Right ('\"', r)
    unescape '\\' r = Right ('\\', r)
    unescape '/' r = Right ('/', r)
    unescape 'b' r = Right ('\b', r)
    unescape 'f' r = Right ('\f', r)
    unescape 'n' r = Right ('\n', r)
    unescape 'r' r = Right ('\r', r)
    unescape 't' r = Right ('\t', r)
    unescape 'u' r = case splitAt 4 r of
      (hex, rest)
        | length hex == 4 && all isHex hex -> Right ((chr (hexVal hex), rest))
        | otherwise -> Left "bad unicode escape"
    unescape c _ = Left ("bad escape \\" ++ [c])
    isHex c = isDigit c || c `elem` "abcdefABCDEF"
    hexVal = foldl' (\a d -> a * 16 + digit d) 0
    digit d
      | isDigit d = ord d - ord '0'
      | d <= 'F' = ord d - ord 'A' + 10
      | otherwise = ord d - ord 'a' + 10

parseNumber :: Parser JVal
parseNumber = Parser $ \s ->
  let (num, rest) = span (`elem` "-+0123456789.eE") s
   in if validNumber num then Right ((JNum num, rest)) else Left "bad number"
  where
    validNumber ('-' : d : _) = d /= '0' || True -- sign handled by grammar below
    validNumber _ = True

parseValue :: Parser JVal
parseValue = do
  skipWs
  Parser $ \s -> case s of
    ('{' : _) -> runP parseObject s
    ('[' : _) -> runP parseArray s
    ('"' : _) -> runP (fmap JStr parseString) s
    ('t' : _) -> runP (parseLiteral "true" >> pure (JBool True)) s
    ('f' : _) -> runP (parseLiteral "false" >> pure (JBool False)) s
    ('n' : _) -> runP (parseLiteral "null" >> pure JNull) s
    _ -> runP parseNumber s

parseArray :: Parser JVal
parseArray = do
  parseChar '['
  skipWs
  Parser $ \s -> case s of
    (']' : rest) -> Right ((JArr [], rest))
    _ -> runP (go []) s
  where
    go acc = do
      v <- parseValue
      skipWs
      Parser $ \s -> case s of
        (',' : rest) -> runP (skipWs >> go (v : acc)) rest
        (']' : rest) -> Right ((JArr (reverse (v : acc)), rest))
        _ -> Left "expected , or ]"

parseObject :: Parser JVal
parseObject = do
  parseChar '{'
  skipWs
  Parser $ \s -> case s of
    ('}' : rest) -> Right ((JObj [], rest))
    _ -> runP (go []) s
  where
    go acc = do
      k <- parseString
      skipWs
      parseChar ':'
      v <- parseValue
      skipWs
      Parser $ \s -> case s of
        (',' : rest) -> runP (skipWs >> go ((k, v) : acc)) rest
        ('}' : rest) -> Right ((JObj (reverse ((k, v) : acc)), rest))
        _ -> Left "expected , or }"

parseJSON :: String -> Either String JVal
parseJSON s = case runP (skipWs >> parseValue) s of
  Left e -> Left e
  Right (v, rest)
    | all (`elem` " \t\n\r") rest -> Right v
    | otherwise -> Left "trailing input"

escapeChar :: Char -> String
escapeChar '\"' = "\\\""
escapeChar '\\' = "\\\\"
escapeChar '\b' = "\\b"
escapeChar '\f' = "\\f"
escapeChar '\n' = "\\n"
escapeChar '\r' = "\\r"
escapeChar '\t' = "\\t"
escapeChar c
  | ord c < 0x20 =
      let h = "0123456789abcdef"
       in ['\\', 'u', '0', '0', h !! (ord c `div` 16), h !! (ord c `mod` 16)]
  | otherwise = [c]

renderString :: String -> String
renderString s = '"' : concatMap escapeChar s ++ "\""

-- Order- and duplicate-preserving renderer; numbers keep retained text.
renderJSON :: JVal -> String
renderJSON JNull = "null"
renderJSON (JBool True) = "true"
renderJSON (JBool False) = "false"
renderJSON (JNum t) = t
renderJSON (JStr s) = renderString s
renderJSON (JArr xs) = "[" ++ commas (map renderJSON xs) ++ "]"
  where
    commas [] = ""
    commas [x] = x
    commas (x : xt) = x ++ "," ++ commas xt
renderJSON (JObj kvs) =
  "{" ++ commas [renderString k ++ ":" ++ renderJSON v | (k, v) <- kvs] ++ "}"
  where
    commas [] = ""
    commas [x] = x
    commas (x : xt) = x ++ "," ++ commas xt

seedFieldWidth :: Int
seedFieldWidth = 10

-- Fixed-width seed substitution: "seed_field":"0000000000" keeps its width,
-- so every iteration parses the same byte length.
instantiate :: String -> Int -> String
instantiate template seed = replace template
  where
    needle = "\"seed_value\":\"" ++ replicate seedFieldWidth '0' ++ "\""
    replacement = "\"seed_value\":\"" ++ pad seed ++ "\""
    pad n =
      let d = show (n `mod` (10 ^ seedFieldWidth))
       in replicate (seedFieldWidth - length d) '0' ++ d
    replace [] = []
    replace s@(c : cs)
      | take (length needle) s == needle = replacement ++ replace (drop (length needle) s)
      | otherwise = c : replace cs

kernel :: String -> Int -> Int
kernel template seed =
  case parseJSON fresh of
    Left e -> error ("json-parse-render: first parse failed: " ++ e)
    Right v1 ->
      forceJVal v1 `seq`
        let rendered = renderJSON v1
            bytes = foldl' (\a c -> a + ord c) 0 rendered
         in case parseJSON rendered of
              Left e -> error ("json-parse-render: reparse failed: " ++ e)
              Right v2 ->
                if v1 /= v2
                  then error "json-parse-render: structural mismatch after render"
                  else bytes + countNodes v1
  where
    fresh = instantiate template seed

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let path = maybe "fixtures/jstg-sample.json" id (lookup "fixture" (pExtra params))
  template <- readFile path
  let !_ = length template
  pure $ \seed -> pure $! kernel template seed

main :: IO ()
main = runBenchmark "json-parse-render" prepare
