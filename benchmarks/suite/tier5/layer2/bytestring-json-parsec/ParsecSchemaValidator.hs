-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family bytestring-json-parsec (Layer 2): a Text.Parsec
-- (String-stream, boot parsec library) JSON parser producing the same
-- JsonAst type as the ByteString scanner, plus a typed schema
-- validator for package-index records, and a structural diff and
-- scalar-path query engine. Number decoding uses the same
-- (mantissa, exponent) convention as ByteStringScanner so both
-- frontends agree exactly.
module ParsecSchemaValidator
  ( parseJson
  , FieldType (..)
  , SchemaError (..)
  , validateCorpus
  , validatePackage
  , isVersion
  , isDepRange
  , Diff (..)
  , diffJson
  , queryPaths
  ) where

import qualified Data.Map.Strict as Map
import ByteStringScanner (maxDepth)
import Data.Char (chr, ord)
import JsonAst (JsonAst (..))
import Text.Parsec (Parsec, eof, many, many1, option, parse, skipMany, (<|>))
import Text.Parsec.Char (char, digit, hexDigit, noneOf, oneOf, string)

type JParser = Parsec String ()

parseJson :: String -> Either String JsonAst
parseJson input = case parse pJson "" input of
  Left err -> Left ("bytestring-json-parsec: parsec: " ++ show err)
  Right v -> Right v

pJson :: JParser JsonAst
pJson = do
  _ <- pSpaces
  v <- pValue 0
  _ <- pSpaces
  _ <- eof
  return v

pSpaces :: JParser ()
pSpaces = skipMany (oneOf " \t\n\r")

pValue :: Int -> JParser JsonAst
pValue d
  | d > maxDepth = fail "bytestring-json-parsec: exceeded maximum nesting depth"
  | otherwise =
      pObject d
        <|> pArray d
        <|> (JStr <$> pStringP)
        <|> pNumberP
        <|> pLiteralP

pObject :: Int -> JParser JsonAst
pObject d = do
  _ <- char '{'
  _ <- pSpaces
  (char '}' >> return (JObj [])) <|> objectRest
  where
    objectRest :: JParser JsonAst
    objectRest = do
      first <- pMember d
      rest <- many (pSpaces >> char ',' >> pSpaces >> pMember d)
      _ <- pSpaces
      _ <- char '}'
      return (JObj (first : rest))
    pMember :: Int -> JParser (String, JsonAst)
    pMember dd = do
      k <- pStringP
      _ <- pSpaces
      _ <- char ':'
      _ <- pSpaces
      v <- pValue (dd + 1)
      return (k, v)

pArray :: Int -> JParser JsonAst
pArray d = do
  _ <- char '['
  _ <- pSpaces
  (char ']' >> return (JArr [])) <|> arrayRest
  where
    arrayRest :: JParser JsonAst
    arrayRest = do
      first <- pValue (d + 1)
      rest <- many (pSpaces >> char ',' >> pSpaces >> pValue (d + 1))
      _ <- pSpaces
      _ <- char ']'
      return (JArr (first : rest))

pLiteralP :: JParser JsonAst
pLiteralP =
  (char 't' >> string "rue" >> return (JBool True))
    <|> (char 'f' >> string "alse" >> return (JBool False))
    <|> (char 'n' >> string "ull" >> return JNull)

escapeOf :: Char -> Char
escapeOf '"' = '"'
escapeOf '\\' = '\\'
escapeOf '/' = '/'
escapeOf 'b' = '\b'
escapeOf 'f' = '\f'
escapeOf 'n' = '\n'
escapeOf 'r' = '\r'
escapeOf 't' = '\t'
escapeOf _ = '\xFFFD'

hexDigitVal :: Char -> Int
hexDigitVal c
  | c >= '0' && c <= '9' = ord c - ord '0'
  | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
  | c >= 'A' && c <= 'F' = ord c - ord 'A' + 10
  | otherwise = 0

digitsToInt :: String -> Int
digitsToInt = foldl' (\a c -> a * 16 + hexDigitVal c) 0

digitsToInteger :: String -> Integer
digitsToInteger = foldl' (\a c -> a * 10 + fromIntegral (ord c - ord '0')) 0

pUnicode :: JParser Char
pUnicode = do
  ds <- sequence [hexDigit, hexDigit, hexDigit, hexDigit]
  let h1 = digitsToInt ds
  if h1 >= 0xD800 && h1 <= 0xDBFF
    then do
      _ <- char '\\'
      _ <- char 'u'
      ds2 <- sequence [hexDigit, hexDigit, hexDigit, hexDigit]
      let h2 = digitsToInt ds2
      if h2 >= 0xDC00 && h2 <= 0xDFFF
        then return (chr (0x10000 + (h1 - 0xD800) * 0x400 + (h2 - 0xDC00)))
        else fail "bytestring-json-parsec: invalid low surrogate"
    else
      if h1 >= 0xDC00 && h1 <= 0xDFFF
        then fail "bytestring-json-parsec: lone low surrogate"
        else return (chr h1)

pEscape :: JParser Char
pEscape =
  (escapeOf <$> oneOf "\"\\/bfnrt")
    <|> (char 'u' >> pUnicode)

pPlain :: JParser Char
pPlain = noneOf ('"' : '\\' : ['\x00' .. '\x1F'])

pStringP :: JParser String
pStringP = do
  _ <- char '"'
  cs <- many ((char '\\' >> pEscape) <|> pPlain)
  _ <- char '"'
  return cs

numFromParts :: Bool -> String -> String -> Integer -> JsonAst
numFromParts neg intDs fracDs e =
  let m = digitsToInteger (intDs ++ fracDs)
      ex = fromInteger e - length fracDs
   in JNum (if neg then negate m else m) ex

pExp :: JParser Integer
pExp =
  option
    0
    ( do
        _ <- oneOf "eE"
        s <- option "" (string "+" <|> string "-")
        ds <- many1 digit
        let v = digitsToInteger ds
        return (if s == "-" then negate v else v)
    )

pNumberP :: JParser JsonAst
pNumberP = do
  s <- option "" (string "-")
  intDs <- (char '0' >> return "0") <|> ((:) <$> oneOf ['1' .. '9'] <*> many digit)
  fracDs <- option "" (char '.' >> many1 digit)
  e <- pExp
  return (numFromParts (s == "-") intDs fracDs e)

data FieldType
  = TNum
  | TStr
  | TBool
  | TArr
  | TObj
  deriving (Eq, Show)

data SchemaError
  = MissingField !String !String
  | TypeMismatch !String !String !String
  | BadVersion !String !String
  | BadDepRange !String !String
  deriving (Eq, Show)

requiredSpec :: Map.Map String FieldType
requiredSpec =
  Map.fromList
    [ ("name", TStr)
    , ("version", TStr)
    , ("deps", TArr)
    , ("license", TStr)
    ]

optionalSpec :: Map.Map String FieldType
optionalSpec =
  Map.fromList
    [ ("downloads", TNum)
    , ("score", TNum)
    , ("private", TBool)
    ]

matchesType :: FieldType -> JsonAst -> Bool
matchesType TNum (JNum _ _) = True
matchesType TStr (JStr _) = True
matchesType TBool (JBool _) = True
matchesType TArr (JArr _) = True
matchesType TObj (JObj _) = True
matchesType _ _ = False

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c : cs)
  | c == d = "" : splitOn d cs
  | otherwise = case splitOn d cs of
      (h : t) -> (c : h) : t
      [] -> [[c]]

isDigitC :: Char -> Bool
isDigitC c = c >= '0' && c <= '9'

isNumComp :: String -> Bool
isNumComp c = not (null c) && all isDigitC c

isVersion :: String -> Bool
isVersion s = let parts = splitOn '.' s in not (null parts) && all isNumComp parts

isRangeChar :: Char -> Bool
isRangeChar c =
  isDigitC c
    || c == '.'
    || c == ' '
    || c == ','
    || c `elem` ("<>=^~!&|-+" :: String)

isDepRange :: String -> Bool
isDepRange r =
  not (null r)
    && all isRangeChar r
    && any isDigitC r
    && any (`elem` ("<>=^~!" :: String)) r

checkField :: String -> String -> JsonAst -> [SchemaError]
checkField path "version" (JStr s)
  | isVersion s = []
  | otherwise = [BadVersion path s]
checkField _ _ _ = []

checkRequired :: String -> [(String, JsonAst)] -> (String, FieldType) -> [SchemaError]
checkRequired path kvs (field, typ) = case lookup field kvs of
  Nothing -> [MissingField path field]
  Just v
    | matchesType typ v -> checkField path field v
    | otherwise -> [TypeMismatch path field (show typ)]

checkOptional :: String -> [(String, JsonAst)] -> (String, FieldType) -> [SchemaError]
checkOptional path kvs (field, typ) = case lookup field kvs of
  Nothing -> []
  Just v
    | matchesType typ v -> checkField path field v
    | otherwise -> [TypeMismatch path field (show typ)]

checkDep :: String -> JsonAst -> [SchemaError]
checkDep dp (JObj dkvs) = case (lookup "name" dkvs, lookup "range" dkvs) of
  (Just (JStr _), Just (JStr r))
    | isDepRange r -> []
    | otherwise -> [BadDepRange dp r]
  _ -> [TypeMismatch dp "dep" "object{name,range}"]
checkDep dp _ = [TypeMismatch dp "dep" "object"]

checkDeps :: String -> [(String, JsonAst)] -> [SchemaError]
checkDeps path kvs = case lookup "deps" kvs of
  Just (JArr ds) ->
    concat
      [ checkDep (path ++ ".deps[" ++ show i ++ "]") d
      | (i, d) <- zip ([0 ..] :: [Int]) ds
      ]
  _ -> []

validatePackage :: String -> JsonAst -> [SchemaError]
validatePackage path (JObj kvs) =
  concatMap (checkRequired path kvs) (Map.toList requiredSpec)
    ++ concatMap (checkOptional path kvs) (Map.toList optionalSpec)
    ++ checkDeps path kvs
validatePackage path _ = [TypeMismatch path "package" "object"]

validateCorpus :: JsonAst -> [SchemaError]
validateCorpus (JArr pkgs) =
  concat
    [ validatePackage ("$[" ++ show i ++ "]") pkg
    | (i, pkg) <- zip ([0 ..] :: [Int]) pkgs
    ]
validateCorpus _ = [TypeMismatch "$" "corpus" "array"]

data Diff
  = DiffAdd !String
  | DiffRemove !String
  | DiffChange !String !String !String
  deriving (Eq, Show)

tagOf :: JsonAst -> String
tagOf JNull = "null"
tagOf (JBool _) = "bool"
tagOf (JNum _ _) = "number"
tagOf (JStr _) = "string"
tagOf (JArr _) = "array"
tagOf (JObj _) = "object"

childPath :: String -> String -> String
childPath "$" k = "$." ++ k
childPath path k = path ++ "." ++ k

diffJson :: JsonAst -> JsonAst -> [Diff]
diffJson = diffAt "$"

diffAt :: String -> JsonAst -> JsonAst -> [Diff]
diffAt _ JNull JNull = []
diffAt path (JBool a) (JBool b)
  | a == b = []
  | otherwise = [DiffChange path (show a) (show b)]
diffAt path (JNum m1 e1) (JNum m2 e2)
  | m1 == m2 && e1 == e2 = []
  | otherwise = [DiffChange path (show m1 ++ "e" ++ show e1) (show m2 ++ "e" ++ show e2)]
diffAt path (JStr a) (JStr b)
  | a == b = []
  | otherwise = [DiffChange path (show a) (show b)]
diffAt path (JArr xs) (JArr ys) = diffArrays path 0 xs ys
diffAt path (JObj a) (JObj b) = diffObjects path a b
diffAt path x y = [DiffChange path (tagOf x) (tagOf y)]

diffArrays :: String -> Int -> [JsonAst] -> [JsonAst] -> [Diff]
diffArrays _ _ [] [] = []
diffArrays path i (x : xt) (y : yt) =
  diffAt (path ++ "[" ++ show i ++ "]") x y ++ diffArrays path (i + 1) xt yt
diffArrays path i (_ : xt) [] =
  DiffRemove (path ++ "[" ++ show i ++ "]") : diffArrays path (i + 1) xt []
diffArrays path i [] (_ : yt) =
  DiffAdd (path ++ "[" ++ show i ++ "]") : diffArrays path (i + 1) [] yt

diffObjects :: String -> [(String, JsonAst)] -> [(String, JsonAst)] -> [Diff]
diffObjects path a b =
  [DiffRemove (childPath path k) | (k, _) <- a, not (any ((== k) . fst) b)]
    ++ [DiffAdd (childPath path k) | (k, _) <- b, not (any ((== k) . fst) a)]
    ++ concatMap matchA a
  where
    matchA :: (String, JsonAst) -> [Diff]
    matchA (k, va) = maybe [] (diffAt (childPath path k) va) (lookup k b)

queryPaths :: JsonAst -> [String]
queryPaths = queryAt "$"

queryAt :: String -> JsonAst -> [String]
queryAt path JNull = [path]
queryAt path (JBool _) = [path]
queryAt path (JNum _ _) = [path]
queryAt path (JStr _) = [path]
queryAt path (JArr xs) =
  concat [queryAt (path ++ "[" ++ show i ++ "]") x | (i, x) <- zip ([0 ..] :: [Int]) xs]
queryAt path (JObj kvs) =
  concat [queryAt (childPath path k) v | (k, v) <- kvs]
