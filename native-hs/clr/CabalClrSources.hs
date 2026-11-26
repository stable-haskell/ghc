-- SPDX-License-Identifier: Apache-2.0
-- | Cabal @clr-sources@ field resolution for the CLR unified driver:
-- parse @clr-sources:@ and @c-sources:@ entries from a @.cabal@
-- package description (top-level, @library@, @executable@, nested
-- @if os(net10)@\/@if arch(clr)@\/@if flag(...)@\/@elif@\/@else@
-- blocks) and evaluate conditions for the fixed
-- @clr-unknown-net10@ bindist, with strict package-root confinement
-- (refusing @..@ traversal and absolute paths).
module CabalClrSources
  ( CabalClrTarget (..)
  , defaultCabalClrTarget
  , resolveCabalClrTarget
  , parseCabalClrSources
  , evalClrCondition
  , printCabalClrSources
  ) where

import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import System.FilePath ((</>), isAbsolute, splitDirectories, takeDirectory, takeFileName)

-- | Fixed platform view of @clr-unknown-net10@: @arch(clr)@,
-- @os(net10)@, plus user-selected flags.
data CabalClrTarget = CabalClrTarget
  { cctArch :: !String
  , cctOs :: !String
  , cctFlags :: ![(String, Bool)]
  } deriving (Show, Eq)

-- | The stock CLR bindist target.
defaultCabalClrTarget :: CabalClrTarget
defaultCabalClrTarget = CabalClrTarget "clr" "net10" []

-- | Resolve the effective target: the platform is fixed per bindist;
-- only flags participate.
resolveCabalClrTarget :: [(String, Bool)] -> CabalClrTarget
resolveCabalClrTarget flags =
  defaultCabalClrTarget { cctFlags = flags }

-- | Condition expression language.
data Cond
  = CTrue
  | CFalse
  | CArch !String
  | COs !String
  | CFlag !String
  | CNot !Cond
  | CAnd !Cond !Cond
  | COr !Cond !Cond
  deriving (Show, Eq)

-- | Evaluate one raw condition for the fixed CLR target.
evalClrCondition :: CabalClrTarget -> String -> Either String Bool
evalClrCondition target raw = case parseCond raw of
  Left why -> Left why
  Right c -> Right (eval c)
  where
    eval CTrue = True
    eval CFalse = False
    eval (CArch a) = map toLower a == cctArch target
    eval (COs o) = map toLower o == cctOs target
    eval (CFlag f) = case lookup f (cctFlags target) of
      Just b -> b
      Nothing -> False
    eval (CNot c) = not (eval c)
    eval (CAnd a b) = eval a && eval b
    eval (COr a b) = eval a || eval b

-- | Tokenizer for the condition language.
data Tok
  = TNot
  | TAnd
  | TOr
  | TLParen
  | TRParen
  | TLit !Bool
  | TFunc !String !String
  deriving (Show, Eq)

tokenize :: String -> Either String [Tok]
tokenize [] = Right []
tokenize (c : cs)
  | isSpace c = tokenize cs
  | c == '!' = (TNot :) <$> tokenize cs
  | c == '(' = (TLParen :) <$> tokenize cs
  | c == ')' = (TRParen :) <$> tokenize cs
  | c == '&' = case cs of
      ('&' : rest) -> (TAnd :) <$> tokenize rest
      _ -> Left "cabal condition wants &&"
  | c == '|' = case cs of
      ('|' : rest) -> (TOr :) <$> tokenize rest
      _ -> Left "cabal condition wants ||"
  | isAlpha c =
      let (w, rest) = span isAlphaNum (c : cs)
      in case map toLower w of
           "true" -> (TLit True :) <$> tokenize rest
           "false" -> (TLit False :) <$> tokenize rest
           _ -> case dropWhile isSpace rest of
             ('(' : rest2) ->
               let (arg, rest3) = span (/= ')') rest2
               in case rest3 of
                    (')' : rest4) ->
                      (TFunc (map toLower w) (map toLower (trim arg)) :)
                        <$> tokenize rest4
                    _ -> Left "cabal condition misses )"
             _ -> Left ("cabal condition names bare word: " ++ w)
  | otherwise = Left ("cabal condition has bad char: " ++ [c])

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseCond :: String -> Either String Cond
parseCond raw = case tokenize raw of
  Left why -> Left why
  Right toks -> case parseOr toks of
    Left why -> Left why
    Right (c, []) -> Right c
    Right _ -> Left ("cabal condition has trailing tokens: " ++ raw)

parseOr :: [Tok] -> Either String (Cond, [Tok])
parseOr toks = do
  (a, rest) <- parseAnd toks
  case rest of
    (TOr : rest2) -> do
      (b, rest3) <- parseOr rest2
      Right (COr a b, rest3)
    _ -> Right (a, rest)

parseAnd :: [Tok] -> Either String (Cond, [Tok])
parseAnd toks = do
  (a, rest) <- parseUna toks
  case rest of
    (TAnd : rest2) -> do
      (b, rest3) <- parseAnd rest2
      Right (CAnd a b, rest3)
    _ -> Right (a, rest)

parseUna :: [Tok] -> Either String (Cond, [Tok])
parseUna (TNot : rest) = do
  (c, rest2) <- parseUna rest
  Right (CNot c, rest2)
parseUna (TLParen : rest) = do
  (c, rest2) <- parseOr rest
  case rest2 of
    (TRParen : rest3) -> Right (c, rest3)
    _ -> Left "cabal condition misses )"
parseUna (TLit b : rest) = Right ((if b then CTrue else CFalse), rest)
parseUna (TFunc name arg : rest) = case name of
  "arch" -> Right (CArch arg, rest)
  "os" -> Right (COs arg, rest)
  "flag" -> Right (CFlag arg, rest)
  _ -> Left ("unknown cabal predicate: " ++ name)
parseUna _ = Left "cabal condition is empty or malformed"

-- | A @.cabal@ line with leading-space depth and comment stripping.
data Line = Line
  { lineDepth :: !Int
  , lineText :: !String
  } deriving (Show, Eq)

prepLines :: String -> [Line]
prepLines content =
  [ Line (depth l) (stripComment l)
  | l <- lines content
  , not (all isSpace l)
  ]
  where
    depth :: String -> Int
    depth = length . takeWhile (== ' ')

    stripComment :: String -> String
    stripComment l = case breakComment l of
      (code, _) -> rstrip code

    breakComment :: String -> (String, String)
    breakComment [] = ([], [])
    breakComment ('-' : '-' : _) = ([], "--")
    breakComment (c : cs) =
      let (code, com) = breakComment cs in (c : code, com)

    rstrip :: String -> String
    rstrip = reverse . dropWhile isSpace . reverse

-- | Confine one listed source path under the package root.
confinePath :: FilePath -> FilePath -> String -> Either String FilePath
confinePath _root _cabalDir raw
  | null raw = Left "empty source path"
  | isAbsolute raw = Left ("absolute path refused: " ++ raw)
  | any (== "..") (splitDirectories raw) =
      Left ("path traversal refused: " ++ raw)
  | otherwise = Right raw

-- | Parse @clr-sources:@ and @c-sources:@ active under conditionals.
-- @root@ is the package directory; @cabalFile@ locates the file.
parseCabalClrSources
  :: CabalClrTarget -> FilePath -> FilePath -> String
  -> Either String [FilePath]
parseCabalClrSources target root cabalFile content =
  collect target root (prepLines content)
  where
    collect
      :: CabalClrTarget -> FilePath -> [Line] -> Either String [FilePath]
    collect _ _ [] = Right []
    collect tgt r (Line d t : rest)
      | Just cond <- stripKw "if" t = do
          let (ifBody, rest1) = spanDeeper d rest
          (chosen, afterChain) <- resolveChain tgt d [(Just cond, ifBody)] rest1
          mine <- collect tgt r chosen
          more <- collect tgt r afterChain
          Right (mine ++ more)
      | Just _ <- stripKw "elif" t =
          Left "unexpected elif without matching if"
      | Just _ <- stripKw "else" t =
          Left "unexpected else without matching if"
      | Just files <- fieldFiles "clr-sources:" t = do
          checked <- confineAll r files
          more <- collect tgt r rest
          Right (checked ++ more)
      | Just files <- fieldFiles "c-sources:" t = do
          checked <- confineAll r files
          more <- collect tgt r rest
          Right (checked ++ more)
      | otherwise = collect tgt r rest

    -- Gather sibling @elif@ / @else@ branches at the exact same indentation @d@,
    -- then return the body of the first branch whose condition evaluates True.
    resolveChain
      :: CabalClrTarget -> Int -> [(Maybe String, [Line])] -> [Line]
      -> Either String ([Line], [Line])
    resolveChain tgt d acc ls = case ls of
      (Line d2 t2 : rest2)
        | d2 == d, Just econd <- stripKw "elif" t2 ->
            let (ebody, rest3) = spanDeeper d rest2
            in resolveChain tgt d (acc ++ [(Just econd, ebody)]) rest3
        | d2 == d, Just _ <- stripKw "else" t2 ->
            let (elseBody, rest3) = spanDeeper d rest2
            in pickBranch tgt (acc ++ [(Nothing, elseBody)]) rest3
      _ -> pickBranch tgt acc ls

    pickBranch
      :: CabalClrTarget -> [(Maybe String, [Line])] -> [Line]
      -> Either String ([Line], [Line])
    pickBranch _ [] after = Right ([], after)
    pickBranch tgt ((Nothing, body) : _) after =
      let _ = tgt in Right (body, after)
    pickBranch tgt ((Just cond, body) : more) after = do
      active <- evalClrCondition tgt cond
      if active
        then Right (body, after)
        else pickBranch tgt more after

    confineAll :: FilePath -> [String] -> Either String [FilePath]
    confineAll r raws =
      mapM (confinePath r (takeDirectory cabalFile)) raws

    stripKw :: String -> String -> Maybe String
    stripKw kw t =
      let s = dropWhile isSpace t
          after = drop (length kw) s
      in if map toLower (take (length kw) s) /= kw
         then Nothing
         else case after of
           [] -> Just []
           (c : _) | isSpace c -> Just (dropWhile isSpace after)
           _ -> Nothing

    fieldFiles :: String -> String -> Maybe [String]
    fieldFiles name t =
      let s = dropWhile isSpace t
      in if map toLower (take (length name) s) == name
         then Just (words (drop (length name) s))
         else Nothing

    spanDeeper :: Int -> [Line] -> ([Line], [Line])
    spanDeeper d = span (\(Line ld _) -> ld > d)

-- | Read a @.cabal@ file and print resolved @clr-sources@ (one per line).
printCabalClrSources :: FilePath -> [(String, Bool)] -> IO (Either String ())
printCabalClrSources cabalFile flags = do
  content <- readFile cabalFile
  let target = resolveCabalClrTarget flags
      root = takeDirectory cabalFile
  case parseCabalClrSources target root cabalFile content of
    Left why -> return (Left why)
    Right files -> do
      mapM_ putStrLn files
      return (Right ())

-- | Keep 'takeFileName' and '</>' referenced for root-join call sites.
_joinRoot :: FilePath -> FilePath -> FilePath
_joinRoot root f = root </> takeFileName f
