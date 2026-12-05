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
  , evalWith
  , flagMapOf
  , printCabalClrSources
  ) where

import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import qualified Data.Map.Strict as Map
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

-- | Strict flag map for one target: first occurrence wins, exactly
-- matching 'lookup' on 'cctFlags' (See Note [B3 CLR Emit Perf] in
-- 'CilDllWriter').
flagMapOf :: CabalClrTarget -> Map.Map String Bool
flagMapOf target =
  Map.fromListWith (\_ old -> old) (cctFlags target)

-- | Evaluate one raw condition for the fixed CLR target.
evalClrCondition :: CabalClrTarget -> String -> Either String Bool
evalClrCondition target raw = case parseCond raw of
  Left why -> Left why
  Right c -> Right (evalWith (flagMapOf target) (cctArch target) (cctOs target) c)

-- | Single-pass condition evaluation over a strict flag map: @O(log
-- F)@ per @flag()@ probe with no per-probe list scan (See Note [B3
-- CLR Emit Perf] in 'CilDllWriter'). Result-identical to the legacy
-- 'lookup' shape (first occurrence wins by 'flagMapOf').
evalWith :: Map.Map String Bool -> String -> String -> Cond -> Bool
evalWith flagMap arch os cond = case cond of
  CTrue -> True
  CFalse -> False
  CArch a -> map toLower a == arch
  COs o -> map toLower o == os
  CFlag f -> case Map.lookup f flagMap of
    Just b -> b
    Nothing -> False
  CNot c -> not (evalWith flagMap arch os c)
  CAnd a b -> evalWith flagMap arch os a && evalWith flagMap arch os b
  COr a b -> evalWith flagMap arch os a || evalWith flagMap arch os b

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
  collect target root flagMap (prepLines content) id
  where
    -- Strict flag map shared by every conditional in this file: built
    -- once, probed in @O(log F)@ (See Note [B3 CLR Emit Perf] in
    -- 'CilDllWriter').
    flagMap :: Map.Map String Bool
    flagMap = flagMapOf target
    -- Single-pass fused collection over difference lists: each
    -- accepted chunk is composed once onto the output function with
    -- no per-field @(++)@ rebuild of the prefix (See Note [B3 CLR
    -- Emit Perf] in 'CilDllWriter'). Output-identical to the legacy
    -- @(++)@ recursion (left-to-right traversal order either way).
    collect
      :: CabalClrTarget -> FilePath -> Map.Map String Bool -> [Line]
      -> ([FilePath] -> [FilePath]) -> Either String [FilePath]
    collect _ _ _ [] acc = Right (acc [])
    collect tgt r fm (Line d t : rest) acc
      | Just cond <- stripKw "if" t = do
          let (ifBody, rest1) = spanDeeper d rest
          (chosen, afterChain) <- resolveChain tgt fm d ((Just cond, ifBody) :) rest1
          mine <- collect tgt r fm chosen id
          more <- collect tgt r fm afterChain id
          Right ((acc . (mine ++) . (more ++)) [])
      | Just _ <- stripKw "elif" t =
          Left "unexpected elif without matching if"
      | Just _ <- stripKw "else" t =
          Left "unexpected else without matching if"
      | Just files <- fieldFiles "clr-sources:" t = do
          checked <- confineAll r files
          collect tgt r fm rest (acc . (checked ++))
      | Just files <- fieldFiles "c-sources:" t = do
          checked <- confineAll r files
          collect tgt r fm rest (acc . (checked ++))
      | otherwise = collect tgt r fm rest acc

    -- Gather sibling @elif@ / @else@ branches at the exact same indentation @d@,
    -- then return the body of the first branch whose condition evaluates True.
    -- Branch accumulation is a difference list: no per-branch @(++)@
    -- rebuild (See Note [B3 CLR Emit Perf] in 'CilDllWriter').
    resolveChain
      :: CabalClrTarget -> Map.Map String Bool -> Int
      -> ([(Maybe String, [Line])] -> [(Maybe String, [Line])]) -> [Line]
      -> Either String ([Line], [Line])
    resolveChain tgt fm d acc ls = case ls of
      (Line d2 t2 : rest2)
        | d2 == d, Just econd <- stripKw "elif" t2 ->
            let (ebody, rest3) = spanDeeper d rest2
            in resolveChain tgt fm d (acc . ((Just econd, ebody) :)) rest3
        | d2 == d, Just _ <- stripKw "else" t2 ->
            let (elseBody, rest3) = spanDeeper d rest2
            in pickBranch fm (cctArch tgt) (cctOs tgt)
              (acc ((Nothing, elseBody) : [])) rest3
      rest -> pickBranch fm (cctArch tgt) (cctOs tgt) (acc []) rest

    pickBranch
      :: Map.Map String Bool -> String -> String
      -> [(Maybe String, [Line])] -> [Line]
      -> Either String ([Line], [Line])
    pickBranch _ _ _ [] after = Right ([], after)
    pickBranch _ _ _ ((Nothing, body) : _) after = Right (body, after)
    pickBranch fm arch os ((Just cond, body) : more) after =
      case parseCond cond of
        Left why -> Left why
        Right c ->
          if evalWith fm arch os c
            then Right (body, after)
            else pickBranch fm arch os more after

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
