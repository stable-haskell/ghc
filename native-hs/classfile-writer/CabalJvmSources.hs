-- SPDX-License-Identifier: Apache-2.0
-- | Cabal @jvm-sources@ field resolution for the unified driver
-- (@UNIFIED-DESIGN.md@ §1 lines 112-179): parse @jvm-sources:@
-- entries from a @.cabal@ package description (top-level, @library@,
-- @executable@, and nested @if@/@elif@/@else@ conditional blocks)
-- and evaluate the condition language (@&&@, @||@, @!@, parentheses,
-- @True@\/@False@, @arch(...)@, @os(...)@, @abi(...)@, @flag(...)@)
-- for the @jvm-unknown-java25@ family of targets.
--
-- Conditional spellings: Cabal-today @os()@ spelling and the @abi()@
-- extension spelling share one evaluator. @os(java25)@ is true on the
-- vanilla compiler; on the graal compiler it is true only inside a
-- condition that also mentions @abi(...)@ (so both design snippets
-- select @stock/Vm.class@ on vanilla and @graal/Vm.class@ on graal),
-- while @os(java25-graal)@ is true only on graal and @abi(vanilla)@,
-- @abi(graal)@, @abi(prof)@ select the matching ABI tag.
--
-- Only pinned boot packages (@base@, @directory@, @filepath@) are
-- used, plus the sibling 'JarWriter' UTF-8 decoder.
module CabalJvmSources
  ( CabalTarget (..)
  , CabalTargetSel (..)
  , defaultCabalTarget
  , resolveCabalTarget
  , resolveCabalJvmSources
  , parseCabalJvmSources
  , evalCabalCondition
  ) where

import Control.Exception (IOException, try)
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List (isPrefixOf)
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory)
import JarWriter (decodeNameBytes)

-- ------------------------------------------------------------ target

-- | The Cabal platform view of one @jvm-unknown-java25@ compiler:
-- architecture, OS and ABI tag, all lowercase.
data CabalTarget = CabalTarget
  { ctArch :: !String
  , ctOs :: !String
  , ctAbi :: !String
  , ctFlags :: ![(String, Bool)]
  } deriving (Show, Eq)

-- | Caller-selected target inputs: explicit flags and environment,
-- before argv0 fallback is applied.
data CabalTargetSel = CabalTargetSel
  { selTriple :: !(Maybe String)
  , selAbi :: !(Maybe String)
  , selOs :: !(Maybe String)
  , selFlags :: ![(String, Bool)]
  } deriving (Show, Eq)

-- | The stock compiler: @arch(jvm)@, @os(java25)@, @abi(vanilla)@.
defaultCabalTarget :: CabalTarget
defaultCabalTarget = CabalTarget "jvm" "java25" "vanilla" []

-- | Resolve the effective target: explicit selections win, then the
-- @GHC_JVM_TARGET_TRIPLE@ environment variable, then the driver
-- program name (a @graal@ component selects the graal compiler),
-- defaulting to the stock @jvm-unknown-java25@ compiler.
resolveCabalTarget :: CabalTargetSel -> String -> IO CabalTarget
resolveCabalTarget sel argv0 = do
  mEnvTriple <- lookupEnv "GHC_JVM_TARGET_TRIPLE"
  let triple = case selTriple sel of
        Just t | not (null t) -> t
        _ -> case mEnvTriple of
          Just t | not (null t) -> t
          _ -> argv0
      lowered = map toLower triple
      isGraal = "graal" `isInfixOf'` lowered
      isProf = not isGraal && "prof" `isInfixOf'` lowered
      abi = case fmap (map toLower) (selAbi sel) of
        Just a | not (null a) -> a
        _ | isGraal -> "graal"
          | isProf -> "prof"
          | otherwise -> "vanilla"
      os = case fmap (map toLower) (selOs sel) of
        Just o | not (null o) -> o
        _ | isGraal -> "java25-graal"
          | otherwise -> "java25"
  return CabalTarget
    { ctArch = "jvm"
    , ctOs = os
    , ctAbi = abi
    , ctFlags = selFlags sel
    }
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' needle haystack =
      any (needle `isPrefixOf`) (tails' haystack)
    tails' :: String -> [String]
    tails' [] = [[]]
    tails' s@(_ : rest) = s : tails' rest

-- ------------------------------------------------------------ conditions

-- | A parsed Cabal condition expression.
data Cond
  = CTrue
  | CFalse
  | CArch !String
  | COs !String
  | CAbi !String
  | CFlag !String
  | CNot !Cond
  | CAnd !Cond !Cond
  | COr !Cond !Cond
  deriving (Show, Eq)

-- | Whether a raw condition text mentions @abi(...)@: only then does
-- @os(java25)@ stay true on the graal compiler (the @abi()@
-- extension spelling means "any Java 25 ABI"). Without @abi(...)@,
-- @os(java25)@ is true only on the vanilla compiler.
mentionsAbiCond :: String -> Bool
mentionsAbiCond text = go (map toLower text) Nothing
  where
    go [] _ = False
    go str@(c : cs) prev = case stripAbi prev str of
      Just rest -> case dropWhile isSpace rest of
        ('(' : _) -> True
        _ -> go cs (Just c)
      Nothing -> go cs (Just c)
    stripAbi mp s
      | "abi" `isPrefixOf` s
      , maybe True (not . isIdentChar) mp =
          Just (drop 3 s)
      | otherwise = Nothing
    isIdentChar ch = isAlphaNum ch || ch == '_' || ch == '\''

-- | Evaluate a raw condition for a target, applying the
-- @os(java25)@\/@abi(...)@ spelling rule above.
evalCabalCondition :: CabalTarget -> String -> Either String Bool
evalCabalCondition target raw = case parseCond raw of
  Left why -> Left why
  Right cond -> Right (eval mentions cond)
  where
    mentions = mentionsAbiCond raw
    eval _ CTrue = True
    eval _ CFalse = False
    eval _ (CArch a) = map toLower a == ctArch target
    eval m (COs o) = evalOs m (map toLower o)
    eval _ (CAbi a) = map toLower a == ctAbi target
    eval _ (CFlag f) = case lookup f (ctFlags target) of
      Just b -> b
      Nothing -> False
    eval m (CNot c) = not (eval m c)
    eval m (CAnd a b) = eval m a && eval m b
    eval m (COr a b) = eval m a || eval m b
    evalOs m o
      | o == "java25"
      , ctOs target == "java25" = True
      | o == "java25"
      , ctOs target == "java25-graal" = m
      | o == "java25-graal" = ctOs target == "java25-graal"
      | otherwise = False

-- | Tokenize and parse one condition expression.
parseCond :: String -> Either String Cond
parseCond raw = case tokenize raw of
  Left why -> Left why
  Right toks -> case parseOr toks of
    Left why -> Left why
    Right (cond, []) -> Right cond
    Right _ -> Left ("cabal condition has trailing tokens: " ++ raw)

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
      _ -> Left "cabal condition wants && (a single & is not a condition operator)"
  | c == '|' = case cs of
      ('|' : rest) -> (TOr :) <$> tokenize rest
      _ -> Left "cabal condition wants || (a single | is not a condition operator)"
  | isAlpha c || c == '_' =
      let (word, rest) = span isIdentChar (c : cs)
          lowered = map toLower word
      in case lowered of
        "true" -> (TLit True :) <$> tokenize rest
        "false" -> (TLit False :) <$> tokenize rest
        _ -> case dropWhile isSpace rest of
          ('(' : after) ->
            let (arg, closing) = span isArgChar after
            in case closing of
              (')' : rest') -> case lowered of
                _ | lowered `elem` ["arch", "os", "abi", "flag"] ->
                      (TFunc lowered (trim arg) :) <$> tokenize rest'
                _ -> Left ("cabal condition has an unsupported test: " ++ word ++ "(...) (want arch, os, abi or flag)")
              _ -> Left ("cabal condition is missing ) after " ++ word ++ "(")
          _ -> Left ("cabal condition has a bare name without (...): " ++ word)
  | otherwise = Left ("cabal condition has an unexpected character: " ++ [c])
  where
    isIdentChar ch = isAlphaNum ch || ch == '_' || ch == '\''
    isArgChar ch = isAlphaNum ch || ch `elem` ("_-.'+" :: String)
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseOr :: [Tok] -> Either String (Cond, [Tok])
parseOr toks = do
  (left, rest) <- parseAnd toks
  case rest of
    (TOr : more) -> do
      (right, final) <- parseOr more
      Right (COr left right, final)
    _ -> Right (left, rest)

parseAnd :: [Tok] -> Either String (Cond, [Tok])
parseAnd toks = do
  (left, rest) <- parseNot toks
  case rest of
    (TAnd : more) -> do
      (right, final) <- parseAnd more
      Right (CAnd left right, final)
    _ -> Right (left, rest)

parseNot :: [Tok] -> Either String (Cond, [Tok])
parseNot (TNot : rest) = do
  (cond, final) <- parseNot rest
  Right (CNot cond, final)
parseNot (TLParen : rest) = do
  (cond, after) <- parseOr rest
  case after of
    (TRParen : final) -> Right (cond, final)
    _ -> Left "cabal condition is missing )"
parseNot (TLit b : rest) = Right ((if b then CTrue else CFalse), rest)
parseNot (TFunc name arg : rest)
  | null arg = Left ("cabal condition has an empty argument: " ++ name ++ "()")
  | name == "arch" = Right (CArch arg, rest)
  | name == "os" = Right (COs arg, rest)
  | name == "abi" = Right (CAbi arg, rest)
  | otherwise = Right (CFlag arg, rest)
parseNot [] = Left "cabal condition ends unexpectedly"
parseNot _ = Left "cabal condition has a misplaced operator or parenthesis"

-- ------------------------------------------------------------ .cabal parsing

-- | One significant line: number, indent width, stripped text.
data CabLine = CabLine
  { clNum :: !Int
  , clIndent :: !Int
  , clText :: !String
  } deriving (Show, Eq)

-- | A conditional frame: the @if@ indent, the enclosing activity,
-- whether any branch has matched, and whether this branch is active.
data Frame = Frame
  { frIndent :: !Int
  , frParent :: !Bool
  , frTaken :: !Bool
  , frActive :: !Bool
  } deriving (Show, Eq)

-- | Parse the @jvm-sources:@ entries of a @.cabal@ file in
-- declaration order, honouring @if@\/@elif@\/@else@ conditionals for
-- the given target. Paths are returned exactly as written (relative
-- to the @.cabal@ file's directory); use 'resolveCabalJvmSources'
-- for validated on-disk paths.
parseCabalJvmSources :: CabalTarget -> String -> Either String [String]
parseCabalJvmSources target content = go [] (prepLines content) []
  where
    go :: [Frame] -> [CabLine] -> [String] -> Either String [String]
    go _ [] acc = Right (reverse acc)
    go frames (line : rest) acc
      | Just cond <- stripKeyword "if" (clText line) = do
          parsed <- parseCondText (clNum line) cond
          let frames' = popTo (clIndent line) frames
              parent = all frActive frames'
              val = evalCond parsed
          go (Frame (clIndent line) parent val (parent && val) : frames') rest acc
      | Just cond <- stripKeyword "elif" (clText line) =
          goElif (clNum line) (clIndent line) cond frames rest acc
      | Just cond <- stripElseIf (clText line) =
          goElif (clNum line) (clIndent line) cond frames rest acc
      | isElse (clText line) =
          goElse (clNum line) (clIndent line) frames rest acc
      | otherwise = do
          let frames' = popTo (clIndent line) frames
              active = all frActive frames'
          case parseField (clText line) of
            Just (name, val)
              | map toLower name == "jvm-sources", active ->
                  let (conts, rest') = spanContinuation (clIndent line) rest
                      entries = splitEntries (unwords (val : conts))
                  in go frames' rest' (reverse entries ++ acc)
            _ -> go frames' rest acc
    goElif ln ind cond frames rest acc = do
      parsed <- parseCondText ln cond
      let frames' = popInner ind frames
      case frames' of
        (top : below)
          | frIndent top == ind -> do
              let val = evalCond parsed
                  active = frParent top && not (frTaken top) && val
                  top' = top { frTaken = frTaken top || val, frActive = active }
              go (top' : below) rest acc
        _ -> Left ("cabal file line " ++ show ln ++ ": elif without a matching if")
    goElse ln ind frames rest acc = do
      let frames' = popInner ind frames
      case frames' of
        (top : below)
          | frIndent top == ind -> do
              let active = frParent top && not (frTaken top)
                  top' = top { frTaken = True, frActive = active }
              go (top' : below) rest acc
        _ -> Left ("cabal file line " ++ show ln ++ ": else without a matching if")
    evalCond cond = case evalCabalCondition target cond of
      -- 'parseCondText' already validated the syntax; evaluation is
      -- total, so this fallback is unreachable in practice.
      Left _ -> False
      Right b -> b
    parseCondText ln cond
      | null (dropWhile isSpace cond) =
          Left ("cabal file line " ++ show ln ++ ": if without a condition")
      | otherwise = case parseCond cond of
          Left why -> Left ("cabal file line " ++ show ln ++ ": " ++ why)
          Right _ -> Right cond
    -- | Drop frames at or above (less indented than or equal to) a
    -- fresh line: a new @if@, field or stanza header ends them.
    popTo :: Int -> [Frame] -> [Frame]
    popTo ind = dropWhile (\f -> frIndent f >= ind)
    -- | Drop frames strictly inside an @elif@\/@else@ line; the
    -- matching @if@ frame sits exactly at the line indent.
    popInner :: Int -> [Frame] -> [Frame]
    popInner ind = dropWhile (\f -> frIndent f > ind)

-- | Prepare significant lines: expand tabs, drop blanks and
-- full-line @--@ comments.
prepLines :: String -> [CabLine]
prepLines content =
  [ CabLine n ind stripped
  | (n, raw) <- zip [1 :: Int ..] (lines content)
  , let expanded = concatMap expandTab raw
        ind = length (takeWhile (== ' ') expanded)
        stripped = drop ind (stripTrailing expanded)
  , not (null stripped)
  , not ("--" `isPrefixOf` stripped)
  ]
  where
    expandTab '\t' = replicate 8 ' '
    expandTab c = [c]
    -- | Cut a @--@ comment: at line start or after whitespace.
    stripTrailing s = take (commentAt ' ' s) s
    commentAt :: Char -> String -> Int
    commentAt _ [] = 0
    commentAt prev ('-' : '-' : _)
      | prev == ' ' || prev == '\t' = 0
    commentAt _ (c : rest) = 1 + commentAt c rest

-- | Strip a leading keyword (@if@, @elif@) followed by a space or
-- @(@, returning the remainder.
stripKeyword :: String -> String -> Maybe String
stripKeyword kw text = case break (\c -> isSpace c || c == '(') text of
  (word, c : rest)
    | map toLower word == kw, c == ' ' || c == '(' ->
        Just (dropWhile isSpace (c : rest))
  _ -> Nothing

-- | Match @else if <cond>@ (two-word Cabal spelling of @elif@).
stripElseIf :: String -> Maybe String
stripElseIf text = case stripKeyword "else" text of
  Just rest -> stripKeyword "if" rest
  Nothing -> Nothing

-- | Match a bare @else@ line (trailing whitespace allowed).
isElse :: String -> Bool
isElse text = case stripKeyword "else" text of
  Just rest -> null (dropWhile isSpace rest)
  Nothing -> map toLower (trimRight text) == "else"
  where
    trimRight = reverse . dropWhile isSpace . reverse

-- | Split @name: value@ field lines (spaces before the colon allowed).
parseField :: String -> Maybe (String, String)
parseField text = case break (== ':') text of
  (rawName, ':' : val) ->
    let name = reverse (dropWhile isSpace (reverse rawName))
    in if not (null name) && all isFieldChar name
      then Just (name, dropWhile isSpace val)
      else Nothing
  _ -> Nothing
  where
    isFieldChar ch = isAlphaNum ch || ch `elem` ("_-+" :: String)

-- | Continuation lines of a field at @fieldIndent@: strictly deeper
-- lines that are neither conditionals nor fresh fields.
spanContinuation :: Int -> [CabLine] -> ([String], [CabLine])
spanContinuation fieldIndent = go []
  where
    go acc [] = (reverse acc, [])
    go acc allLines@(line : rest)
      | clIndent line <= fieldIndent = (reverse acc, allLines)
      | isCondLine (clText line) = (reverse acc, allLines)
      | otherwise = case parseField (clText line) of
          Just _ -> (reverse acc, allLines)
          Nothing -> go (clText line : acc) rest
    isCondLine t =
      isElse t
        || maybe False (const True) (stripKeyword "if" t)
        || maybe False (const True) (stripKeyword "elif" t)
        || maybe False (const True) (stripElseIf t)

-- | Split an entry list on commas and whitespace.
splitEntries :: String -> [String]
splitEntries = words . map (\c -> if c == ',' then ' ' else c)

-- ------------------------------------------------------------ resolution

-- | Resolve the @jvm-sources@ entries of a @.cabal@ file to on-disk
-- paths in declaration order: every entry must end with @.java@ or
-- @.class@ and exist on disk, resolved relative to the @.cabal@
-- file's directory (falling back to the working directory when the
-- relative path exists there instead).
resolveCabalJvmSources :: FilePath -> CabalTarget -> IO (Either String [FilePath])
resolveCabalJvmSources cabalFile target = do
  bytesResult <- try (BS.readFile cabalFile) :: IO (Either IOException BS.ByteString)
  case bytesResult of
    Left err -> return (Left ("cabal file cannot be read (" ++ cabalFile ++ "): " ++ show err))
    Right bytes -> case decodeNameBytes bytes of
      Left why -> return (Left ("cabal file is not valid UTF-8 (" ++ cabalFile ++ "): " ++ why))
      Right content -> case parseCabalJvmSources target content of
        Left why -> return (Left ("cabal file " ++ cabalFile ++ ": " ++ why))
        Right entries -> resolveEntries (takeDirectory cabalFile) entries
  where
    resolveEntries :: FilePath -> [String] -> IO (Either String [FilePath])
    resolveEntries _ [] = return (Right [])
    resolveEntries baseDir (entry : rest)
      | not (hasJvmSuffix entry) =
          return (Left ("cabal file " ++ cabalFile
            ++ ": jvm-sources entry has an unsupported extension (want .java or .class): " ++ entry))
      | otherwise = do
          picked <- pickPath baseDir entry
          case picked of
            Nothing -> return (Left ("cabal file " ++ cabalFile
              ++ ": jvm-sources entry is missing on disk: " ++ entry))
            Just path -> do
              tailResult <- resolveEntries baseDir rest
              case tailResult of
                Left why -> return (Left why)
                Right paths -> return (Right (path : paths))
    pickPath :: FilePath -> FilePath -> IO (Maybe FilePath)
    pickPath baseDir entry
      | null entry = return Nothing
      | "/" `isPrefixOf` entry = checkOne entry
      | otherwise = do
          let underBase = if null baseDir || baseDir == "." then entry else baseDir </> entry
          hitBase <- checkExists underBase
          if hitBase
            then return (Just underBase)
            else checkOne entry
    checkOne :: FilePath -> IO (Maybe FilePath)
    checkOne path = do
      hit <- checkExists path
      return (if hit then Just path else Nothing)
    checkExists :: FilePath -> IO Bool
    checkExists path = do
      result <- try (doesFileExist path) :: IO (Either IOException Bool)
      case result of
        Right True -> return True
        _ -> return False
    hasJvmSuffix entry = any (`isSuffixOf'` entry) [".java", ".class"]
    isSuffixOf' suffix str =
      length str >= length suffix
        && map toLower (drop (length str - length suffix) str) == suffix
