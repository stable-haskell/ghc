-- SPDX-License-Identifier: Apache-2.0
-- | Cabal @jvm-sources@ field resolution for the unified driver
-- (@UNIFIED-DESIGN.md@ §1 lines 112-179): parse @jvm-sources:@
-- entries from a @.cabal@ package description (top-level, @library@,
-- @executable@, and nested @if@/@elif@/@else@ conditional blocks)
-- and evaluate the condition language (@&&@, @||@, @!@, parentheses,
-- @True@\/@False@, @arch(...)@, @os(...)@, @abi(...)@, @flag(...)@)
-- for the @jvm-unknown-java25@ family of targets.
--
-- Bindist identity comes strictly from the invoked program name
-- (@argv0@, or @GHC_JVM_ARGV0@ when forwarded by the daemon): a
-- basename containing @java25-graal@ selects graal, @java25-prof@
-- selects prof, otherwise vanilla. No @--target@, @--cabal-abi@,
-- @--cabal-os@ or @GHC_JVM_TARGET_TRIPLE@ runtime switching exists.
--
-- The platform is fixed per @.cabal@ file (not per expression): when
-- the file uses @abi(...)@ anywhere, the fixed platform keeps
-- @os(java25)@ true for every bindist (@arch(jvm)@, @os(java25)@,
-- @abi(vanilla|graal|prof)@); otherwise the Cabal-3.16 @os()@
-- spelling carries the ABI (@os(java25)@ vanilla, @os(java25-graal)@
-- graal, @os(java25-prof)@ prof). Evaluation is then a pure,
-- syntax-insensitive boolean over @(arch, os, abi, flags)@.
--
-- Only pinned boot packages (@base@, @bytestring@, @directory@,
-- @filepath@) are used, plus the sibling 'JarWriter' UTF-8 decoder.
module CabalJvmSources
  ( CabalTarget (..)
  , CabalTargetSel (..)
  , defaultCabalTarget
  , resolveCabalTarget
  , resolveCabalJvmSources
  , parseCabalJvmSources
  , parseCabalJvmSourcesB3
  , mergeFlagsB3
  , evalCabalCondition
  , cabalFileUsesAbi
  , parseCabalFlagDefaults
  ) where

import Control.Exception (IOException, try)
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>), isAbsolute, takeDirectory, takeFileName)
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

-- | Caller-selected target inputs. The triple\/abi\/os selections are
-- retained for API compatibility but ignored: bindist identity comes
-- strictly from the program name (see 'resolveCabalTarget'). Only
-- 'selFlags' participates.
data CabalTargetSel = CabalTargetSel
  { selTriple :: !(Maybe String)
  , selAbi :: !(Maybe String)
  , selOs :: !(Maybe String)
  , selFlags :: ![(String, Bool)]
  } deriving (Show, Eq)

-- | The stock compiler: @arch(jvm)@, @os(java25)@, @abi(vanilla)@.
defaultCabalTarget :: CabalTarget
defaultCabalTarget = CabalTarget "jvm" "java25" "vanilla" []

-- | Resolve the effective target strictly from bindist identity: the
-- @GHC_JVM_ARGV0@ environment variable when the daemon forwards the
-- client program name, otherwise @argv0@. A basename containing
-- @java25-graal@ selects graal (@os(java25-graal)@, @abi(graal)@); a
-- basename containing @java25-prof@ selects prof
-- (@os(java25-prof)@, @abi(prof)@); otherwise vanilla
-- (@os(java25)@, @abi(vanilla)@). Explicit triple\/abi\/os selections
-- and @GHC_JVM_TARGET_TRIPLE@ are ignored (the driver refuses those
-- flags before this point).
resolveCabalTarget :: CabalTargetSel -> String -> IO CabalTarget
resolveCabalTarget sel argv0 = do
  mForwarded <- lookupEnv "GHC_JVM_ARGV0"
  let effective = case mForwarded of
        Just s | not (null s) -> s
        _ -> argv0
      base = map toLower (takeFileName effective)
      isGraal = "java25-graal" `isInfixOf'` base
      isProf = not isGraal && "java25-prof" `isInfixOf` base
      (os, abi)
        | isGraal = ("java25-graal", "graal")
        | isProf = ("java25-prof", "prof")
        | otherwise = ("java25", "vanilla")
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

-- | Whether a @.cabal@ file uses the @abi(...)@ extension in any
-- parsed @if@\/@elif@ condition expression. Comments (full-line or
-- trailing @--@, stripped by 'prepLines') and prose in other fields
-- (for example @description: abi(graal)@) never flip the platform:
-- only a tokenized @abi@ predicate in a condition counts. When
-- true the fixed platform keeps @os(java25)@ for every bindist;
-- otherwise the @os()@ spelling carries the ABI.
cabalFileUsesAbi :: String -> Bool
cabalFileUsesAbi content = any lineUsesAbi (prepLines content)
  where
    lineUsesAbi line = case condOf (clText line) of
      Nothing -> False
      Just cond -> case tokenize cond of
        Right toks -> any isAbiPred toks
        -- An untokenizable condition fails 'parseCabalJvmSources'
        -- downstream regardless of platform; it selects nothing.
        Left _ -> False
    condOf text = case stripKeyword "if" text of
      Just cond -> Just cond
      Nothing -> case stripKeyword "elif" text of
        Just cond -> Just cond
        Nothing -> stripElseIf text
    isAbiPred (TFunc name _) = name == "abi"
    isAbiPred _ = False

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

-- | Evaluate a raw condition for a fixed per-file target. The
-- evaluator is pure and syntax-insensitive: @arch@, @os@ and @abi@
-- compare directly against the fixed @(ctArch, ctOs, ctAbi)@, so a
-- nested @if os(java25)@ containing @if abi(graal)@ evaluates
-- identically to @if os(java25) && abi(graal)@, and @|| (False &&
-- abi(vanilla))@ never alters @os(java25)@.
evalCabalCondition :: CabalTarget -> String -> Either String Bool
evalCabalCondition target raw = case parseCond raw of
  Left why -> Left why
  Right cond -> Right (eval cond)
  where
    eval CTrue = True
    eval CFalse = False
    eval (CArch a) = map toLower a == ctArch target
    eval (COs o) = map toLower o == ctOs target
    eval (CAbi a) = map toLower a == ctAbi target
    eval (CFlag f) = case lookup f (ctFlags target) of
      Just b -> b
      Nothing -> False
    eval (CNot c) = not (eval c)
    eval (CAnd a b) = eval a && eval b
    eval (COr a b) = eval a || eval b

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
-- the given fixed per-file target. Paths are returned exactly as
-- written (relative to the @.cabal@ file's directory, quotes
-- stripped); use 'resolveCabalJvmSources' for validated on-disk
-- paths.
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
                  in case splitEntries (unwords (val : conts)) of
                    Left why -> Left ("cabal file line " ++ show (clNum line) ++ ": " ++ why)
                    Right entries -> go frames' rest' (reverse entries ++ acc)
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

-- | Parse top-level @flag <name>@ stanza defaults from a @.cabal@
-- file: each @flag@ header collects its following indented
-- @default:@ field (case-insensitive @True@\/@False@, @1@\/@0@); when
-- @default:@ is omitted Cabal defaults to @True@. Later stanzas with
-- the same name replace earlier ones.
parseCabalFlagDefaults :: String -> [(String, Bool)]
parseCabalFlagDefaults content = go (prepLines content) []
  where
    go [] acc = reverse acc
    go (line : rest) acc = case parseFlagHeader (clText line) of
      Just name | clIndent line == 0 ->
        let (block, after) = span (\l -> clIndent l > clIndent line) rest
            def = findDefault block
            acc' = (name, def) : filter (\(n, _) -> n /= name) acc
        in go after acc'
      _ -> go rest acc
    parseFlagHeader text = case stripKeyword "flag" text of
      Just raw ->
        let name = takeWhile isFlagChar (dropWhile isSpace raw)
        in case not (null name) && all isFlagChar name of
          True -> Just name
          False -> Nothing
      Nothing -> Nothing
    isFlagChar ch = isAlphaNum ch || ch == '_' || ch == '-'
    findDefault block = case [ v | l <- block, Just v <- [parseDefaultLine (clText l)] ] of
      (b : _) -> b
      [] -> True
    parseDefaultLine text = case parseField text of
      Just (name, val)
        | map toLower name == "default" -> case map toLower (takeWhile (not . isSpace) val) of
            "true" -> Just True
            "1" -> Just True
            "false" -> Just False
            "0" -> Just False
            _ -> Nothing
      _ -> Nothing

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
    -- | Cut a @--@ comment: at line start or after whitespace, but
    -- never inside double quotes (so
    -- @jvm-sources: "common/My -- Support.class"@ keeps its @--@).
    -- A backslash escapes the next character inside quotes.
    stripTrailing s = take (commentAt False ' ' s) s
    commentAt :: Bool -> Char -> String -> Int
    commentAt _ _ [] = 0
    commentAt inQuote prev (c : rest)
      | inQuote, c == '\\' = case rest of
          (c2 : rest2) -> 2 + commentAt inQuote c2 rest2
          [] -> 1
      | c == '"' = 1 + commentAt (not inQuote) c rest
      | c == '-', not inQuote = case rest of
          ('-' : _)
            | prev == ' ' || prev == '\t' -> 0
          _ -> 1 + commentAt inQuote c rest
      | otherwise = 1 + commentAt inQuote c rest

-- | Strip a leading keyword (@if@, @elif@, @flag@) followed by a space or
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

-- | Split an entry list on commas and whitespace, honouring
-- double-quoted filenames (for example
-- @jvm-sources: "common/My Support.class", other/A.class@). An
-- unterminated quote refuses.
splitEntries :: String -> Either String [String]
splitEntries input = go (dropSep input)
  where
    dropSep = dropWhile (\c -> isSpace c || c == ',')
    go [] = Right []
    go ('"' : rest) = case break (== '"') rest of
      (_, []) -> Left "unterminated quoted filename in jvm-sources"
      (tok, _ : after) -> (tok :) <$> go (dropSep after)
    go str =
      let (tok, after) = break (\c -> isSpace c || c == ',' || c == '"') str
      in case tok of
        [] -> go (dropSep after)
        _ -> (tok :) <$> go (dropSep after)

-- ------------------------------------------------------------ resolution

-- | Resolve the @jvm-sources@ entries of a @.cabal@ file to on-disk
-- paths in declaration order: every entry must end with @.java@ or
-- @.class@, must not be absolute, must not escape the @.cabal@
-- package directory via @..@, and must exist strictly relative to the
-- @.cabal@ file's directory (no working-directory fallback). Flag
-- stanza defaults merge under explicit CLI flags, and the fixed
-- per-file platform applies (@abi()@ files keep @os(java25)@ for
-- every bindist).
resolveCabalJvmSources :: FilePath -> CabalTarget -> IO (Either String [FilePath])
resolveCabalJvmSources cabalFile target = do
  bytesResult <- try (BS.readFile cabalFile) :: IO (Either IOException BS.ByteString)
  case bytesResult of
    Left err -> return (Left ("cabal file cannot be read (" ++ cabalFile ++ "): " ++ show err))
    Right bytes -> case decodeNameBytes bytes of
      Left why -> return (Left ("cabal file is not valid UTF-8 (" ++ cabalFile ++ "): " ++ why))
      Right content ->
        let usesAbi = cabalFileUsesAbi content
            defaults = parseCabalFlagDefaults content
            cliFlags = ctFlags target
            merged = cliFlags ++ [ (n, b) | (n, b) <- defaults, not (any (\(cn, _) -> cn == n) cliFlags) ]
            osFixed = case usesAbi of
              True -> "java25"
              False -> ctOs target
            effective = target { ctOs = osFixed, ctFlags = merged }
        in case parseCabalJvmSources effective content of
          Left why -> return (Left ("cabal file " ++ cabalFile ++ ": " ++ why))
          Right entries -> resolveEntries (takeDirectory cabalFile) entries
  where
    resolveEntries :: FilePath -> [String] -> IO (Either String [FilePath])
    resolveEntries _ [] = return (Right [])
    resolveEntries baseDir (entry : rest)
      | null entry =
          return (Left ("cabal file " ++ cabalFile ++ ": jvm-sources entry is empty"))
      | '\0' `elem` entry =
          return (Left ("cabal file " ++ cabalFile ++ ": jvm-sources entry carries NUL: " ++ entry))
      | isAbsolute entry || "/" `isPrefixOf` entry =
          return (Left ("cabal file " ++ cabalFile ++ ": jvm-sources entry must be package-relative (absolute path refused): " ++ entry))
      | not (hasJvmSuffix entry) =
          return (Left ("cabal file " ++ cabalFile
            ++ ": jvm-sources entry has an unsupported extension (want .java or .class): " ++ entry))
      | escapesBase baseDir entry =
          return (Left ("cabal file " ++ cabalFile
            ++ ": jvm-sources entry escapes the package directory (.. refused): " ++ entry))
      | otherwise = do
          let full = case baseDir of
                "" -> entry
                "." -> entry
                _ -> baseDir </> entry
          hit <- checkExists full
          case hit of
            False -> return (Left ("cabal file " ++ cabalFile
              ++ ": jvm-sources entry is missing on disk: " ++ entry))
            True -> do
              tailResult <- resolveEntries baseDir rest
              case tailResult of
                Left why -> return (Left why)
                Right paths -> return (Right (full : paths))
    checkExists :: FilePath -> IO Bool
    checkExists path = do
      result <- try (doesFileExist path) :: IO (Either IOException Bool)
      case result of
        Right True -> return True
        _ -> return False
    escapesBase :: FilePath -> FilePath -> Bool
    escapesBase _base entry = entryEscapes entry
    -- | Whether a raw @jvm-sources:@ entry escapes its package:
    -- absolute paths (@/@ or a drive letter) refuse, and the entry
    -- split on @/@ and @\\@ refuses any @..@ segment, any empty
    -- segment (after trimming trailing slashes) or any @.@
    -- segment that would normalize away the package root. Cabal
    -- forbids @..@ in package source paths outright, so 'normalise'
    -- (which leaves @..@ segments uncollapsed) is never consulted.
    entryEscapes :: String -> Bool
    entryEscapes entry
      | isAbsEntry entry = True
      | otherwise = hasBadSegment (splitEntrySegments (trimTrailingSlashes entry))
      where
        isAbsEntry e =
          isAbsolute e || "/" `isPrefixOf` e || hasDriveLetter e
        -- | A Windows drive-letter prefix (@C:...@): the first
        -- segment carries a single-letter drive.
        hasDriveLetter (drive : ':' : _) = isAlpha drive
        hasDriveLetter _ = False
        trimTrailingSlashes = reverse . dropWhile (`elem` "/\\") . reverse
        splitEntrySegments [] = [""]
        splitEntrySegments ('/' : rest) = "" : splitEntrySegments rest
        splitEntrySegments ('\\' : rest) = "" : splitEntrySegments rest
        splitEntrySegments (c : rest) = case splitEntrySegments rest of
          piece : pieces -> (c : piece) : pieces
          [] -> [[c]]
        hasBadSegment [] = False
        hasBadSegment (seg : rest)
          -- Cabal forbids @..@ in package source paths: refuse
          -- whenever a @..@ segment appears, without consulting
          -- 'normalise'.
          | seg == ".." = True
          -- Empty segments (@a\/\/b@) refuse; trailing slashes are
          -- trimmed above so a trailing @/@ never counts.
          | null seg = True
          -- @.@ segments normalize away and never escape (no @..@
          -- can pop above the package root, since @..@ refuses).
          | seg == "." = hasBadSegment rest
          | otherwise = hasBadSegment rest
    hasJvmSuffix entry = any (`isSuffixOf'` entry) [".java", ".class"]
    isSuffixOf' suffix str =
      length str >= length suffix
        && map toLower (drop (length str - length suffix) str) == suffix

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the Cabal side: 'parseCabalJvmSources'
-- threads @reverse entries ++ acc@ (O(A) per field, O(F*A) overall)
-- and 'resolveCabalJvmSources' merges flags with an 'any' rescan per
-- default. The B3 entry points accumulate entries as a difference
-- list and merge flags through a single strict 'Map', with entry
-- order and refusals identical to the legacy paths.

-- | Merge CLI flags over stanza defaults in one 'Map' pass: CLI
-- entries win, defaults fill the gaps. Equals the legacy merge,
-- order included (See Note [B3 BcoV2 HostVm Perf]).
mergeFlagsB3 :: [(String, Bool)] -> [(String, Bool)] -> [(String, Bool)]
mergeFlagsB3 cli defaults =
  cli ++ [(n, b) | (n, b) <- defaults, Map.notMember n cliSet]
  where
    cliSet = Map.fromList [(n, ()) | (n, _) <- cli]

-- | Parse the @jvm-sources:@ entries with difference-list
-- accumulation instead of the @reverse entries ++ acc@ spine;
-- entries and refusals equal 'parseCabalJvmSources' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
parseCabalJvmSourcesB3 :: CabalTarget -> String -> Either String [String]
parseCabalJvmSourcesB3 target content = go [] (prepLines content) id
  where
    go :: [Frame] -> [CabLine] -> ([String] -> [String]) -> Either String [String]
    go _ [] acc = Right (acc [])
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
                  in case splitEntries (unwords (val : conts)) of
                    Left why -> Left ("cabal file line " ++ show (clNum line) ++ ": " ++ why)
                    Right entries -> go frames' rest' (acc . (entries ++))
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
      Left _ -> False
      Right b -> b
    parseCondText ln cond
      | null (dropWhile isSpace cond) =
          Left ("cabal file line " ++ show ln ++ ": if without a condition")
      | otherwise = case parseCond cond of
          Left why -> Left ("cabal file line " ++ show ln ++ ": " ++ why)
          Right _ -> Right cond
    popTo :: Int -> [Frame] -> [Frame]
    popTo ind = dropWhile (\f -> frIndent f >= ind)
    popInner :: Int -> [Frame] -> [Frame]
    popInner ind = dropWhile (\f -> frIndent f > ind)
