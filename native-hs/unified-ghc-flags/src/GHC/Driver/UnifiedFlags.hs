-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native GHC-compatible command-line flags and response-file parser
-- (Goal 0037 Phase C2, @INV-COMP-007@).
--
-- 'UnifiedFlags' is the closed Phase-C2 flag surface of the single
-- unified binary: mode selectors (@--make@, @--show-iface@, @--info@,
-- @--print-libdir@, @--supported-extensions@, @--numeric-version@),
-- path flags (@-B@, @-o@, @-outputdir@, @-odir@, @-hidir@) and
-- optimisation levels (@-O@, @-O0@, @-O1@, @-O2@, clamped above @-O2@
-- exactly as GHC accepts @-O3@). 'parseUnifiedArgs' parses an
-- already-expanded argument list purely; 'expandResponseFiles' splices
-- @\@response-file@ arguments with a hard nesting bound and cycle
-- refusal; 'parseUnifiedFlags' composes both. Failures are
-- 'FlagError's rendered by 'renderFlagError' with the exact GHC
-- diagnostic shapes observed from @ghc-9.14.1@.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no Hadrian, no build-description evaluation.
--
-- See Note [Supported flag surface].
-- See Note [Response-file expansion bound].
module GHC.Driver.UnifiedFlags
  ( OptLevel (..)
  , UnifiedFlags (..)
  , emptyUnifiedFlags
  , FlagError (..)
  , maxResponseDepth
  , parseUnifiedArgs
  , tokenizeResponseFile
  , expandResponseFiles
  , parseUnifiedFlags
  , renderFlagError
  , renderUnifiedSummary
  , usageText
  ) where

import Control.Exception (IOException, evaluate, try)
import Data.Char (isDigit, isSpace)
import Data.List (intercalate, isPrefixOf, stripPrefix)

-- Note [Supported flag surface]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase C2 covers exactly the flags the unified-binary driver needs
-- first. Every other dash-led token is 'UnrecognisedFlag': fail closed,
-- never silently dropped. The surface mirrors observed @ghc-9.14.1@
-- behaviour point for point:
--
-- * @--make@, @--info@, @--print-libdir@, @--supported-extensions@,
--   @--numeric-version@ are bare switches.
-- * @--show-iface@ takes a separate argument or an @=@-attached one
--   (@--show-iface=X.hi@ opens @X.hi@ on real GHC).
-- * @-B@, @-o@, @-outputdir@, @-odir@, @-hidir@ take a separate
--   argument or an attached one (@-odir\/tmp@ and @-ofoo@ both work on
--   real GHC); a missing argument is 'MissingArgument'.
-- * @-O@ means @-O1@; @-O0@\/@-O1@\/@-O2@ select the level and higher
--   digit runs clamp to 'OptO2' because real GHC compiles @-O3@
--   cleanly. A non-digit suffix (@-On@) is 'MalformedIntArgument'.
-- * A bare @--@ is skipped: real GHC ignores it rather than treating
--   it as a terminator (@ghc -- --numeric-version@ prints the
--   version), and a lone @-@ is likewise skipped.
-- * Anything else is a source file; flags may be repeated and the last
--   occurrence wins, matching GHC's left-to-right driver override.
--
-- Note [Response-file expansion bound]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @\@file@ arguments splice the whitespace-separated, single- and
-- double-quote-aware tokens of @file@ in place (both quote flavours
-- were observed to group on real GHC; backslashes are literal).
-- Includes nest, so expansion carries the lexical include chain and a
-- depth counter. A file already on the chain is 'ResponseFileCycle';
-- nesting deeper than 'maxResponseDepth' is
-- 'ResponseFileDepthExceeded'; an unreadable file is
-- 'ResponseFileNotFound'. The depth bound alone guarantees
-- termination even across symlinked aliases of the same file, where
-- the lexical chain cannot see the loop; real GHC instead panics on a
-- missing response file, so failing closed here is the deliberate
-- Phase-C2 hardening.

-- | Optimisation level selected by @-O@ flags. Higher digit runs
-- (@-O3@ and above) clamp to 'OptO2', as real GHC accepts them.
-- See Note [Supported flag surface].
data OptLevel = OptO0 | OptO1 | OptO2
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The closed Phase-C2 flag surface.
-- See Note [Supported flag surface].
data UnifiedFlags = UnifiedFlags
  { ufMake :: !Bool
  , ufShowIface :: !(Maybe FilePath)
  , ufInfo :: !Bool
  , ufPrintLibdir :: !Bool
  , ufSupportedExtensions :: !Bool
  , ufNumericVersion :: !Bool
  , ufBaseDir :: !(Maybe FilePath)
  , ufOutputFile :: !(Maybe FilePath)
  , ufOutputDir :: !(Maybe FilePath)
  , ufObjectDir :: !(Maybe FilePath)
  , ufHiDir :: !(Maybe FilePath)
  , ufOptLevel :: !(Maybe OptLevel)
  , ufSources :: ![FilePath]
  } deriving (Eq, Show)

-- | No flags selected and no sources: the 'parseUnifiedArgs' seed.
emptyUnifiedFlags :: UnifiedFlags
emptyUnifiedFlags = UnifiedFlags
  { ufMake = False
  , ufShowIface = Nothing
  , ufInfo = False
  , ufPrintLibdir = False
  , ufSupportedExtensions = False
  , ufNumericVersion = False
  , ufBaseDir = Nothing
  , ufOutputFile = Nothing
  , ufOutputDir = Nothing
  , ufObjectDir = Nothing
  , ufHiDir = Nothing
  , ufOptLevel = Nothing
  , ufSources = []
  }

-- | Every way Phase-C2 flag handling fails closed. Rendering via
-- 'renderFlagError' reproduces the exact @ghc-9.14.1@ shapes for the
-- first three; the response-file failures use the same
-- @\<prog\>: \<detail\>@ plus usage-hint shape.
data FlagError
  = UnrecognisedFlag !String
  | MissingArgument !String
  | MalformedIntArgument !String
  | ResponseFileNotFound !FilePath
  | ResponseFileCycle ![FilePath]
  | ResponseFileDepthExceeded !FilePath
  deriving (Eq, Show)

-- | Maximum @\@file@ nesting depth. Sixteen levels cover generated
-- wrapper chains while keeping adversarial nesting cheap.
-- See Note [Response-file expansion bound].
maxResponseDepth :: Int
maxResponseDepth = 16

-- | Pure left-to-right parse of an already-expanded argument list.
-- Later occurrences override earlier ones; see Note [Supported flag
-- surface].
parseUnifiedArgs :: [String] -> Either FlagError UnifiedFlags
parseUnifiedArgs = go emptyUnifiedFlags
  where
    go :: UnifiedFlags -> [String] -> Either FlagError UnifiedFlags
    go st [] = Right st
    go st (arg : rest) = case arg of
      "--" -> go st rest
      "-" -> go st rest
      "--make" -> go (st { ufMake = True }) rest
      "--info" -> go (st { ufInfo = True }) rest
      "--print-libdir" -> go (st { ufPrintLibdir = True }) rest
      "--supported-extensions" ->
        go (st { ufSupportedExtensions = True }) rest
      "--numeric-version" ->
        go (st { ufNumericVersion = True }) rest
      "--show-iface" ->
        nextArg "--show-iface" (\p s -> s { ufShowIface = Just p }) st rest
      "-B" ->
        nextArg "-B" (\p s -> s { ufBaseDir = Just p }) st rest
      "-o" ->
        nextArg "-o" (\p s -> s { ufOutputFile = Just p }) st rest
      "-outputdir" ->
        nextArg "-outputdir" (\p s -> s { ufOutputDir = Just p }) st rest
      "-odir" ->
        nextArg "-odir" (\p s -> s { ufObjectDir = Just p }) st rest
      "-hidir" ->
        nextArg "-hidir" (\p s -> s { ufHiDir = Just p }) st rest
      "-O" -> go (st { ufOptLevel = Just OptO1 }) rest
      _ -> guarded st arg rest
    nextArg flag set st rest = case rest of
      [] -> Left (MissingArgument flag)
      (val : rest') -> go (set val st) rest'
    guarded :: UnifiedFlags -> String -> [String] -> Either FlagError UnifiedFlags
    guarded st arg rest
      | Just path <- stripPrefix "--show-iface=" arg
      , not (null path) =
          go (st { ufShowIface = Just path }) rest
      | Just dir <- stripPrefix "-outputdir" arg
      , not (null dir) =
          go (st { ufOutputDir = Just dir }) rest
      | Just dir <- stripPrefix "-odir" arg
      , not (null dir) =
          go (st { ufObjectDir = Just dir }) rest
      | Just dir <- stripPrefix "-hidir" arg
      , not (null dir) =
          go (st { ufHiDir = Just dir }) rest
      | Just file <- stripPrefix "-o" arg
      , not (null file) =
          go (st { ufOutputFile = Just file }) rest
      | Just dir <- stripPrefix "-B" arg
      , not (null dir) =
          go (st { ufBaseDir = Just dir }) rest
      | Just suffix <- stripPrefix "-O" arg
      , not (null suffix) =
          case parseOptSuffix suffix of
            Just level -> go (st { ufOptLevel = Just level }) rest
            Nothing -> Left (MalformedIntArgument arg)
      | "-" `isPrefixOf` arg =
          Left (UnrecognisedFlag arg)
      | otherwise =
          go (st { ufSources = ufSources st ++ [arg] }) rest

-- | Parse an @-O@ suffix: all-digit runs select (and clamp to) the
-- level, anything else is rejected. See Note [Supported flag
-- surface].
parseOptSuffix :: String -> Maybe OptLevel
parseOptSuffix suffix
  | null suffix = Nothing
  | all isDigit suffix =
      Just (if length suffix > 2 then OptO2 else clamp (foldl step 0 suffix))
  | otherwise = Nothing
  where
    step :: Int -> Char -> Int
    step n c = n * 10 + fromEnum c - fromEnum '0'
    clamp :: Int -> OptLevel
    clamp n
      | n <= 0 = OptO0
      | n == 1 = OptO1
      | otherwise = OptO2

-- | Split response-file bytes into arguments: whitespace separates,
-- single and double quotes group (the quote characters themselves are
-- dropped), and an unterminated quote runs to end of file. Never
-- produces empty tokens from blank input.
-- See Note [Response-file expansion bound].
tokenizeResponseFile :: String -> [String]
tokenizeResponseFile input = tokens (dropWhile isSpace input)
  where
    tokens :: String -> [String]
    tokens [] = []
    tokens s =
      let (tok, rest) = token [] False False s
      in tok : tokens (dropWhile isSpace rest)
    token :: [Char] -> Bool -> Bool -> String -> (String, String)
    token acc _ _ [] = (reverse acc, [])
    token acc inSingle inDouble (c : cs)
      | c == '"' && not inSingle =
          token acc inSingle (not inDouble) cs
      | c == '\'' && not inDouble =
          token acc (not inSingle) inDouble cs
      | isSpace c && not inSingle && not inDouble =
          (reverse acc, c : cs)
      | otherwise =
          token (c : acc) inSingle inDouble cs

-- | Strictly read a response file: 'Nothing' when it is missing or
-- unreadable.
readResponseFile :: FilePath -> IO (Maybe String)
readResponseFile path = do
  opened <- (try (readFile path) :: IO (Either IOException String))
  case opened of
    Left _ -> return Nothing
    Right content -> do
      forced <- (try (evaluate (length content)) :: IO (Either IOException Int))
      case forced of
        Left _ -> return Nothing
        Right _ -> return (Just content)

-- | Splice @\@file@ arguments in place with cycle refusal and the
-- 'maxResponseDepth' bound. A lone @\@ is kept as a source name.
-- See Note [Response-file expansion bound].
expandResponseFiles :: [String] -> IO (Either FlagError [String])
expandResponseFiles = expand [] 0
  where
    expand :: [FilePath] -> Int -> [String] -> IO (Either FlagError [String])
    expand _ _ [] = return (Right [])
    expand chain depth (arg : rest) = case stripAt arg of
      Nothing -> do
        tailResult <- expand chain depth rest
        case tailResult of
          Left err -> return (Left err)
          Right toks -> return (Right (arg : toks))
      Just path
        | path `elem` chain ->
            return (Left (ResponseFileCycle (chain ++ [path])))
        | depth >= maxResponseDepth ->
            return (Left (ResponseFileDepthExceeded path))
        | otherwise -> do
            content <- readResponseFile path
            case content of
              Nothing -> return (Left (ResponseFileNotFound path))
              Just text -> do
                headResult <- expand (chain ++ [path]) (depth + 1)
                  (tokenizeResponseFile text)
                case headResult of
                  Left err -> return (Left err)
                  Right toks -> do
                    tailResult <- expand chain depth rest
                    case tailResult of
                      Left err -> return (Left err)
                      Right toks' -> return (Right (toks ++ toks'))
    stripAt :: String -> Maybe FilePath
    stripAt ('@' : path)
      | not (null path) = Just path
    stripAt _ = Nothing

-- | Expand @\@files@ then parse: the full Phase-C2 driver entry point.
parseUnifiedFlags :: [String] -> IO (Either FlagError UnifiedFlags)
parseUnifiedFlags args = do
  expanded <- expandResponseFiles args
  case expanded of
    Left err -> return (Left err)
    Right toks -> return (parseUnifiedArgs toks)

-- | Render a failure with the exact @ghc-9.14.1@ shapes:
-- @\<prog\>: unrecognised flag: F@,
-- @\<prog\>: on the commandline: missing argument for flag: F@ and
-- @\<prog\>: on the commandline: malformed integer argument in F@,
-- each followed by the usage hint; response-file failures reuse the
-- same @\<prog\>: \<detail\>@ plus hint shape.
renderFlagError :: String -> FlagError -> String
renderFlagError prog err = prog ++ ": " ++ detail ++ "\n" ++ usageHint
  where
    usageHint = "Usage: For basic information, try the `--help' option."
    detail = case err of
      UnrecognisedFlag flag ->
        "unrecognised flag: " ++ flag ++ "\n"
      MissingArgument flag ->
        "on the commandline: missing argument for flag: " ++ flag
      MalformedIntArgument flag ->
        "on the commandline: malformed integer argument in " ++ flag
      ResponseFileNotFound path ->
        "response file not found: " ++ path
      ResponseFileCycle chain ->
        "response file cycle detected: " ++ intercalate " -> " chain
      ResponseFileDepthExceeded path ->
        "response file nesting too deep (maximum depth "
          ++ show maxResponseDepth
          ++ "): "
          ++ path

-- | Render the selected flags as stable @key=value@ lines with one
-- @source=@ line per source file, for driver output and tests.
renderUnifiedSummary :: UnifiedFlags -> String
renderUnifiedSummary flags =
  unlines
    ( [ "make=" ++ yesNo (ufMake flags)
      , "show-iface=" ++ optPath (ufShowIface flags)
      , "info=" ++ yesNo (ufInfo flags)
      , "print-libdir=" ++ yesNo (ufPrintLibdir flags)
      , "supported-extensions=" ++ yesNo (ufSupportedExtensions flags)
      , "numeric-version=" ++ yesNo (ufNumericVersion flags)
      , "basedir=" ++ optPath (ufBaseDir flags)
      , "output=" ++ optPath (ufOutputFile flags)
      , "outputdir=" ++ optPath (ufOutputDir flags)
      , "odir=" ++ optPath (ufObjectDir flags)
      , "hidir=" ++ optPath (ufHiDir flags)
      , "opt=" ++ optLevel (ufOptLevel flags)
      ]
        ++ map ("source=" ++) (ufSources flags)
    )
  where
    yesNo :: Bool -> String
    yesNo True = "yes"
    yesNo False = "no"
    optPath :: Maybe FilePath -> String
    optPath current = case current of
      Nothing -> "-"
      Just path -> path
    optLevel :: Maybe OptLevel -> String
    optLevel current = case current of
      Nothing -> "none"
      Just OptO0 -> "O0"
      Just OptO1 -> "O1"
      Just OptO2 -> "O2"

-- | Compact driver usage covering exactly the Phase-C2 surface. The
-- one-line hint inside 'renderFlagError' reproduces GHC's own usage
-- pointer verbatim; this fuller text documents the flags the single
-- binary accepts in this phase.
usageText :: String
usageText = unlines
  [ "Usage: unified-ghc [FLAG]... [SOURCE]..."
  , ""
  , "  --make                  build dependencies (GHC --make mode)"
  , "  --show-iface FILE       dump the interface in FILE"
  , "  --info                  print compiler info"
  , "  --print-libdir          print the library directory"
  , "  --supported-extensions  list supported language extensions"
  , "  --numeric-version       print the version number"
  , "  -B DIR                  compiler library directory"
  , "  -o FILE                 output file"
  , "  -outputdir DIR          output directory for build products"
  , "  -odir DIR               object file directory"
  , "  -hidir DIR              interface file directory"
  , "  -O, -O0, -O1, -O2        optimisation level (-O means -O1)"
  , "  @FILE                   read additional flags from FILE"
  ]
