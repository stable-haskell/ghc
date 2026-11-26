-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-wasmgc-jsffi@: standalone CLI compiling @.jsffi@ (also
-- @.mstg@\/@.bmstg@-adjacent) specs into @<out>.wasm@ + @<out>.mjs@.
--
-- Spec lines (@#@ comments and blanks ignored):
--
-- > builtins js-string | polyfill
-- > async jspi | cont-stack
-- > import unsafe|safe|interruptible <hsName> <args...> -> <result> = "<snippet>"
-- > export "<jsName>" <hsName> <args...> -> <result>
-- > reexport "<jsName>" <importHsName> <args...> -> <result>
--
-- Type tokens: @JSVal JSString Int Int32 Int64 Word Word32 Word64
-- Double Bool ()@, results additionally @IO <t>@.  The CLI lowers
-- imports plus re-exports of imports (defined-function exports are a
-- library-API concern via 'HsFunc'); every output is verified before
-- it is written.  Compilation performs zero subprocess calls
-- (INV-COMP-006): only file reads\/writes plus pure lowering.
module Main (main) where

import qualified Data.ByteString as B
import Data.List (isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (dropExtension, takeBaseName)
import System.IO (hPutStrLn, stderr)

import WasmGcAst (FuncType (..), Instr (..))
import WasmGcBinaryWriter (writeWasm)
import WasmGcJsFfiAst
import WasmGcJsFfiLower
import WasmGcMjsEmitter
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- | CLI options.
data Options = Options
  { optBuiltins :: Maybe BuiltinMode
  , optAsync :: Maybe AsyncMode
  , optVerifyOnly :: Bool
  , optOut :: Maybe FilePath
  , optInput :: Maybe FilePath
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options Nothing Nothing False Nothing Nothing

-- | Parse @argv@.
parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go o [] = Right o
    go o ("--builtins=js-string" : rest) = go (o { optBuiltins = Just BuiltinPrefer }) rest
    go o ("--builtins=polyfill" : rest) = go (o { optBuiltins = Just PolyfillAlways }) rest
    go o ("--async=jspi" : rest) = go (o { optAsync = Just AsyncJspi }) rest
    go o ("--async=cont-stack" : rest) = go (o { optAsync = Just AsyncContStack }) rest
    go _ ("--async=cont_stack" : _) = Left "did you mean --async=cont-stack?"
    go _ (a : _) | "--builtins=" `isPrefixOf` a = Left ("unknown --builtins mode: " ++ a)
    go _ (a : _) | "--async=" `isPrefixOf` a = Left ("unknown --async mode: " ++ a)
    go o ("--verify" : rest) = go (o { optVerifyOnly = True }) rest
    go o ("-o" : out : rest) = go (o { optOut = Just out }) rest
    go _ ("-o" : []) = Left "-o requires an output prefix"
    go o (f : rest) = case optInput o of
      Nothing -> go (o { optInput = Just f }) rest
      Just _ -> Left ("unexpected extra argument: " ++ f)

-- | Raw parsed spec.
data Spec = Spec
  { specBuiltins :: BuiltinMode
  , specAsync :: AsyncMode
  , specImports :: [JsImportDecl]
  , specExports :: [(JsExportDecl, HsFunc)]
  , specReExports :: [(JsExportDecl, String)]
  } deriving (Eq, Show)

emptySpec :: Spec
emptySpec = Spec BuiltinPrefer AsyncJspi [] [] []

-- | Parse a whole spec file.
parseSpec :: String -> Either String Spec
parseSpec = go emptySpec . zip [1 :: Int ..] . lines
  where
    go spec [] = Right spec
    go spec ((n, raw) : rest) =
      let line = takeWhile (/= '#') raw
          toks = words line
      in if null toks
        then go spec rest
        else case parseLine toks raw of
          Left err -> Left ("line " ++ show n ++ ": " ++ err)
          Right f -> go (f spec) rest

-- | Parse one spec line into a spec update (blank lines are
-- filtered by the caller).
parseLine :: [String] -> String -> Either String (Spec -> Spec)
parseLine [] _ = Left "empty directive"
parseLine (w : ws) raw = case w of
  "builtins" -> case ws of
    [mode] -> case mode of
      "js-string" -> Right (\s -> s { specBuiltins = BuiltinPrefer })
      "polyfill" -> Right (\s -> s { specBuiltins = PolyfillAlways })
      _ -> Left ("unknown builtins mode: " ++ mode)
    _ -> Left "builtins requires exactly one mode"
  "async" -> case ws of
    [mode] -> case mode of
      "jspi" -> Right (\s -> s { specAsync = AsyncJspi })
      "cont-stack" -> Right (\s -> s { specAsync = AsyncContStack })
      _ -> Left ("unknown async mode: " ++ mode)
    _ -> Left "async requires exactly one mode"
  "import" -> case ws of
    (safety : hs : rest) -> do
      safe <- parseSafety safety
      (sigToks, snippet) <- splitSnippet rest raw
      (args, res) <- parseSig sigToks
      let decl = JsImportDecl hs snippet safe args res
      Right (\s -> s { specImports = specImports s ++ [decl] })
    _ -> Left "import requires <safety> <hsName> <signature> = \"<snippet>\""
  "export" -> do
    (js, hs, sigToks) <- parseExportHead ws
    (args, res) <- parseSig sigToks
    let e = JsExportDecl js hs args res
    Right (\s -> s { specExports = specExports s ++ [(e, stubFunc e)] })
  "reexport" -> do
    (js, hs, sigToks) <- parseExportHead ws
    (args, res) <- parseSig sigToks
    Right (\s -> s { specReExports = specReExports s ++ [(JsExportDecl js hs args res, hs)] })
  _ -> Left ("unknown directive: " ++ w)

-- | A CLI-declared @export@ with no library-supplied body lowers to
-- an @unreachable@-trapping stub: calling it is a loud failure, and
-- verification stays green.  Real bodies come from the library API.
stubFunc :: JsExportDecl -> HsFunc
stubFunc e = HsFunc (jeHsName e) sig [I_Unreachable]
  where
    sig = case signatureOf (jeArgTypes e) (jeResultType e) of
      Right s -> s
      Left _ -> FuncType [] []

parseSafety :: String -> Either String JsSafety
parseSafety "unsafe" = Right JsUnsafe
parseSafety "safe" = Right JsSafe
parseSafety "interruptible" = Right JsInterruptible
parseSafety s = Left ("unknown safety: " ++ s)

-- | Split @<sig toks> = "<snippet>"@: the raw line is authoritative
-- for the snippet (it may contain spaces and @=@).
splitSnippet :: [String] -> String -> Either String ([String], String)
splitSnippet toks raw = case break (== "=") toks of
  (sig, "=" : _) -> do
    snippet <- extractQuoted raw
    Right (sig, snippet)
  _ -> Left "import requires = \"<snippet>\""

-- | Extract the first double-quoted span from the raw line.
extractQuoted :: String -> Either String String
extractQuoted raw = case dropWhile (/= '"') raw of
  ('"' : rest) -> case break (== '"') rest of
    (snippet, '"' : _) -> Right snippet
    _ -> Left "unterminated snippet quote"
  _ -> Left "import requires a double-quoted snippet"

-- | Parse @export@\/@reexport@ head: quoted JS name, Haskell name,
-- then signature tokens.
parseExportHead :: [String] -> Either String (String, String, [String])
parseExportHead toks = case toks of
  (q : hs : sig)
    | isQuoted q -> Right (unquote q, hs, sig)
    | otherwise -> Left "export requires a quoted JS name"
  _ -> Left "export requires \"<jsName>\" <hsName> <signature>"

isQuoted :: String -> Bool
isQuoted s = length s >= 2 && startsQuote && endsQuote
  where
    startsQuote = case s of
      ('"' : _) -> True
      _ -> False
    endsQuote = case reverse s of
      ('"' : _) -> True
      _ -> False

unquote :: String -> String
unquote s = case s of
  ('"' : cs) -> case reverse cs of
    ('"' : revMid) -> reverse revMid
    _ -> s
  _ -> s

-- | Parse @<args...> -> <result>@ token sequences.
parseSig :: [String] -> Either String ([JsType], JsType)
parseSig toks = case break (== "->") toks of
  (_, []) -> Left "signature requires ->"
  (lhs, _ : rhs) -> do
    args <- parseTypeSeq lhs
    res <- parseJsType (unwords rhs)
    Right (args, res)

-- | Parse a sequence of argument type tokens (@IO@ consumes two).
parseTypeSeq :: [String] -> Either String [JsType]
parseTypeSeq [] = Right []
parseTypeSeq ("IO" : t : rest) = do
  base <- parseJsType t
  more <- parseTypeSeq rest
  Right (JT_IO base : more)
parseTypeSeq (t : rest) = do
  base <- parseJsType t
  more <- parseTypeSeq rest
  Right (base : more)

-- | Replace every occurrence of a needle.
replaceAll :: String -> String -> String -> String
replaceAll _ _ [] = []
replaceAll needle rep hay@(c : _)
  | null needle = hay
  | needle `isPrefixOf` hay = rep ++ replaceAll needle rep (drop (length needle) hay)
  | otherwise = c : replaceAll needle rep (drop 1 hay)

main :: IO ()
main = do
  argv <- getArgs
  case parseArgs argv of
    Left err -> die ("usage: ghc-wasmgc-jsffi [--builtins=js-string|polyfill]"
      ++ " [--async=jspi|cont-stack] [--verify] [-o OUT] INPUT.jsffi\n" ++ err)
    Right opts -> case optInput opts of
      Nothing -> die "no input spec (usage: ghc-wasmgc-jsffi [-o OUT] INPUT.jsffi)"
      Just input -> run opts input

run :: Options -> FilePath -> IO ()
run opts input = do
  raw <- readFile input
  spec <- either die return (parseSpec raw)
  let builtins = maybe (specBuiltins spec) id (optBuiltins opts)
      amode = maybe (specAsync spec) id (optAsync opts)
      cfg = LowerConfig amode (builtins == BuiltinPrefer)
  lr <- either die return
    (lowerModule cfg (specImports spec) (specExports spec) (specReExports spec))
  let bytes = writeWasm (lrModule lr)
  _ <- either die return (verifyWasmModule (lrModule lr))
  _ <- either die return (verifyWasmGcBytes bytes)
  let digest = emitManifest bytes
  if optVerifyOnly opts
    then putStrLn ("verify ok: " ++ digest)
    else do
      let outBase = maybe (dropExtension input) id (optOut opts)
          stem = takeBaseName outBase
          mjsOpts = MjsOptions builtins amode
          mjsRaw = emitMjs stem mjsOpts lr
          mjs = replaceAll mjsManifestPlaceholder digest mjsRaw
      B.writeFile (outBase ++ ".wasm") bytes
      writeFile (outBase ++ ".mjs") mjs
      putStrLn digest

die :: String -> IO a
die msg = hPutStrLn stderr ("ghc-wasmgc-jsffi: " ++ msg) >> exitFailure
