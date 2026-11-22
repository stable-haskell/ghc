-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell LLVM bitcode pipe filter (builds to @ghc-bc-pipe@).
--
-- A standard-IO filter over the pinned bitcode APIs: thaw (decode) an
-- 'LlvmModule', optionally run the optimization pipeline ('BitcodeOpt')
-- and/or the module linter ('BitcodeLinter'), then freeze (encode) the
-- result. The default mode is a thaw\/re-emit identity filter. No
-- external tool is ever spawned: @System.Process@ is not imported and
-- every transformation runs in-process on 'LlvmModule'
-- (INV-COMP-006: pure filter).
--
-- Build and run (artifacts stay outside the worktree):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -outputdir /tmp/wt-llvm-bc-pipe-build \
--   -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/bitcode-pipe \
--   --make native-hs/bitcode-pipe/BitcodePipeMain.hs \
--   -o /tmp/wt-llvm-bc-pipe-build/ghc-bc-pipe
-- @
module Main (main) where

import BitcodeLinter (LintIssue, lintModule)
import BitcodeOpt (OptStats, runBitcodePipeline)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import LlvmBitcodeAst (LlvmModule)
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule, writeBitcodeFile)

import Control.Exception (try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (intercalate, stripPrefix)
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)
import System.IO (hPutStrLn, hSetBinaryMode, stderr, stdin, stdout)

-- ---------------------------------------------------------------------------
-- * Options
-- ---------------------------------------------------------------------------

-- | Parsed command-line options.
data Options = Options
  { optInput :: !(Maybe FilePath)
  , optOutput :: !(Maybe FilePath)
  , optCheck :: !Bool
  , optToSexpr :: !Bool
  , optFromSexpr :: !Bool
  , optPasses :: !(Maybe [String])
  , optDoLint :: !Bool
  , optHelp :: !Bool
  }

-- | Defaults: identity filter over stdin to binary stdout.
defaultOptions :: Options
defaultOptions = Options
  { optInput = Nothing
  , optOutput = Nothing
  , optCheck = False
  , optToSexpr = False
  , optFromSexpr = False
  , optPasses = Nothing
  , optDoLint = False
  , optHelp = False
  }

-- | Pass names accepted by '--opt' (passed through to
-- 'runBitcodePipeline'; bare '--opt' means @all@).
allowedPasses :: [String]
allowedPasses = ["const", "dce", "got-devirt", "global-dce", "all"]

-- | Usage text printed by '--help' and after usage errors.
usage :: String
usage = unlines
  [ "usage: ghc-bc-pipe [options]"
  , ""
  , "  Pure LLVM bitcode filter: thaw stdin (or --in) to a module,"
  , "  optionally optimize and/or lint, then emit .bc to stdout (or -o)."
  , ""
  , "  --in <file>          read input bytes from <file> instead of stdin"
  , "  -o <file>            write output bytes to <file> instead of stdout"
  , "  --thaw-freeze-check  verify thaw+re-encode is byte-identical;"
  , "                       print OK with byte count, emit no output"
  , "  --to-sexpr           emit the module as S-expression text"
  , "  --from-sexpr         decode the input as S-expression text"
  , "  --opt[=spec]         run opt passes, then emit .bc plus an"
  , "                       stderr stats line (bare --opt means all;"
  , "                       spec is a comma-separated subset of"
  , "                       const,dce,got-devirt,global-dce,all)"
  , "  --lint               lint the (optimized, if --opt) module: print"
  , "                       issues to stderr, exit 1 if any"
  , "  --help               print this usage"
  , ""
  , "  --thaw-freeze-check emits no output and takes no other mode"
  , "  flags; --to-sexpr conflicts with --from-sexpr and --opt."
  ]

-- | Parse @argv@. Unknown flags, missing arguments, unknown opt
-- passes and conflicting mode flags are usage errors.
parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go o [] = validateOptions o
    go o ("--help" : _) = Right o { optHelp = True }
    go o ("-h" : _) = Right o { optHelp = True }
    go o ("--thaw-freeze-check" : rest) = go o { optCheck = True } rest
    go o ("--to-sexpr" : rest) = go o { optToSexpr = True } rest
    go o ("--from-sexpr" : rest) = go o { optFromSexpr = True } rest
    go o ("--lint" : rest) = go o { optDoLint = True } rest
    go o ("--opt" : rest) = go o { optPasses = Just ["all"] } rest
    go o ("--in" : path : rest) = go o { optInput = Just path } rest
    go _ ("--in" : []) = Left "missing argument: --in <file>"
    go o ("-o" : path : rest) = go o { optOutput = Just path } rest
    go _ ("-o" : []) = Left "missing argument: -o <file>"
    go o (arg : rest)
      | Just spec <- stripPrefix "--opt=" arg =
          case parseOptSpec spec of
            Left err -> Left err
            Right passes -> go o { optPasses = Just passes } rest
      | Just path <- stripPrefix "--in=" arg =
          go o { optInput = Just path } rest
      | otherwise = Left ("unknown argument: " ++ arg)

-- | Reject conflicting mode-flag combinations.
validateOptions :: Options -> Either String Options
validateOptions o
  | optCheck o && (optToSexpr o || optFromSexpr o || optDoLint o
                    || hasPasses || hasOutput) =
      Left "--thaw-freeze-check emits no output and takes no other mode flags"
  | optToSexpr o && optFromSexpr o =
      Left "cannot combine --to-sexpr with --from-sexpr"
  | optToSexpr o && hasPasses =
      Left "cannot combine --to-sexpr with --opt"
  | otherwise = Right o
  where
    hasPasses = case optPasses o of
      Just _ -> True
      Nothing -> False
    hasOutput = case optOutput o of
      Just _ -> True
      Nothing -> False

-- | Parse and validate an '--opt=spec' pass list.
parseOptSpec :: String -> Either String [String]
parseOptSpec spec = mapM checkPass (splitOnComma spec)
  where
    checkPass p
      | p `elem` allowedPasses = Right p
      | otherwise =
          Left ("unknown opt pass: " ++ show p
                ++ " (expected comma-separated subset of "
                ++ intercalate "," allowedPasses ++ ")")

-- | Split a comma-separated list (no dependencies beyond base).
splitOnComma :: String -> [String]
splitOnComma s = case break (== ',') s of
  (field, []) -> [field]
  (field, _ : rest) -> field : splitOnComma rest

-- ---------------------------------------------------------------------------
-- * Pipe
-- ---------------------------------------------------------------------------

-- | Entry point. Exit 0 on success; usage, input, decode, opt and
-- lint failures exit 1 with a stderr message.
main :: IO ()
main = do
  args <- getArgs
  opts <- case parseArgs args of
    Left err -> die (err ++ "\n" ++ usage)
    Right o -> return o
  if optHelp opts
    then do
      putStr usage
      exitSuccess
    else runPipe opts

-- | Read input, decode to a module, then dispatch to check or emit.
runPipe :: Options -> IO ()
runPipe opts = do
  input <- readInputBytes (optInput opts)
  modul <- case decodeInput opts input of
    Left err -> die ("decode error: " ++ err)
    Right m -> return m
  if optCheck opts
    then runThawFreezeCheck input modul
    else runEmit opts modul

-- | Decode input bytes: S-expression text with '--from-sexpr',
-- bitcode otherwise.
decodeInput :: Options -> ByteString -> Either String LlvmModule
decodeInput opts input
  | optFromSexpr opts = thawBcSexpr input
  | otherwise = thawBitcode input

-- | Read input bytes: '--in <file>' or binary stdin.
readInputBytes :: Maybe FilePath -> IO ByteString
readInputBytes input = case input of
  Just path -> do
    result <- try (BS.readFile path) :: IO (Either IOError ByteString)
    case result of
      Left err -> die ("input error: " ++ show err)
      Right bytes -> return bytes
  Nothing -> do
    hSetBinaryMode stdin True
    BS.getContents

-- | Verify thaw+re-encode is byte-identical: print an OK line with
-- the byte count and exit 0, else stderr and exit 1. Emits no
-- output bytes.
runThawFreezeCheck :: ByteString -> LlvmModule -> IO ()
runThawFreezeCheck input modul =
  if encodeModule modul == input
    then putStrLn
           ("thaw-freeze-check OK: " ++ show (BS.length input) ++ " bytes")
    else die ("thaw-freeze-check MISMATCH: re-encoded module differs "
              ++ "from input (" ++ show (BS.length input)
              ++ " input bytes)")

-- | Optionally optimize, optionally lint, then emit @.bc@ (or
-- S-expression text with '--to-sexpr') to '-o' or binary stdout.
runEmit :: Options -> LlvmModule -> IO ()
runEmit opts modul0 = do
  modul1 <- case optPasses opts of
    Nothing -> return modul0
    Just passes -> case runBitcodePipeline passes modul0 of
      Left err -> die ("opt error: " ++ err)
      Right (modul', stats) -> do
        hPutStrLn stderr (statsLine stats)
        return modul'
  if optDoLint opts
    then lintOrDie modul1
    else return ()
  if optToSexpr opts
    then emitSexpr opts modul1
    else emitBitcode opts modul1

-- | Emit S-expression text to '-o' or binary stdout.
emitSexpr :: Options -> LlvmModule -> IO ()
emitSexpr opts modul = do
  let outBytes = freezeBcSexpr modul
  case optOutput opts of
    Just path -> BS.writeFile path outBytes
    Nothing -> do
      hSetBinaryMode stdout True
      BS.putStr outBytes

-- | Emit @.bc@ bytes to '-o' (via 'writeBitcodeFile') or binary
-- stdout.
emitBitcode :: Options -> LlvmModule -> IO ()
emitBitcode opts modul = case optOutput opts of
  Just path -> writeBitcodeFile path modul
  Nothing -> do
    hSetBinaryMode stdout True
    BS.putStr (encodeModule modul)

-- | Lint the module: issues go to stderr with exit 1; a clean
-- module prints @lint OK@ to stderr (stdout stays purely binary
-- for the emitted bytes).
lintOrDie :: LlvmModule -> IO ()
lintOrDie modul =
  case lintModule modul of
    [] -> hPutStrLn stderr "lint OK"
    issues -> do
      mapM_ (hPutStrLn stderr . lintLine) issues
      die ("lint FAILED: " ++ show (length issues) ++ " issue(s)")

-- | Render one linter issue for stderr.
lintLine :: LintIssue -> String
lintLine issue = "lint: " ++ show issue

-- | Render the optimizer statistics line for stderr. The field
-- names name the folded/dce/devirt/pruned counters; the full
-- 'OptStats' record follows so no counter is ever dropped.
statsLine :: OptStats -> String
statsLine stats = "opt folded/dce/devirt/pruned: " ++ show stats
