-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @ghc-pure-th@: standalone driver for the 'PureTH' hermetic
-- metaprogramming engine.
--
-- Modes:
--
-- * @--expand FILE@: parse, gate, and expand one splice unit,
--   printing the expanded Haskell to stdout;
-- * @--check-hermetic FILE@: run only the fail-closed impurity gate,
--   printing @(line, col, category, symbol, remediation)@ diagnostics;
-- * @--target=\<triple\>@: stamp splice modules with a target triple
--   (semantics are identical on all 'crossTargets');
-- * @--cas-dir=\<dir\>@: persist content-addressed splice results
--   across runs.
--
-- The driver never spawns subprocesses: no @python@, no @ghc-iserv@,
-- no @java@\/@dotnet@\/@node@. Under a poisoned @PATH@ every mode
-- still works because evaluation stays inside 'BcoV2Interp'.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.Char (isSpace)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThImpurityGate
import PureThParser
import PureThReify (emptyReifyEnv)

-- | CLI options.
data Opts = Opts
  { optExpand :: Bool
  , optCheckHermetic :: Bool
  , optTarget :: String
  , optCasDir :: Maybe String
  , optFile :: Maybe String
  } deriving (Eq, Show)

defaultOpts :: Opts
defaultOpts = Opts False False "jvm-unknown-java25-ghc" Nothing Nothing

-- | Parse command-line arguments.
--
-- B3 audit (See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207'): the
-- walk is already a single linear pass with single-pass prefix
-- matching and newest-first file accumulation, so no rewrite was
-- needed.
parseArgs :: [String] -> Either String Opts
parseArgs = go defaultOpts
  where
    go o [] = case optFile o of
      Nothing
        | optExpand o || optCheckHermetic o -> Left "no input file"
        | otherwise -> Left "usage: ghc-pure-th (--expand | --check-hermetic) FILE [--target=T] [--cas-dir=D]"
      Just _ -> Right o
    go o (a : as)
      | a == "--expand" = go (o { optExpand = True }) as
      | a == "--check-hermetic" = go (o { optCheckHermetic = True }) as
      | "--target=" `isPrefixOf` a = go (o { optTarget = drop 9 a }) as
      | "--cas-dir=" `isPrefixOf` a = go (o { optCasDir = Just (drop 10 a) }) as
      | "--" `isPrefixOf` a = Left ("unknown flag: " ++ a)
      | otherwise = case optFile o of
          Just _ -> Left "too many input files"
          Nothing -> go (o { optFile = Just a }) as
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

-- | Entry point.
main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left msg -> do
      hPutStrLn stderr msg
      exitFailure
    Right opts -> case optFile opts of
      Nothing -> do
        hPutStrLn stderr "no input file"
        exitFailure
      Just file -> do
        srcOrErr <- try (readFile file) :: IO (Either SomeException String)
        case srcOrErr of
          Left ex -> do
            hPutStrLn stderr ("cannot read " ++ file ++ ": " ++ show ex)
            exitFailure
          Right src -> run opts src

-- | Run the requested mode.
run :: Opts -> String -> IO ()
run opts src = case parseSpliceUnit src of
  Left err -> do
    hPutStrLn stderr ("parse error at " ++ show (peLine err) ++ ":" ++ show (peCol err) ++ ": " ++ peMsg err)
    exitFailure
  Right unit
    | optCheckHermetic opts -> do
        case checkSpliceUnit (1, 1) unit of
          GateClean -> do
            putStrLn "hermetic: clean"
            exitSuccess
          GateRefused ds -> do
            mapM_ (hPutStrLn stderr . renderDiagnosis) ds
            exitFailure
    | optExpand opts -> do
        let cfg = defaultEvalConfig { ecTarget = optTarget opts }
        outOrErr <- case (optCasDir opts, unit) of
          (Just dir, UnitSplice _ e) -> expandCached dir cfg e
          _ -> return (expandUnit cfg unit)
        case outOrErr of
          Left errMsg -> do
            hPutStrLn stderr errMsg
            exitFailure
          Right out -> putStrLn out
    | otherwise -> do
        hPutStrLn stderr "choose --expand or --check-hermetic"
        exitFailure

-- | Expand an untyped or typed splice with a file-backed
-- content-addressed cache: on a hit the cached value is reused with
-- zero re-evaluation; on a miss the splice runs through BCOv2 once and
-- the result is stored under its content address.
expandCached :: String -> EvalConfig -> Exp -> IO (Either String String)
expandCached dir cfg e = case expandSpliceLit cfg e of
  -- Pure litE/lift/stringPrimL payloads denote their literal
  -- directly: no evaluation, no cache entry (the value is the
  -- immutable literal itself, never an integer result).
  Just lit -> return (Right (renderExp lit))
  Nothing -> expandCachedEval dir cfg e

-- | Cached BCOv2 evaluation for splices with no pure literal
-- reduction (see 'expandSpliceLit').
expandCachedEval :: String -> EvalConfig -> Exp -> IO (Either String String)
expandCachedEval dir cfg e = do
  let key = spliceKey e emptyReifyEnv
      path = dir ++ "/" ++ ckExprHash key ++ "-" ++ ckEnvHash key ++ ".cache"
  createDirectoryIfMissing True dir
  hit <- doesFileExist path
  if hit
    then do
      contentOrErr <- try (readFile path) :: IO (Either SomeException String)
      case contentOrErr of
        -- Strict whole-file read: trailing garbage after the
        -- numeral is a corrupt cache entry, not a hit (recompute).
        -- Forcing the full spine first also closes the lazy
        -- 'readFile' handle, so the recompute path can rewrite the
        -- same cache file instead of failing with a locked handle.
        Right content -> let len = length content in len `seq` case reads content of
          [(v, rest)] | all isSpace rest -> return (Right (renderExp (LitE (IntegerL (v :: Integer)))))
          _ -> evaluateAndStore path
        Left _ -> evaluateAndStore path
    else evaluateAndStore path
  where
    evaluateAndStore path = case evalSplice cfg e of
      Left err -> return (Left (renderSpliceError err))
      Right r -> do
        storeOrErr <- try (writeFile path (show (srValue r))) :: IO (Either SomeException ())
        case storeOrErr of
          Left ex -> return (Left ("cannot write cache: " ++ show ex))
          Right () -> return (Right (renderExp (srExp r)))

