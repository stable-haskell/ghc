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
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import PureThAst
import PureThBcoV2Eval
import PureThCasCache
import PureThDerive (expandQuasiQuoter)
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
expandCached dir cfg e = do
  let key = spliceKey e emptyReifyEnv
      path = dir ++ "/" ++ ckExprHash key ++ "-" ++ ckEnvHash key ++ ".cache"
  createDirectoryIfMissing True dir
  hit <- doesFileExist path
  if hit
    then do
      contentOrErr <- try (readFile path) :: IO (Either SomeException String)
      case contentOrErr of
        Right content -> case reads content of
          [(v, _)] -> return (Right (renderExp (LitE (IntegerL (v :: Integer)))))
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

-- | Expand one splice unit to Haskell source text.
expandUnit :: EvalConfig -> SpliceUnit -> Either String String
expandUnit cfg unit = case unit of
  UnitQuoteExp e -> fmap renderExp (expandExp cfg e)
  UnitQuoteDec ds -> Right (unlines (map renderDec ds))
  UnitQuoteType t -> Right (renderType t)
  UnitQuotePat p -> Right (renderPat p)
  UnitQuoteTyped e -> fmap renderExp (expandExp cfg e)
  UnitSplice _ e -> case evalSplice cfg e of
    Left err -> Left (renderSpliceError err)
    Right r -> Right (renderExp (srExp r))
  UnitVarQuote n -> Right (renderName n)
  UnitTypeQuote n -> Right ("'" ++ renderName n)
  UnitQuasi q raw -> case expandQuasi q raw of
    Left err -> Left err
    Right e -> fmap renderExp (expandExp cfg e)

-- | Expand nested splices inside an expression: supported integer
-- splices evaluate through BCOv2 and splice back as literals.
expandExp :: EvalConfig -> Exp -> Either String Exp
expandExp cfg e = case e of
  SpliceE k raw x -> case evalSplice cfg x of
    Left err -> Left ("in $(" ++ raw ++ "): " ++ renderSpliceError err)
    Right r -> Right (srExp r)
    where _ = k
  AppE f x -> AppE <$> expandExp cfg f <*> expandExp cfg x
  AppTypeE f t -> AppTypeE <$> expandExp cfg f <*> pure t
  InfixE ml o mr -> InfixE <$> trav ml <*> expandExp cfg o <*> trav mr
    where trav = maybe (Right Nothing) (fmap Just . expandExp cfg)
  UInfixE a o b -> UInfixE <$> expandExp cfg a <*> expandExp cfg o <*> expandExp cfg b
  ParensE x -> ParensE <$> expandExp cfg x
  LamE ps b -> LamE ps <$> expandExp cfg b
  LamCaseE cs -> LamCaseE <$> mapM (expandClause cfg) cs
  TupE xs -> TupE <$> mapM (maybe (Right Nothing) (fmap Just . expandExp cfg)) xs
  UnboxedTupE xs -> UnboxedTupE <$> mapM (maybe (Right Nothing) (fmap Just . expandExp cfg)) xs
  UnboxedSumE x alt arity -> (\y -> UnboxedSumE y alt arity) <$> expandExp cfg x
  ListE xs -> ListE <$> mapM (expandExp cfg) xs
  SigE x t -> SigE <$> expandExp cfg x <*> pure t
  LetE ds b -> LetE ds <$> expandExp cfg b
  CaseE s ms -> CaseE <$> expandExp cfg s <*> mapM (expandMatch cfg) ms
  CondE c t f -> CondE <$> expandExp cfg c <*> expandExp cfg t <*> expandExp cfg f
  MultiIfE gs -> MultiIfE <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandExp cfg x) gs
  DoE ss -> DoE <$> mapM (expandStmt cfg) ss
  CompE ss -> CompE <$> mapM (expandStmt cfg) ss
  ArithSeqE r -> ArithSeqE <$> expandRange cfg r
  TExpE x -> TExpE <$> expandExp cfg x
  QuoteE _ _ -> Right e
  QuasiE q raw -> case expandQuasi q raw of
    Left err -> Left err
    Right x -> expandExp cfg x
  _ -> Right e

-- | Expand a clause body.
expandClause :: EvalConfig -> Clause -> Either String Clause
expandClause cfg (Clause ps b ds) = Clause ps <$> expandBody cfg b <*> pure ds

-- | Expand a match body.
expandMatch :: EvalConfig -> Match -> Either String Match
expandMatch cfg (Match p b ds) = Match p <$> expandBody cfg b <*> pure ds

-- | Expand a body.
expandBody :: EvalConfig -> Body -> Either String Body
expandBody cfg b = case b of
  NormalB x -> NormalB <$> expandExp cfg x
  GuardedB gs -> GuardedB <$> mapM (\(g, x) -> (,) <$> expandGuard cfg g <*> expandExp cfg x) gs

-- | Expand a guard.
expandGuard :: EvalConfig -> Guard -> Either String Guard
expandGuard cfg g = case g of
  NormalG x -> NormalG <$> expandExp cfg x
  PatG s -> PatG <$> expandStmt cfg s

-- | Expand a statement.
expandStmt :: EvalConfig -> Stmt -> Either String Stmt
expandStmt cfg s = case s of
  BindS p x -> BindS p <$> expandExp cfg x
  LetS ds -> Right (LetS ds)
  NoBindS x -> NoBindS <$> expandExp cfg x
  ParS xss -> ParS <$> mapM (mapM (expandStmt cfg)) xss

-- | Expand an arithmetic sequence.
expandRange :: EvalConfig -> Range -> Either String Range
expandRange cfg r = case r of
  FromR x -> FromR <$> expandExp cfg x
  FromThenR x y -> FromThenR <$> expandExp cfg x <*> expandExp cfg y
  FromToR x y -> FromToR <$> expandExp cfg x <*> expandExp cfg y
  FromThenToR x y z -> FromThenToR <$> expandExp cfg x <*> expandExp cfg y <*> expandExp cfg z

-- | Expand a blessed quasi-quoter (library implementation).
expandQuasi :: String -> String -> Either String Exp
expandQuasi = expandQuasiQuoter
