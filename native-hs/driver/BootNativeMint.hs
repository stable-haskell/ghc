-- SPDX-License-Identifier: Apache-2.0
-- | Setup-only mint for the installer-owned persisted native boot-validation
-- receipt (Goal29 lane C). Runs ONE fresh native FullValidation pass
-- against an already-installed prefix and persists @boot-native-receipt.json@
-- plus its SHA record into the given output directory. Never used on the
-- production path: the gate ('SourceToJar.validateBootDocsNative') reads
-- the installed copy and accepts it WITHOUT semantic revalidation only on
-- exact 'checkBootReuse' equality, otherwise falling back to a full pass.
--
-- The mint runs the gate's own establishment derivation
-- ('SourceToJar.mintBootNativeReceipt'), so minted bindings match gate
-- bindings by construction: same discovery, same snapshot order, same
-- 16 MiB boot owner cap, same validator identity, same profile. The tool
-- binding is the argv @--java@ spelling, which must equal the install
-- record (@jdk-home.txt@): the mint refuses otherwise, so a receipt can
-- never bless a foreign toolchain.
--
-- Usage:
-- boot-native-mint --home H --java J --supervisor S --sha256sum E --out O
--   [--timeout T] [--cpu C]
--
-- Exit codes: 0 minted; 1 refusal (evidence on stderr); 2 caller usage
-- failure. Setup only (heavy Root window: one full 207-document pass).
--
-- Strict pinned GHC -Wall -Werror. The build closure mirrors
-- native-jar-build (the mint links the driver gate); execution is owed
-- to a Root strict window.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import DriverBinding (shaProvider)
import InstalledResources
  ( DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , discoverInstalledResources
  )
import Jstg.Json (JVal, parseJson)
import SourceToJar
  ( JarRequest (..)
  , mintBootNativeReceipt
  , renderFailure
  )
import SupervisedCapture (CaptureCaps (..))
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , executable
  , removeDirectoryRecursive
  )
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), isAbsolute, takeDirectory)
import System.IO (hPutStrLn, stderr)

-- | Parsed mint invocation. Every path is caller-bound and absolute;
-- timeouts are per-tool supervisor bounds (the FullValidation pass
-- itself is pure Haskell and unbounded here, as in the gate).
data MintOpts = MintOpts
  { moHome :: !(Maybe FilePath)
  , moJava :: !(Maybe FilePath)
  , moSupervisor :: !(Maybe FilePath)
  , moSha256sum :: !(Maybe FilePath)
  , moOut :: !(Maybe FilePath)
  , moTimeout :: !(Maybe Double)
  , moCpu :: !(Maybe Double)
  } deriving (Eq, Show)

defaultMintOpts :: MintOpts
defaultMintOpts = MintOpts Nothing Nothing Nothing Nothing Nothing Nothing Nothing

usage :: String -> String
usage prog =
  "usage: " ++ prog
  ++ " --home H --java J --supervisor S --sha256sum E --out O"
  ++ " [--timeout T] [--cpu C]"

mintCaps :: CaptureCaps
mintCaps =
  CaptureCaps
    { capStdout = 1048576
    , drainStdout = 1048576
    , capStderr = 1048576
    , drainStderr = 1048576
    }

parseArgs :: [String] -> Either String MintOpts
parseArgs argv = go defaultMintOpts argv >>= check
  where
    go opts [] = Right opts
    go opts ("--home" : value : rest) = case moHome opts of
      Just _ -> Left "duplicate flag: --home"
      Nothing -> go (opts { moHome = Just value }) rest
    go opts ("--java" : value : rest) = case moJava opts of
      Just _ -> Left "duplicate flag: --java"
      Nothing -> go (opts { moJava = Just value }) rest
    go opts ("--supervisor" : value : rest) = case moSupervisor opts of
      Just _ -> Left "duplicate flag: --supervisor"
      Nothing -> go (opts { moSupervisor = Just value }) rest
    go opts ("--sha256sum" : value : rest) = case moSha256sum opts of
      Just _ -> Left "duplicate flag: --sha256sum"
      Nothing -> go (opts { moSha256sum = Just value }) rest
    go opts ("--out" : value : rest) = case moOut opts of
      Just _ -> Left "duplicate flag: --out"
      Nothing -> go (opts { moOut = Just value }) rest
    go opts ("--timeout" : raw : rest) = case moTimeout opts of
      Just _ -> Left "duplicate flag: --timeout"
      Nothing -> case reads raw of
        [(value, "")] | value > 0 && not (isInfinite value) && not (isNaN value) -> go (opts { moTimeout = Just value }) rest
        _ -> Left ("--timeout must be a positive finite number (got " ++ raw ++ ")")
    go opts ("--cpu" : raw : rest) = case moCpu opts of
      Just _ -> Left "duplicate flag: --cpu"
      Nothing -> case reads raw of
        [(value, "")] | value > 0 && not (isInfinite value) && not (isNaN value) -> go (opts { moCpu = Just value }) rest
        _ -> Left ("--cpu must be a positive finite number (got " ++ raw ++ ")")
    go _ (flag : _) = Left ("unknown or unpaired flag: " ++ flag)
    check opts = case opts of
      MintOpts (Just _) (Just _) (Just _) (Just _) (Just _) _ _ -> Right opts
      _ -> Left "missing required flag (want --home H --java J --supervisor S --sha256sum E --out O)"

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'strip' drops leading whitespace before the single
-- reverse-drop-reverse trailing pass: the old
-- @dropWhile isSpace . reverse . dropWhile isSpace . reverse@
-- spelling reversed the (already droppable) leading run twice.
-- Results are identical.
strip :: String -> String
strip text = reverse (dropWhile isSpace (reverse (dropWhile isSpace text)))

requireAbsoluteFile :: String -> FilePath -> IO (Either String ())
requireAbsoluteFile label path
  | not (isAbsolute path) =
      return (Left (label ++ " must be absolute (got " ++ path ++ ")"))
  | otherwise = do
      exists <- doesFileExist path
      if not exists
        then return (Left (label ++ " is missing (got " ++ path ++ ")"))
        else return (Right ())

requireAbsoluteDir :: String -> FilePath -> IO (Either String ())
requireAbsoluteDir label path
  | not (isAbsolute path) =
      return (Left (label ++ " must be absolute (got " ++ path ++ ")"))
  | otherwise = do
      exists <- doesDirectoryExist path
      if not exists
        then return (Left (label ++ " is missing (got " ++ path ++ ")"))
        else return (Right ())

requireExecutable :: String -> FilePath -> IO (Either String ())
requireExecutable label path = do
  plain <- requireAbsoluteFile label path
  case plain of
    Left why -> return (Left why)
    Right () -> do
      queried <- try (fmap executable (getPermissions path)) :: IO (Either IOException Bool)
      case queried of
        Left err -> return (Left (label ++ " permissions unreadable: " ++ show err))
        Right True -> return (Right ())
        Right False -> return (Left (label ++ " is not executable (got " ++ path ++ ")"))

main :: IO ()
main = do
  prog <- getProgName
  argv <- getArgs
  case parseArgs argv of
    Left why -> do
      hPutStrLn stderr (usage prog ++ ": " ++ why)
      exitWith (ExitFailure 2)
    Right opts -> runMint opts

runMint :: MintOpts -> IO ()
runMint opts = case (moHome opts, moJava opts, moSupervisor opts, moSha256sum opts, moOut opts) of
  (Just home, Just java, Just supervisor, Just shaExe, Just out) -> do
    refused <- runMintInner home java supervisor shaExe out (fromMaybe 60 (moTimeout opts)) (fromMaybe 60 (moCpu opts))
    case refused of
      Nothing -> exitWith ExitSuccess
      Just why -> do
        hPutStrLn stderr ("boot-native-mint: refusing: " ++ why)
        exitWith (ExitFailure 1)
  _ -> do
    hPutStrLn stderr (usage "boot-native-mint" ++ ": missing required flag")
    exitWith (ExitFailure 2)

runMintInner :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> Double -> Double -> IO (Maybe String)
runMintInner home java supervisor shaExe out timeout cpu = do
  javaOk <- requireExecutable "--java" java
  case javaOk of
    Left why -> return (Just why)
    Right () -> do
      supOk <- requireExecutable "--supervisor" supervisor
      case supOk of
        Left why -> return (Just why)
        Right () -> do
          shaOk <- requireExecutable "--sha256sum" shaExe
          case shaOk of
            Left why -> return (Just why)
            Right () -> do
              outOk <- requireAbsoluteDir "--out" out
              case outOk of
                Left why -> return (Just why)
                Right () -> mintAfterPreflight home java supervisor shaExe out timeout cpu

mintAfterPreflight :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> Double -> Double -> IO (Maybe String)
mintAfterPreflight home java supervisor shaExe out timeout cpu = do
  disco <- discoverInstalledResources (Just home)
  case disco of
    Left refusal -> return (Just ("install discovery refused: " ++ show refusal))
    Right resources -> do
      let layout = discoveredLayout resources
      recordJava <- readRecordedJava (jdkRecord layout)
      case recordJava of
        Left why -> return (Just why)
        Right recorded
          | recorded /= java ->
              return (Just ("argv java does not match the install record (argv " ++ java ++ ", record " ++ recorded ++ "); refusing"))
          | otherwise -> do
              schema <- readMintSchema (validatorSchema layout)
              case schema of
                Left why -> return (Just why)
                Right bound -> do
                  let provider :: DigestProvider
                      provider = shaProvider supervisor shaExe timeout cpu
                      stage = out </> "mint-stage"
                      req = JarRequest
                        { jrHome = Just home
                        , jrDigestProvider = Just provider
                        , jrSchema = bound
                        , jrMaxJstgBytes = 1048576
                        , jrSupervisor = supervisor
                        , jrTimeoutSecs = timeout
                        , jrCpuSecs = cpu
                        , jrCaps = mintCaps
                        , jrSource = bootlibIndex layout
                        , jrSourceDisplay = bootlibIndex layout
                        , jrDriverCwd = takeDirectory (bootlibIndex layout)
                        , jrOutput = out </> "unused.jar"
                        , jrOpt = "-O1"
                        , jrFrontendChecks = []
                        , jrPrune = False
                        , jrSaveMainJstg = Nothing
                        , jrCompileOnly = False
                        , jrExtraSources = []
                        , jrFrontendArgs = []
                        , jrOutputDir = Nothing
                        , jrHidir = Nothing
                        , jrOdir = Nothing
                        , jrHiedir = Nothing
                        , jrOutputExplicit = False
                        }
                  made <- try (createDirectory stage) :: IO (Either IOException ())
                  case made of
                    Left err -> return (Just ("mint stage refused (already present or uncreatable): " ++ show err))
                    Right () -> do
                      outcome <- mintBootNativeReceipt provider req resources java stage out
                      _ <- try (removeDirectoryRecursive stage) :: IO (Either IOException ())
                      case outcome of
                        Left failure -> return (Just (renderFailure failure))
                        Right _ -> return Nothing

readRecordedJava :: FilePath -> IO (Either String FilePath)
readRecordedJava record = do
  input <- readBoundedInput 1048576 record
  case input of
    Left failure -> return (Left ("jdk record snapshot refused: " ++ show failure))
    Right snapshot ->
      let line = strip (decodedText snapshot)
      in if null line
        then return (Left "jdk record is empty; refusing")
        else return (Right (line </> "bin/java"))

readMintSchema :: FilePath -> IO (Either String JVal)
readMintSchema schemaPath = do
  input <- readBoundedInput 1048576 schemaPath
  case input of
    Left failure -> return (Left ("mint schema snapshot refused: " ++ show failure))
    Right snapshot -> case parseJson (decodedText snapshot) of
      Left why -> return (Left ("mint schema unparsable: " ++ why))
      Right value -> return (Right value)
