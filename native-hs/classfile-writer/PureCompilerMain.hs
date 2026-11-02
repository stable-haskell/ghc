-- SPDX-License-Identifier: Apache-2.0
-- | Standalone CLI for @jvm-unknown-java25-ghc@: the Goal 0030 Phase 14
-- bound-corpus driver. It compiles Haskell sources via the pinned
-- frontend plus the pinned module-envelope producer and assembles a
-- standalone executable JAR, with no Python, JDK, JVM or @jar@ call
-- on the compilation host.
--
-- Usage: @jvm-unknown-java25-ghc [--prune] [-o OUT.jar] [-iDIR | -i DIR]
-- [--repo-root DIR] [--help] [--version] \<Src1.hs\> [Src2.hs ...]@.
-- When @-o@ is omitted the output defaults to the last source with
-- its extension replaced by @.jar@. The repository root is taken
-- from @--repo-root@, otherwise by walking up from the executable
-- path and the current directory until
-- @.build/boot-archive/frontend/bin/ghc-jvm-frontend@ is found.
module Main (main) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import qualified Data.ByteString as BS
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), replaceExtension, takeDirectory)
import System.IO (hPutStrLn, stderr)
import JarWriter (decodeNameBytes)
import PureSourceToJar
  ( PureEnvelopeToJarSpec (..)
  , compileSourcesViaModuleEnvelopePure
  )

versionString :: String
versionString = "jvm-unknown-java25-ghc 0.1.0"

usageString :: String
usageString =
  "usage: jvm-unknown-java25-ghc [--prune] [-O0|-O1|-O2] [-o OUT.jar] [-iDIR | -i DIR]"
    ++ " [--repo-root DIR] [--help] [--version] <Src1.hs> [Src2.hs ...]"

-- | Parsed command line.
data Options = Options
  { optPrune :: !Bool
  , optOut :: !(Maybe FilePath)
  , optIncludes :: ![FilePath]
  , optRepoRoot :: !(Maybe FilePath)
  , optSources :: ![FilePath]
  , optLevel :: !String
  } deriving (Show, Eq)

emptyOptions :: Options
emptyOptions = Options False Nothing [] Nothing [] "-O1"

parseArgs :: [String] -> Either String Options
parseArgs = go emptyOptions
  where
    go :: Options -> [String] -> Either String Options
    go opts [] = case optSources opts of
      [] -> Left "no source files given"
      _ -> Right opts
    go opts ("--prune" : rest) = go (opts { optPrune = True }) rest
    go opts ("-O0" : rest) = go (opts { optLevel = "-O0" }) rest
    go opts ("-O1" : rest) = go (opts { optLevel = "-O1" }) rest
    go opts ("-O2" : rest) = go (opts { optLevel = "-O2" }) rest
    go _ ("--help" : _) = Left "__help__"
    go _ ("--version" : _) = Left "__version__"
    go opts ("--repo-root" : dir : rest) = go (opts { optRepoRoot = Just dir }) rest
    go _ ("--repo-root" : []) = Left "--repo-root needs a directory"
    go opts ("-o" : out : rest) = go (opts { optOut = Just out }) rest
    go _ ("-o" : []) = Left "-o needs an output file"
    go opts ("-i" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-i needs a directory"
      | otherwise = go (opts { optIncludes = optIncludes opts ++ [dir] }) rest
    go _ ("-i" : []) = Left "-i needs a directory"
    go opts (arg : rest)
      | arg == "-o" = Left "-o needs an output file"
      | arg == "-i" = Left "-i needs a directory"
      | "-o" `isPrefixOf` arg && length arg > 2 =
          go (opts { optOut = Just (drop 2 arg) }) rest
      | "-i" `isPrefixOf` arg && length arg > 2 =
          go (opts { optIncludes = optIncludes opts ++ [drop 2 arg] }) rest
      | "--" `isPrefixOf` arg = Left ("unknown flag: " ++ arg)
      | "-" `isPrefixOf` arg && length arg > 1 = Left ("unknown flag: " ++ arg)
      | otherwise = go (opts { optSources = optSources opts ++ [arg] }) rest

-- | Strip leading and trailing whitespace (for example the trailing
-- newline of @frontend-tools-path.txt@).
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Walk up from @start@ until @rel@ exists, returning the root
-- directory or 'Nothing'.
walkUp :: FilePath -> FilePath -> IO (Maybe FilePath)
walkUp start rel = do
  let candidates = start : parents start
  found <- findFirst candidates
  return found
  where
    parents :: FilePath -> [FilePath]
    parents dir =
      let parent = takeDirectory dir
      in if parent == dir then [] else parent : parents parent
    findFirst :: [FilePath] -> IO (Maybe FilePath)
    findFirst [] = return Nothing
    findFirst (dir : rest) = do
      exists <- doesFileExist (dir </> rel)
      if exists then return (Just dir) else findFirst rest

frontendRel :: FilePath
frontendRel = ".build/boot-archive/frontend/bin/ghc-jvm-frontend"

-- | Locate the repository root: @--repo-root@ wins, otherwise walk
-- up from the executable path and the current directory.
findRepoRoot :: Maybe FilePath -> IO (Either String FilePath)
findRepoRoot (Just dir) = do
  exists <- doesFileExist (dir </> frontendRel)
  if exists
    then return (Right dir)
    else return (Left ("repo root does not contain " ++ frontendRel ++ ": " ++ dir))
findRepoRoot Nothing = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  cwd <- getCurrentDirectory
  let starts = case exeResult of
        Right exe -> [takeDirectory exe, cwd]
        Left _ -> [cwd]
  found <- findFrom starts
  case found of
    Just root -> return (Right root)
    Nothing -> return (Left ("cannot locate " ++ frontendRel ++ " from the executable or working directory"))
  where
    findFrom :: [FilePath] -> IO (Maybe FilePath)
    findFrom [] = return Nothing
    findFrom (start : rest) = do
      hit <- walkUp start frontendRel
      case hit of
        Just root -> return (Just root)
        Nothing -> findFrom rest

readTrimmed :: FilePath -> IO (Either String String)
readTrimmed path = do
  result <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case result of
    Left err -> return (Left ("cannot read " ++ path ++ ": " ++ show err))
    Right bytes -> case decodeNameBytes bytes of
      Left why -> return (Left ("cannot decode " ++ path ++ ": " ++ why))
      Right content -> return (Right (trim content))

buildSpec :: FilePath -> Options -> IO (Either String PureEnvelopeToJarSpec)
buildSpec repo opts = do
  toolsResult <- readTrimmed (repo </> ".build/boot-archive/frontend-tools-path.txt")
  case toolsResult of
    Left why -> return (Left why)
    Right toolsDir -> do
      shaResult <- readTrimmed (repo </> ".build/boot-archive/sha256sum-path.txt")
      case shaResult of
        Left why -> return (Left why)
        Right shaExe ->
          if null toolsDir
            then return (Left "frontend tools directory is empty")
            else return (Right PureEnvelopeToJarSpec
              { petjFrontendExe = repo </> frontendRel
              , petjFrontendToolsDir = toolsDir
              , petjModuleEnvelopeExe = repo </> ".build/boot-archive/module-envelope"
              , petjSha256SumExe = shaExe
              , petjBootArchiveJar = repo </> ".build/boot-archive/boot-archive.jar"
              , petjBootLinksStoredJar = Just (repo </> ".build/boot-archive/boot-links-stored.jar")
              , petjRtsClassesDir = repo </> ".build/jvm/rts"
              , petjBcprovJar = repo </> ".build/deps/bcprov-jdk18on-1.83.jar"
              , petjNativeDir = Just (repo </> ".build/boot-archive/native")
              , petjLicensesDir = Just (repo </> ".build/boot-archive/licenses")
              , petjPrune = optPrune opts
              , petjIncludeDirs = optIncludes opts
              , petjOptLevel = optLevel opts
              })

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left "__help__" -> do
      putStrLn usageString
      exitSuccess
    Left "__version__" -> do
      putStrLn versionString
      exitSuccess
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
      hPutStrLn stderr usageString
      exitFailure
    Right opts -> do
      rootResult <- findRepoRoot (optRepoRoot opts)
      case rootResult of
        Left why -> do
          hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
          exitFailure
        Right repo -> do
          specResult <- buildSpec repo opts
          case specResult of
            Left why -> do
              hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
              exitFailure
            Right spec -> do
              let sources = optSources opts
                  outJar = case optOut opts of
                    Just out -> out
                    Nothing -> replaceExtension (last sources) ".jar"
              result <- compileSourcesViaModuleEnvelopePure spec sources outJar
              case result of
                Left why -> do
                  hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
                  exitFailure
                Right _ -> return ()
