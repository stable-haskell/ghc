-- SPDX-License-Identifier: Apache-2.0
-- | Standalone CLI and persistent compiler daemon for
-- @jvm-unknown-java25-ghc@: the Goal 0030 Phase 14 bound-corpus
-- driver plus the Goal 0034 Stage B zero-Python native Haskell/C
-- @ghcd@ daemon and thin @ghc@ client (@INV-COMP-006@).
--
-- It compiles Haskell sources and JSTG inputs via the pinned frontend
-- plus the pinned module-envelope producer and assembles a standalone
-- executable JAR, with no Python, JDK, JVM or @jar@ call on the
-- compilation host.
module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, when)
import Data.Char (isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub, sortOn)
import Data.Maybe (isJust, isNothing)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), (<.>), replaceExtension, takeDirectory)
import System.IO (hPutStrLn, stderr)
import ExecutableJarAssembler (PreloadedBootCache)
import JarWriter (decodeNameBytes, encodeUtf8)
import PureCompilerDaemon
  ( DaemonCliMode (..)
  , DaemonConfig (..)
  , parseDaemonFlags
  , resolveClientPath
  , runDaemonClientCompile
  , runDaemonServe
  , runDaemonStatus
  , runDaemonStop
  , shouldUseDaemonByEnv
  )
import PureSourceToJar
  ( PureEnvelopeToJarSpec (..)
  , compileInputsViaModuleEnvelopePureBytes
  , compileInputsWithBootCachePureBytes
  , compileJstgDocsViaModuleEnvelopePureBytes
  , compileJstgDocsWithBootCachePureBytes
  , emitJstgForSourcesPure
  , parseJstgStreamDocs
  )
import StockTestsuiteHc
  ( isStandaloneGhcQuery
  , runStandaloneGhcQuery
  , runStockHcMode
  , shouldRunStockHcMode
  )

versionString :: String
versionString = "jvm-unknown-java25-ghc 0.1.0"

usageString :: String
usageString =
  "usage: jvm-unknown-java25-ghc [--daemon|--no-daemon|--daemon-serve|--daemon-status|--daemon-stop]"
    ++ " [--socket PATH] [--daemon-cores K] [--idle-timeout-ms MS]"
    ++ " [--prune] [-O0|-O1|-O2] [-o OUT.jar] [-iDIR | -i DIR]"
    ++ " [--jstg-out DIR|-] [-ddump-jstg]"
    ++ " [--repo-root DIR] [--help] [--version] <Src1.hs|Doc1.jstg.json|-> [Src2.hs|Doc2.jstg ...]"

-- | Parsed command line.
data Options = Options
  { optPrune :: !Bool
  , optOut :: !(Maybe FilePath)
  , optOutGiven :: !Bool
  , optIncludes :: ![FilePath]
  , optRepoRoot :: !(Maybe FilePath)
  , optSources :: ![FilePath]
  , optLevel :: !String
  , optJstgOut :: !(Maybe FilePath)
  , optDumpJstg :: !Bool
  } deriving (Show, Eq)

emptyOptions :: Options
emptyOptions = Options False Nothing False [] Nothing [] "-O1" Nothing False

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
    go opts ("-o" : out : rest) = go (opts { optOut = Just out, optOutGiven = True }) rest
    go _ ("-o" : []) = Left "-o needs an output file"
    go opts ("--jstg-out" : dir : rest)
      | null dir = Left "--jstg-out needs a directory or -"
      | otherwise = go (opts { optJstgOut = Just dir }) rest
    go _ ("--jstg-out" : []) = Left "--jstg-out needs a directory or -"
    go opts ("-ddump-jstg" : rest) = go (opts { optDumpJstg = True }) rest
    go opts ("-ddump-to-file" : rest) = go opts rest
    -- @-fhpc@ is refused (ADR 0010 §1, T19667): no clause consumes it,
    -- so it falls through to the generic unknown-flag refusal below.
    go opts ("-i" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-i needs a directory"
      | otherwise = go (opts { optIncludes = optIncludes opts ++ [dir] }) rest
    go _ ("-i" : []) = Left "-i needs a directory"
    go opts ("-I" : dir : rest)
      | "-" `isPrefixOf` dir = Left "-I needs a directory"
      | otherwise = go (opts { optIncludes = optIncludes opts ++ [dir] }) rest
    go _ ("-I" : []) = Left "-I needs a directory"
    go opts (arg : rest)
      | arg == "-o" = Left "-o needs an output file"
      | arg == "-i" = Left "-i needs a directory"
      | arg == "-I" = Left "-I needs a directory"
      | "-o" `isPrefixOf` arg && length arg > 2 =
          go (opts { optOut = Just (drop 2 arg), optOutGiven = True }) rest
      | "-i" `isPrefixOf` arg && length arg > 2 =
          go (opts { optIncludes = optIncludes opts ++ [drop 2 arg] }) rest
      | "-I" `isPrefixOf` arg && length arg > 2 =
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

-- | Report a fatal diagnostic and exit non-zero.
die :: String -> IO a
die why = do
  hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
  exitFailure

-- | Default output JAR path when @-o@ is omitted: the LAST input
-- wins, so @CatchStmEntry.hs CatchStmNativeMain.hs@ still defaults to
-- @CatchStmNativeMain.jar@. Stdin @-@ maps to @Main.jar@,
-- @.jstg.json@ inputs strip the double suffix, and everything else
-- replaces the extension with @.jar@.
defaultOutputJar :: [FilePath] -> FilePath
defaultOutputJar [] = "Main.jar"
defaultOutputJar sources = case last sources of
  "-" -> "Main.jar"
  lastSrc
    | ".jstg.json" `isSuffixOf` lastSrc ->
        take (length lastSrc - length ".jstg.json") lastSrc ++ ".jar"
    | ".jstg" `isSuffixOf` lastSrc -> replaceExtension lastSrc ".jar"
    | otherwise -> replaceExtension lastSrc ".jar"

-- | Ensure one JSTG document ends with a newline so multi-module
-- output stays clean newline-delimited JSON on stdout.
ensureNewline :: BS.ByteString -> BS.ByteString
ensureNewline bs
  | BS.null bs = bs
  | BS.last bs == 10 = bs
  | otherwise = BS.snoc bs 10

-- | Read stdin bytes when @-@ is among the inputs.
readStdinInput :: [FilePath] -> IO (Either String (Maybe BS.ByteString))
readStdinInput inputs
  | "-" `elem` inputs = do
      result <- try BS.getContents :: IO (Either IOException BS.ByteString)
      case result of
        Left err -> return (Left ("cannot read stdin: " ++ show err))
        Right bs -> return (Right (Just bs))
  | otherwise = return (Right Nothing)

-- | Gather validated JSTG documents for @--jstg-out@ and
-- @-ddump-jstg@: @.hs@ files are emitted through the frontend,
-- @.jstg@ / @.jstg.json@ files are read and validated, and @-@
-- contributes the stdin bytes. Returns @fileName@-sorted
-- @(\<Module\>.jstg.json, bytes)@ pairs.
gatherJstgDocs :: PureEnvelopeToJarSpec -> [FilePath] -> Maybe BS.ByteString -> IO (Either String [(FilePath, BS.ByteString)])
gatherJstgDocs spec inputs mStdin = do
  let isJstg p = ".jstg.json" `isSuffixOf` p || ".jstg" `isSuffixOf` p
      isHs p = ".hs" `isSuffixOf` p
  case [p | p <- inputs, p /= "-", not (isJstg p), not (isHs p)] of
    (bad : _) -> return (Left ("pure envelope-to-jar: unsupported input file extension: " ++ bad))
    [] -> do
      let hsFiles = [p | p <- inputs, p /= "-", isHs p]
          jstgFiles = [p | p <- inputs, isJstg p]
      stdinDocs <- case ("-" `elem` inputs, mStdin) of
        (False, _) -> return (Right [] :: Either String [(String, BS.ByteString)])
        (True, Just bs) -> return (Right [("stdin", bs)])
        (True, Nothing) -> return (Left "pure envelope-to-jar: no stdin bytes provided for stdin")
      case stdinDocs of
        Left why -> return (Left why)
        Right stdinPairs -> do
          fileResults <- forM jstgFiles $ \p -> do
            bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
            case bytesResult of
              Left err -> return (Left ("pure envelope-to-jar: cannot read JSTG input " ++ p ++ ": " ++ show err) :: Either String (String, BS.ByteString))
              Right bs -> return (Right (p, bs))
          case sequence fileResults of
            Left why -> return (Left why)
            Right filePairs -> do
              hsResult <- if null hsFiles
                then return (Right [])
                else emitJstgForSourcesPure spec hsFiles
              case hsResult of
                Left why -> return (Left why)
                Right emitted -> do
                  let labeled = stdinPairs ++ filePairs ++ emitted
                  case sequence [parseJstgStreamDocs label bs | (label, bs) <- labeled] of
                    Left why -> return (Left why)
                    Right nested -> do
                      let flat = concat nested
                          mods = [modName | (modName, _) <- flat]
                      case nub mods == mods of
                        False -> return (Left "pure jstg-emit: duplicate module across JSTG documents")
                        True -> return (Right (sortOn fst [(modName <.> "jstg.json", canonical) | (modName, canonical) <- flat]))

-- | Write gathered JSTG documents into a directory.
writeDocs :: FilePath -> [(FilePath, BS.ByteString)] -> IO (Either String ())
writeDocs dir docs = do
  results <- forM docs $ \(fileName, bytes) -> do
    writeResult <- try (BS.writeFile (dir </> fileName) bytes) :: IO (Either IOException ())
    case writeResult of
      Left err -> return (Left ("cannot write " ++ (dir </> fileName) ++ ": " ++ show err) :: Either String ())
      Right _ -> return (Right ())
  case [why | Left why <- results] of
    (why : _) -> return (Left why)
    [] -> return (Right ())

-- | Write JAR bytes to @outJar@, creating parent directories as
-- needed, returning an error string on failure.
writeJarBytesEither :: FilePath -> BS.ByteString -> IO (Either String ())
writeJarBytesEither outJar content = do
  let outDir = takeDirectory outJar
  dirOk <- if outDir /= ""
    then do
      mkResult <- try (createDirectoryIfMissing True outDir) :: IO (Either IOException ())
      case mkResult of
        Left err -> return (Left ("cannot create output dir: " ++ show err))
        Right _ -> return (Right ())
    else return (Right ())
  case dirOk of
    Left why -> return (Left why)
    Right () -> do
      writeResult <- try (BS.writeFile outJar content) :: IO (Either IOException ())
      case writeResult of
        Left err -> return (Left ("cannot write " ++ outJar ++ ": " ++ show err))
        Right _ -> return (Right ())

-- | Write JAR bytes to @outJar@, creating parent directories as
-- needed.
writeJarBytes :: FilePath -> BS.ByteString -> IO ()
writeJarBytes outJar content = do
  res <- writeJarBytesEither outJar content
  case res of
    Left why -> die why
    Right () -> return ()

-- | Compile mixed @.hs@ / @.jstg@ / stdin inputs and write the
-- standalone executable JAR to @outJar@, creating parent
-- directories as needed.
compileAndWrite :: PureEnvelopeToJarSpec -> [FilePath] -> Maybe BS.ByteString -> FilePath -> IO ()
compileAndWrite spec inputs mStdin outJar = do
  result <- compileInputsViaModuleEnvelopePureBytes spec inputs mStdin
  case result of
    Left why -> die why
    Right content -> writeJarBytes outJar content

-- | Compile already-gathered JSTG documents and write the standalone
-- executable JAR to @outJar@, creating parent directories as needed.
compileDocsAndWrite :: PureEnvelopeToJarSpec -> [(FilePath, BS.ByteString)] -> FilePath -> IO ()
compileDocsAndWrite spec docs outJar = do
  result <- compileJstgDocsViaModuleEnvelopePureBytes spec docs
  case result of
    Left why -> die why
    Right content -> writeJarBytes outJar content

-- | Run the compiler once the repository root and spec are known.
runCompiler :: PureEnvelopeToJarSpec -> Options -> IO ()
runCompiler spec opts = do
  let inputs = optSources opts
  stdinResult <- readStdinInput inputs
  case stdinResult of
    Left why -> die why
    Right mStdin -> do
      let outJar = case optOut opts of
            Just out -> out
            Nothing -> defaultOutputJar inputs
          shouldCompileJar = isJust (optOut opts) || isNothing (optJstgOut opts)
      case optJstgOut opts of
        Just "-" -> do
          docsResult <- gatherJstgDocs spec inputs mStdin
          case docsResult of
            Left why -> die why
            Right docs -> do
              forM_ docs $ \(_, bytes) -> BS.putStr (ensureNewline bytes)
              when shouldCompileJar (compileDocsAndWrite spec docs outJar)
        Just dir -> do
          docsResult <- gatherJstgDocs spec inputs mStdin
          case docsResult of
            Left why -> die why
            Right docs -> do
              mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
              case mkResult of
                Left err -> die ("cannot create JSTG output dir " ++ dir ++ ": " ++ show err)
                Right _ -> do
                  writeResult <- writeDocs dir docs
                  case writeResult of
                    Left why -> die why
                    Right _ -> when shouldCompileJar (compileDocsAndWrite spec docs outJar)
        Nothing -> case optDumpJstg opts of
          True -> do
            docsResult <- gatherJstgDocs spec inputs mStdin
            case docsResult of
              Left why -> die why
              Right docs -> do
                let dumpDir = case takeDirectory outJar of
                      "" -> "."
                      d -> d
                mkResult <- try (createDirectoryIfMissing True dumpDir) :: IO (Either IOException ())
                case mkResult of
                  Left err -> die ("cannot create JSTG dump dir " ++ dumpDir ++ ": " ++ show err)
                  Right _ -> do
                    writeResult <- writeDocs dumpDir docs
                    case writeResult of
                      Left why -> die why
                      Right _ -> compileDocsAndWrite spec docs outJar
          False -> compileAndWrite spec inputs mStdin outJar

-- | Execute one compiler job inside the persistent daemon using its
-- warm 'PreloadedBootCache' without mutating process-global @cwd@,
-- @stdout@ or @stderr@.
executeDaemonCompileJob
  :: FilePath
  -> Maybe PreloadedBootCache
  -> FilePath
  -> [String]
  -> BS.ByteString
  -> IO (Int, BS.ByteString, BS.ByteString, Bool)
executeDaemonCompileJob daemonRepo mBootCache clientCwd normArgs stdinBytes =
  case parseArgs normArgs of
    Left "__help__" ->
      return (0, encodeUtf8Bs (usageString ++ "\n"), BS.empty, False)
    Left "__version__" ->
      return (0, encodeUtf8Bs (versionString ++ "\n"), BS.empty, False)
    Left why ->
      return (1, BS.empty, encodeUtf8Bs ("jvm-unknown-java25-ghc: " ++ why ++ "\n" ++ usageString ++ "\n"), False)
    Right rawOpts -> do
      let rawInputs = optSources rawOpts
          rawOut = case optOut rawOpts of
            Just out -> out
            Nothing -> defaultOutputJar rawInputs
          resolvedOut = resolveClientPath clientCwd rawOut
          resolvedInputs = map (resolveClientPath clientCwd) rawInputs
          resolvedIncludes = map (resolveClientPath clientCwd) (optIncludes rawOpts)
          resolvedJstgOut = case optJstgOut rawOpts of
            Nothing -> Nothing
            Just "-" -> Just "-"
            Just dir -> Just (resolveClientPath clientCwd dir)
          opts = rawOpts
            { optOut = Just resolvedOut
            , optIncludes = resolvedIncludes
            , optSources = resolvedInputs
            , optJstgOut = resolvedJstgOut
            }
          mStdin = if "-" `elem` resolvedInputs then Just stdinBytes else Nothing
          shouldCompileJar = isJust (optOut rawOpts) || isNothing (optJstgOut rawOpts)
          hasCache = isJust mBootCache
      repoResult <- case optRepoRoot rawOpts of
        Nothing -> return (Right daemonRepo)
        Just r -> findRepoRoot (Just (resolveClientPath clientCwd r))
      case repoResult of
        Left why -> return (1, BS.empty, errLine why, False)
        Right repo -> do
          specResult <- buildSpec repo opts
          case specResult of
            Left why -> return (1, BS.empty, errLine why, False)
            Right spec -> case optJstgOut opts of
              Just "-" -> do
                docsResult <- gatherJstgDocs spec resolvedInputs mStdin
                case docsResult of
                  Left why -> return (1, BS.empty, errLine why, False)
                  Right docs -> do
                    let outPayload = BS.concat [ensureNewline bytes | (_, bytes) <- docs]
                    if not shouldCompileJar
                      then return (0, outPayload, BS.empty, False)
                      else do
                        jarRes <- compileJstgDocsWithBootCachePureBytes spec mBootCache docs
                        case jarRes of
                          Left why -> return (1, BS.empty, errLine why, False)
                          Right jarBytes -> do
                            wRes <- writeJarBytesEither resolvedOut jarBytes
                            case wRes of
                              Left why -> return (1, BS.empty, errLine why, False)
                              Right () -> return (0, outPayload, BS.empty, hasCache)
              Just dir -> do
                docsResult <- gatherJstgDocs spec resolvedInputs mStdin
                case docsResult of
                  Left why -> return (1, BS.empty, errLine why, False)
                  Right docs -> do
                    mkResult <- try (createDirectoryIfMissing True dir) :: IO (Either IOException ())
                    case mkResult of
                      Left err -> return (1, BS.empty, errLine ("cannot create JSTG output dir " ++ dir ++ ": " ++ show err), False)
                      Right _ -> do
                        writeResult <- writeDocs dir docs
                        case writeResult of
                          Left why -> return (1, BS.empty, errLine why, False)
                          Right _ ->
                            if not shouldCompileJar
                              then return (0, BS.empty, BS.empty, False)
                              else do
                                jarRes <- compileJstgDocsWithBootCachePureBytes spec mBootCache docs
                                case jarRes of
                                  Left why -> return (1, BS.empty, errLine why, False)
                                  Right jarBytes -> do
                                    wRes <- writeJarBytesEither resolvedOut jarBytes
                                    case wRes of
                                      Left why -> return (1, BS.empty, errLine why, False)
                                      Right () -> return (0, BS.empty, BS.empty, hasCache)
              Nothing -> case optDumpJstg opts of
                True -> do
                  docsResult <- gatherJstgDocs spec resolvedInputs mStdin
                  case docsResult of
                    Left why -> return (1, BS.empty, errLine why, False)
                    Right docs -> do
                      let dumpDir = case takeDirectory resolvedOut of
                            "" -> clientCwd
                            d -> d
                      mkResult <- try (createDirectoryIfMissing True dumpDir) :: IO (Either IOException ())
                      case mkResult of
                        Left err -> return (1, BS.empty, errLine ("cannot create JSTG dump dir " ++ dumpDir ++ ": " ++ show err), False)
                        Right _ -> do
                          writeResult <- writeDocs dumpDir docs
                          case writeResult of
                            Left why -> return (1, BS.empty, errLine why, False)
                            Right _ -> do
                              jarRes <- compileJstgDocsWithBootCachePureBytes spec mBootCache docs
                              case jarRes of
                                Left why -> return (1, BS.empty, errLine why, False)
                                Right jarBytes -> do
                                  wRes <- writeJarBytesEither resolvedOut jarBytes
                                  case wRes of
                                    Left why -> return (1, BS.empty, errLine why, False)
                                    Right () -> return (0, BS.empty, BS.empty, hasCache)
                False -> do
                  jarRes <- compileInputsWithBootCachePureBytes spec mBootCache resolvedInputs mStdin
                  case jarRes of
                    Left why -> return (1, BS.empty, errLine why, False)
                    Right jarBytes -> do
                      wRes <- writeJarBytesEither resolvedOut jarBytes
                      case wRes of
                        Left why -> return (1, BS.empty, errLine why, False)
                        Right () -> return (0, BS.empty, BS.empty, hasCache)
  where
    encodeUtf8Bs :: String -> BS.ByteString
    encodeUtf8Bs s = case encodeUtf8 s of
      Right bs -> bs
      Left _ -> BS.empty
    errLine :: String -> BS.ByteString
    errLine why = encodeUtf8Bs ("jvm-unknown-java25-ghc: " ++ why ++ "\n")

main :: IO ()
main = do
  rawArgs <- getArgs
  stockMode <- shouldRunStockHcMode
  if stockMode
    then runStockHcMode rawArgs
    else case parseDaemonFlags rawArgs of
      Left why -> do
        hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
        hPutStrLn stderr usageString
        exitFailure
      Right daemonCfg -> case dcMode daemonCfg of
        ModeDaemonServe ->
          runDaemonServe findRepoRoot executeDaemonCompileJob daemonCfg
        ModeDaemonStatus ->
          runDaemonStatus daemonCfg
        ModeDaemonStop ->
          runDaemonStop daemonCfg
        ModeDaemonClient ->
          runDaemonClientCompile findRepoRoot daemonCfg
        ModeDirectCompile -> do
          let remArgs = dcRemainingArgs daemonCfg
          if isStandaloneGhcQuery remArgs
            then do
              rootResult <- findRepoRoot (dcRepoRoot daemonCfg)
              case rootResult of
                Left why -> die why
                Right repo -> runStandaloneGhcQuery repo remArgs
            else do
              useDaemonEnv <- shouldUseDaemonByEnv daemonCfg
              if useDaemonEnv
                then runDaemonClientCompile findRepoRoot daemonCfg
                else runDirectCli remArgs

runDirectCli :: [String] -> IO ()
runDirectCli args =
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
        Left why -> die why
        Right repo -> do
          specResult <- buildSpec repo opts
          case specResult of
            Left why -> die why
            Right spec -> runCompiler spec opts
