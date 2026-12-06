-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Native Haskell @$HC@ testsuite driver and GHC query handler for
-- @jvm-unknown-java25-ghc@ (Goal 0035 Phase 2 unified pipeline,
-- @INV-COMP-006@).
--
-- When @GHC_JVM_STOCK_CONFIG@ is set in the environment (or when
-- standard GHC query flags @--numeric-version@, @--info@,
-- @--supported-extensions@, @--supported-languages@ are passed),
-- @jvm-unknown-java25-ghc@ acts directly as the @$HC@ compiler for
-- upstream @runtests.py@ without any Python wrapper in the compile or
-- executable launch path. Linked test executables are emitted as
-- zero-Python POSIX @#!/bin/sh@ scripts launching
-- @ghcjvm.rts.StockTestsuiteLauncher@ under @sandbox-exec@.
module StockTestsuiteHc
  ( shouldRunStockHcMode
  , runStockHcMode
  , isStandaloneGhcQuery
  , runStandaloneGhcQuery
  , parseStockInvocation
  , StockInvocation (..)
  , cleanFrontendStderr
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, ord)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.Set as Set
import Data.Maybe (isJust, isNothing)
import Data.Word (Word32, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (Ptr, castPtr)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getCurrentDirectory
  , listDirectory
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath
  ( (</>)
  , (<.>)
  , isAbsolute
  , replaceExtension
  , takeBaseName
  , takeDirectory
  , takeExtension
  , takeFileName
  )
import System.IO (hFlush, hPutStr, hPutStrLn, stderr, stdout)
import qualified System.Process as Process
import Text.Read (readMaybe)
import Jstg.Json (JVal (..), parseJson)
import JarWriter (ZipEntryRaw (..), crc32, decodeNameBytes, readZipEntriesRaw, writeJarRaw)
import PureSourceToJar (hasPrivateRtsHeader)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): C-source
-- collection below deduplicated the merged source list with the
-- quadratic 'nub'. 'nubOrdB3' replaces it with one membership-set pass
-- (O(N log N)) preserving first-occurrence order, so include order and
-- the compile command line are byte-identical. Every other scan on
-- this path tests fixed flag/type spellings only.
-- See Note [B3 Codegen Atoms Perf].

-- | First-occurrence-wins deduplication: exactly 'Data.List.nub' for
-- 'Ord' elements, in O(N log N) via a membership set.
-- See Note [B3 Codegen Atoms Perf].
nubOrdB3 :: Ord a => [a] -> [a]
nubOrdB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

foreign import ccall safe "ghcd_tcp_request"
  c_ghcd_tcp_request
    :: CInt -> CInt -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32 -> IO CInt

foreign import ccall safe "ghcd_chmod_exec"
  c_ghcd_chmod_exec :: CString -> IO CInt

data StockConfig = StockConfig
  { scPort :: !Int
  , scFrontend :: !FilePath
  , scRtsJar :: !FilePath
  , scBcJar :: !FilePath
  , scCompilerTestCp :: !FilePath
  , scPosiLib :: !FilePath
  , scJavaBin :: !FilePath
  , scGhcVersion :: !String
  } deriving (Show, Eq)

data StockInvocation = StockInvocation
  { siHasC :: !Bool
  , siHasMake :: !Bool
  , siCheckPrimBounds :: !Bool
  , siNoHsMain :: !Bool
  , siOutput :: !(Maybe FilePath)
  , siForward :: ![String]
  , siSources :: ![FilePath]
  , siCSources :: ![FilePath]
  , siCFlags :: ![String]
  } deriving (Show, Eq)

emptyStockInvocation :: StockInvocation
emptyStockInvocation = StockInvocation False False False False Nothing [] [] [] []

-- | Check whether @GHC_JVM_STOCK_CONFIG@ is set to a non-empty path.
shouldRunStockHcMode :: IO Bool
shouldRunStockHcMode = do
  mCfg <- lookupEnv "GHC_JVM_STOCK_CONFIG"
  case mCfg of
    Just p | not (null p) -> return True
    _ -> return False

-- | Check whether raw CLI arguments are a single standalone GHC query
-- flag supported outside @GHC_JVM_STOCK_CONFIG@ mode.
isStandaloneGhcQuery :: [String] -> Bool
isStandaloneGhcQuery [flag] =
  flag `elem`
    [ "--numeric-version"
    , "--info"
    , "--supported-extensions"
    , "--supported-languages"
    ]
isStandaloneGhcQuery _ = False

-- | Answer a standalone GHC query flag in normal CLI mode.
runStandaloneGhcQuery :: FilePath -> [String] -> IO ()
runStandaloneGhcQuery repo [flag] = do
  let cfg = StockConfig
        { scPort = 0
        , scFrontend = repo </> ".build/boot-archive/frontend/bin/ghc-jvm-frontend"
        , scRtsJar = repo </> ".build/jvm/ghc-jvm-rts.jar"
        , scBcJar = repo </> ".build/deps/bcprov-jdk18on-1.83.jar"
        , scCompilerTestCp = repo </> ".build/jvm/compiler-test"
        , scPosiLib = ""
        , scJavaBin = "java"
        , scGhcVersion = "9.14"
        }
  code <- answerStockQuery flag cfg
  exitWith code
runStandaloneGhcQuery _ _ = exitFailure

loadStockConfig :: IO (Either String StockConfig)
loadStockConfig = do
  mRaw <- lookupEnv "GHC_JVM_STOCK_CONFIG"
  case mRaw of
    Nothing -> return (Left "ghc-jvm-hc: GHC_JVM_STOCK_CONFIG is not set")
    Just "" -> return (Left "ghc-jvm-hc: GHC_JVM_STOCK_CONFIG is not set")
    Just path -> do
      bsRes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case bsRes of
        Left err -> return (Left ("ghc-jvm-hc: cannot read GHC_JVM_STOCK_CONFIG=" ++ path ++ ": " ++ show err))
        Right bs -> case decodeNameBytes bs of
          Left why -> return (Left ("ghc-jvm-hc: cannot decode " ++ path ++ ": " ++ why))
          Right txt -> case parseJson txt of
            Left why -> return (Left ("ghc-jvm-hc: cannot parse " ++ path ++ ": " ++ why))
            Right (JObj fields) -> do
              let getStr k = case lookup k fields of
                    Just (JStr s) | not (null s) -> Right s
                    _ -> Left ("ghc-jvm-hc: " ++ path ++ " is missing " ++ show k)
                  getPort = case lookup "port" fields of
                    Just (JNum s) | Just n <- (readMaybe s :: Maybe Int), n > 0 -> Right n
                    _ -> Left ("ghc-jvm-hc: " ++ path ++ " is missing 'port'")
                  ver = case lookup "ghc_version" fields of
                    Just (JStr s) | not (null s) -> s
                    _ -> "9.14"
              case (getPort, getStr "frontend", getStr "rts_jar", getStr "bc_jar", getStr "compiler_test_cp", getStr "posi_lib", getStr "java_bin") of
                (Right port, Right fe, Right rts, Right bc, Right ccp, Right posi, Right jb) ->
                  return (Right StockConfig
                    { scPort = port
                    , scFrontend = fe
                    , scRtsJar = rts
                    , scBcJar = bc
                    , scCompilerTestCp = ccp
                    , scPosiLib = posi
                    , scJavaBin = jb
                    , scGhcVersion = ver
                    })
                (Left e, _, _, _, _, _, _) -> return (Left e)
                (_, Left e, _, _, _, _, _) -> return (Left e)
                (_, _, Left e, _, _, _, _) -> return (Left e)
                (_, _, _, Left e, _, _, _) -> return (Left e)
                (_, _, _, _, Left e, _, _) -> return (Left e)
                (_, _, _, _, _, Left e, _) -> return (Left e)
                (_, _, _, _, _, _, Left e) -> return (Left e)
            Right _ -> return (Left ("ghc-jvm-hc: " ++ path ++ " is not a JSON object"))

jsonEscape :: String -> String
jsonEscape s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c = [c]

answerStockQuery :: String -> StockConfig -> IO ExitCode
answerStockQuery flag cfg
  | flag == "--numeric-version" = do
      putStrLn (scGhcVersion cfg)
      hFlush stdout
      return ExitSuccess
  | flag == "--version" = do
      putStrLn ("The Glorious Glasgow Haskell Compilation System, version " ++ scGhcVersion cfg ++ " (GHC-JVM)")
      hFlush stdout
      return ExitSuccess
  | flag `elem` ["--supported-extensions", "--supported-languages"] = do
      res <- try (Process.readProcessWithExitCode (scFrontend cfg) [flag] "") ::
        IO (Either IOException (ExitCode, String, String))
      case res of
        Left err -> do
          hPutStrLn stderr ("ghc-jvm-hc: frontend " ++ flag ++ " failed: " ++ show err)
          return ExitSuccess
        Right (_, outTxt, errTxt) -> do
          hPutStr stdout outTxt
          hPutStr stderr errTxt
          hFlush stdout
          hFlush stderr
          return ExitSuccess
  | flag == "--info" = do
      let ver = scGhcVersion cfg
          pairs =
            [ ("Project version", ver)
            , ("target platform string", "jvm-unknown-java25")
            , ("Target platform", "jvm-unknown-java25")
            , ("target os string", "java")
            , ("Target OS", "OSJava25")
            , ("target os", "OSJava25")
            , ("target arch string", "jvm")
            , ("Target arch", "ArchJVM")
            , ("target arch", "ArchJVM")
            , ("target word size in bits", "64")
            , ("Target word size", "8")
            , ("ABI", "vanilla")
            , ("abi", "vanilla")
            , ("Have native code generator", "NO")
            , ("Have interpreter", "NO")
            , ("target has RTS linker", "NO")
            , ("cross compiling", "YES")
            , ("JSTG ABI", "jstg-2.2-draft")
            , ("Testsuite recipe", "stock JVM loopback; warm batch driver")
            ]
          rendered = "[" ++ intercalate "," ["(" ++ jsonEscape k ++ "," ++ jsonEscape v ++ ")" | (k, v) <- pairs] ++ "]"
      putStrLn rendered
      hFlush stdout
      return ExitSuccess
  | otherwise = do
      hPutStrLn stderr ("ghc-jvm-hc: unsupported query " ++ flag)
      return (ExitFailure 1)

stripRtsTokens :: [String] -> [String]
stripRtsTokens [] = []
stripRtsTokens ("+RTS" : rest) =
  let afterRts = dropWhile (\x -> x /= "-RTS" && x /= "--RTS") rest
  in case afterRts of
    (_ : tailArgs) -> stripRtsTokens tailArgs
    [] -> []
stripRtsTokens (x : rest) = x : stripRtsTokens rest

twoArgFlags :: [String]
twoArgFlags =
  [ "-package", "-package-id", "-package-db", "-package-env"
  , "-hide-package", "-ignore-package", "-trust", "-distrust"
  , "-this-unit-id", "-working-dir", "-tmpdir", "-stubdir", "-dumpdir"
  , "-ddump-file-prefix", "-main-is", "-x", "-L", "-I", "-D", "-U", "-F"
  , "-framework", "-framework-path"
  ]

refusedSuffixes :: [String]
refusedSuffixes = [".cmm", ".cpp", ".m", ".mm", ".s", ".S"]

parseStockInvocation :: FilePath -> [String] -> IO (Either String StockInvocation)
parseStockInvocation cwd args = do
  case walk emptyStockInvocation [] args of
    Left why -> return (Left why)
    Right (inv0, positional) -> do
      cChecks <- forM positional $ \p ->
        if ".c" `isSuffixOf` p
          then doesFileExist (cwd </> p)
          else return False
      let onlyCInputs = not (null positional) && and cChecks
      classify inv0 onlyCInputs positional
  where
    walk :: StockInvocation -> [String] -> [String] -> Either String (StockInvocation, [String])
    walk inv pos [] = Right (inv, reverse pos)
    walk inv pos ("-c" : rest) = walk (inv { siHasC = True }) pos rest
    walk inv pos ("--make" : rest) = walk (inv { siHasMake = True }) pos rest
    walk inv pos ("-o" : rest) = case rest of
      (out : rest') | not (null out) && not ("-" `isPrefixOf` out) ->
        if isJust (siOutput inv)
          then Left "ghc-jvm-hc: duplicate -o"
          else walk (inv { siOutput = Just out }) pos rest'
      _ -> Left "ghc-jvm-hc: -o needs an output path"
    walk inv pos (flag : rest)
      | flag `elem` ["-ohi", "-odir", "-hidir", "-outputdir"] =
          case rest of
            (_ : rest') -> walk inv pos rest'
            [] -> Left ("ghc-jvm-hc: " ++ flag ++ " needs a value")
      | flag `elem` twoArgFlags =
          case rest of
            (val : rest') ->
              let cExtra = if flag == "-I" then ["-I", val] else []
              in walk
                (inv
                  { siForward = siForward inv ++ [flag, val]
                  , siCFlags = siCFlags inv ++ cExtra
                  })
                pos
                rest'
            [] -> Left ("ghc-jvm-hc: " ++ flag ++ " needs a value")
      | flag == "-fcheck-prim-bounds" =
          walk
            (inv
              { siCheckPrimBounds = True
              , siForward = siForward inv ++ [flag]
              })
            pos
            rest
      | flag == "-optc" =
          case rest of
            (val : rest') -> walk (inv { siCFlags = siCFlags inv ++ [val] }) pos rest'
            [] -> walk inv pos []
      | "-optc" `isPrefixOf` flag =
          let extra = drop 5 flag
          in walk (inv { siCFlags = siCFlags inv ++ (if null extra then [] else [extra]) }) pos rest
      | flag `elem` ["-g", "-g0", "-g1", "-g2", "-g3"] =
          walk inv pos rest
      -- @-fhpc@ is never consumed here (ADR 0010 §1, T19667): it falls
      -- through to the generic dash-flag case below and is forwarded to
      -- @ghc-jvm-frontend@, which refuses it loudly.
      | flag == "-no-hs-main" =
          walk (inv { siNoHsMain = True }) pos rest
      | flag == "--backpack" || "-unit" `isPrefixOf` flag =
          Left ("ghc-jvm-hc: unsupported input " ++ flag)
      | "-" `isPrefixOf` flag =
          let cExtra = if "-I" `isPrefixOf` flag && length flag > 2 then [flag] else []
          in walk
            (inv
              { siForward = siForward inv ++ [flag]
              , siCFlags = siCFlags inv ++ cExtra
              })
            pos
            rest
      | otherwise = walk inv (flag : pos) rest

    classify :: StockInvocation -> Bool -> [String] -> IO (Either String StockInvocation)
    classify inv _ [] = return (Right inv)
    classify inv onlyC (p : rest)
      | ".c" `isSuffixOf` p =
          if (siHasC inv && not onlyC) || (not (siHasC inv) && isNothing (siOutput inv))
            then return (Left ("ghc-jvm-hc: unsupported non-Haskell input " ++ p))
            else classify (inv { siCSources = siCSources inv ++ [p] }) onlyC rest
      | any (`isSuffixOf` p) refusedSuffixes =
          return (Left ("ghc-jvm-hc: unsupported non-Haskell input " ++ p))
      | ".o" `isSuffixOf` p || ".hi" `isSuffixOf` p = do
          extraC <- if ".o" `isSuffixOf` p && isJust (siOutput inv)
            then do
              let cCand = replaceExtension p ".c"
              exists <- doesFileExist (cwd </> cCand)
              return (if exists then [cCand] else [])
            else return []
          classify (inv { siCSources = siCSources inv ++ extraC }) onlyC rest
      | otherwise =
          classify
            (inv
              { siSources = siSources inv ++ [p]
              , siForward = siForward inv ++ [p]
              })
            onlyC
            rest

isHookLine :: String -> Bool
isHookLine line =
  case stripPrefixStr "ghc-jvm-frontend: wrote " line of
    Nothing -> False
    Just afterWrote ->
      let (digits, rest) = span isDigit afterWrote
      in not (null digits) && " documents: " `isPrefixOf` rest
  where
    stripPrefixStr :: String -> String -> Maybe String
    stripPrefixStr pre s
      | pre `isPrefixOf` s = Just (drop (length pre) s)
      | otherwise = Nothing

stripHookLines :: String -> String
stripHookLines errTxt =
  unlines [l | l <- lines errTxt, not (isHookLine l)]

-- | Strip the internal frontend hook status line; nothing else.
-- GHC diagnostics pass through byte-for-byte (INV-TEST-003): the
-- @ghc-jvm-frontend@ duplicate-warning source fix (probe depanal
-- silenced) makes @T3731@ emit its deprecation warning exactly once,
-- so no stderr normalization beyond the hook line is performed. In
-- particular, legitimately repeated diagnostics such as the doubled
-- @GHC-52083@ errors in @polykinds/T22743.stderr@ are preserved
-- untouched. Mirrors @clean_frontend_stderr@ in
-- @scripts/ghc_testsuite_hc_wrapper.py@.
cleanFrontendStderr :: String -> String
cleanFrontendStderr = stripHookLines

runStockFrontend
  :: StockConfig
  -> FilePath
  -> FilePath
  -> [String]
  -> Maybe FilePath
  -> [FilePath]
  -> IO Int
runStockFrontend cfg cwd jstgDir forward mLinkOutput sources = do
  createDirectoryIfMissing True jstgDir
  -- Normal-way tests always run with their exact unmodified flags
  -- (INV-TEST-003): no link output ever injects an optimization level.
  -- Optimized runs are reported separately, never as normal-way passes.
  extraTmp <- case mLinkOutput of
    Nothing -> return []
    Just _ -> do
      namesRes <- try (listDirectory cwd) :: IO (Either IOException [FilePath])
      let hsNames = case namesRes of
            Right ns -> [cwd </> n | n <- ns, ".hs" `isSuffixOf` n]
            Left _ -> []
      flags <- forM hsNames $ \p -> do
        bsRes <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
        case bsRes of
          Right bs -> case decodeNameBytes bs of
            Right txt -> return ("CApiFFI" `isInfixOf` txt)
            Left _ -> return False
          Left _ -> return False
      return (if or flags then ["-tmpdir", jstgDir, "-keep-tmp-files"] else [])
  -- When linking, ask the frontend to write <Module>_stub.h for modules
  -- with foreign export ccall into jstgDir (test C sources include it).
  let linkFlags = case mLinkOutput of
        Nothing -> []
        Just _ -> ["-stubdir", jstgDir]
      argv = ["--jstg-out", jstgDir, "-no-link"] ++ extraTmp ++ linkFlags ++ forward
      cp = (Process.proc (scFrontend cfg) argv)
        { Process.cwd = Just cwd
        , Process.close_fds = True
        }
  res <- try (Process.readCreateProcessWithExitCode cp "") ::
    IO (Either IOException (ExitCode, String, String))
  case res of
    Left err -> do
      hPutStrLn stderr ("ghc-jvm-hc: frontend failed: " ++ show err)
      return 1
    Right (code, outTxt, errTxt) -> do
      hPutStr stdout outTxt
      let cleanedErr = cleanFrontendStderr errTxt
          rc = case code of
            ExitSuccess -> 0
            ExitFailure n -> n
      case (rc == 0, mLinkOutput, "-v0" `notElem` forward, sources, not (null cleanedErr)) of
        (True, Just linkOut, True, [src], True) -> do
          let stem = if null (takeExtension src) then src else takeBaseName src
          hasHs <- doesFileExist (cwd </> (src <.> "hs"))
          let dispSrc = if not (".hs" `isSuffixOf` src) && hasHs then src <.> "hs" else src
              trimmedErr = reverse (dropWhile (== '\n') (reverse cleanedErr))
          hPutStr stderr $
            "[1 of 2] Compiling Main             ( " ++ dispSrc ++ ", " ++ stem ++ ".o )\n"
              ++ trimmedErr ++ "\n"
              ++ "[2 of 2] Linking " ++ linkOut ++ "\n"
        _ -> hPutStr stderr cleanedErr
      hFlush stdout
      hFlush stderr
      return rc

findRepoIncludeDir :: StockConfig -> FilePath
findRepoIncludeDir cfg =
  let rtsPath = scRtsJar cfg
      -- rts_jar is <repo>/.build/jvm/ghc-jvm-rts.jar
      repoRoot = takeDirectory (takeDirectory (takeDirectory rtsPath))
  in repoRoot </> "include"

compileStockCObjects :: StockConfig -> FilePath -> FilePath -> [FilePath] -> [String] -> IO Int
compileStockCObjects cfg cwd jstgDir cSources cFlags = go cSources
  where
    repoInc = findRepoIncludeDir cfg
    go [] = return 0
    go (cSrc : rest) = do
      let cPath = if isAbsolute cSrc then cSrc else cwd </> cSrc
      bsRes <- try (BS.readFile cPath) :: IO (Either IOException BS.ByteString)
      case bsRes of
        Left err -> do
          hPutStrLn stderr ("ghc-jvm-hc: cannot read C source " ++ cSrc ++ ": " ++ show err)
          return 1
        Right bs -> do
          let txt = case decodeNameBytes bs of
                Right s -> s
                Left _ -> ""
          if hasPrivateRtsHeader txt
            then do
              hPutStrLn stderr ("ghc-jvm-hc: refused private GHC RTS header in " ++ cSrc ++ " (INV-FFI-003)")
              return 1
            else do
              let obj = cwd </> (takeBaseName cSrc <.> "o")
                  argv = ["-c", "-O1", "-Wno-everything", "-I" ++ repoInc, "-I" ++ cwd, "-I" ++ jstgDir] ++ cFlags ++ [cSrc, "-o", obj]
                  cp = (Process.proc "/usr/bin/cc" argv)
                    { Process.cwd = Just cwd
                    , Process.close_fds = True
                    }
              res <- try (Process.readCreateProcessWithExitCode cp "") ::
                IO (Either IOException (ExitCode, String, String))
              case res of
                Left err -> do
                  hPutStrLn stderr ("ghc-jvm-hc: C compilation failed: " ++ show err)
                  return 1
                Right (code, outTxt, errTxt) -> do
                  hPutStr stdout outTxt
                  hPutStr stderr errTxt
                  hFlush stdout
                  hFlush stderr
                  case code of
                    ExitSuccess -> go rest
                    ExitFailure n -> return n

compileStockCSources :: StockConfig -> FilePath -> String -> FilePath -> [FilePath] -> [String] -> IO (Int, Maybe FilePath)
compileStockCSources _ _ _ _ [] _ = return (0, Nothing)
compileStockCSources cfg cwd output jstgDir cSources cFlags = do
  let checkOne [] = return True
      checkOne (cSrc : rest) = do
        let cPath = if isAbsolute cSrc then cSrc else cwd </> cSrc
        bsRes <- try (BS.readFile cPath) :: IO (Either IOException BS.ByteString)
        case bsRes of
          Left err -> do
            hPutStrLn stderr ("ghc-jvm-hc: cannot read C source " ++ cSrc ++ ": " ++ show err)
            return False
          Right bs -> do
            let txt = case decodeNameBytes bs of
                  Right s -> s
                  Left _ -> ""
            if hasPrivateRtsHeader txt
              then do
                hPutStrLn stderr ("ghc-jvm-hc: refused private GHC RTS header in " ++ cSrc ++ " (INV-FFI-003)")
                return False
              else checkOne rest
  ok <- checkOne cSources
  if not ok
    then return (1, Nothing)
    else do
      let repoInc = findRepoIncludeDir cfg
          dylib = cwd </> ("lib" ++ takeFileName output ++ "_cbits.dylib")
          argv = ["-dynamiclib", "-O1", "-Wno-everything", "-I" ++ repoInc, "-I" ++ cwd, "-I" ++ jstgDir] ++ cFlags ++ cSources ++ ["-o", dylib]
          cp = (Process.proc "/usr/bin/cc" argv)
            { Process.cwd = Just cwd
            , Process.close_fds = True
            }
      res <- try (Process.readCreateProcessWithExitCode cp "") ::
        IO (Either IOException (ExitCode, String, String))
      case res of
        Left err -> do
          hPutStrLn stderr ("ghc-jvm-hc: C compilation failed: " ++ show err)
          return (1, Nothing)
        Right (code, outTxt, errTxt) -> do
          hPutStr stdout outTxt
          hPutStr stderr errTxt
          hFlush stdout
          hFlush stderr
          case code of
            ExitSuccess -> return (0, Just dylib)
            ExitFailure n -> return (n, Nothing)

-- | A @foreign export ccall@ prototype scraped from a frontend @_stub.h@:
-- C return type, C name, and @(C type, C name)@ parameters.
data ExportProto = ExportProto
  { epRet :: !String
  , epName :: !String
  , epParams :: ![(String, String)]
  } deriving (Show, Eq)

-- | Parse @extern <ret> <name>(<params>);@ lines from a @_stub.h@ file.
-- Drops varargs (@...@) and non-identifier names.
parseStubPrototypes :: String -> [ExportProto]
parseStubPrototypes txt = concatMap parseLine (lines txt)
  where
    parseLine line =
      let s = trim line
      in if "extern " `isPrefixOf` s && ";" `isSuffixOf` s
        then case break (== '(') (drop 7 s) of
          (decl, '(' : rest) ->
            case reverse (words decl) of
              [] -> []
              (name : retRev) ->
                let ret = unwords (reverse retRev)
                    params = takeWhile (/= ')') rest
                in if validCIdent name && "..." `notElem` words (map commaToSpace params)
                  then [ExportProto ret name (parseParams params)]
                  else []
          _ -> []
        else []
    parseParams params =
      let ps = splitComma params
      in case ps of
        ["void"] -> []
        _ -> zipWith namedParam [1 :: Int ..] ps
    -- | GHC's @_stub.h@ spells libffi-closure wrapper parameters as
    -- @void *cif STG_UNUSED@. @STG_UNUSED@ is an RTS macro (@Rts.h@) that
    -- the test-dylib compile cannot see (@HsFFI.h@ only), so drop it as a
    -- whole word and reattach a @*@-prefixed name (@*@cif@) to its type.
    namedParam i p =
      case reverse [w | w <- words p, w /= "STG_UNUSED"] of
        [] -> ("int", "p" ++ show i)
        (rawNm : tipeRev) ->
          let stars = takeWhile (== '*') rawNm
              nm = dropWhile (== '*') rawNm
              tipe = unwords (reverse tipeRev)
              tn = tipe ++ (if null stars then "" else " " ++ stars)
          in if validCIdent nm && not (null tipe)
            then (tn, nm)
            else (unwords (reverse (rawNm : tipeRev)), "p" ++ show i)
    splitComma = splitOn ','
    splitOn _ [] = [""]
    splitOn c (x : xs)
      | x == c = "" : splitOn c xs
      | otherwise = case splitOn c xs of
          [] -> [[x]]
          (h : t) -> (x : h) : t
    commaToSpace ',' = ' '
    commaToSpace c = c
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

validCIdent :: String -> Bool
validCIdent [] = False
validCIdent (c : cs) = (c == '_' || isAlpha c) && all (\x -> x == '_' || isAlphaNum x) cs

-- | Map a C type spelling to the one-letter descriptor the RTS upcall
-- builder understands (first char: return; rest: args).
cTypeCode :: String -> Maybe Char
cTypeCode raw =
  let t = unwords [w | w <- words raw, w `notElem` ["const", "volatile", "signed", "struct", "union", "enum"]]
  in if '*' `elem` t
    then Just 'p'
    else case t of
      _ | t `elem` ["void"] -> Just 'v'
        | t `elem` ["HsInt", "HsWord", "HsLong", "long", "unsigned long", "long long"
                   , "unsigned long long", "HsInt64", "HsWord64", "int64_t", "uint64_t"
                   , "size_t", "ssize_t", "HsBool", "intptr_t", "uintptr_t"] -> Just 'l'
        | t `elem` ["int", "HsInt32", "short", "HsInt16"] -> Just 'W'
        | t `elem` ["unsigned int", "unsigned short", "HsWord32", "HsWord16", "HsChar"] -> Just 'w'
        | t `elem` ["unsigned", "unsigned long int"] -> Just 'w'
        | t `elem` ["char", "HsInt8", "int8_t", "signed char"] -> Just 'B'
        | t `elem` ["unsigned char", "HsWord8", "uint8_t"] -> Just 'b'
        | t `elem` ["float", "HsFloat"] -> Just 'f'
        | t `elem` ["double", "HsDouble"] -> Just 'd'
        | t `elem` ["HsPtr", "HsStablePtr", "HsFunPtr", "HsAddr"] -> Just 'p'
        | otherwise -> Nothing

exportSig :: ExportProto -> Maybe String
exportSig (ExportProto ret _ params) = do
  r <- cTypeCode ret
  as <- mapM (cTypeCode . fst) params
  return (r : as)

-- | Render @ghc_jvm_exports_stub.c@: one null-guarded forwarder per
-- export (through a global the RTS fills with a live FFM upcall stub),
-- plus the @hs_try_putmvar@ forwarder and no-op @hs_init@/@hs_exit@.
renderExportsStub :: [ExportProto] -> String
renderExportsStub protos = unlines $
  [ "/* Generated by ghc-jvm-hc: foreign-export forwarders + RTS shims. */"
  , "#include <stddef.h>"
  , "#include \"HsFFI.h\""
  , ""
  ] ++ concatMap renderProto live ++ renderShims
  where
    -- Pointer/sig globals need external linkage: the RTS patches them by
    -- dlsym after loading the test dylib. Deduped by C name.
    live = [(p, s) | p <- dedupeProtos protos, Just s <- [exportSig p]]
    dedupeProtos = go []
      where
        go _ [] = []
        go seen (p : ps)
          | epName p `elem` seen = go seen ps
          | otherwise = p : go (epName p : seen) ps
    renderProto (ExportProto ret name params, sig) =
      let tyName = "__ghc_jvm_ty_" ++ name
          fpName = "__ghc_jvm_export_" ++ name
          sigName = "__ghc_jvm_export_sig_" ++ name
          pTypes = if null params then "void" else intercalate ", " (map fst params)
          pDecls = if null params then "void" else intercalate ", " [t ++ " " ++ n | (t, n) <- params]
          pArgs = intercalate ", " (map snd params)
          call = "((" ++ tyName ++ ")" ++ fpName ++ ")(" ++ pArgs ++ ")"
      in [ "void* " ++ fpName ++ " = 0;"
         , "const char " ++ sigName ++ "[] = \"" ++ sig ++ "\";"
         , "typedef " ++ ret ++ " (*" ++ tyName ++ ")(" ++ pTypes ++ ");"
         , ret ++ " " ++ name ++ "(" ++ pDecls ++ ")"
         , "{"
         , "  if (!" ++ fpName ++ ")" ++ nullReturn ret
         , "  " ++ (if ret == "void" then call ++ ";" else "return " ++ call ++ ";")
         , "}"
         , ""
         ]
    nullReturn ret
      | ret == "void" = " { return; }"
      | '*' `elem` ret = " { return 0; }"
      | ret `elem` ["float", "double", "HsFloat", "HsDouble"] = " { return 0; }"
      | otherwise = " { return 0; }"
    renderShims =
      [ "void* __ghc_jvm_hs_try_putmvar_fp = 0;"
      , "void hs_try_putmvar(int cap, void* sp)"
      , "{"
      , "  if (__ghc_jvm_hs_try_putmvar_fp)"
      , "  {"
      , "    typedef void (*__ghc_jvm_try_t)(int, void*);"
      , "    ((__ghc_jvm_try_t)__ghc_jvm_hs_try_putmvar_fp)(cap, sp);"
      , "  }"
      , "}"
      , "void hs_init(int* argc, char*** argv) { (void)argc; (void)argv; }"
      , "void hs_exit(void) {}"
      ]

-- | Read every @_stub.h@ in @jstgDir@ and write the companion
-- @ghc_jvm_exports_stub.c@ for the test-dylib link.
generateExportsStub :: FilePath -> IO (Maybe FilePath)
generateExportsStub jstgDir = do
  namesRes <- try (listDirectory jstgDir) :: IO (Either IOException [FilePath])
  case namesRes of
    Left _ -> return Nothing
    Right names -> do
      let hdrs = sort [jstgDir </> n | n <- names, "_stub.h" `isSuffixOf` n]
      sigs <- fmap concat (forM hdrs $ \h -> do
        bsRes <- try (BS.readFile h) :: IO (Either IOException BS.ByteString)
        case bsRes of
          Right bs -> case decodeNameBytes bs of
            Right txt -> return (parseStubPrototypes txt)
            Left _ -> return []
          Left _ -> return [])
      let out = jstgDir </> "ghc_jvm_exports_stub.c"
      wRes <- try (writeFile out (renderExportsStub sigs)) :: IO (Either IOException ())
      case wRes of
        Right () -> return (Just out)
        Left _ -> return Nothing

-- | Synthesized @Main@ for @-no-hs-main@ links: the JVM starts here and
-- calls the C @main@ (compiled as @ghc_jvm_c_main@) after RTS startup,
-- marshalling @getProgName@/@getArgs@ into a null-terminated @argv@
-- vector so argument access (including @argv[0]@) is sound.
noHsMainMainSrc :: String
noHsMainMainSrc = unlines
  [ "{-# LANGUAGE ForeignFunctionInterface #-}"
  , "module Main where"
  , "import Foreign.C.String (CString, withCString)"
  , "import Foreign.C.Types (CInt(..))"
  , "import Foreign.Marshal.Array (withArray0)"
  , "import Foreign.Ptr (Ptr, nullPtr)"
  , "import System.Environment (getArgs, getProgName)"
  , "import System.Exit (ExitCode(..), exitWith)"
  , "foreign import ccall \"ghc_jvm_c_main\" c_main :: CInt -> Ptr CString -> IO CInt"
  , "withCStrings :: [String] -> ([CString] -> IO a) -> IO a"
  , "withCStrings [] k = k []"
  , "withCStrings (s:ss) k = withCString s (\\cs -> withCStrings ss (\\css -> k (cs:css)))"
  , "main :: IO ()"
  , "main = do"
  , "  prog <- getProgName"
  , "  args <- getArgs"
  , "  let allArgs = prog : args"
  , "  rc <- withCStrings allArgs $ \\cstrs ->"
  , "    withArray0 nullPtr cstrs $ \\argv ->"
  , "      c_main (fromIntegral (length allArgs)) argv"
  , "  if rc == 0 then return () else exitWith (ExitFailure (fromIntegral rc))"
  ]

-- | Stage the synthesized @Main.hs@ for a @-no-hs-main@ link.
prepareNoHsMain :: FilePath -> StockInvocation -> IO StockInvocation
prepareNoHsMain jstgDir inv = do
  createDirectoryIfMissing True jstgDir
  let mainHs = jstgDir </> "Main.hs"
  _ <- try (writeFile mainHs noHsMainMainSrc) :: IO (Either IOException ())
  return inv
    { siSources = siSources inv ++ [mainHs]
    , siForward = siForward inv ++ [mainHs]
    }

collectCapiWrappers :: FilePath -> IO [FilePath]
collectCapiWrappers jstgDir = do
  files <- walkCFiles jstgDir
  out <- forM (sort files) $ \cand -> do
    bsRes <- try (BS.readFile cand) :: IO (Either IOException BS.ByteString)
    case bsRes of
      Right bs -> case decodeNameBytes bs of
        Right txt | "ghczuwrapperZC" `isInfixOf` txt -> do
          let cleaned = unlines (concatMap sanitizeLine (lines txt))
              sanitized = takeDirectory cand </> ("capi_" ++ takeFileName cand)
          wRes <- try (writeFile sanitized cleaned) :: IO (Either IOException ())
          case wRes of
            Right () -> return [sanitized]
            Left _ -> return []
        _ -> return []
      Left _ -> return []
  return (concat out)
  where
    walkCFiles :: FilePath -> IO [FilePath]
    walkCFiles dir = do
      namesRes <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case namesRes of
        Left _ -> return []
        Right names -> do
          sub <- forM names $ \n -> do
            let full = dir </> n
            isDir <- doesDirectoryExist full
            if isDir
              then walkCFiles full
              else if "ghc_" `isPrefixOf` n && ".c" `isSuffixOf` n
                then return [full]
                else return []
          return (concat sub)
    sanitizeLine :: String -> [String]
    sanitizeLine line =
      let s = dropWhile isSpace (reverse (dropWhile isSpace (reverse line)))
      in if s `elem` ["#include <Rts.h>", "#include \"Rts.h\""]
        then
          [ "#include <HsFFI.h>"
          , "typedef void* StgAddr;"
          , "typedef void* StgByteArray;"
          , "typedef void* StgMutableByteArray;"
          ]
        else if s `elem` ["#include \"Stg.h\"", "#include <Stg.h>", "#include \"rts/ghc_ffi.h\""]
          then []
          else [line]

stockDaemonRequest :: Int -> String -> IO (Either String (String, String))
stockDaemonRequest port payloadLine = do
  let reqBytes = map (fromIntegral . ord) (payloadLine ++ "\n") :: [Word8]
      respCap = 65536 :: Int
  withArrayLen reqBytes $ \reqLen reqPtr ->
    allocaBytes respCap $ \respPtr -> do
      got <- c_ghcd_tcp_request
        (fromIntegral port)
        180000
        reqPtr
        (fromIntegral reqLen)
        respPtr
        (fromIntegral respCap)
      if got == -2
        then return (Left "ghc-jvm-hc: batch driver response timed out")
        else if got < 0
          then return (Left ("ghc-jvm-hc: cannot reach batch driver on 127.0.0.1:" ++ show port))
          else do
            bs <- BS.packCStringLen (castPtr respPtr, fromIntegral got)
            case decodeNameBytes bs of
              Left why -> return (Left ("ghc-jvm-hc: batch driver bad UTF-8: " ++ why))
              Right txt -> case parseJson txt of
                Left _ -> return (Left ("ghc-jvm-hc: batch driver bad response: " ++ take 200 txt))
                Right (JObj fields) -> do
                  let status = case lookup "status" fields of
                        Just (JStr s) -> s
                        _ -> ""
                      msg = case lookup "message" fields of
                        Just (JStr s) -> s
                        _ -> "codegen failed"
                  return (Right (status, msg))
                Right _ -> return (Left "ghc-jvm-hc: batch driver bad response shape")

ensureStubOutputs :: FilePath -> [FilePath] -> IO ()
ensureStubOutputs cwd sources =
  forM_ sources $ \src -> do
    let stem = if null (takeExtension src) then src else takeBaseName src
    forM_ [".o", ".hi"] $ \ext -> do
      let witness = cwd </> (stem ++ ext)
      exists <- doesFileExist witness
      when (not exists) $ do
        _ <- try (BS.writeFile witness BS.empty) :: IO (Either IOException ())
        return ()

safeCanonicalize :: FilePath -> IO FilePath
safeCanonicalize p = do
  res <- try (canonicalizePath p) :: IO (Either IOException FilePath)
  case res of
    Right cp -> return cp
    Left _ -> return p

hasUnsafeSandboxChar :: FilePath -> Bool
hasUnsafeSandboxChar = any (`elem` ['"', '\\', '\n', '\r'])

shQuote :: String -> String
shQuote s = "'" ++ concatMap esc s ++ "'"
  where
    esc '\'' = "'\\''"
    esc c = [c]

-- | Pack the test C dylib into the linked jar as a @STORED@
-- @META-INF/native/<lib>@ entry so @Main@ picks it up via
-- @registerEmbeddedLibrary@ (and the jar is self-contained beside the
-- zero-Python launcher). @Nothing@ means no C sources: no rewrite.
-- Returns @Just why@ on any refusal or IO failure.
packUserLibIntoJar :: FilePath -> Maybe FilePath -> IO (Maybe String)
packUserLibIntoJar _ Nothing = return Nothing
packUserLibIntoJar absJar (Just ul) = do
  let entryName = "META-INF/native/" ++ takeFileName ul
  jarRes <- try (BS.readFile absJar) :: IO (Either IOException BS.ByteString)
  case jarRes of
    Left err -> return (Just ("ghc-jvm-hc: cannot read linked jar: " ++ show err))
    Right jarBytes -> case readZipEntriesRaw jarBytes of
      Left why -> return (Just ("ghc-jvm-hc: cannot parse linked jar: " ++ why))
      Right entries
        | any ((== entryName) . zerPath) entries ->
            return (Just ("ghc-jvm-hc: linked jar already has " ++ entryName))
        | otherwise -> do
            libRes <- try (BS.readFile ul) :: IO (Either IOException BS.ByteString)
            case libRes of
              Left err -> return (Just ("ghc-jvm-hc: cannot read C library: " ++ show err))
              Right libBytes
                | toInteger (BS.length libBytes) > 0xFFFFFFFF ->
                    return (Just "ghc-jvm-hc: C library exceeds the u4 bound")
                | otherwise ->
                    let newEntry = ZipEntryRaw entryName 0 (crc32 libBytes)
                          (fromIntegral (BS.length libBytes)) libBytes
                    in case writeJarRaw (entries ++ [newEntry]) of
                      Left why -> return (Just ("ghc-jvm-hc: cannot repack linked jar: " ++ why))
                      Right out -> do
                        wRes <- try (BS.writeFile absJar out) :: IO (Either IOException ())
                        case wRes of
                          Left err -> return (Just ("ghc-jvm-hc: cannot write linked jar: " ++ show err))
                          Right () -> return Nothing

writeStockLinkOutputs
  :: StockConfig
  -> FilePath
  -> FilePath
  -> FilePath
  -> Maybe FilePath
  -> Bool
  -> IO Int
writeStockLinkOutputs cfg cwd output absJar mUserLib checkPrimBounds = do
  workDir <- safeCanonicalize cwd
  javaBin <- safeCanonicalize (scJavaBin cfg)
  rtsJar <- safeCanonicalize (scRtsJar cfg)
  bcJar <- safeCanonicalize (scBcJar cfg)
  compTestCp <- safeCanonicalize (scCompilerTestCp cfg)
  posiLib <- safeCanonicalize (scPosiLib cfg)
  jarPath <- safeCanonicalize absJar
  let jdkDir = takeDirectory (takeDirectory javaBin)
      sbPath = takeDirectory workDir </> (takeFileName workDir ++ "-" ++ takeFileName output ++ ".sb")
  childrenRes <- try (listDirectory workDir) :: IO (Either IOException [FilePath])
  childPaths <- case childrenRes of
    Left _ -> return []
    Right names -> do
      nested <- forM names $ \n -> do
        let child = workDir </> n
        rc <- safeCanonicalize child
        let parent = takeDirectory rc
        return (if parent /= workDir then [rc, parent] else [rc])
      return (concat nested)
  userLibPaths <- case mUserLib of
    Nothing -> return []
    Just ul -> do
      rul <- safeCanonicalize ul
      return [rul]
  let readPaths = [rtsJar, bcJar, compTestCp, jarPath, posiLib, workDir] ++ childPaths ++ userLibPaths
      allPaths = [workDir, javaBin, jdkDir] ++ readPaths
  if any hasUnsafeSandboxChar allPaths
    then do
      hPutStrLn stderr "ghc-jvm-hc: unsafe path character for sandbox profile"
      return 1
    else do
      inputRules <- forM readPaths $ \p -> do
        isDir <- doesDirectoryExist p
        let kind = if isDir then "subpath" else "literal"
        return ("(allow file-read* (" ++ kind ++ " \"" ++ p ++ "\"))")
      let sbLines =
            [ "(version 1)"
            , "(deny default)"
            , "(allow process-exec (literal \"" ++ javaBin ++ "\"))"
            , "(allow sysctl-read)"
            , "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))"
            , "(allow mach*)"
            , "(allow file-read-metadata)"
            , "(allow file-read* (literal \"/\"))"
            , "(allow file-read* (subpath \"/System/Library/CoreServices\"))"
            , "(allow file-read* (literal \"/dev/urandom\"))"
            , "(allow file-read* (literal \"/dev/random\"))"
            , "(allow file-read* (subpath \"" ++ jdkDir ++ "\"))"
            ]
            ++ inputRules
            ++
            [ "(allow file-read* (subpath \"" ++ workDir ++ "\"))"
            , "(allow file-write* (subpath \"" ++ workDir ++ "\"))"
            , "(deny process-fork)"
            , "(deny network*)"
            ]
      sbRes <- try (writeFile sbPath (unlines sbLines)) :: IO (Either IOException ())
      case sbRes of
        Left err -> do
          hPutStrLn stderr ("ghc-jvm-hc: cannot write sandbox profile: " ++ show err)
          return 1
        Right () -> do
          let progPath = cwd </> output
              extraProps =
                ["-Dghcjvm.allowUserFfi=true"]
                  ++ (case mUserLib of
                        Just ul -> ["-Dghcjvm.user.libs=" ++ ul]
                        Nothing -> [])
                  ++ (if checkPrimBounds then ["-Dghcjvm.checkPrimBounds=true"] else [])
              cpVal = scRtsJar cfg ++ ":" ++ scBcJar cfg ++ ":" ++ scCompilerTestCp cfg
              cmdTokens =
                [ "/usr/bin/sandbox-exec"
                , "-f", sbPath
                , scJavaBin cfg
                , "--enable-native-access=ALL-UNNAMED"
                , "-Dghcjvm.posi.lib=" ++ scPosiLib cfg
                ]
                ++ extraProps
                ++
                [ "-Xmx1g"
                , "-XX:ActiveProcessorCount=4"
                , "-XX:-DontCompileHugeMethods"
                , "-Djava.io.tmpdir=" ++ workDir
                , "-cp", cpVal
                , "ghcjvm.rts.StockTestsuiteLauncher"
                , jarPath
                , "Main.main"
                ]
              scriptLines =
                [ "#!/bin/sh"
                , "export PATH='/usr/bin:/bin'"
                , "export LC_ALL='C'"
                , "export TMPDIR=" ++ shQuote workDir
                , "export HOME=" ++ shQuote workDir
                , "exec " ++ unwords (map shQuote cmdTokens) ++ " \"$0\" \"$@\""
                ]
          wRes <- try (writeFile progPath (unlines scriptLines)) :: IO (Either IOException ())
          case wRes of
            Left err -> do
              hPutStrLn stderr ("ghc-jvm-hc: cannot write executable " ++ progPath ++ ": " ++ show err)
              return 1
            Right () -> do
              chmodRc <- withCString progPath c_ghcd_chmod_exec
              if chmodRc /= 0
                then do
                  hPutStrLn stderr ("ghc-jvm-hc: chmod failed on " ++ progPath)
                  return 1
                else return 0

compileStockInvocation :: StockConfig -> StockInvocation -> IO Int
compileStockInvocation cfg inv = do
  cwd <- getCurrentDirectory
  let jstgDir = cwd </> ".ghc-jvm-jstg"
  if siHasC inv && null (siSources inv) && not (null (siCSources inv))
    then compileStockCObjects cfg cwd jstgDir (siCSources inv) (siCFlags inv)
    else do
      -- -no-hs-main: stage the synthesized Main that calls ghc_jvm_c_main.
      inv2 <- if siNoHsMain inv then prepareNoHsMain jstgDir inv else return inv
      feRc <- runStockFrontend cfg cwd jstgDir (siForward inv2) (siOutput inv2) (siSources inv2)
      if feRc /= 0
        then return feRc
        else do
          namesRes <- try (listDirectory jstgDir) :: IO (Either IOException [FilePath])
          let jstgs = case namesRes of
                Right ns -> sort [jstgDir </> n | n <- ns, ".jstg.json" `isSuffixOf` n]
                Left _ -> []
          if null jstgs
            then return 0
            else case siOutput inv2 of
              Just output -> do
                capiWrappers <- collectCapiWrappers jstgDir
                -- Companion forwarders for foreign export ccall + the
                -- hs_try_putmvar/hs_init/hs_exit shims, linked into the
                -- test dylib whenever C sources (or a C main) are present.
                mStub <- if null (siCSources inv2) && not (siNoHsMain inv2)
                  then return Nothing
                  else generateExportsStub jstgDir
                let extraCFlags = siCFlags inv2
                      ++ if siNoHsMain inv2 then ["-Dmain=ghc_jvm_c_main"] else []
                    stubC = case mStub of
                      Just stub -> [stub]
                      Nothing -> []
                    -- See Note [B3 Codegen Atoms Perf].
                    allC = nubOrdB3 (siCSources inv2 ++ capiWrappers ++ stubC)
                (cRc, mUserLib) <- compileStockCSources cfg cwd output jstgDir allC extraCFlags
                if cRc /= 0
                  then return cRc
                  else do
                    absJar <- safeCanonicalize (cwd </> (output <.> "jar"))
                    let reqId = takeFileName cwd ++ ":" ++ output
                        jstgArr = "[" ++ intercalate "," (map jsonEscape jstgs) ++ "]"
                        payload =
                          "{\"id\":" ++ jsonEscape reqId
                            ++ ",\"jstg\":" ++ jstgArr
                            ++ ",\"out\":" ++ jsonEscape absJar
                            ++ "}"
                    dRes <- stockDaemonRequest (scPort cfg) payload
                    case dRes of
                      Left why -> do
                        hPutStrLn stderr why
                        return 1
                      Right (status, msg)
                        | status /= "ok" -> do
                            hPutStrLn stderr msg
                            return 1
                        | otherwise -> do
                            packRes <- packUserLibIntoJar absJar mUserLib
                            case packRes of
                              Just why -> do
                                hPutStrLn stderr why
                                return 1
                              Nothing ->
                                writeStockLinkOutputs cfg cwd output absJar mUserLib (siCheckPrimBounds inv2)
              Nothing -> do
                let reqId = takeFileName cwd ++ ":compile"
                    jstgArr = "[" ++ intercalate "," (map jsonEscape jstgs) ++ "]"
                    payload =
                      "{\"id\":" ++ jsonEscape reqId
                        ++ ",\"jstg\":" ++ jstgArr
                        ++ ",\"compile_only\":true}"
                dRes <- stockDaemonRequest (scPort cfg) payload
                case dRes of
                  Left why -> do
                    hPutStrLn stderr why
                    return 1
                  Right (status, msg)
                    | status /= "ok" -> do
                        hPutStrLn stderr ("ghc-jvm-codegen: " ++ msg)
                        return 1
                    | otherwise -> do
                        ensureStubOutputs cwd (siSources inv2)
                        return 0

-- | Run @jvm-unknown-java25-ghc@ in @$HC@ stock-testsuite mode.
runStockHcMode :: [String] -> IO ()
runStockHcMode rawArgs = do
  cfgRes <- loadStockConfig
  case cfgRes of
    Left why -> do
      hPutStrLn stderr why
      exitFailure
    Right cfg -> case rawArgs of
      [flag]
        | flag `elem`
            [ "--numeric-version"
            , "--version"
            , "--supported-extensions"
            , "--supported-languages"
            , "--info"
            ] -> do
            code <- answerStockQuery flag cfg
            exitWith code
      _ -> do
        cwd <- getCurrentDirectory
        invRes <- parseStockInvocation cwd (stripRtsTokens rawArgs)
        case invRes of
          Left why -> do
            hPutStrLn stderr why
            exitFailure
          Right inv -> do
            mSetupOnly <- lookupEnv "GHC_JVM_STOCK_SETUP_ONLY"
            rc <- case mSetupOnly of
              Just "1" ->
                if siHasC inv && null (siSources inv) && not (null (siCSources inv))
                  then compileStockCObjects cfg cwd (cwd </> ".ghc-jvm-jstg") (siCSources inv) (siCFlags inv)
                  else do
                    invSetup <- if siNoHsMain inv
                      then prepareNoHsMain (cwd </> ".ghc-jvm-jstg") inv
                      else return inv
                    runStockFrontend cfg cwd (cwd </> ".ghc-jvm-jstg") (siForward invSetup) Nothing []
              _ -> compileStockInvocation cfg inv
            if rc == 0
              then exitSuccess
              else exitWith (ExitFailure rc)
