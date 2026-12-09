-- SPDX-License-Identifier: Apache-2.0
-- | Self-check and driver for the Phase-C2 flags parser (Goal 0037).
--
-- With no arguments this runs the pure and live self-check legs end to
-- end: full-surface parsing, optimisation-level clamping, every
-- fail-closed refusal, the exact GHC diagnostic goldens, the
-- response-file tokenizer, and live @\@file@ roundtrips (basic,
-- nested, missing, self-cyclic and over-depth) in a fresh temporary
-- directory. Any failed leg prints @\<leg\>-FAILED@ and exits nonzero.
-- With arguments it acts as a tiny driver: it expands @\@files@,
-- parses, prints the stable @key=value@ summary on success, and the
-- exact GHC diagnostic to stderr with exit 1 on failure.
module Main (main) where

import GHC.Driver.UnifiedFlags
  ( FlagError (..)
  , OptLevel (..)
  , UnifiedFlags (..)
  , emptyUnifiedFlags
  , expandResponseFiles
  , maxResponseDepth
  , parseUnifiedArgs
  , renderFlagError
  , renderUnifiedSummary
  , tokenizeResponseFile
  )
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

-- | Join two path segments. 'System.FilePath' would pull in the
-- filepath package for two characters, so this package joins with a
-- plain slash instead.
joinPath :: FilePath -> FilePath -> FilePath
joinPath dir name = case reverse dir of
  [] -> name
  ('/' : _) -> dir ++ name
  _ -> dir ++ "/" ++ name

-- | Assert a positive leg: print @<leg>-ok@, or @<leg>-FAILED@ and
-- exit nonzero.
check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

-- | Assert an equality leg, showing both sides on mismatch.
checkEq :: (Eq value, Show value) => String -> value -> value -> IO ()
checkEq leg expected actual =
  check (leg ++ " expected " ++ show expected ++ " got " ++ show actual)
    (expected == actual)

-- | Assert a refusal leg: the value must be the expected 'Left'.
checkLeft :: (Eq err, Show err, Show value) => String -> err -> Either err value -> IO ()
checkLeft leg expected result = case result of
  Left got -> checkEq leg expected got
  Right val -> do
    putStrLn (leg ++ " unexpectedly accepted " ++ show val ++ "-FAILED")
    exitFailure

progName :: String
progName = "unified-ghc"

-- | The entry point: self-check with no arguments, driver otherwise.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> selfCheck
    _ -> drive args

-- | Parse @args@ (with @\@file@ expansion) and report the summary or
-- the exact diagnostic.
drive :: [String] -> IO ()
drive args = do
  expanded <- expandResponseFiles args
  case expanded of
    Left err -> do
      hPutStrLn stderr (renderFlagError progName err)
      exitWith (ExitFailure 1)
    Right toks -> case parseUnifiedArgs toks of
      Left err -> do
        hPutStrLn stderr (renderFlagError progName err)
        exitWith (ExitFailure 1)
      Right flags -> putStr (renderUnifiedSummary flags)

-- | Every self-check leg. Object and response files stay in a fresh
-- @unified-flags-check@ subdirectory of the system temporary
-- directory and are removed afterwards.
selfCheck :: IO ()
selfCheck = do
  checkFullSurface
  checkOptLevels
  checkRefusals
  checkDiagnostics
  checkTokenizer
  checkResponseFiles

-- | The whole surface in one argv: every flag exercises its setter and
-- the last occurrence wins.
checkFullSurface :: IO ()
checkFullSurface = do
  let argv =
        [ "--make"
        , "--show-iface", "A.hi"
        , "--info"
        , "--print-libdir"
        , "--supported-extensions"
        , "--numeric-version"
        , "-B", "/libdir"
        , "-oout1", "-o", "out2"
        , "-outputdir", "od"
        , "-odirobj", "-odir", "obj2"
        , "-hidirhi", "-hidir", "hi2"
        , "-O0", "-O2"
        , "--", "Main.hs", "Aux.hs"
        ]
      expected = emptyUnifiedFlags
        { ufMake = True
        , ufShowIface = Just "A.hi"
        , ufInfo = True
        , ufPrintLibdir = True
        , ufSupportedExtensions = True
        , ufNumericVersion = True
        , ufBaseDir = Just "/libdir"
        , ufOutputFile = Just "out2"
        , ufOutputDir = Just "od"
        , ufObjectDir = Just "obj2"
        , ufHiDir = Just "hi2"
        , ufOptLevel = Just OptO2
        , ufSources = ["Main.hs", "Aux.hs"]
        }
  checkEq "parse-full-surface" (Right expected) (parseUnifiedArgs argv)
  checkEq "parse-eq-attached-show-iface"
    (Right (emptyUnifiedFlags { ufShowIface = Just "B.hi" }))
    (parseUnifiedArgs ["--show-iface=B.hi"])
  checkEq "parse-separate-basedir"
    (Right (emptyUnifiedFlags { ufBaseDir = Just "/b" }))
    (parseUnifiedArgs ["-B", "/b"])

-- | @-O@ levels: bare @-O@ is @-O1@, digits clamp above @-O2@.
checkOptLevels :: IO ()
checkOptLevels = do
  checkEq "opt-bare-O"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO1 }))
    (parseUnifiedArgs ["-O"])
  checkEq "opt-O0"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO0 }))
    (parseUnifiedArgs ["-O0"])
  checkEq "opt-O1"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO1 }))
    (parseUnifiedArgs ["-O1"])
  checkEq "opt-O2"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO2 }))
    (parseUnifiedArgs ["-O2"])
  checkEq "opt-O3-clamps"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO2 }))
    (parseUnifiedArgs ["-O3"])
  checkEq "opt-O00"
    (Right (emptyUnifiedFlags { ufOptLevel = Just OptO0 }))
    (parseUnifiedArgs ["-O00"])

-- | Every fail-closed refusal in the pure parser.
checkRefusals :: IO ()
checkRefusals = do
  checkLeft "reject-long-unknown"
    (UnrecognisedFlag "--frobnicate")
    (parseUnifiedArgs ["--frobnicate"])
  checkLeft "reject-short-unknown"
    (UnrecognisedFlag "-Z")
    (parseUnifiedArgs ["-Z"])
  checkLeft "reject-show-iface-missing"
    (MissingArgument "--show-iface")
    (parseUnifiedArgs ["--show-iface"])
  checkLeft "reject-o-missing"
    (MissingArgument "-o")
    (parseUnifiedArgs ["-o"])
  checkLeft "reject-odir-missing"
    (MissingArgument "-odir")
    (parseUnifiedArgs ["--make", "-odir"])
  checkLeft "reject-hidir-missing"
    (MissingArgument "-hidir")
    (parseUnifiedArgs ["-hidir"])
  checkLeft "reject-outputdir-missing"
    (MissingArgument "-outputdir")
    (parseUnifiedArgs ["-outputdir"])
  checkLeft "reject-basedir-missing"
    (MissingArgument "-B")
    (parseUnifiedArgs ["-B"])
  checkLeft "reject-malformed-int"
    (MalformedIntArgument "-On")
    (parseUnifiedArgs ["-On"])
  checkLeft "reject-malformed-int-tail"
    (MalformedIntArgument "-O2x")
    (parseUnifiedArgs ["-O2x"])

-- | The exact @ghc-9.14.1@ diagnostic goldens transcribed from live
-- probes of the real compiler.
checkDiagnostics :: IO ()
checkDiagnostics = do
  checkEq "diag-unrecognised"
    "ghc-9.14.1: unrecognised flag: --nonexistent-flag-xyz\n\nUsage: For basic information, try the `--help' option."
    (renderFlagError "ghc-9.14.1" (UnrecognisedFlag "--nonexistent-flag-xyz"))
  checkEq "diag-missing"
    "ghc-9.14.1: on the commandline: missing argument for flag: -odir\nUsage: For basic information, try the `--help' option."
    (renderFlagError "ghc-9.14.1" (MissingArgument "-odir"))
  checkEq "diag-malformed"
    "ghc-9.14.1: on the commandline: malformed integer argument in -On\nUsage: For basic information, try the `--help' option."
    (renderFlagError "ghc-9.14.1" (MalformedIntArgument "-On"))
  checkEq "diag-cycle"
    "unified-ghc: response file cycle detected: a.rsp -> a.rsp\nUsage: For basic information, try the `--help' option."
    (renderFlagError progName (ResponseFileCycle ["a.rsp", "a.rsp"]))

-- | Tokenizer goldens: blank input, whitespace runs, both quote
-- flavours, and quote grouping across spaces.
checkTokenizer :: IO ()
checkTokenizer = do
  checkEq "token-blank" ([] :: [String]) (tokenizeResponseFile "  \n\t \n")
  checkEq "token-words"
    ["--make", "-O2", "Main.hs"]
    (tokenizeResponseFile "--make\n-O2 Main.hs\n")
  checkEq "token-quotes"
    ["--numeric-version", "My File.hs"]
    (tokenizeResponseFile "\"--numeric-version\" 'My File.hs'\n")
  checkEq "token-midquote"
    ["-oMy Out"]
    (tokenizeResponseFile "-o\"My Out\"\n")

-- | Live @\@file@ roundtrips in a scratch directory: basic splicing,
-- one nesting level, a missing file, a self-include cycle, and a
-- chain deeper than 'maxResponseDepth'.
checkResponseFiles :: IO ()
checkResponseFiles = do
  sysTmp <- getTemporaryDirectory
  let dir = joinPath sysTmp "unified-flags-check"
  createDirectoryIfMissing True dir
  let basic = joinPath dir "basic.rsp"
      inner = joinPath dir "inner.rsp"
      outer = joinPath dir "outer.rsp"
      cyc = joinPath dir "cyc.rsp"
      absent = joinPath dir "absent.rsp"
  writeFile basic "--make\n-O2\nMain.hs\n"
  writeFile inner "-odir obj\n"
  writeFile outer ("@" ++ inner ++ "\n--info\n")
  writeFile cyc ("@" ++ cyc ++ "\n")
  basicResult <- expandResponseFiles ["@" ++ basic]
  checkEq "response-basic"
    (Right ["--make", "-O2", "Main.hs"]) basicResult
  outerResult <- expandResponseFiles ["@" ++ outer]
  checkEq "response-nested"
    (Right ["-odir", "obj", "--info"]) outerResult
  missingResult <- expandResponseFiles ["@" ++ absent]
  checkLeft "response-missing"
    (ResponseFileNotFound absent) missingResult
  cycResult <- expandResponseFiles ["@" ++ cyc]
  checkLeft "response-cycle"
    (ResponseFileCycle [cyc, cyc]) cycResult
  first <- writeDeepChain dir (maxResponseDepth + 2)
  over <- expandResponseFiles ["@" ++ first]
  case over of
    Left (ResponseFileDepthExceeded _) ->
      check "response-depth-ok" True
    Left err ->
      check ("response-depth wrong error " ++ show err) False
    Right toks ->
      check ("response-depth unexpectedly expanded " ++ show toks) False
  let deepPaths = deepChainPaths dir (maxResponseDepth + 2)
  mapM_ removeFile (deepPaths ++ [basic, inner, outer, cyc])

-- | Paths of a numbered deep chain (shared by the writer and cleanup).
deepChainPaths :: FilePath -> Int -> [FilePath]
deepChainPaths dir n =
  [joinPath dir ("deep" ++ show i ++ ".rsp") | i <- [1 .. n]]

-- | Write a chain of @n@ response files each including the next and
-- return the first path. The tail holds @--make@ so an unbounded
-- expander would succeed with it. Callers always pass @n >= 1@.
writeDeepChain :: FilePath -> Int -> IO FilePath
writeDeepChain dir n = do
  let paths = deepChainPaths dir n
  case paths of
    [] -> return dir
    (first : _) -> do
      linkChain paths
      return first
  where
    linkChain :: [FilePath] -> IO ()
    linkChain files = case files of
      [] -> return ()
      [here] -> writeFile here "--make\n"
      (here : next : rest) -> do
        writeFile here ("@" ++ next ++ "\n")
        linkChain (next : rest)
