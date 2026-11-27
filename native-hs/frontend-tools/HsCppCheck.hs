-- SPDX-License-Identifier: Apache-2.0
-- | External third-party verifier for the in-process Haskell CPP
-- (INV-QUAL-002) with the INV-QUAL-007 test triad.
--
-- For every @parity@ case in @corpus\/manifest.txt@ (a POSITIVE+ valid
-- boundary\/corpus case: basic directives, @MIN_VERSION_*@ macros,
-- nested @#if@, string\/char quotes, macro expansion, includes,
-- @#line@ markers), this check runs the real external reference tool
-- (@clang -E -undef -traditional -x c@, or @cpp -undef -traditional@
-- when clang is unavailable) and 'NativeHsCpp.cppPreprocess' on the
-- same bytes and requires byte-for-byte identical output.
--
-- For every @neg@ case (a NEGATIVE- malformed\/adversarial refusal
-- case: unterminated @#if@, include cycles, division by zero in @#if@,
-- missing includes, arity errors, ...), it requires BOTH sides to
-- refuse (nonzero reference exit, @Left@ natively).  Output bytes are
-- not compared for refusal cases, and nothing here may crash or hang:
-- each reference invocation is wall-clock bounded.
--
-- The @spacing.hs@ corpus case doubles as the regression leg of the
-- triad: it pins the traditional verbatim-argument-spacing behaviour
-- (@ADD(1, 2)@ expanding to @((1)+( 2))@) that a past collapse bug got
-- wrong.  @paste.hs@ pins verbatim @##@\/@#@ passthrough, @linemarker.hs@
-- pins @#line@\/GNU markers with @__LINE__@\/@__FILE__@, and
-- @condelif.hs@ pins two Lane 16 defects the oracle exposed: long
-- blank-run resync markers (@# 37 "condelif.hs"@) and false-@#elif@
-- taken-tracking (a false @#elif 0@ must not block a later @#elif 1@).
-- See Note [HsCppCheck differential oracle] and
-- See Note [HsCppCheck refusal triad].
--
-- Usage (run from @native-hs\/frontend-tools@):
--
-- > ghc -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
-- >   -Wincomplete-record-updates -Widentities \
-- >   -Wredundant-constraints -Wmissing-export-lists \
-- >   --make HsCppCheck.hs -o /tmp/HsCppCheck -i.
-- > /tmp/HsCppCheck corpus /tmp/hs-cpp-work
--
-- Env @HSCPP_CLANG@ overrides the reference binary (default @clang@,
-- fallback @cpp@).  Exit 0 iff every corpus case passes.
--
-- Note [HsCppCheck differential oracle]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The oracle is genuinely external: the reference preprocessor runs as
-- a subprocess over files copied to a scratch work directory, and the
-- in-process implementation reads those same bytes with the process
-- working directory pointed at the same root, so include search and
-- linemarker display paths agree.  The only calibrated input is the
-- toolchain-version padding run (See Note [Toolchain built-in padding]
-- in NativeHsCpp): it is measured from the reference output on every
-- run, reported, sanity-bounded, and every other byte is still compared
-- exactly.  Flag spellings come from @manifest.txt@ in clang form and
-- are mapped 1:1 to 'NativeHsCpp.CppFlag' values.
--
-- Note [HsCppCheck refusal triad]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The INV-QUAL-007 triad for this slice is: regression
-- (@corpus\/spacing.hs@ pins the spacing behaviour), POSITIVE+ (the
-- @parity@ corpus: valid boundary inputs such as empty macro bodies,
-- zero-parameter macros, nested conditionals and pragma-once headers),
-- and NEGATIVE- (the @neg@ corpus: malformed inputs both sides must
-- refuse, including unterminated conditionals\/comments, include
-- cycles, and division by zero in @#if@).  Zero crashes or hangs is
-- part of the contract: reference calls are bounded by 'timeout', and
-- the native side is total (every failure is a 'Left').
--
-- See Note [Traditional entry spacing] in NativeHsCpp.
-- See Note [Column-zero directives] in NativeHsCpp.
-- See Note [Linemarker emission] in NativeHsCpp.
-- See Note [Toolchain built-in padding] in NativeHsCpp.
module Main (main) where

import Control.Exception (IOException, bracket, evaluate, try)
import NativeHsCpp
  ( CppConfig (..)
  , CppFlag (..)
  , cppPreprocess
  )
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getCurrentDirectory
  , listDirectory
  , removeDirectoryRecursive
  , setCurrentDirectory
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath (combine)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

-- | One corpus case from the manifest.
data CorpusCase
  = Parity !FilePath ![String]
    -- ^ Valid boundary\/corpus input plus extra clang args.
  | Neg !FilePath ![String]
    -- ^ Malformed refusal input plus extra clang args.
  deriving (Eq, Show)

-- | Outcome of one case.
data CaseResult
  = CasePass !String
  | CaseFail !String
  deriving (Eq, Show)

-- | Parse @manifest.txt@ (skips blanks and @#@ comments).
parseManifest :: String -> [CorpusCase]
parseManifest content = case lines content of
  [] -> []
  l : rest ->
    let ws = words l
    in case ws of
      ("parity" : rel : args) ->
        Parity rel (dropDashes args) : parseManifest (unlines rest)
      ("neg" : rel : args) ->
        Neg rel (dropDashes args) : parseManifest (unlines rest)
      _ -> parseManifest (unlines rest)
  where
    dropDashes args = case args of
      "--" : xs -> xs
      xs -> xs

-- | Copy a directory tree (corpus to scratch work directory).
copyTree :: FilePath -> FilePath -> IO ()
copyTree src dst = do
  createDirectoryIfMissing True dst
  entries <- listDirectory src
  copyEntries entries
  where
    copyEntries es = case es of
      [] -> return ()
      e : rest -> do
        let from = combine src e
            to = combine dst e
        isDir <- doesDirectoryExist from
        if isDir
          then copyTree from to
          else copyFile from to
        copyEntries rest

-- | Strict file read (forces bytes so lazy IO cannot escape).
readStrict :: FilePath -> IO String
readStrict path = do
  content <- readFile path
  _ <- evaluate (length content)
  return content

-- | Probe whether a reference binary runs (bounded, never throws).
probeTool :: FilePath -> [String] -> IO Bool
probeTool bin argv = do
  result <- try (timeout 30000000
    (readProcessWithExitCode bin argv "")) :: IO
      (Either IOException (Maybe (ExitCode, String, String)))
  case result of
    Right (Just (ExitSuccess, _, _)) -> return True
    _ -> return False

-- | Read a tool choice: @HSCPP_CLANG@, else @clang@, else @cpp@.
-- Returns the binary and whether it is clang-style (needs @-E -x c@).
-- Exits loudly when neither reference tool exists.
pickTool :: IO (FilePath, Bool)
pickTool = do
  override <- lookupEnv "HSCPP_CLANG"
  case override of
    Just bin -> return (bin, True)
    Nothing -> do
      clangOk <- probeTool "clang" ["--version"]
      if clangOk
        then return ("clang", True)
        else do
          cppOk <- probeTool "cpp" ["--version"]
          if cppOk
            then return ("cpp", False)
            else do
              hPutStrLn stderr
                "HsCppCheck: neither clang nor cpp is available"
              exitFailure

-- | Reference argv for one case (clang-style or cpp-style).
referenceArgv :: Bool -> FilePath -> [String] -> (FilePath, [String])
referenceArgv isClang rel extra =
  if isClang
    then ("clang", ["-E", "-undef", "-traditional", "-x", "c", rel] ++ extra)
    else ("cpp", ["-undef", "-traditional", rel] ++ extra)

-- | Measure the toolchain padding run from reference output: blanks
-- between @# 1 \"\<built-in\>\" 3@ and @# 1 \"\<command line\>\" 1@.
-- See Note [Toolchain built-in padding] in NativeHsCpp.
measurePadding :: String -> Maybe Int
measurePadding output = countAfter (lines output)
  where
    countAfter ls = case ls of
      [] -> Nothing
      l : rest ->
        if l == "# 1 \"<built-in>\" 3"
          then Just (countBlanks rest 0)
          else countAfter rest
    countBlanks ls n = case ls of
      [] -> n
      l : rest ->
        if l == "# 1 \"<command line>\" 1"
          then n
          else if null l
            then countBlanks rest (n + 1)
            else n

-- | Map manifest clang args to native flags and include dirs.
toNativeConfig :: Int -> [String] -> CppConfig
toNativeConfig padding args =
  let (flags, dirs) = foldArgs args [] []
  in CppConfig flags dirs padding
  where
    foldArgs as flags dirs = case as of
      [] -> (reverse flags, reverse dirs)
      "-I" : dir : rest -> foldArgs rest flags (dir : dirs)
      "-D" : def : rest -> foldArgs rest (CppDefine def : flags) dirs
      "-U" : name : rest -> foldArgs rest (CppUndef name : flags) dirs
      a : rest -> case stripPrefix "-D" a of
        Just def -> foldArgs rest (CppDefine def : flags) dirs
        Nothing -> case stripPrefix "-U" a of
          Just name -> foldArgs rest (CppUndef name : flags) dirs
          Nothing -> case stripPrefix "-I" a of
            Just dir -> foldArgs rest flags (dir : dirs)
            Nothing -> foldArgs rest flags dirs
    stripPrefix p s =
      if take (length p) s == p
        then Just (drop (length p) s)
        else Nothing

-- | First differing line between two outputs (1-based), if any.
firstDiff :: String -> String -> Maybe (Int, String, String)
firstDiff expected actual = go 1 (lines expected) (lines actual)
  where
    go n es as = case (es, as) of
      ([], []) -> Nothing
      (e : _, []) -> Just (n, e, "<missing>")
      ([], a : _) -> Just (n, "<missing>", a)
      (e : er, a : ar) ->
        if e == a then go (n + 1) er ar else Just (n, e, a)

-- | Run one parity case: both must succeed with identical bytes.
-- The reference tool runs with the scratch root as its working
-- directory, and so does the native side, so include search and
-- linemarker display paths agree.
runParity
  :: Bool -> FilePath -> Int -> CorpusCase -> IO CaseResult
runParity isClang workDir padding (Parity rel extra) = do
  let (bin, argv) = referenceArgv isClang rel extra
  refResult <- withDir workDir (timeout 120000000
    (readProcessWithExitCode bin argv ""))
  case refResult of
    Nothing ->
      return (CaseFail ("parity " ++ rel ++ ": reference tool timed out"))
    Just (refExit, refOut, _) -> case refExit of
      ExitFailure code ->
        return (CaseFail ("parity " ++ rel
          ++ ": reference refused (exit " ++ show code ++ ")"))
      ExitSuccess -> do
        nativeResult <- withDir workDir (do
          content <- readStrict rel
          cppPreprocess (toNativeConfig padding extra) rel content)
        case nativeResult of
          Left err ->
            return (CaseFail ("parity " ++ rel ++ ": native refused: "
              ++ show err))
          Right nativeOut ->
            if nativeOut == refOut
              then return (CasePass ("parity " ++ rel ++ " ("
                ++ show (length (lines refOut)) ++ " lines)"))
              else case firstDiff refOut nativeOut of
                Nothing ->
                  return (CaseFail ("parity " ++ rel
                    ++ ": outputs differ in trailing newline"))
                Just (n, e, a) ->
                  return (CaseFail ("parity " ++ rel
                    ++ ": first diff at line " ++ show n
                    ++ "\n  ref:    " ++ e ++ "\n  native: " ++ a))
runParity _ _ _ (Neg rel _) =
  return (CaseFail ("internal: parity runner got neg case " ++ rel))

-- | Run one refusal case: both must fail, without hanging.
runNeg :: Bool -> FilePath -> Int -> CorpusCase -> IO CaseResult
runNeg isClang workDir padding (Neg rel extra) = do
  let (bin, argv) = referenceArgv isClang rel extra
  refResult <- withDir workDir (timeout 120000000
    (readProcessWithExitCode bin argv ""))
  case refResult of
    Nothing ->
      return (CaseFail ("neg " ++ rel ++ ": reference tool timed out"))
    Just (refExit, _, _) -> case refExit of
      ExitSuccess ->
        return (CaseFail ("neg " ++ rel
          ++ ": reference accepted malformed input"))
      ExitFailure _ -> do
        nativeResult <- withDir workDir (do
          content <- readStrict rel
          cppPreprocess (toNativeConfig padding extra) rel content)
        case nativeResult of
          Left _ ->
            return (CasePass ("neg " ++ rel ++ " (both refused)"))
          Right _ ->
            return (CaseFail ("neg " ++ rel ++ ": native accepted "
              ++ "malformed input"))
runNeg _ _ _ (Parity rel _) =
  return (CaseFail ("internal: neg runner got parity case " ++ rel))

-- | Run an action with the working directory pointed at the scratch root.
withDir :: FilePath -> IO a -> IO a
withDir dir action =
  bracket getCurrentDirectory setCurrentDirectory (\_ -> do
    setCurrentDirectory dir
    action)

-- | Calibrate with a probe file, then run every corpus case.
runAll :: FilePath -> FilePath -> IO [CaseResult]
runAll corpusDir workDir = do
  exists <- doesDirectoryExist workDir
  if exists then removeDirectoryRecursive workDir else return ()
  copyTree corpusDir workDir
  (bin, isClang) <- pickTool
  let probeRel = "__probe__.hs"
  writeFile (combine workDir probeRel) "x = 1\n"
  let (probeBin, probeArgv) = referenceArgv isClang probeRel []
  probeResult <- withDir workDir (timeout 120000000
    (readProcessWithExitCode probeBin probeArgv ""))
  case probeResult of
    Nothing -> do
      hPutStrLn stderr "HsCppCheck: reference probe timed out"
      exitFailure
    Just (probeExit, probeOut, _) -> case probeExit of
      ExitFailure code -> do
        hPutStrLn stderr ("HsCppCheck: reference probe refused (exit "
          ++ show code ++ ")")
        exitFailure
      ExitSuccess -> case measurePadding probeOut of
        Nothing -> do
          hPutStrLn stderr "HsCppCheck: could not measure padding run"
          exitFailure
        Just padding ->
          if padding < 0 || padding > 64
            then do
              hPutStrLn stderr ("HsCppCheck: absurd padding run: "
                ++ show padding)
              exitFailure
            else do
              putStrLn ("HsCppCheck: tool=" ++ bin
                ++ " padding=" ++ show padding)
              manifest <- readStrict (combine corpusDir "manifest.txt")
              runCases isClang workDir padding (parseManifest manifest)

-- | Run every case, preserving manifest order.
runCases :: Bool -> FilePath -> Int -> [CorpusCase] -> IO [CaseResult]
runCases isClang workDir padding cases = case cases of
  [] -> return []
  c : rest -> do
    r <- runOne c
    rs <- runCases isClang workDir padding rest
    return (r : rs)
  where
    runOne cc = case cc of
      Parity _ _ -> runParity isClang workDir padding cc
      Neg _ _ -> runNeg isClang workDir padding cc

-- | Report results; exit 0 iff every case passed.
report :: [CaseResult] -> IO ()
report results = do
  mapM_ reportOne results
  let failures = [msg | CaseFail msg <- results]
      passes = [msg | CasePass msg <- results]
  putStrLn ("HsCppCheck: " ++ show (length passes)
    ++ " passed, " ++ show (length failures) ++ " failed")
  if null failures then exitSuccess else exitFailure
  where
    reportOne r = case r of
      CasePass msg -> putStrLn ("PASS " ++ msg)
      CaseFail msg -> do
        hPutStrLn stderr ("FAIL " ++ msg)
        putStrLn ("FAIL " ++ msg)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [corpusDir, workDir] -> do
      results <- runAll corpusDir workDir
      report results
    _ -> do
      hPutStrLn stderr "usage: HsCppCheck <corpusDir> <workDir>"
      exitFailure
