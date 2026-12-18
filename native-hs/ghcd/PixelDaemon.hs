{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pixel warm-daemon protocol loop for production JVM compiles.
--
-- The broker (see the Pixel runner) launches one sandboxed
-- @exe:ghc --daemon@ worker and speaks this module's byte protocol on
-- the child's binary stdin\/stdout only:
--
-- * ready line: @pixel-ready-v1 EPOCH\\n@, emitted once, after the
--   caller (GhcdMain) has completed its startup epoch snapshot and
--   validated boot preload;
-- * request: one JSON line, at most 1048576 bytes, of the form
--   @{\"id\":...,\"epoch\":...,\"cwd\":...,\"args\":[...],\"env\":{...},\"merged\":bool}@;
-- * response: @pixel-result-v1 ID EPOCH RC OUTLEN ERRLEN\\n@ followed
--   by the exact raw stdout bytes then the exact raw stderr bytes,
--   with no delimiter.
--
-- Fail-closed contract: any malformed, oversize, drifted, or
-- internally failing request poisons the worker (this loop returns
-- without a response, so the broker discards the worker on EOF).
-- A callback 'ExitCode' with a value in @0..255@ is a legitimate
-- compile result, not poisoning: its captured output is returned
-- with that return code and the worker keeps serving.  Asynchronous
-- exceptions are never swallowed; they propagate after all scoped
-- state (handles, working directory, environment) is restored.
module PixelDaemon (servePixel) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (AsyncException, SomeException, bracket, finally,
                          fromException, throwIO, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAscii, isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf)
import System.Directory (getTemporaryDirectory, doesDirectoryExist,
                         getCurrentDirectory, removeDirectoryRecursive,
                         removeFile, setCurrentDirectory)
import System.Environment (getEnvironment, lookupEnv, withArgs)
import System.Posix.Env (setEnvironment)
import System.Posix.Process (exitImmediately, getParentProcessID)
import System.Posix.Temp (mkdtemp)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.IO (BufferMode (..), Handle, IOMode (..), SeekMode (..),
                  hClose, hFileSize, hFlush, hSetEncoding, utf8,
                  hPutStrLn, hSeek, hSetBinaryMode, hSetBuffering, openFile,
                  stdin, stderr, stdout)

import GhcdDapJson (Json (..), parseJson)

-- Note [Pixel daemon wire limits]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One request line is at most 1048576 bytes (the same bound as
-- 'GhcdDapJson.maxJsonBytes', enforced here on the raw line before
-- parsing so an unterminated line cannot grow without bound).
-- Captured stdout plus stderr per request is at most 32 MiB; a
-- callback that writes more poisons the worker instead of being
-- truncated, because a truncated reply would silently misreport the
-- compile.  Return codes on the wire are 0..255.
--
-- See Note [Pixel daemon scoped execution] for how a request runs,
-- and Note [Pixel daemon validation] for the exact request shape.

maxRequestLineBytes :: Int
maxRequestLineBytes = 1048576

maxCaptureBytes :: Integer
maxCaptureBytes = 33554432

pixelEpochEnv :: String
pixelEpochEnv = "GHC_JVM_PIXEL_EPOCH"

bootJarEnv :: String
bootJarEnv = "GHC_JVM_PRODUCTION_BOOT_JAR"

-- | One validated request.  The epoch field has already been checked
-- against the startup epoch, so it is not carried further.
data Request = Request
  { requestId :: String
  , requestCwd :: FilePath
  , requestArgs :: [String]
  , requestEnv :: [(String, String)]
  , requestMerged :: Bool
  }

-- | Why a bounded line read stopped: clean EOF at a line boundary,
-- or a line that must poison the worker (oversize, or EOF mid-line).
data LineEnd = LineEOF | LineBad

-- | Serve Pixel requests until EOF or poisoning.
--
-- The first argument is the startup epoch (64 lowercase hex digits)
-- owned and verified by the caller; the callback compiles one
-- validated production argv and signals a legitimate nonzero result
-- by throwing 'ExitCode'.  The caller must already have completed
-- its startup epoch verification and validated boot preload: the
-- ready line is emitted only from here, on entry.
--
-- The startup boot-jar path is bound from the process environment
-- (@GHC_JVM_PRODUCTION_BOOT_JAR@, set by the broker alongside the
-- epoch): a request argv is accepted only with the exact prefix
-- @--make --target=jvm --rts-abi=production --boot-jar PATH@ where
-- @PATH@ is that startup path, or the bare ``-c`` one-shot prefix
-- without ``--make`` in the minimal shape of 'validBareCArgv'.
-- Any other shape poisons the worker.
servePixel :: String -> ([String] -> IO ()) -> IO ()
servePixel epoch callback
  | not (isLowerHexLen 64 epoch) = pure ()
  | otherwise = do
      mEpochEnv <- lookupEnv pixelEpochEnv
      case mEpochEnv of
        Just envEpoch | envEpoch /= epoch -> pure ()
        _other -> do
          mBoot <- lookupEnv bootJarEnv
          case mBoot of
            Just boot
              | isAbsolute boot && '\NUL' `notElem` boot ->
                  serveWith epoch boot callback
            _otherBoot -> pure ()

-- | 'serveWith' runs the loop under a private server-side temporary
-- directory.  Capture files live only there; no request field can
-- name a server temporary path.
serveWith :: String -> FilePath -> ([String] -> IO ()) -> IO ()
serveWith epoch boot callback = withBrokerLifetime $
  bracket (getTemporaryDirectory >>= \base -> mkdtemp (base </> "ghcd-pixel-"))
          (\dir -> ignoreIOError (removeDirectoryRecursive dir))
          (\tmpDir -> do
             hSetBinaryMode stdin True
             hSetBinaryMode stdout True
             -- Unbuffered standard handles are load-bearing: a
             -- buffered protocol read must never hide bytes in the
             -- stdin handle buffer where guest code could drain
             -- them as its own stdin, and buffered guest output
             -- must never flush into the protocol stream after
             -- the handles are restored.
             hSetBuffering stdin NoBuffering
             hSetBuffering stdout NoBuffering
             BC.hPutStr stdout
               (BC.pack ("pixel-ready-v1 " ++ epoch ++ "\n"))
             hFlush stdout
             go tmpDir B.empty)
  where
    -- | Carry leftover bytes between requests: one bounded chunk
    -- read may already hold bytes of the next pipelined line.
    go :: FilePath -> B.ByteString -> IO ()
    go tmpDir pending = do
      line <- readRequestLine pending
      case line of
        Left LineEOF -> pure ()
        Left LineBad -> notePoison
        Right (requestLine, leftover) ->
          case parseRequest epoch boot requestLine of
            Nothing -> notePoison
            Just req -> do
              dirOk <- doesDirectoryExist (requestCwd req)
              if not dirOk
                then notePoison
                else do
                  outcome <- try (executeRequest tmpDir epoch boot req callback)
                             :: IO (Either SomeException
                                      (Either String (Int, B.ByteString, B.ByteString)))
                  case outcome of
                    Left err ->
                      case (fromException err :: Maybe AsyncException) of
                        Just asyncErr -> throwIO asyncErr
                        Nothing -> notePoison
                    Right (Left _why) -> notePoison
                    Right (Right (rc, outBytes, errBytes)) -> do
                      writeResult epoch req rc outBytes errBytes
                      go tmpDir leftover

-- Note [Pixel worker lifetime]
-- The broker normally terminates each worker group. If the outer
-- testsuite supervisor kills the broker, an idle worker gets EOF, but
-- an active worker can be inside GHC with stdin redirected. Watch the
-- parent independently so a lost run cannot keep compiling into a test
-- directory after its owner has gone. See Note [Pixel daemon scoped execution].
withBrokerLifetime :: IO a -> IO a
withBrokerLifetime action = do
  owner <- getParentProcessID
  let watch = do
        threadDelay 500000
        parent <- getParentProcessID
        if parent == owner && parent > 1
          then watch
          else exitImmediately (ExitFailure 1)
  bracket (forkIO watch) killThread (const action)

-- | Read one bounded request line, returning the line (without the
-- newline) and any leftover bytes already read past it.  At most
-- 'maxRequestLineBytes' content bytes are accepted; exceeding the
-- bound, or EOF in the middle of a line, is 'LineBad'.
readRequestLine :: B.ByteString -> IO (Either LineEnd (B.ByteString, B.ByteString))
readRequestLine pending = case B.findIndex (== 0x0A) pending of
  Just idx
    | idx <= maxRequestLineBytes ->
        pure (Right (B.take idx pending, B.drop (idx + 1) pending))
    | otherwise -> pure (Left LineBad)
  Nothing
    | B.length pending > maxRequestLineBytes -> pure (Left LineBad)
    | otherwise -> do
        chunk <- B.hGetSome stdin 8192
        if B.null chunk
          then pure (Left (if B.null pending then LineEOF else LineBad))
          else readRequestLine (pending `B.append` chunk)

-- Note [Pixel daemon validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A request is accepted whole or not at all: the JSON object must
-- carry exactly the fields @id@, @epoch@, @cwd@, @args@, @env@ and
-- @merged@ (the parser already refuses duplicate keys); @id@ is 32
-- lowercase hex digits; @epoch@ equals the startup epoch; @cwd@ is
-- absolute; @args@ begins with the exact production prefix binding
-- the startup boot-jar path; @env@ values are strings under keys
-- that can appear in a process environment; @merged@ is a boolean.
-- Nothing is defaulted, coerced, or partially applied: any other
-- shape returns 'Nothing' and poisons the worker.
parseRequest :: String -> FilePath -> B.ByteString -> Maybe Request
parseRequest epoch boot line = case parseJson line of
  Left _err -> Nothing
  Right (JObj kvs) -> do
    require (length kvs == 6)
    require (all (\key -> key `elem` map fst kvs) expectedKeys)
    rid <- stringField "id" kvs
    require (isLowerHexLen 32 rid)
    replyEpoch <- stringField "epoch" kvs
    require (replyEpoch == epoch)
    cwd <- stringField "cwd" kvs
    require (isAbsolute cwd && '\NUL' `notElem` cwd)
    argsJson <- fieldValue "args" kvs
    args <- stringsOf argsJson
    require (validArgv boot args)
    envJson <- fieldValue "env" kvs
    env <- envPairsOf envJson
    require (validEnv env)
    require (bootEnvAgrees boot env)
    merged <- boolField "merged" kvs
    pure (Request rid cwd args env merged)
  Right _other -> Nothing
  where
    expectedKeys = ["id", "epoch", "cwd", "args", "env", "merged"]

require :: Bool -> Maybe ()
require True = Just ()
require False = Nothing

fieldValue :: String -> [(String, Json)] -> Maybe Json
fieldValue key kvs = lookup key kvs

stringField :: String -> [(String, Json)] -> Maybe String
stringField key kvs = case lookup key kvs of
  Just (JStr value) -> Just value
  _other -> Nothing

boolField :: String -> [(String, Json)] -> Maybe Bool
boolField key kvs = case lookup key kvs of
  Just (JBool value) -> Just value
  _other -> Nothing

stringsOf :: Json -> Maybe [String]
stringsOf (JArr items) = go items
  where
    go [] = Just []
    go (JStr value : rest) = (value :) <$> go rest
    go (_other : _rest) = Nothing
stringsOf _other = Nothing

envPairsOf :: Json -> Maybe [(String, String)]
envPairsOf (JObj pairs) = go pairs
  where
    go [] = Just []
    go ((key, JStr value) : rest) = ((key, value) :) <$> go rest
    go (_other : _rest) = Nothing
envPairsOf _other = Nothing

-- | The exact production prefix, binding the startup boot-jar path.
-- The bare ``-c`` one-shot prefix (no synthesized ``--make``) is
-- admitted only in the minimal single-source shape
-- ('validBareCArgv'): ``production_argv`` omits ``--make`` there so
-- GhcdMain keeps stock OneShot semantics, and the callback's
-- 'ccExplicitMake' stays 'False' exactly as on the cold door.
validArgv :: FilePath -> [String] -> Bool
validArgv boot args = case args of
  "--make" : "--target=jvm" : "--rts-abi=production" : "--boot-jar" : jar : _rest
    | jar == boot -> all (\arg -> '\NUL' `notElem` arg) args
    | otherwise -> False
  "--target=jvm" : "--rts-abi=production" : "--boot-jar" : jar : _rest
    | jar == boot -> validBareCArgv args
                     && all (\arg -> '\NUL' `notElem` arg) args
    | otherwise -> False
  _other -> False

-- | Minimal bare ``-c`` one-shot admission (mirror of the Python
-- broker predicate ``pixel_daemon._bare_c_oneshot_tail``): finite
-- scan counting ``-c`` only as a flag token.  Exact claim flags take
-- a non-dash operand; ``=``/glued numeric forms take a
-- single-signed digit payload; attached ``-i`` admits only
-- dot-relative or absolute paths; all else must be an exact or
-- strict no-operand spelling ('barePlain').
validBareCArgv :: [String] -> Bool
validBareCArgv args = case args of
  "--target=jvm" : "--rts-abi=production" : "--boot-jar" : boot : rest
    | bootOk boot ->
        let (sources :: Int, compiles :: Int, ok) = scan rest
        in ok && sources == 1 && compiles == 1
    | otherwise -> False
  _other -> False
  where
    bootOk boot = not (null boot) && not ("-" `isPrefixOf` boot)
                  && all (\ch -> ch /= '\NUL' && ch /= '\r'
                                  && ch /= '\n' && ch /= '\t') boot
    bad = (0, 0, False) :: (Int, Int, Bool)
    bumpS (s, c, ok) = (s + 1, c, ok)
    bumpC (s, c, ok) = (s, c + 1, ok)
    scan :: [String] -> (Int, Int, Bool)
    scan [] = (0, 0, True)
    scan (token : more)
      | null token || '\NUL' `elem` token = bad
      | token == "-c" = bumpC (scan more)
      | token `elem` bareClaimFlags = claim more
      | token `elem` bareNumericFlags = claimNumeric more
      | otherwise = scanStep token more
    claim [] = bad
    claim (operand : rest)
      | null operand || "-" `isPrefixOf` operand || "@" `isPrefixOf` operand
        || '\NUL' `elem` operand = bad
      | otherwise = scan rest
    claimNumeric [] = bad
    claimNumeric (operand : rest)
      | bareNumericPayload operand = scan rest
      | otherwise = bad
    scanStep token more
      | joinedOk token = scan more
      | attachedI token = scan more
      | attachedUpperI token = scan more
      | "@" `isPrefixOf` token = bad
      | not ("-" `isPrefixOf` token)
        = if isSource token then bumpS (scan more) else bad
      | barePlain token = scan more
      | otherwise = bad
    joinedOk tok =
      joinedVerdict sepPayload bareSepFlags tok == Just True
      || joinedVerdict bareNumericPayload bareNumericFlags tok
           == Just True
      || gluedVerdict tok == Just True
    sepPayload payload = not (null payload)
                         && not ("-" `isPrefixOf` payload)
                         && '\NUL' `notElem` payload
    joinedVerdict checkPayload flags token = go flags
      where
        go [] = Nothing
        go (flag : rest)
          | (flag ++ "=") `isPrefixOf` token
            = Just (checkPayload (drop (length flag + 1) token))
          | otherwise = go rest
    gluedVerdict token = go bareNumericFlags
      where
        go [] = Nothing
        go (flag : rest)
          | flag `isPrefixOf` token && token /= flag
            = Just (bareNumericPayload (drop (length flag) token))
          | otherwise = go rest
    attachedI tok = case tok of
      ('-' : 'i' : ch : _rest)
        -> (ch == '.' || ch == '/') && all (not . isSpace) tok
      _other -> False
    attachedUpperI tok = case tok of
      ('-' : 'I' : ch : _rest)
        -> ch /= '-' && ch /= '@' && all (not . isSpace) tok
      _other -> False
    isSource tok = ".hs" `isSuffixOf` tok || ".lhs" `isSuffixOf` tok

bareSepFlags :: [String]
bareSepFlags =
  [ "-package", "-package-id", "-package-name", "-package-db"
  , "-ignore-package", "-hide-package"
  , "-trusted-package", "-trust-package-id", "-distrust-package" ]
bareNumericFlags :: [String]
bareNumericFlags =
  [ "-dppr-cols", "-dppr-user-length", "-dunique-increment"
  , "-dinitial-unique", "-fmax-worker-args", "-fmax-relevant-binds"
  , "-fcontext-stack", "-fsimpl-tick-factor", "-fmax-pmcheck-models"
  , "-fmax-pmcheck-transitions" ]
bareClaimFlags :: [String]
bareClaimFlags =
  bareSepFlags ++ ["-dinline-check", "-drule-check", "-i", "-I", "-D", "-U"]
barePlainExact :: [String]
barePlainExact =
  [ "-cpp", "-threaded", "-debug", "-smp", "-prof", "-rtsopts"
  , "-rtsopts-all", "-no-user-package-db", "-no-global-package-db"
  , "-clear-package-db", "-eventlog", "-O", "-Os", "-v", "-N", "-g"
  , "-Wall", "-Wcompat", "-Werror", "-Werror=compat", "-dcore-lint"
  , "-dstg-lint", "-dcmm-lint", "-dno-debug-output"
  , "-fno-dump-with-ways", "-fno-warn-missed-specialisations"
  , "-fshow-warning-groups", "-fdiagnostics-color=never"
  , "-fno-diagnostics-show-caret", "-fprint-error-index-links=never" ]

bareNumericPayload :: String -> Bool
bareNumericPayload payload = case payload of
  ('+' : ds) -> allDigits ds
  ('-' : ds) -> allDigits ds
  ds -> allDigits ds
  where
    allDigits cs = not (null cs) && all isDigit cs

-- | Exact or strict no-operand spellings (mirror of
-- ``pixel_daemon._bare_c_plain``).
barePlain :: String -> Bool
barePlain token
  | not (all isAscii token) = False
  | token `elem` barePlainExact = True
  | shortDigit token = True
  | "-N" `isPrefixOf` token && allDigits (drop 2 token) = True
  | xToken token = True
  | duToken token = True
  | otherwise = False
  where
    allDigits cs = not (null cs) && all isDigit cs
    shortDigit ['-', x, ch] =
      (x == 'O' || x == 'v' || x == 'g') && isDigit ch
    shortDigit _other = False
    xToken ('-' : 'X' : ch : rest) =
      isAlpha ch
      && all (\c -> isAlphaNum c || c == '_' || c == '-') (ch : rest)
    xToken _other = False
    duToken tok = case tok of
      ('-' : x : ch : rest)
        | x == 'D' || x == 'U'
        , isAlpha ch || ch == '_'
        , all (\c -> not (isSpace c) && c /= '/' && c /= '\\') rest
        -> eqOk tok
      _other -> False
    eqOk tok = case dropWhile (/= '=') tok of
      '=' : payload -> not (null payload)
                       && not ("-" `isPrefixOf` payload)
                       && not ("+" `isPrefixOf` payload)
      _other -> True

validEnv :: [(String, String)] -> Bool
validEnv env = all validPair env
  where
    validPair (key, value) =
      not (null key) && '=' `notElem` key && '\NUL' `notElem` key
      && '\NUL' `notElem` value

-- | A request environment that names a different boot jar than the
-- startup binding is drift, not an override.
bootEnvAgrees :: FilePath -> [(String, String)] -> Bool
bootEnvAgrees boot env = case lookup bootJarEnv env of
  Just value -> value == boot
  Nothing -> True

isLowerHexChar :: Char -> Bool
isLowerHexChar c =
  ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

isLowerHexLen :: Int -> String -> Bool
isLowerHexLen n value = length value == n && all isLowerHexChar value

-- Note [Pixel daemon scoped execution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each accepted request runs the callback in a fresh scope:
--
-- * the working directory is the request @cwd@;
-- * the process environment is replaced wholesale by the request
--   @env@, after stripping every @GHC_JVM_PIXEL_*@ key the request
--   carried (so no endpoint or epoch value can leak in from the
--   wire, and this worker can never recursively dispatch through
--   an endpoint), then re-stamping only the server's own trusted
--   @GHC_JVM_PIXEL_SERVER=1@ and @GHC_JVM_PIXEL_EPOCH@ (the startup
--   epoch, which the callback rechecks), and the startup boot-jar
--   binding when the request env omitted it;
-- * stdin is a fresh empty private file, so guest code cannot
--   consume protocol bytes as its input;
-- * stdout and stderr are private capture files; when @merged@ is
--   true both handles are duplicated onto the one capture file, so
--   they share a single open file description and interleaving is
--   preserved exactly.
--
-- Restoration of handles, directory, and environment runs in a
-- 'finally' block, so it happens on success, on 'ExitCode', on any
-- other failure, and on asynchronous delivery alike.  The callback
-- outcome is captured (not propagated) only so it can be classified
-- after restoration: an async exception is rethrown untouched, an
-- 'ExitCode' in @0..255@ becomes the wire return code with its
-- captured output intact, and anything else poisons the worker.
executeRequest :: FilePath -> String -> FilePath -> Request
               -> ([String] -> IO ())
               -> IO (Either String (Int, B.ByteString, B.ByteString))
executeRequest tmpDir epoch boot req callback =
  withCaptures tmpDir (requestMerged req) $ \inH outH errH -> do
    savedOut <- hDuplicate stdout
    savedErr <- hDuplicate stderr
    savedIn <- hDuplicate stdin
    origCwd <- getCurrentDirectory
    origEnv <- getEnvironment
    let guest = do
          hDuplicateTo outH stdout
          hDuplicateTo errH stderr
          hDuplicateTo inH stdin
          -- The wire is binary. GHC diagnostics use the UTF-8 text
          -- handles of the regular production compiler.
          hSetEncoding stdout utf8
          hSetEncoding stderr utf8
          hSetBuffering stdout NoBuffering
          hSetBuffering stderr NoBuffering
          setCurrentDirectory (requestCwd req)
          setEnvironment (guestEnvOf epoch boot (requestEnv req))
          withArgs (requestArgs req) (callback (requestArgs req))
        restore = do
          hFlush stdout
          hFlush stderr
          hDuplicateTo savedOut stdout
          hDuplicateTo savedErr stderr
          hDuplicateTo savedIn stdin
          ignoreIOError (hClose savedOut)
          ignoreIOError (hClose savedErr)
          ignoreIOError (hClose savedIn)
          setCurrentDirectory origCwd
          setEnvironment origEnv
    outcome <- finally (try guest :: IO (Either SomeException ())) restore
    case outcome of
      Right () -> captureResult (requestMerged req) 0 outH errH
      Left err -> do
        rc <- classifyException err
        case rc of
          Left why -> pure (Left why)
          Right code -> captureResult (requestMerged req) code outH errH

-- | The environment the guest callback sees: the complete request
-- environment minus every @GHC_JVM_PIXEL_*@ key, plus the server's
-- own trusted pixel identity.  See Note [Pixel daemon scoped
-- execution].
guestEnvOf :: String -> FilePath -> [(String, String)] -> [(String, String)]
guestEnvOf epoch boot reqEnv =
  [("GHC_JVM_PIXEL_SERVER", "1"), (pixelEpochEnv, epoch)]
  ++ bootBinding
  ++ sanitized
  where
    sanitized = filter (\(key, _value) -> not (pixelKey key)) reqEnv
    pixelKey key = "GHC_JVM_PIXEL_" `isPrefixOf` key
    bootBinding = case lookup bootJarEnv sanitized of
      Just _value -> []
      Nothing -> [(bootJarEnv, boot)]

-- | Classify a callback failure after restoration.  Async exceptions
-- are rethrown; 'ExitCode' in @0..255@ is the wire return code;
-- anything else (including an out-of-range exit code) poisons.
classifyException :: SomeException -> IO (Either String Int)
classifyException err =
  case (fromException err :: Maybe AsyncException) of
    Just asyncErr -> throwIO asyncErr
    Nothing -> case (fromException err :: Maybe ExitCode) of
      Just ExitSuccess -> pure (Right 0)
      Just (ExitFailure code)
        | code >= 0 && code <= 255 -> pure (Right code)
      Just _otherCode -> pure (Left "pixel-daemon: exit code out of range")
      Nothing -> pure (Left "pixel-daemon: callback failed")

-- | Open the per-request capture files inside the private server
-- temporary directory and close them afterwards.  In merged mode
-- the same handle serves as stdout and stderr, which is what makes
-- the two streams share one open file description.
withCaptures :: FilePath -> Bool
             -> (Handle -> Handle -> Handle -> IO a) -> IO a
withCaptures tmpDir merged act =
  bracket (openCapture (tmpDir </> "in")) hCloseSafe $ \inH ->
  bracket (openCapture (tmpDir </> "out")) hCloseSafe $ \outH ->
  if merged
    then act inH outH outH
    else bracket (openCapture (tmpDir </> "err")) hCloseSafe $ \errH ->
           act inH outH errH

openCapture :: FilePath -> IO Handle
openCapture path = do
  ignoreIOError (removeFile path)
  handle <- openFile path ReadWriteMode
  hSetBinaryMode handle True
  hSeek handle AbsoluteSeek 0
  pure handle

hCloseSafe :: Handle -> IO ()
hCloseSafe handle = ignoreIOError (hClose handle)

-- | Read one capture file exactly, refusing (poisoning) when it
-- exceeds the capture bound or does not read back at its size.
readCapture :: Handle -> IO (Maybe B.ByteString)
readCapture handle = do
  size <- hFileSize handle
  if size < 0 || size > maxCaptureBytes
    then pure Nothing
    else do
      hSeek handle AbsoluteSeek 0
      bytes <- B.hGet handle (fromIntegral size)
      if B.length bytes == fromIntegral size
        then pure (Just bytes)
        else pure Nothing

captureResult :: Bool -> Int -> Handle -> Handle -> IO (Either String (Int, B.ByteString, B.ByteString))
captureResult merged rc outH errH
  | merged = do
      mOut <- readCapture outH
      case mOut of
        Nothing -> pure (Left "pixel-daemon: merged capture oversize or unreadable")
        Just outBytes -> pure (Right (rc, outBytes, B.empty))
  | otherwise = do
      outSize <- hFileSize outH
      errSize <- hFileSize errH
      if outSize + errSize > maxCaptureBytes
        then pure (Left "pixel-daemon: capture oversize")
        else do
          mOut <- readCapture outH
          mErr <- readCapture errH
          case (mOut, mErr) of
            (Just outBytes, Just errBytes) ->
              pure (Right (rc, outBytes, errBytes))
            _other -> pure (Left "pixel-daemon: capture unreadable")

writeResult :: String -> Request -> Int -> B.ByteString -> B.ByteString -> IO ()
writeResult epoch req rc outBytes errBytes = do
  BC.hPutStr stdout (BC.pack header)
  B.hPutStr stdout outBytes
  B.hPutStr stdout errBytes
  hFlush stdout
  where
    -- The echoed epoch is the startup epoch this worker is bound
    -- to; it was validated against the request epoch at parse time.
    header = "pixel-result-v1 " ++ requestId req ++ " " ++ epoch
             ++ " " ++ show rc ++ " " ++ show (B.length outBytes)
             ++ " " ++ show (B.length errBytes) ++ "\n"

notePoison :: IO ()
notePoison = ignoreIOError
  (hPutStrLn stderr "pixel-daemon: discarding worker")

ignoreIOError :: IO () -> IO ()
ignoreIOError act = do
  result <- try act :: IO (Either IOError ())
  case result of
    Left _err -> pure ()
    Right () -> pure ()
