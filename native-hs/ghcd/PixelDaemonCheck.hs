-- SPDX-License-Identifier: Apache-2.0
-- | INV-QUAL-007 triad for 'PixelDaemon.servePixel', exercised
-- black-box over real pipes: this program re-executes itself as the
-- daemon child (argument @pixel-daemon-self@) and speaks the wire
-- protocol to it exactly as the broker would.
--
-- Regression: guest stdin consumption must not eat protocol bytes,
-- and scoped env\/cwd replacement must not leak between requests.
-- Positive: merged and unmerged exact captures, an @ExitCode 3@
-- compile (output intact, worker still serving), and binary-exact
-- payloads.  Negative: malformed, drifted, oversize, and
-- internally failing requests poison the worker (EOF, no reply).
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (evaluate, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Numeric (showHex)
import System.Directory (canonicalizePath, doesFileExist, getTemporaryDirectory,
                         getCurrentDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, getEnvironment, getExecutablePath,
                           lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath ((</>))
import System.IO (Handle, hClose, hFlush, hPutStrLn,
                  hSetBinaryMode, stdin, stdout, stderr)
import System.Posix.Process (exitImmediately)
import System.Posix.Temp (mkdtemp)
import System.Process (StdStream (CreatePipe, Inherit, NoStream), ProcessHandle,
                       createProcess, env, proc, std_err, std_in, std_out,
                       terminateProcess, waitForProcess)
import System.Timeout (timeout)

import PixelDaemon (servePixel)

testEpoch :: String
testEpoch = replicate 64 'a'

testId :: String
testId = replicate 32 '0'

bootJarEnvName :: String
bootJarEnvName = "GHC_JVM_PRODUCTION_BOOT_JAR"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pixel-daemon-self"] -> servePixel testEpoch testCallback
    ["pixel-lost-broker", boot, dir] -> dropBroker boot dir
    _other -> runChecks

-- | Check the complete OneShot tail, including flag order. In particular,
-- an added --make must not turn an ordinary -c request into a graph load.
testCallback :: [String] -> IO ()
testCallback ("--target=jvm" : "--rts-abi=production" : "--boot-jar" : _boot : args) =
  case args of
    ["-c", "scenario-ok.hs"] -> scenarioOk
    ["-c", "scenario-ok.hs", "-dcore-lint", "-fno-dump-with-ways",
     "-no-user-package-db", "-rtsopts"] -> scenarioOk
    ["-O2", "-i.", "-Iinc", "-DFOO=1", "-XFlexibleInstances",
     "-Wall", "-dcore-lint", "-c", "scenario-ok.hs"] -> scenarioOk
    _other -> exitWith (ExitFailure 9)
testCallback args = case drop 5 args of
  ["scenario-ok"] -> scenarioOk
  ["scenario-busy"] -> do
    writeFile "busy" "running"
    threadDelay 5000000
    writeFile "late" "broker no longer alive"
  ["scenario-bytes"] -> scenarioBytes
  ["scenario-exit3"] -> do
    putStrLn "BEFORE-EXIT"
    hPutStrLn stderr "ERR-EXIT"
    hFlush stdout
    hFlush stderr
    exitWith (ExitFailure 3)
  ["scenario-boom"] -> do
    putStrLn "BEFORE-BOOM"
    hFlush stdout
    ioError (userError "pixel-daemon-check boom")
  _other -> exitWith (ExitFailure 9)

scenarioOk :: IO ()
scenarioOk = do
  cwd <- getCurrentDirectory
  marker <- lookupEnv "PIXEL_TEST_MARKER"
  ep <- lookupEnv "GHC_JVM_PIXEL_EPOCH"
  endpoint <- lookupEnv "GHC_JVM_PIXEL_ENDPOINT"
  lazyStdin <- BL.hGetContents stdin
  stdinLen <- evaluate (BL.length lazyStdin)
  putStrLn ("OUT cwd=" ++ cwd ++ " marker=" ++ show marker
             ++ " epoch=" ++ show ep ++ " endpoint=" ++ show endpoint
             ++ " stdinlen=" ++ show stdinLen)
  hPutStrLn stderr "ERR1"
  putStrLn "OUT2"
  hFlush stdout
  hFlush stderr

scenarioBytes :: IO ()
scenarioBytes = do
  B.hPutStr stdout (B.pack [0, 255])
  hFlush stdout
  B.hPutStr stderr (B.pack [10, 13])
  hFlush stderr

-- JSON request construction (test values are plain ASCII, but the
-- escaper is total over every character).

jsonString :: String -> String
jsonString value = '"' : concatMap escapeChar value ++ "\""
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar c
      | ord c < 0x20 =
          let hex = showHex (ord c) ""
          in "\\u" ++ replicate (4 - length hex) '0' ++ hex
      | otherwise = [c]

joinComma :: [String] -> String
joinComma [] = ""
joinComma [only] = only
joinComma (first : rest) = first ++ "," ++ joinComma rest

requestJsonFull :: String -> String -> FilePath -> [String]
                -> [(String, String)] -> String -> String
requestJsonFull rid ep cwd args envPairs mergedRaw =
  "{\"id\":" ++ jsonString rid
  ++ ",\"epoch\":" ++ jsonString ep
  ++ ",\"cwd\":" ++ jsonString cwd
  ++ ",\"args\":[" ++ joinComma (map jsonString args) ++ "]"
  ++ ",\"env\":{" ++ joinComma (map envPair envPairs) ++ "}"
  ++ ",\"merged\":" ++ mergedRaw ++ "}"
  where
    envPair (key, value) = jsonString key ++ ":" ++ jsonString value

requestJson :: String -> String -> FilePath -> [String]
            -> [(String, String)] -> Bool -> String
requestJson rid ep cwd args envPairs merged =
  requestJsonFull rid ep cwd args envPairs (if merged then "true" else "false")

argsFor :: FilePath -> String -> [String]
argsFor bootAbs scenario =
  ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", bootAbs, scenario]

-- Bare ``-c`` one-shot shape (no synthesized ``--make``): the
-- scenario token still lands at index 5, after ``-c``.
argsForBare :: FilePath -> String -> [String]
argsForBare bootAbs scenario =
  ["--target=jvm", "--rts-abi=production", "--boot-jar", bootAbs, "-c", scenario]

expectedOk :: FilePath -> Maybe String -> String
expectedOk cwd marker =
  "OUT cwd=" ++ cwd ++ " marker=" ++ show marker
  ++ " epoch=" ++ show (Just testEpoch)
  ++ " endpoint=" ++ show (Nothing :: Maybe String)
  ++ " stdinlen=0\n"

parseNat :: String -> Maybe Int
parseNat [] = Nothing
parseNat subject = go subject 0
  where
    go [] acc = Just acc
    go (c : rest) acc
      | '0' <= c && c <= '9' = go rest (acc * 10 + (ord c - ord '0'))
      | otherwise = Nothing

-- One spawned daemon child and its buffered stdout pipe.  The
-- buffer matters: header lines and raw payloads share the pipe, so
-- bytes read past a newline must be kept for the payload.

data Child = Child
  { chIn :: Handle
  , chOut :: Handle
  , chProc :: ProcessHandle
  , chBuf :: IORef B.ByteString
  }

spawnChild :: FilePath -> IO Child
spawnChild bootAbs = do
  exe <- getExecutablePath
  parentEnv <- getEnvironment
  let dropped = ["GHC_JVM_PIXEL_SERVER", "GHC_JVM_PIXEL_EPOCH",
                 "GHC_JVM_PIXEL_ENDPOINT", bootJarEnvName]
      childEnv = [pair | pair@(key, _value) <- parentEnv
                        , key `notElem` dropped]
                 ++ [ ("GHC_JVM_PIXEL_SERVER", "1")
                    , ("GHC_JVM_PIXEL_EPOCH", testEpoch)
                    , (bootJarEnvName, bootAbs) ]
  launched <- createProcess (proc exe ["pixel-daemon-self"])
                { env = Just childEnv, std_in = CreatePipe
                , std_out = CreatePipe, std_err = NoStream }
  case launched of
    (Just hin, Just hout, _merr, ph) -> do
      hSetBinaryMode hin True
      hSetBinaryMode hout True
      buf <- newIORef B.empty
      pure (Child hin hout ph buf)
    _other -> exitFailure

ignoreIO :: IO () -> IO ()
ignoreIO act = do
  result <- try act :: IO (Either IOError ())
  case result of
    Left _err -> pure ()
    Right () -> pure ()

bufFill :: Child -> IO Bool
bufFill child = do
  chunk <- B.hGetSome (chOut child) 8192
  if B.null chunk
    then pure False
    else do
      modifyIORef' (chBuf child) (`B.append` chunk)
      pure True

readLineB :: Child -> IO (Maybe B.ByteString)
readLineB child = do
  buf <- readIORef (chBuf child)
  case B.findIndex (== 0x0A) buf of
    Just idx -> do
      writeIORef (chBuf child) (B.drop (idx + 1) buf)
      pure (Just (B.take idx buf))
    Nothing -> do
      filled <- bufFill child
      if filled then readLineB child else pure Nothing

readExactB :: Child -> Int -> IO (Maybe B.ByteString)
readExactB child count = do
  buf <- readIORef (chBuf child)
  if B.length buf >= count
    then do
      let (outBytes, rest) = B.splitAt count buf
      writeIORef (chBuf child) rest
      pure (Just outBytes)
    else do
      filled <- bufFill child
      if filled then readExactB child count else pure Nothing

readLineT :: Child -> IO (Maybe (Maybe B.ByteString))
readLineT child = timeout 5000000 (readLineB child)

readExactT :: Child -> Int -> IO (Maybe (Maybe B.ByteString))
readExactT child count = timeout 5000000 (readExactB child count)

sendBytes :: Child -> B.ByteString -> IO Bool
sendBytes child bytes = do
  result <- try (do B.hPutStr (chIn child) bytes
                    hFlush (chIn child)) :: IO (Either IOError ())
  case result of
    Left _err -> pure False
    Right () -> pure True

-- | Close stdin and require the child to exit on its own within a
-- bounded wait (EOF shutdown, or exit after poisoning).
closeAndWait :: Child -> IO Bool
closeAndWait child = do
  ignoreIO (hClose (chIn child))
  waited <- timeout 3000000 (waitForProcess (chProc child))
  case waited of
    Just _code -> pure True
    Nothing -> do
      terminateProcess (chProc child)
      _ <- timeout 3000000 (waitForProcess (chProc child))
      pure False

parseHeader :: String -> Maybe (Int, Int, Int)
parseHeader header = case words header of
  ["pixel-result-v1", _rid, _ep, rcText, outText, errText] -> do
    rc <- parseNat rcText
    outLen <- parseNat outText
    errLen <- parseNat errText
    pure (rc, outLen, errLen)
  _other -> Nothing

-- | Send one request line and read its framed reply, if any.
exchange :: Child -> String -> IO (Maybe (String, Int, B.ByteString, B.ByteString))
exchange child requestLine = do
  _sent <- sendBytes child (BC.pack requestLine `B.append` BC.pack "\n")
  mHeader <- readLineT child
  case mHeader of
    Just (Just headerBytes) -> do
      let header = BC.unpack headerBytes
      case parseHeader header of
        Nothing -> pure Nothing
        Just (rc, outLen, errLen) -> do
          mOut <- readExactT child outLen
          case mOut of
            Just (Just outBytes) -> do
              mErr <- readExactT child errLen
              case mErr of
                Just (Just errBytes) -> pure (Just (header, rc, outBytes, errBytes))
                _otherErr -> pure Nothing
            _otherOut -> pure Nothing
    _otherHeader -> pure Nothing

checkReady :: Child -> IO Bool
checkReady child = do
  ready <- readLineT child
  pure $ case ready of
    Just (Just bytes) -> BC.unpack bytes == "pixel-ready-v1 " ++ testEpoch
    _other -> False

-- | A poison leg: fresh child, ready line, one bad request, then
-- EOF with no result line and a worker that exits on its own.
expectPoison :: (String -> Bool -> IO ()) -> String -> B.ByteString -> FilePath -> IO ()
expectPoison check label raw bootAbs = do
  child <- spawnChild bootAbs
  readyOk <- checkReady child
  _sent <- sendBytes child (raw `B.append` BC.pack "\n")
  hdr <- readLineT child
  exited <- closeAndWait child
  check label (readyOk && hdr == Just Nothing && exited)

-- Keep a pipe open in the nested worker so EOF proves that the worker
-- has exited. Wait for the callback to begin before its parent disappears.
dropBroker :: FilePath -> FilePath -> IO ()
dropBroker boot dir = do
  exe <- getExecutablePath
  parentEnv <- getEnvironment
  let clean = filter ((`notElem` [bootJarEnvName, "GHC_JVM_PIXEL_EPOCH"]) . fst) parentEnv
      childEnv = (bootJarEnvName, boot) : ("GHC_JVM_PIXEL_EPOCH", testEpoch) : clean
      body = requestJson testId testEpoch dir (argsFor boot "scenario-busy") [] False
  child <- createProcess (proc exe ["pixel-daemon-self"])
    { env = Just childEnv, std_in = CreatePipe, std_out = Inherit }
  case child of
    (Just hin, _, _, _) -> do
      hPutStrLn hin body
      hFlush hin
      let awaitBusy = do
            running <- doesFileExist (dir </> "busy")
            if running then pure () else threadDelay 20000 >> awaitBusy
      started <- timeout 3000000 awaitBusy
      exitImmediately (if started == Just () then ExitSuccess else ExitFailure 1)
    _ -> exitFailure

checkBrokerLoss :: FilePath -> FilePath -> IO Bool
checkBrokerLoss boot dir = do
  exe <- getExecutablePath
  broker <- createProcess (proc exe ["pixel-lost-broker", boot, dir])
    { std_out = CreatePipe }
  case broker of
    (_, Just hout, _, ph) -> do
      rc <- timeout 6000000 (waitForProcess ph)
      case rc of
        Nothing -> terminateProcess ph >> pure False
        Just code -> do
          reply <- timeout 3000000 (B.hGetContents hout)
          late <- doesFileExist (dir </> "late")
          pure (code == ExitSuccess && not late &&
                reply == Just (BC.pack ("pixel-ready-v1 " ++ testEpoch ++ "\n")))
    _ -> pure False

runChecks :: IO ()
runChecks = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  let check name ok = do
        modifyIORef' ref (\(passed, failed) ->
          if ok then (passed + 1, failed) else (passed, failed + 1))
        putStrLn ((if ok then "ok - " else "FAIL - ") ++ name)
      finish dirs = do
        mapM_ (\dir -> ignoreIO (removeDirectoryRecursive dir)) dirs
        (passed, failed) <- readIORef ref
        putStrLn ("passed " ++ show passed ++ ", failed " ++ show failed)
        if failed == 0 then exitSuccess else exitFailure
  dirARaw <- getTemporaryDirectory >>= \base -> mkdtemp (base </> "pixel-daemon-check-a-")
  dirBRaw <- getTemporaryDirectory >>= \base -> mkdtemp (base </> "pixel-daemon-check-b-")
  dirA <- canonicalizePath dirARaw
  dirB <- canonicalizePath dirBRaw
  let bootAbs = dirA </> "boot.jar"
      envBoot = [(bootJarEnvName, bootAbs)]
  writeFile bootAbs ""
  -- Main worker: merged positive (with spoofed pixel env that must
  -- be stripped), the stdin/framing regression, the scoped
  -- replacement regression, and an ExitCode leg on the same worker.
  mainChild <- spawnChild bootAbs
  mainReady <- checkReady mainChild
  check "P0 ready line" mainReady
  let spoofEnv = [ ("PIXEL_TEST_MARKER", "first")
                 , ("GHC_JVM_PIXEL_EPOCH", replicate 64 'b')
                 , ("GHC_JVM_PIXEL_ENDPOINT", "/evil/endpoint")
                 , (bootJarEnvName, bootAbs) ]
      mergedOut = expectedOk dirA (Just "first") ++ "ERR1\nOUT2\n"
      mergedHeader = "pixel-result-v1 " ++ testId ++ " " ++ testEpoch
                     ++ " 0 " ++ show (length mergedOut) ++ " 0"
  mergedReply <- exchange mainChild
    (requestJson testId testEpoch dirA (argsFor bootAbs "scenario-ok") spoofEnv True)
  check "P1 merged exact capture, spoofed pixel env stripped, trusted epoch stamped"
    (mergedReply == Just (mergedHeader, 0, BC.pack mergedOut, B.empty))
  let secondOut = expectedOk dirB Nothing ++ "OUT2\n"
      secondHeader = "pixel-result-v1 " ++ testId ++ " " ++ testEpoch
                     ++ " 0 " ++ show (length secondOut) ++ " 5"
  secondReply <- exchange mainChild
    (requestJson testId testEpoch dirB (argsFor bootAbs "scenario-ok") envBoot False)
  check "R1 framing intact after guest read stdin"
    (case secondReply of Just (_h, 0, _o, _e) -> True; _other -> False)
  check "R2 scoped env/cwd replaced, not leaked from previous request"
    (secondReply == Just (secondHeader, 0, BC.pack secondOut, BC.pack "ERR1\n"))
  exitReply <- exchange mainChild
    (requestJson testId testEpoch dirA (argsFor bootAbs "scenario-exit3") envBoot False)
  check "P3 ExitFailure 3 returns rc 3 with output intact"
    (case exitReply of
       Just (_h, 3, outB, errB) ->
         outB == BC.pack "BEFORE-EXIT\n" && errB == BC.pack "ERR-EXIT\n"
       _other -> False)
  let afterOut = expectedOk dirA Nothing ++ "ERR1\nOUT2\n"
  afterReply <- exchange mainChild
    (requestJson testId testEpoch dirA (argsFor bootAbs "scenario-ok") envBoot True)
  check "P4 worker keeps serving after legitimate nonzero"
    (case afterReply of
       Just (_h, 0, outB, errB) -> outB == BC.pack afterOut && B.null errB
       _other -> False)
  mainExited <- closeAndWait mainChild
  check "P5 EOF shuts the worker down" mainExited
  -- Unmerged exact capture on a fresh worker.
  plainChild <- spawnChild bootAbs
  plainReady <- checkReady plainChild
  let plainOut = expectedOk dirA (Just "second") ++ "OUT2\n"
      plainEnv = ("PIXEL_TEST_MARKER", "second") : envBoot
  plainReply <- exchange plainChild
    (requestJson testId testEpoch dirA (argsFor bootAbs "scenario-ok") plainEnv False)
  check "P6 unmerged stdout/stderr exact"
    (plainReady && plainReply == Just
       ( "pixel-result-v1 " ++ testId ++ " " ++ testEpoch ++ " 0 "
         ++ show (length plainOut) ++ " 5"
       , 0, BC.pack plainOut, BC.pack "ERR1\n"))
  plainExited <- closeAndWait plainChild
  check "P7 plain worker EOF shutdown" plainExited
  -- Binary-exact payloads: NUL and 0xFF on stdout, CR LF on stderr.
  bytesChild <- spawnChild bootAbs
  bytesReady <- checkReady bytesChild
  bytesReply <- exchange bytesChild
    (requestJson testId testEpoch dirA (argsFor bootAbs "scenario-bytes") envBoot False)
  check "P8 binary-exact bytes, no delimiter confusion"
    (bytesReady && bytesReply == Just
       ( "pixel-result-v1 " ++ testId ++ " " ++ testEpoch ++ " 0 2 2"
       , 0, B.pack [0, 255], B.pack [10, 13] ))
  bytesExited <- closeAndWait bytesChild
  check "P9 bytes worker EOF shutdown" bytesExited
  -- Bare -c one-shot shape on a fresh worker (no --make prefix).
  bareChild <- spawnChild bootAbs
  bareReady <- checkReady bareChild
  bareReply <- exchange bareChild
    (requestJson testId testEpoch dirA
       (argsForBare bootAbs "scenario-ok.hs") spoofEnv True)
  check "P10 bare -c one-shot served on resident worker"
    (bareReady && bareReply == Just (mergedHeader, 0, BC.pack mergedOut, B.empty))
  bareLintReply <- exchange bareChild
    (requestJson testId testEpoch dirA
       ["--target=jvm", "--rts-abi=production", "--boot-jar"
       , bootAbs, "-c", "scenario-ok.hs", "-dcore-lint"
       , "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts"] spoofEnv True)
  check "P12 bare -c observed lint lane served on resident worker"
    (bareLintReply == Just (mergedHeader, 0, BC.pack mergedOut, B.empty))
  bareFamilyReply <- exchange bareChild
    (requestJson testId testEpoch dirA
       ["--target=jvm", "--rts-abi=production", "--boot-jar"
       , bootAbs, "-O2", "-i.", "-Iinc", "-DFOO=1"
       , "-XFlexibleInstances", "-Wall", "-dcore-lint"
       , "-c", "scenario-ok.hs"] spoofEnv True)
  check "P13 bare -c observed ordinary families served on resident worker"
    (bareFamilyReply == Just (mergedHeader, 0, BC.pack mergedOut, B.empty))
  bareExited <- closeAndWait bareChild
  check "P11 bare worker EOF shutdown" bareExited
  -- Negative legs: each poisons its fresh worker.
  let validOk = requestJson testId testEpoch dirA
                  (argsFor bootAbs "scenario-ok") envBoot True
      dupIdJson = "{\"id\":" ++ jsonString testId
                  ++ ",\"id\":" ++ jsonString (replicate 32 '1')
                  ++ ",\"epoch\":" ++ jsonString testEpoch
                  ++ ",\"cwd\":" ++ jsonString dirA
                  ++ ",\"args\":[" ++ joinComma (map jsonString (argsFor bootAbs "scenario-ok")) ++ "]"
                  ++ ",\"env\":{" ++ joinComma [jsonString bootJarEnvName ++ ":" ++ jsonString bootAbs] ++ "}"
                  ++ ",\"merged\":true}"
      extraFieldJson = take (length validOk - 1) validOk ++ ",\"extra\":1}"
      wrongTargetArgs = ["--make", "--target=native", "--rts-abi=production",
                         "--boot-jar", bootAbs, "scenario-ok"]
      negatives =
        [ ("N1 malformed JSON refused", BC.pack "{not-json")
        , ("N2 wrong request epoch refused"
          , BC.pack (requestJson testId (replicate 64 'b') dirA
                       (argsFor bootAbs "scenario-ok") envBoot True))
        , ("N3 short id refused"
          , BC.pack (requestJson (replicate 31 '0') testEpoch dirA
                       (argsFor bootAbs "scenario-ok") envBoot True))
        , ("N4 uppercase id refused"
          , BC.pack (requestJson (replicate 32 'A') testEpoch dirA
                       (argsFor bootAbs "scenario-ok") envBoot True))
        , ("N5 relative cwd refused"
          , BC.pack (requestJson testId testEpoch "relative/dir"
                       (argsFor bootAbs "scenario-ok") envBoot True))
        , ("N6 nonexistent cwd refused"
          , BC.pack (requestJson testId testEpoch (dirA </> "no-such-dir-xyz")
                       (argsFor bootAbs "scenario-ok") envBoot True))
        , ("N7 boot-jar path drift refused"
          , BC.pack (requestJson testId testEpoch dirA
                       (argsFor (bootAbs ++ "x") "scenario-ok") envBoot True))
        , ("N8 wrong target flag refused"
          , BC.pack (requestJson testId testEpoch dirA wrongTargetArgs envBoot True))
        , ("N9 duplicate id key refused", BC.pack dupIdJson)
        , ("N10 extra field refused", BC.pack extraFieldJson)
        , ("N11 non-boolean merged refused"
          , BC.pack (requestJsonFull testId testEpoch dirA
                       (argsFor bootAbs "scenario-ok") envBoot "\"true\""))
        , ("N12 env key containing '=' refused"
          , BC.pack (requestJson testId testEpoch dirA
                       (argsFor bootAbs "scenario-ok")
                       (("BAD=KEY", "x") : envBoot) True))
        , ("N13 env boot-jar drift refused"
          , BC.pack (requestJson testId testEpoch dirA
                       (argsFor bootAbs "scenario-ok")
                       [(bootJarEnvName, bootAbs ++ "x")] True))
        , ("N14 oversize line refused", B.replicate 1048577 0x61)
        , ("N15 callback internal failure poisons"
          , BC.pack (requestJson testId testEpoch dirA
                       (argsFor bootAbs "scenario-boom") envBoot True))
        , ("N16 bare -c two sources refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "A.hs", "B.hs"] envBoot True))
        , ("N17 bare -c with -fno-code refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "-fno-code", "Foo.hs"] envBoot True))
        , ("N18 bare -c with output selector refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-o", "Foo.o"] envBoot True))
        , ("N19 bare -i claiming -c refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-i", "-c", "Foo.hs"] envBoot True))
        , ("N20 bare -c arbitrary token refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "frobnicate"] envBoot True))
        , ("N21 bare -c duplicate --boot-jar refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "--boot-jar", bootAbs] envBoot True))
        , ("N22 bare -c non-Haskell positional refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "notes.txt"] envBoot True))
        , ("N23 bare -c unknown flag refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-Zfrobnicate"] envBoot True))
        , ("N24 bare -c response-as-root refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "@resp.hs"] envBoot True))
        , ("bare -c response file cannot be a package operand"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-package", "@response"] envBoot True))
        , ("N25 bare -c unknown -f flag refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-fakeUnknown"] envBoot True))
        , ("N26 bare -c dump flag refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-ddump-to-file"] envBoot True))
        , ("N27 bare -c glued package selector refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-ignore-packageX"] envBoot True))
        , ("N28 bare -c -include selector refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-include"] envBoot True))
        , ("N29 bare -c plugin selector refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-fplugin=Foo"] envBoot True))
        , ("N30 bare -c repeated-sign numeric refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-dppr-cols=++80"] envBoot True))
        , ("N31 bare -c dash-led attached -I payload refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "Foo.hs", "-I-foo"] envBoot True))
        , ("N32 bare -c ambiguous attached -i path refused"
          , BC.pack (requestJson testId testEpoch dirA
                       ["--target=jvm", "--rts-abi=production", "--boot-jar"
                       , bootAbs, "-c", "-isub", "Foo.hs"] envBoot True))
        ]
  mapM_ (\(label, raw) -> expectPoison check label raw bootAbs) negatives
  lost <- checkBrokerLoss bootAbs dirB
  check "R3 busy worker exits when its parent disappears" lost
  finish [dirARaw, dirBRaw]
