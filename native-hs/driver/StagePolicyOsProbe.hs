-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded host evidence for the installed per-stage sandbox policy.
--
-- This is a test tool, not a product caller and not a sandbox oracle for
-- arbitrary errors. Each denied operation is accepted only when the Java
-- fixture reports an exact EPERM/EACCES-shaped reason. Loader, offline,
-- missing-file, and other failures remain failures.
module StagePolicyOsProbe
  ( ProbeBindings (..)
  , runStagePolicyOsProbe
  ) where

import Capture (CaptureFailure (..), DrainOutcome (..))
import CompilerPolicy (StageInputs (..))
import Control.Exception (IOException, evaluate, try)
import Data.Char (chr, ord)
import Data.List (intercalate, isPrefixOf)
import Data.Word (Word8)
import DriverBinding (supervisorTerminal)
import Numeric (showHex)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import StagePolicyIO
  ( makePolicyDir
  , resolveExecTarget
  , withFreshPolicyRoot
  , withStagedPolicy
  , wrapRequestArgv
  )
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCapturedIn
  )
import System.Directory
  ( canonicalizePath
  , getTemporaryDirectory
  )
import System.FilePath (isAbsolute, normalise, takeDirectory, (</>))

data ProbeBindings = ProbeBindings
  { probeSupervisor :: FilePath
  , probeSupervisorSha256 :: String
  , probeSha256sum :: FilePath
  , probeSha256sumSha256 :: String
  , probeJava :: FilePath
  , probeJavaSha256 :: String
  , probeJdkHome :: FilePath
  , probeFixture :: FilePath
  , probeFixtureSha256 :: String
  }
  deriving (Eq, Show)

runStagePolicyOsProbe :: ProbeBindings -> IO (Either String [String])
runStagePolicyOsProbe bindings = do
  resolved <- resolveBindings bindings
  case resolved of
    Left why -> pure (Left why)
    Right bound -> withOwnedRoot $ \root -> do
      files <- prepareFiles root
      case files of
        Left why -> pure (Left why)
        Right (policyDir, workRoot, outsideWriteRoot, insideRead, outsideRead, outsideWrite) -> do
          hashes <- verifyBindings bound root
          case hashes of
            Left why -> pure (Left why)
            Right () -> do
              checks <- runControls bound policyDir workRoot outsideWriteRoot
                insideRead outsideRead outsideWrite
              pure (("bound executable/source hashes" :) <$> checks)

-- | Canonicalize data paths and validate executable aliases against their
-- canonical regular executable targets. Keep the original executable
-- spellings for invocation and hash-output labels: argv[0] selects the
-- applet of multicall tools such as Nix's sha256sum -> coreutils alias.
-- The Java target, rather than its invocation alias, must be in the bound
-- JDK home. The outer receipt supplies the unchanged expected hashes.
resolveBindings :: ProbeBindings -> IO (Either String ProbeBindings)
resolveBindings bindings = do
  supervisor <- resolveExecTarget (probeSupervisor bindings)
  hasher <- resolveExecTarget (probeSha256sum bindings)
  java <- resolveExecTarget (probeJava bindings)
  dataPaths <- canonicalDataPaths [probeJdkHome bindings, probeFixture bindings]
  pure $ do
    _ <- supervisor
    _ <- hasher
    javaTarget <- java
    paths <- dataPaths
    case paths of
      [jdkHome, fixture]
        | not (underRoot javaTarget jdkHome) ->
            Left "resolved Java executable is outside the bound JDK home"
        | any (not . validDigest)
            [ probeSupervisorSha256 bindings
            , probeSha256sumSha256 bindings
            , probeJavaSha256 bindings
            , probeFixtureSha256 bindings
            ] ->
            Left "expected SHA-256 binding must be 64 lowercase hexadecimal characters"
        | otherwise -> Right (bindings
            { probeJdkHome = jdkHome
            , probeFixture = fixture
            })
      _ -> Left "probe binding path count changed unexpectedly"

canonicalDataPaths :: [FilePath] -> IO (Either String [FilePath])
canonicalDataPaths paths = do
  results <- mapM canonicalDataPath paths
  pure (sequence results)
  where
    canonicalDataPath path
      | null path || not (isAbsolute path) || normalise path /= path
          || '\0' `elem` path || '\n' `elem` path || '\r' `elem` path
          || any ((> 0x7f) . ord) path =
          pure (Left "probe data path must be canonical absolute text")
      | otherwise = do
          result <- try (canonicalizePath path) :: IO (Either IOException FilePath)
          pure $ case result of
            Left err -> Left ("cannot resolve probe data path: " ++ show err)
            Right resolved
              | resolved == path -> Right resolved
              | otherwise -> Left "probe data path resolves through a symlink alias"

validDigest :: String -> Bool
validDigest digest = length digest == 64 && all isLowerHex digest
  where
    isLowerHex char = (char >= '0' && char <= '9') || (char >= 'a' && char <= 'f')

underRoot :: FilePath -> FilePath -> Bool
underRoot path root = path == root || (root ++ "/") `isPrefixOf` path

withOwnedRoot :: (FilePath -> IO (Either String a)) -> IO (Either String a)
withOwnedRoot action = do
  tmp <- try getTemporaryDirectory :: IO (Either IOException FilePath)
  case tmp of
    Left err -> pure (Left ("cannot locate temporary directory: " ++ show err))
    Right path -> do
      canonical <- try (canonicalizePath path) :: IO (Either IOException FilePath)
      case canonical of
        Left err -> pure (Left ("cannot canonicalize temporary directory: " ++ show err))
        Right parent -> do
          result <- withFreshPolicyRoot parent "stage-policy-os-probe" action
          pure $ case result of
            Left why -> Left why
            Right value -> value

prepareFiles
  :: FilePath
  -> IO (Either String (FilePath, FilePath, FilePath, FilePath, FilePath, FilePath))
prepareFiles root = do
  let policy = root </> "policy"
      work = root </> "work"
      outsideWrite = root </> "outside-write"
      insideRead = root </> "inside-read.txt"
      outsideRead = root </> "outside-read.txt"
      outsideWriteFile = outsideWrite </> "target.txt"
  policyMade <- makePolicyDir policy
  workMade <- makePolicyDir work
  outsideMade <- makePolicyDir outsideWrite
  case (policyMade, workMade, outsideMade) of
    (Right policyPath, Right workPath, Right outsidePath) -> do
      writeFile insideRead "inside-read-token"
      writeFile outsideRead "outside-read-token"
      writeFile outsideWriteFile "outside-write-seed"
      pure (Right (policyPath, workPath, outsidePath, insideRead, outsideRead, outsideWriteFile))
    _ -> pure (Left "could not create owned probe directories")

verifyBindings :: ProbeBindings -> FilePath -> IO (Either String ())
verifyBindings bindings tmp =
  verifyAll
    [ verifyOne "supervisor" (probeSupervisor bindings) (probeSupervisorSha256 bindings)
    , verifyOne "sha256sum" (probeSha256sum bindings) (probeSha256sumSha256 bindings)
    , verifyOne "Java" (probeJava bindings) (probeJavaSha256 bindings)
    , verifyOne "fixture" (probeFixture bindings) (probeFixtureSha256 bindings)
    ]
  where
    -- A failed binding stops before any later hash child or control runs.
    -- Success still requires all four unchanged receipt comparisons.
    verifyAll :: [IO (Either String ())] -> IO (Either String ())
    verifyAll [] = pure (Right ())
    verifyAll (next : rest) = do
      result <- next
      case result of
        Left why -> pure (Left why)
        Right () -> verifyAll rest

    verifyOne :: String -> FilePath -> String -> IO (Either String ())
    verifyOne label path expected = do
      let expectedLine = expected ++ "  " ++ path ++ "\n"
      outcome <- runRaw bindings tmp (probeSha256sum bindings)
        ["--", path]
      pure $ if exactOutput (ascii expectedLine) outcome
        then Right ()
        else Left (label ++ " SHA-256 did not match its bound receipt"
          ++ "; hasher=" ++ diagnosticText (probeSha256sum bindings)
          ++ "; hashed-path=" ++ diagnosticText path
          ++ "; expected-stdout=" ++ diagnosticText expectedLine
          ++ "; " ++ captureDiagnostic outcome)

runControls
  :: ProbeBindings
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> IO (Either String [String])
runControls bindings policyDir workRoot outsideWriteRoot insideRead outsideRead outsideWrite = do
  inside <- runPolicy bindings policyDir workRoot insideRead [] [] "inside" [insideRead, workRoot]
    ["INSIDE:read+write+exec\n"]
  readAllowed <- runPolicy bindings policyDir workRoot insideRead [outsideRead] [] "read" [outsideRead, "outside-read-token"]
    ["READ_OK:outside-read-token\n"]
  readDenied <- runPolicy bindings policyDir workRoot insideRead [] [] "read" [outsideRead, "outside-read-token"]
    ["DENIED:READ:EPERM\n", "DENIED:READ:EACCES\n"]
  writeAllowed <- runPolicy bindings policyDir workRoot insideRead [] [outsideWriteRoot] "write" [outsideWrite, "outside-write-token"]
    ["WRITE_OK:outside-write-token\n"]
  writeSeed <- try (writeFile outsideWrite "outside-write-seed") :: IO (Either IOException ())
  writeDenied <- case writeSeed of
    Left err -> pure (Left ("cannot reset outside-write control file: " ++ show err))
    Right () -> runPolicy bindings policyDir workRoot insideRead [] [] "write" [outsideWrite, "outside-write-denied"]
      ["DENIED:WRITE:EPERM\n", "DENIED:WRITE:EACCES\n"]
  writeAfter <- try readBackStrict :: IO (Either IOException String)
  networkAllowed <- runUnconfined bindings workRoot "network" [] ["NETWORK_OK\n"]
  networkDenied <- runPolicy bindings policyDir workRoot insideRead [] [] "network" []
    ["DENIED:NETWORK:EPERM\n", "DENIED:NETWORK:EACCES\n"]
  let writeUnchanged = writeAfter == Right "outside-write-seed"
      resultRows =
        [ ("declared read/write/exec", inside)
        , ("outside-read positive", readAllowed)
        , ("outside-read denied", readDenied)
        , ("outside-write positive", writeAllowed)
        , ("outside-write denied", writeDenied)
        , ("loopback positive outside policy", networkAllowed)
        , ("network denied", networkDenied)
        ]
      failures = [label ++ ": " ++ why | (label, Left why) <- resultRows]
  pure $ case failures of
    [] | writeUnchanged -> Right (map fst resultRows)
       | otherwise -> Left "denied outside write changed its target"
    firstFailure : _ -> Left firstFailure
  where
    readBackStrict = do
      contents <- readFile outsideWrite
      _ <- evaluate (length contents)
      pure contents

runPolicy
  :: ProbeBindings
  -> FilePath
  -> FilePath
  -> FilePath
  -> [FilePath]
  -> [FilePath]
  -> String
  -> [String]
  -> [String]
  -> IO (Either String ())
runPolicy bindings policyDir workRoot insideRead extraReads extraWrites mode args accepted = do
  let inputs = StageInputs
        { readablePaths = [probeJdkHome bindings, probeFixture bindings, insideRead, workRoot] ++ extraReads
        , writableRoots = workRoot : extraWrites
        , allowedExecs = [probeJava bindings, "/usr/bin/env", "/usr/bin/sandbox-exec"]
        , pinnedEnv =
            [ ("PATH", takeDirectory (probeJava bindings))
            , ("LC_ALL", "C")
            , ("LANG", "C")
            , ("HOME", workRoot)
            , ("TMPDIR", workRoot)
            ]
        }
  staged <- withStagedPolicy policyDir inputs $ \(effective, profile) -> do
    let toolArgs = javaArgs bindings mode args
    case wrapRequestArgv effective profile (probeJava bindings : toolArgs) of
      Left why -> pure (Left ("policy argv refused: " ++ why))
      Right argv -> do
        outcome <- runArgv workRoot (probeSupervisor bindings) argv
        pure (expectOneOf accepted outcome)
  pure $ case staged of
    Left why -> Left ("policy staging refused: " ++ why)
    Right outcome -> outcome

runUnconfined
  :: ProbeBindings -> FilePath -> String -> [String] -> [String]
  -> IO (Either String ())
runUnconfined bindings workRoot mode args accepted = do
  let argv = cleanEnvArgv (probeJava bindings) workRoot
        (javaArgs bindings mode args)
  outcome <- runArgv workRoot (probeSupervisor bindings) argv
  pure (expectOneOf accepted outcome)

javaArgs :: ProbeBindings -> String -> [String] -> [String]
javaArgs bindings mode args =
  ["--source", "25", probeFixture bindings, mode] ++ args

cleanEnvArgv :: FilePath -> FilePath -> [String] -> [String]
cleanEnvArgv executable tmp args =
  [ "/usr/bin/env", "-i", "LC_ALL=C", "LANG=C"
  , "PATH=" ++ takeDirectory executable
  , "HOME=" ++ tmp, "TMPDIR=" ++ tmp
  , executable
  ] ++ args

runRaw :: ProbeBindings -> FilePath -> FilePath -> [String] -> IO CapturedOutcome
runRaw bindings tmp executable args =
  runArgv tmp (probeSupervisor bindings) (cleanEnvArgv executable tmp args)

-- | Use an existing owned canonical cwd for each child, never the parent's
-- inherited cwd. Policy controls use their already-readable work root; the
-- HOST loopback control uses the same root, and hash checks use the probe root.
runArgv :: FilePath -> FilePath -> [String] -> IO CapturedOutcome
runArgv cwd supervisor argv = case argv of
  [] -> ioError (userError "supervised probe argv unexpectedly empty")
  executable : args -> runCapturedIn cwd
    SupervisedRequest
      { srSupervisor = supervisor
      , srTool = executable
      , srToolArgs = args
      , srTimeoutSecs = 8
      , srCpuSecs = 3
      , srAdapterSecs = 14
      }
    (CaptureCaps 4096 4096 4096 4096)
expectOneOf :: [String] -> CapturedOutcome -> Either String ()
expectOneOf accepted outcome
  | any (\expected -> exactOutput (ascii expected) outcome) accepted = Right ()
  | otherwise = Left ("child did not return an exact expected stdout, supervisor terminal stderr, and complete capture"
      ++ "; expected-stdout=" ++ diagnosticText (intercalate " OR " accepted)
      ++ "; " ++ captureDiagnostic outcome)

-- | Refusal evidence only; this never changes the exact acceptance predicate.
-- Each text prefix is ASCII-escaped and bounded to 4 KiB of rendered text.
-- Capture caps, discarded-byte counts, EOF and drain-bound flags remain
-- separate from diagnostic truncation. A failed drainer retains its partial
-- outcome rather than hiding the bytes that preceded the failure.
captureDiagnostic :: CapturedOutcome -> String
captureDiagnostic outcome =
  "proc=" ++ procDiagnostic (coProc outcome)
    ++ "; expected-stderr=" ++ diagnosticText supervisorTerminal
    ++ "; stdout=" ++ streamDiagnostic (coStdout outcome)
    ++ "; stderr=" ++ streamDiagnostic (coStderr outcome)

procDiagnostic :: ProcOutcome -> String
procDiagnostic (ProcRefused why) = "ProcRefused " ++ diagnosticText why
procDiagnostic outcome = show outcome

streamDiagnostic :: Either CaptureFailure DrainOutcome -> String
streamDiagnostic captured = case captured of
  Left failure -> "{failure=" ++ diagnosticText (cfReason failure)
    ++ "; partial=" ++ drainDiagnostic (cfPartial failure) ++ "}"
  Right drained -> drainDiagnostic drained

drainDiagnostic :: DrainOutcome -> String
drainDiagnostic drained =
  "{kept-bytes=" ++ show (length (doKept drained))
    ++ "; total-bytes=" ++ show (doTotal drained)
    ++ "; discarded-bytes=" ++ show (doDrained drained)
    ++ "; capped=" ++ show (doCapped drained)
    ++ "; eof=" ++ show (doEOF drained)
    ++ "; hit-drain-bound=" ++ show (doHitDrainBound drained)
    ++ "; prefix=" ++ diagnosticText (map (chr . fromIntegral) (doKept drained))
    ++ "}"

diagnosticText :: String -> String
diagnosticText value =
  let limit = 4096
      input = take (limit + 1) value
      escaped = concatMap escapeDiagnosticChar (take limit input)
      truncated = length input > limit || length escaped > limit
  in "\"" ++ take limit escaped ++ "\" (diagnostic-truncated=" ++ show truncated ++ ")"

escapeDiagnosticChar :: Char -> String
escapeDiagnosticChar char
  | char >= ' ' && char <= '~' && char /= '"' && char /= '\\' = [char]
  | otherwise = "\\x{" ++ showHex (ord char) "" ++ "}"

exactOutput :: [Word8] -> CapturedOutcome -> Bool
exactOutput expected outcome =
  coProc outcome == ProcOk
    && exactDrain expected (coStdout outcome)
    && exactDrain (ascii supervisorTerminal) (coStderr outcome)

exactDrain :: [Word8] -> Either a DrainOutcome -> Bool
exactDrain expected captured = case captured of
  Left _ -> False
  Right drained ->
    doKept drained == expected
      && doTotal drained == length expected
      && doDrained drained == 0
      && doEOF drained
      && not (doCapped drained)
      && not (doHitDrainBound drained)

ascii :: String -> [Word8]
ascii = map (fromIntegral . ord)
