-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for snapshot phase observation. No validator process is
-- launched; the assertions only cover the existing bounded snapshot path.
module Main where

import Control.Exception
  ( AsyncException (UserInterrupt)
  , SomeException
  , bracket
  , fromException
  , throwIO
  , try
  )
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import PipelineTiming
  ( Phase (..)
  , TimingEvent (..)
  , TimingExit (Returned)
  , noTiming
  , timingWithClock
  )
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath ((</>), takeFileName)
import System.IO (hClose, openTempFile)
import System.Posix.Files (setFileMode)
import BootValidatorSnapshot
  ( SnapshotRefusal (..)
  , readBounded
  , snapshotDocuments
  , snapshotDocumentsTimed
  )

main :: IO ()
main = do
  failures <- sequence
    [ timedPhaseOrder
    , defaultEntryMatchesNoTiming
    , timedPartialFailureCleans
    , timedCancellationAt BootSnapshotRead
    , timedCancellationAt BootSnapshotWrite
    , timedCancellationAt BootSnapshotReread
    , timedCancellationAt BootSnapshotCompare
    ]
  if sum failures == 0 then pure () else exitFailure

check :: String -> Bool -> IO Int
check label passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure (if passed then 0 else 1)

timedPhaseOrder :: IO Int
timedPhaseOrder = withTempDir $ \root -> do
  let source = root </> "source.json"
      stage = root </> "stage"
  writeFile source "{\"document\":1}\n"
  createDirectory stage
  setFileMode stage 0o700
  tick <- newIORef (0 :: Word64)
  events <- newIORef ([] :: [TimingEvent])
  let clock = do
        value <- readIORef tick
        modifyIORef' tick (+ 1)
        pure value
      emit event = modifyIORef' events (++ [event])
      timing = timingWithClock clock emit
      expectedPhases =
        [ BootSnapshotRead, BootSnapshotWrite
        , BootSnapshotReread, BootSnapshotCompare
        ]
  result <- snapshotDocumentsTimed timing stage [(source, digestA)]
  actualEvents <- readIORef events
  copied <- case result of
    Right [(_, snap, expected)] | expected == digestA -> readBounded snap
    _ -> pure (Left "snapshot result shape/refusal")
  original <- readBounded source
  check "timed snapshot records read/write/reread/forced-compare order and exact bytes"
    (map eventPhase actualEvents == concatMap (replicate 2) expectedPhases
      && beginEndPairs expectedPhases actualEvents
      && copied == original)

defaultEntryMatchesNoTiming :: IO Int
defaultEntryMatchesNoTiming = withTempDir $ \root -> do
  let source = root </> "source.json"
      stageDefault = root </> "stage-default"
      stageExplicit = root </> "stage-explicit"
  writeFile source "unchanged bytes with a stable payload"
  createDirectory stageDefault
  createDirectory stageExplicit
  setFileMode stageDefault 0o700
  setFileMode stageExplicit 0o700
  defaultResult <- snapshotDocuments stageDefault [(source, digestA)]
  explicitResult <- snapshotDocumentsTimed noTiming stageExplicit [(source, digestA)]
  defaultBytes <- readResult defaultResult
  explicitBytes <- readResult explicitResult
  sourceBytes <- readBounded source
  check "legacy snapshot entry remains the noTiming behavior"
    (successfulResult defaultResult && successfulResult explicitResult
      && defaultBytes == sourceBytes && explicitBytes == sourceBytes
      && summary defaultResult == summary explicitResult
      && defaultBytes == explicitBytes)
  where
    successfulResult result = case result of
      Right [(_, _, expected)] -> expected == digestA
      _ -> False
    readResult result = case result of
      Right [(_, snap, _)] -> readBounded snap
      _ -> pure (Left "snapshot result shape/refusal")
    summary :: Either SnapshotRefusal [(FilePath, FilePath, String)]
      -> Either SnapshotRefusal (FilePath, FilePath, String)
    summary result = case result of
      Right [(caller, snap, expected)] -> Right (caller, takeFileName snap, expected)
      Left refusal -> Left refusal
      Right _ -> Left (SnapshotRefusal "unexpected result count")

timedPartialFailureCleans :: IO Int
timedPartialFailureCleans = withTempDir $ \root -> do
  let source = root </> "source.json"
      missing = root </> "missing.json"
      stage = root </> "stage"
  writeFile source "first document"
  createDirectory stage
  setFileMode stage 0o700
  tick <- newIORef (0 :: Word64)
  events <- newIORef ([] :: [TimingEvent])
  let clock = do
        value <- readIORef tick
        modifyIORef' tick (+ 1)
        pure value
      emit event = modifyIORef' events (++ [event])
      timing = timingWithClock clock emit
      firstDocumentPhases =
        [ BootSnapshotRead, BootSnapshotWrite
        , BootSnapshotReread, BootSnapshotCompare
        ]
  result <- snapshotDocumentsTimed timing stage
    [(source, digestA), (missing, digestB)]
  leftovers <- listDirectory stage
  actualEvents <- readIORef events
  check "timed partial refusal removes earlier staged snapshots"
    (case result of
      Left _ -> null leftovers && beginEndPairs firstDocumentPhases actualEvents
      Right _ -> False)

timedCancellationAt :: Phase -> IO Int
timedCancellationAt cancelledPhase = withTempDir $ \root -> do
  let source = root </> "source.json"
      stage = root </> "stage"
      allPhases =
        [ BootSnapshotRead, BootSnapshotWrite
        , BootSnapshotReread, BootSnapshotCompare
        ]
      expectedPhases = throughPhase cancelledPhase allPhases
  writeFile source "cancel me after the selected timing phase"
  createDirectory stage
  setFileMode stage 0o700
  tick <- newIORef (0 :: Word64)
  events <- newIORef ([] :: [TimingEvent])
  let clock = do
        value <- readIORef tick
        modifyIORef' tick (+ 1)
        pure value
      emit event = do
        modifyIORef' events (++ [event])
        case event of
          TimingEnd phase _ _ Returned | phase == cancelledPhase ->
            throwIO UserInterrupt
          _ -> pure ()
      timing = timingWithClock clock emit
  outcome <- try (snapshotDocumentsTimed timing stage [(source, digestA)])
    :: IO (Either SomeException (Either SnapshotRefusal [(FilePath, FilePath, String)]))
  actualEvents <- readIORef events
  leftovers <- listDirectory stage
  let propagated = case outcome of
        Left err -> case fromException err :: Maybe AsyncException of
          Just UserInterrupt -> True
          _ -> False
        Right _ -> False
  check ("async cancellation at " ++ show cancelledPhase ++ " propagates and cleans up")
    (propagated && beginEndPairs expectedPhases actualEvents && null leftovers)

eventPhase :: TimingEvent -> Phase
eventPhase event = case event of
  TimingBegin phase _ -> phase
  TimingEnd phase _ _ _ -> phase

beginEndPairs :: [Phase] -> [TimingEvent] -> Bool
beginEndPairs phases events = case (phases, events) of
  ([], []) -> True
  (phase : restPhases, TimingBegin beginPhase _ : TimingEnd endPhase _ _ Returned : restEvents) ->
    beginPhase == phase && endPhase == phase
      && beginEndPairs restPhases restEvents
  _ -> False

throughPhase :: Phase -> [Phase] -> [Phase]
throughPhase _ [] = []
throughPhase wanted (phase : rest)
  | phase == wanted = [phase]
  | otherwise = phase : throughPhase wanted rest

digestA, digestB :: String
digestA = replicate 64 'a'
digestB = replicate 64 'b'

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  bracket (freshDirectory tmp) removeDirectoryRecursive action
  where
    freshDirectory tmp = do
      (path, handle) <- openTempFile tmp "boot-snapshot-timing-"
      hClose handle
      removeFile path
      createDirectory path
      setFileMode path 0o700
      pure path
