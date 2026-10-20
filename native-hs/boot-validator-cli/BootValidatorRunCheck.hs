-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused consumer-contract controls for the supervised boot validator.
--
-- Pure legs pin the strict UTF-8 decoder, the exact line gate, the
-- snapshot-path restoration, the both-stream completeness gate and the
-- launch preflight; IO legs round-trip one snapshot through a staging
-- directory (byte equality, symlink refusal, cleanup removal). No tool
-- is spawned and no fixture digest oracle is invented here. Fresh
-- execution shape/native/JAR is UNRUN.
--
-- Strict pinned GHC -Wall -Werror, base + directory + filepath + unix
-- (same consumer set as native-jar-check-build), with -i
-- boot-validator-cli and -i proc-adapter. This module is NOT in the
-- base-only validator-CLI contract check closure.
module Main (main) where

import BootValidatorCli (DocVerdict (..))
import BootValidatorLaunch (LaunchSpec (..), validateLaunchSpec)
import BootValidatorRun
  ( decodeUtf8
  , exactOutputLines
  , requireStream
  , restoreSnapshotPaths
  )
import BootValidatorSnapshot
  ( SnapshotRefusal (..)
  , cleanupSnapshots
  , snapshotDocuments
  )
import Capture (CaptureFailure (..), DrainOutcome (..))
import Control.Exception (catch)
import Data.Word (Word8)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (createSymbolicLink)

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

completeDrain :: [Word8] -> DrainOutcome
completeDrain kept = DrainOutcome
  { doKept = kept
  , doTotal = length kept
  , doCapped = False
  , doDrained = 0
  , doEOF = True
  , doHitDrainBound = False
  }

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let stage = tmp </> "boot-validator-run-check-stage"
  removeDirectoryRecursive stage `catchIO` return ()
  createDirectoryIfMissing True stage
  results <- sequence
    [ check "utf8 accepts pure ascii" $
        decodeUtf8 [0x48, 0x69] == Right "Hi"
    , check "utf8 accepts 2-byte sequence" $
        decodeUtf8 [0xC3, 0xA9] == Right "\233"
    , check "utf8 accepts 3-byte sequence" $
        decodeUtf8 [0xE2, 0x82, 0xAC] == Right "\8364"
    , check "utf8 accepts max codepoint" $
        decodeUtf8 [0xF4, 0x8F, 0xBF, 0xBF] == Right "\1114111"
    , check "utf8 refuses overlong C0" $
        decodeUtf8 [0xC0, 0xAF] /= Right "\47"
    , check "utf8 refuses surrogate ED" $
        decodeUtf8 [0xED, 0xA0, 0x80] /= Right "\55296"
    , check "utf8 refuses truncated tail" $
        decodeUtf8 [0xE2, 0x82] /= Right "\8364"
    , check "utf8 refuses past U+10FFFF" $
        decodeUtf8 [0xF4, 0x90, 0x80, 0x80] /= Right "\1114112"
    , check "lines accept normal trailing newline" $
        exactOutputLines "VALID\ta\n" == Right ["VALID\ta"]
    , check "lines refuse extra trailing blank" $
        exactOutputLines "VALID\ta\n\n" /= Right ["VALID\ta"]
    , check "lines refuse interior blank" $
        exactOutputLines "VALID\ta\n\nVALID\tb\n" /= Right ["VALID\ta", "VALID\tb"]
    , check "lines accept empty output" $
        exactOutputLines "" == Right []
    , check "restore maps snapshot to caller" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocValid "/stage/0-a.json"]
          == Right [DocValid "/caller/a.json"]
    , check "restore maps refusal row" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocRefused "/stage/0-a.json" "V1.1" "#" "depth"]
          == Right [DocRefused "/caller/a.json" "V1.1" "#" "depth"]
    , check "restore refuses unstaged path" $
        restoreSnapshotPaths [("/caller/a.json", "/stage/0-a.json", "e")]
          [DocValid "/elsewhere/b.json"]
          /= Right [DocValid "/elsewhere/b.json"]
    , check "stream accepts complete drain" $
        requireStream "stdout" (Right (completeDrain [65])) == Right [65]
    , check "stream refuses capture failure" $
        requireStream "stdout"
          (Left (CaptureFailure (completeDrain []) "boom"))
          /= Right []
    , check "stream refuses missing EOF" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doEOF = False }))
          /= Right [65]
    , check "stream refuses drain bound" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doHitDrainBound = True }))
          /= Right [65]
    , check "stream refuses lost tail" $
        requireStream "stdout"
          (Right ((completeDrain [65]) { doCapped = True, doDrained = 3, doTotal = 4 }))
          /= Right [65]
    , check "launch preflight gates empty java" $
        validateLaunchSpec (LaunchSpec "" "512m" ["/c.jar"]) /= Right ()
    , check "launch preflight gates empty heap" $
        validateLaunchSpec (LaunchSpec "java" "" ["/c.jar"]) /= Right ()
    , check "launch preflight gates empty classpath" $
        validateLaunchSpec (LaunchSpec "java" "512m" []) /= Right ()
    , check "launch preflight accepts bound entries" $
        validateLaunchSpec (LaunchSpec "java" "512m" ["/c.jar"]) == Right ()
    ]
  ioResults <- sequence
    [ checkSnapshotRoundTrip stage
    , checkSnapshotSymlink stage
    ]
  removeDirectoryRecursive stage `catchIO` return ()
  if and (results ++ ioResults) then return () else exitFailure

catchIO :: IO () -> IO () -> IO ()
catchIO action handler = action `catch` (\(_ :: IOError) -> handler)

checkSnapshotRoundTrip :: FilePath -> IO Bool
checkSnapshotRoundTrip stage = do
  let source = stage </> "source.json"
  writeFile source "{\"valid\":true}\n"
  staged <- snapshotDocuments stage [(source, "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")]
  case staged of
    Left (SnapshotRefusal reason) -> check ("snapshot roundtrip stages: " ++ reason) False
    Right [(caller, snap, _)] -> do
      content <- readFile snap
      expected <- readFile source
      -- Force both lazy reads BEFORE cleanup removes the files:
      -- 'if' on the Bool result evaluates the full comparison now.
      let same = caller == source && content == expected
      if same
        then do
          cleanupSnapshots [snap]
          gone <- not <$> doesFileExist snap
          check "snapshot roundtrip byte-equal, caller-kept, cleaned" gone
        else check "snapshot roundtrip byte-equal, caller-kept, cleaned" False
    Right _ -> check "snapshot roundtrip keeps order" False

checkSnapshotSymlink :: FilePath -> IO Bool
checkSnapshotSymlink stage = do
  let source = stage </> "link-target.json"
      link = stage </> "link.json"
  writeFile source "{}\n"
  removeFile link `catchIO` return ()
  createSymbolicLink source link
  staged <- snapshotDocuments stage [(link, "abcd")]
  case staged of
    Left (SnapshotRefusal _) -> check "snapshot refuses symlink" True
    Right _ -> check "snapshot refuses symlink" False
