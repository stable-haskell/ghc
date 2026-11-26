-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused real-file and cancellation checks; args OWNED_DIR ACTUAL_JSTG.
-- Pinned GHC 9.14 -Wall -Werror -threaded; base + unix + bytestring + text.
-- Run under the existing no-network/no-fork sandbox and resource controller.
-- Literal octets/code points below are independent expected fixtures, not a
-- second UTF-8 implementation. fixtures/check_vectors.py uses Python's strict
-- decoder independently against the same literal TSV corpus.
module Main (main) where

import BoundedInput
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, readMVar, threadDelay, threadWaitRead)
import Control.Exception (AsyncException (ThreadKilled), IOException, SomeException, bracket, bracket_, catch, fromException, try)
import Control.Monad (filterM, forM_, unless)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (createNamedPipe, removeLink)
import System.Posix.IO (FdOption (CloseOnExec), OpenMode (ReadWrite), closeFd, createPipe, defaultFileFlags, openFd, queryFdOption)
import System.Posix.Types (Fd)
import System.Timeout (timeout)

data Expected = Accept [Int] | TooLarge Int | BadUtf8
data Vector = Vector String Integer [Word8] Expected

-- Keep these explicit: no decoder under test manufactures expected text.
vectors :: [Vector]
vectors =
  [ Vector "empty-zero" 0 [] (Accept [])
  , Vector "empty-one" 1 [] (Accept [])
  , Vector "ascii-exact" 3 [97,98,99] (Accept [97,98,99])
  , Vector "ascii-overflow" 2 [97,98,99] (TooLarge 3)
  , Vector "zero-overflow" 0 [97] (TooLarge 1)
  , Vector "astral-exact" 4 [240,159,152,128] (Accept [128512])
  , Vector "astral-byte-bound" 3 [240,159,152,128] (TooLarge 4)
  , Vector "mixed space path" 13 [0,10,65,195,169,226,130,172,240,159,152,128,10] (Accept [0,10,65,233,8364,128512,10])
  , Vector "bom-preserved" 4 [239,187,191,10] (Accept [65279,10])
  , Vector "crlf-preserved" 4 [97,13,10,98] (Accept [97,13,10,98])
  , Vector "boundary-7f" 1 [127] (Accept [127])
  , Vector "boundary-80" 2 [194,128] (Accept [128])
  , Vector "boundary-7ff" 2 [223,191] (Accept [2047])
  , Vector "boundary-800" 3 [224,160,128] (Accept [2048])
  , Vector "boundary-d7ff" 3 [237,159,191] (Accept [55295])
  , Vector "boundary-e000" 3 [238,128,128] (Accept [57344])
  , Vector "boundary-ffff" 3 [239,191,191] (Accept [65535])
  , Vector "boundary-10000" 4 [240,144,128,128] (Accept [65536])
  , Vector "boundary-10ffff" 4 [244,143,191,191] (Accept [1114111])
  , Vector "lone-continuation-80" 1 [128] BadUtf8
  , Vector "lone-continuation-bf" 1 [191] BadUtf8
  , Vector "overlong-nul" 2 [192,128] BadUtf8
  , Vector "overlong-c1" 2 [193,191] BadUtf8
  , Vector "overlong-three" 3 [224,128,128] BadUtf8
  , Vector "overlong-four" 4 [240,128,128,128] BadUtf8
  , Vector "surrogate-first" 3 [237,160,128] BadUtf8
  , Vector "surrogate-last" 3 [237,191,191] BadUtf8
  , Vector "above-unicode" 4 [244,144,128,128] BadUtf8
  , Vector "leading-f5" 4 [245,128,128,128] BadUtf8
  , Vector "leading-fe" 1 [254] BadUtf8
  , Vector "leading-ff" 1 [255] BadUtf8
  , Vector "bad-continuation-two" 2 [194,65] BadUtf8
  , Vector "bad-continuation-three" 3 [226,40,161] BadUtf8
  , Vector "bad-continuation-four" 4 [240,40,140,188] BadUtf8
  , Vector "truncated-two" 1 [194] BadUtf8
  , Vector "truncated-three" 2 [226,130] BadUtf8
  , Vector "truncated-four" 3 [240,159,152] BadUtf8
  , Vector "invalid-after-nul" 2 [0,255] BadUtf8
  , Vector "truncated-after-ascii" 2 [65,195] BadUtf8
  , Vector "overflow-before-utf8" 0 [255] (TooLarge 1)
  ]

assert :: String -> Bool -> IO ()
assert name ok = unless ok (ioError (userError name))

bounded :: String -> IO a -> IO a
bounded name action = do
  result <- timeout 5000000 action
  case result of
    Just value -> return value
    Nothing -> ioError (userError (name ++ ": timed out"))

fds :: IO [Fd]
fds = filterM open [0..511]
  where
    open fd = catch (queryFdOption fd CloseOnExec >> return True) absent
    absent :: IOException -> IO Bool
    absent _ = return False

checkVector :: FilePath -> Vector -> IO ()
checkVector owned (Vector label cap bytes expected) = do
  let path = owned ++ "/" ++ label
  bracket_ (BS.writeFile path (BS.pack bytes)) (removeLink path) $ do
    result <- readBoundedInput cap path
    case (expected, result) of
      (Accept points, Right value) -> do
        assert (label ++ ": exact raw bytes") (rawBytes value == BS.pack bytes)
        assert (label ++ ": byte count") (byteCount value == length bytes)
        assert (label ++ ": exact decoded code points") (decodedText value == map chr points)
      (TooLarge observed, Left (InputTooLarge gotPath gotCap gotCount)) ->
        assert (label ++ ": exact overflow observation") (gotPath == path && gotCap == cap && gotCount == observed)
      (BadUtf8, Left (InputUtf8Failure gotPath _)) ->
        assert (label ++ ": typed UTF8 refusal path") (gotPath == path)
      _ -> ioError (userError (label ++ ": unexpected verdict " ++ show result))
    putStrLn ("PASS " ++ label)

cancelCheck :: FilePath -> IO ()
cancelCheck owned = do
  let path = owned ++ "/cancel.fifo"
  -- Holding one read/write end open makes the reader's open complete but
  -- leaves hGet blocked without any bytes or EOF. This is a test-only handle
  -- cancellation boundary; production callers supply owned regular files.
  bracket_ (createNamedPipe path 0o600) (removeLink path) $
    bracket (openFd path ReadWrite defaultFileFlags) closeFd $ \_writer -> do
      before <- fds
      done <- newEmptyMVar
      let start = forkIO $ do
            result <- try (readBoundedInput 1 path) :: IO (Either SomeException (Either InputFailure BoundedInput))
            putMVar done result
          stop worker = do
            bounded "cleanup cancelled worker" (killThread worker)
            _ <- bounded "cleanup worker completion" (readMVar done)
            return ()
      bracket start stop $ \worker -> do
        let opened = do
              now <- fds
              if length now > length before then return () else threadDelay 10000 >> opened
        bounded "wait for owned reader handle" opened
        bounded "deliver ThreadKilled" (killThread worker)
        result <- bounded "cancelled reader completion" (readMVar done)
        assert "AsyncException propagates instead of becoming InputFailure"
          (case result of Left err -> fromException err == Just ThreadKilled; Right _ -> False)
        after <- fds
        assert "async cleanup closes the owned reader handle" (before == after)
        putStrLn "PASS async propagation and owned handle cleanup"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [owned, actual] -> do
      createDirectory owned 0o700
      -- Initialize the RTS readiness manager before measuring owned-handle
      -- cleanup; its persistent event descriptors are runtime resources.
      bracket createPipe (\(reader, writer) -> closeFd reader >> closeFd writer) $ \(reader, _) -> do
        _ <- timeout 1000 (threadWaitRead reader)
        return ()
      before <- fds
      forM_ vectors (checkVector owned)
      forM_ [-1, toInteger (maxBound :: Int), 2^(200 :: Int)] $ \cap -> do
        result <- readBoundedInput cap (owned ++ "/missing-invalid-cap")
        assert "invalid cap refuses before attempting missing path"
          (case result of Left (InvalidCap got) -> got == cap; _ -> False)
      missing <- readBoundedInput 1 (owned ++ "/missing")
      assert "missing input is typed synchronous IOException"
        (case missing of Left (InputIOFailure path err) -> path == owned ++ "/missing" && isDoesNotExistError err; _ -> False)
      let largePath = owned ++ "/large"
      bracket_ (BS.writeFile largePath (BS.replicate 1048576 65)) (removeLink largePath) $ do
        result <- readBoundedInput 7 largePath
        assert "large file observes only cap+1 bytes, not stat size"
          (case result of Left (InputTooLarge path 7 8) -> path == largePath; _ -> False)
      -- This is the immutable, already-qualified ae554 production document.
      -- Its ASCII trait and direct independent bytes define expected text;
      -- this check neither produces nor semantically validates JSTG.
      expected <- BS.readFile actual
      assert "bound actual JSTG is ASCII and nonempty" (not (BS.null expected) && BS.all (<128) expected)
      result <- readBoundedInput (toInteger (BS.length expected)) actual
      case result of
        Left err -> ioError (userError (show err))
        Right value -> do
          assert "actual exact bytes/count/text" (rawBytes value == expected && byteCount value == BS.length expected && decodedText value == map (chr . fromIntegral) (BS.unpack expected))
          putStrLn ("PASS actual JSTG bytes=" ++ show (byteCount value))
      cancelCheck owned
      after <- fds
      assert "no descriptor leaks after all real-file refusals and cancellation" (before == after)
      putStrLn "PASS 47 bounded input checks; no file descriptor leak"
    _ -> ioError (userError "expected OWNED_DIR ACTUAL_JSTG")
