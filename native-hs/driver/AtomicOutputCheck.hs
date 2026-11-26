-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for 'AtomicOutput' (real I/O).
--
-- All fixtures live in an owned unique directory minted at check time
-- under the system temporary directory (base 'openTempFile' minting;
-- removed recursively at the end): no global filesystem writes and no
-- repository writes. Vectors cover success content exactness (plus
-- final-absent-during-callback visibility), callback-exception cleanup
-- (no final, no staging residue), failed-rebuild old-bytes-preserved
-- (with exception-propagation asserted), space-containing paths,
-- staging-next-to-output (staging directory equals final directory,
-- hence the same filesystem), rename failure via callback-removed
-- staging (old final byte-identical), rename failure via
-- final-is-owned-directory (directory plus sentinel preserved),
-- async-during-callback via an owned thread with bounded joins
-- (no final, no residue), and no-staging-residue on every leg.
-- Any failure exits non-zero.
--
-- Pinned toolchain: GHC 9.14 with provisioned boot packages
-- base-4.22.0.0 ('Control.Concurrent', 'Control.Exception',
-- 'System.IO', 'System.Timeout'), directory-1.3.10.0 and
-- filepath-1.5.4.0. No unix, no cabal, no extra packages, no
-- handwritten FFI.
--
-- The atomic rename is the commit point: legs below cover failures
-- strictly before publication (callback exception, rename failure,
-- async during the callback). No leg promises async post-publication
-- rollback: once the rename succeeds the new bytes stay.
module Main (main) where

import AtomicOutput (withAtomicOutput)
import Control.Concurrent
  ( forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , takeMVar
  , threadDelay
  )
import Control.Exception (SomeException, throwIO, try)
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

-- | Mint an owned unique fixture directory without unix/getpid:
-- 'openTempFile' already guarantees uniqueness.
mintFixtureDir :: IO FilePath
mintFixtureDir = do
  tmp <- getTemporaryDirectory
  (path, h) <- openTempFile tmp "atomic-output-check"
  hClose h
  removeFile path
  createDirectory path
  pure path

expectOnly :: String -> FilePath -> [FilePath] -> IO ()
expectOnly leg dir wanted = do
  got <- listDirectory dir
  check (leg ++ ": no-staging-residue") (null [f | f <- got, f `notElem` wanted])

main :: IO ()
main = do
  root <- mintFixtureDir

  -- Leg 1: success content exactness + visibility (final absent
  -- while the callback is still writing).
  let dir1 = root </> "leg1"
  createDirectory dir1
  let final1 = dir1 </> "out.jar"
  seenDuring1 <- withAtomicOutput final1 $ \staging -> do
    writeFile staging "hello-atomic-bytes"
    absent <- fmap not (doesFileExist final1)
    check "success: final-absent-during-callback" absent
    pure staging
  check "success: staging-next-to-output" (takeDirectory seenDuring1 == takeDirectory final1)
  check "success: staging-differs-from-final" (seenDuring1 /= final1)
  content1 <- readFile final1
  check "success: content-exact" (content1 == "hello-atomic-bytes")
  expectOnly "success" dir1 ["out.jar"]

  -- Leg 2: callback exception on fresh publish: no final, no residue.
  let dir2 = root </> "leg2"
  createDirectory dir2
  let final2 = dir2 </> "fresh.jar"
  seenDuring2 <- try (withAtomicOutput final2 $ \staging -> do
    writeFile staging "partial-bytes"
    throwIO (userError "boom")) :: IO (Either SomeException String)
  check "failure: exception-propagates" (either (const True) (const False) seenDuring2)
  check "failure: no-final-left" =<< fmap not (doesFileExist final2)
  expectOnly "failure" dir2 []

  -- Leg 3: failed rebuild preserves old bytes exactly.
  let dir3 = root </> "leg3"
  createDirectory dir3
  let final3 = dir3 </> "rebuild.jar"
  writeFile final3 "OLD-BYTES-KEPT"
  r3 <- try (withAtomicOutput final3 $ \staging -> do
    writeFile staging "new-bytes-that-must-vanish"
    throwIO (userError "rebuild-boom")) :: IO (Either SomeException ())
  check "rebuild: exception-propagates" (either (const True) (const False) r3)
  content3 <- readFile final3
  check "rebuild: old-bytes-preserved" (content3 == "OLD-BYTES-KEPT")
  expectOnly "rebuild" dir3 ["rebuild.jar"]

  -- Leg 4: space-containing directory and file names work.
  let dir4 = root </> "leg with spaces"
  createDirectory dir4
  let final4 = dir4 </> "my artifact out.jar"
  seenDuring4 <- withAtomicOutput final4 $ \staging -> do
    writeFile staging "spaced-bytes"
    pure staging
  check "spaces: staging-next-to-output" (takeDirectory seenDuring4 == takeDirectory final4)
  content4 <- readFile final4
  check "spaces: content-exact" (content4 == "spaced-bytes")
  expectOnly "spaces" dir4 ["my artifact out.jar"]

  -- Leg 5: failed publish under space paths leaves no residue either.
  let dir5 = root </> "leg fail spaces"
  createDirectory dir5
  let final5 = dir5 </> "doomed artifact.jar"
  _ <- try (withAtomicOutput final5 $ \_staging ->
    throwIO (userError "space-boom")) :: IO (Either SomeException ())
  check "spaces-failure: no-final-left" =<< fmap not (doesFileExist final5)
  expectOnly "spaces-failure" dir5 []

  -- Leg 6: rename failure because the callback removed the staging
  -- file itself: the exception propagates and the old final stays
  -- byte-identical with no residue.
  let dir6 = root </> "leg6-rename-missing"
  createDirectory dir6
  let final6 = dir6 </> "kept.jar"
  writeFile final6 "OLD-KEPT-BYTES"
  r6 <- try (withAtomicOutput final6 $ \staging -> do
    writeFile staging "doomed-new-bytes"
    removeFile staging) :: IO (Either SomeException ())
  check "rename-missing: exception-propagates" (either (const True) (const False) r6)
  content6 <- readFile final6
  check "rename-missing: old-bytes-preserved" (content6 == "OLD-KEPT-BYTES")
  expectOnly "rename-missing" dir6 ["kept.jar"]

  -- Leg 7: rename failure because the final path is an owned
  -- directory: the exception propagates, the directory (and its
  -- sentinel) is preserved, and no staging residue remains.
  let dir7 = root </> "leg7-final-is-dir"
  createDirectory dir7
  let final7 = dir7 </> "finaldir"
  createDirectory final7
  writeFile (final7 </> "sentinel.txt") "SENTINEL"
  r7 <- try (withAtomicOutput final7 $ \staging ->
    writeFile staging "new-bytes-for-dir") :: IO (Either SomeException ())
  check "final-is-dir: exception-propagates" (either (const True) (const False) r7)
  check "final-is-dir: directory-preserved" =<< doesDirectoryExist final7
  sentinel7 <- readFile (final7 </> "sentinel.txt")
  check "final-is-dir: sentinel-preserved" (sentinel7 == "SENTINEL")
  expectOnly "final-is-dir" dir7 ["finaldir"]
  expectOnly "final-is-dir-inner" final7 ["sentinel.txt"]

  -- Leg 8: async exception during the callback (owned worker thread,
  -- bounded joins): cleanup leaves no final and no residue.
  let dir8 = root </> "leg8-async"
  createDirectory dir8
  let final8 = dir8 </> "async.jar"
  started8 <- newEmptyMVar
  result8 <- newEmptyMVar
  tid8 <- forkIO $ do
    r <- try (withAtomicOutput final8 $ \staging -> do
      putMVar started8 ()
      writeFile staging "async-partial-bytes"
      threadDelay 30000000) :: IO (Either SomeException ())
    putMVar result8 r
  entered8 <- timeout 5000000 (takeMVar started8)
  check "async: callback-entered" (entered8 == Just ())
  killThread tid8
  joined8 <- timeout 5000000 (takeMVar result8)
  case joined8 of
    Nothing -> check "async: bounded-join" False
    Just r -> do
      check "async: bounded-join" True
      check "async: exception-delivered" (either (const True) (const False) r)
  check "async: no-final-left" =<< fmap not (doesFileExist final8)
  expectOnly "async" dir8 []

  removeDirectoryRecursive root
  putStrLn "ALL ATOMIC-OUTPUT CHECKS PASSED"
