-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for 'AtomicOutput' (real I/O).
--
-- All fixtures live in an owned unique directory minted at check time
-- under the system temporary directory (base 'openTempFile' minting;
-- removed recursively at the end): no global filesystem writes and no
-- repository writes. Vectors cover success content exactness (plus
-- final-absent-during-callback visibility), callback-exception cleanup
-- (no final, no staging residue), failed-rebuild old-bytes-preserved,
-- space-containing paths, staging-next-to-output (staging directory
-- equals final directory, hence the same filesystem), and
-- no-staging-residue on every leg. Any failure exits non-zero.
--
-- Pinned toolchain: GHC 9.14 with provisioned boot packages
-- base-4.22.0.0, directory-1.3.10.0 and filepath-1.5.4.0. No unix,
-- no cabal, no extra packages, no handwritten FFI.
module Main (main) where

import AtomicOutput (withAtomicOutput)
import Control.Exception (SomeException, throwIO, try)
import System.Directory
  ( createDirectory
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)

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
  _ <- try (withAtomicOutput final3 $ \staging -> do
    writeFile staging "new-bytes-that-must-vanish"
    throwIO (userError "rebuild-boom")) :: IO (Either SomeException ())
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

  removeDirectoryRecursive root
  putStrLn "ALL ATOMIC-OUTPUT CHECKS PASSED"
