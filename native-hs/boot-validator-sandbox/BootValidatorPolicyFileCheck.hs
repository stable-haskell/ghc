-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded ownership, creation, verification and cleanup checks for the
-- temporary validator policy file. No child process is started here.
module Main (main) where

import BootValidatorPolicyFile (withValidatorPolicyFile)
import BootValidatorSandbox (validatorReadOnlyPolicy)
import Control.Exception (IOException, bracket, evaluate, onException, try)
import Control.Monad (unless)
import Data.Bits ((.&.))
import System.Directory
  ( canonicalizePath
  , createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode), hClose, hGetChar, hIsEOF, hPutStrLn,
                  openTempFile, stderr, withFile)
import System.Posix.Files
  ( createSymbolicLink
  , fileMode
  , getSymbolicLinkStatus
  , setFileMode
  )

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

withOwnedScratch :: (FilePath -> IO a) -> IO a
withOwnedScratch = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      tmp <- getTemporaryDirectory
      (marker, handle) <- openTempFile tmp "validator-policy-check-"
      hClose handle `onException` removeFile marker
      let scratch = marker ++ ".dir"
      createDirectory scratch `onException` removeFile marker
      removeFile marker `onException` removeDirectoryRecursive scratch
      setFileMode scratch 0o700 `onException` removeDirectoryRecursive scratch
      canonicalizePath scratch

withPrivateDirectory :: FilePath -> String -> (FilePath -> IO a) -> IO a
withPrivateDirectory root name use = do
  let path = root </> name
  createDirectory path
  setFileMode path 0o700
  canonical <- canonicalizePath path
  use canonical

directoryEmpty :: FilePath -> IO Bool
directoryEmpty path = null <$> listDirectory path

readBoundedText :: FilePath -> Int -> IO (Either String String)
readBoundedText path cap = withFile path ReadMode (readAtMost cap)
  where
    readAtMost limit handle = go limit []
      where
        go remaining chars = do
          eof <- hIsEOF handle
          if eof
            then pure (Right (reverse chars))
            else if remaining == 0
              then pure (Left "file exceeds bounded check input")
              else do
                char <- hGetChar handle
                go (remaining - 1) (char : chars)

main :: IO ()
main = withOwnedScratch $ \root -> do
  normal <- withPrivateDirectory root "normal" $ \directory -> do
    result <- withValidatorPolicyFile directory $ \path -> do
      bytes <- readBoundedText path (length validatorReadOnlyPolicy + 1)
      names <- listDirectory directory
      status <- getSymbolicLinkStatus path
      verified <- evaluate (bytes == Right validatorReadOnlyPolicy
        && names == ["validator-read-only.sb"]
        && fileMode status .&. 0o7777 == 0o400)
      pure verified
    empty <- directoryEmpty directory
    pure (result == Right True && empty)

  malformed <- withPrivateDirectory root "malformed" $ \directory -> do
    emptyPath <- withValidatorPolicyFile "" (\_ -> pure ())
    relative <- withValidatorPolicyFile "relative/policy-dir" (\_ -> pure ())
    noncanonical <- withValidatorPolicyFile (directory </> ".") (\_ -> pure ())
    nul <- withValidatorPolicyFile (directory ++ "\0bad") (\_ -> pure ())
    empty <- directoryEmpty directory
    pure (isLeft emptyPath && isLeft relative && isLeft noncanonical && isLeft nul && empty)

  modeRefusal <- withPrivateDirectory root "mode-refusal" $ \directory -> do
    setFileMode directory 0o750
    result <- withValidatorPolicyFile directory (\_ -> pure ())
    setFileMode directory 0o700
    empty <- directoryEmpty directory
    pure (isLeft result && empty)

  linkRefusal <- withOwnedScratch $ \linkRoot -> do
    target <- withPrivateDirectory linkRoot "target" pure
    let link = linkRoot </> "private-link"
    createSymbolicLink target link
    result <- withValidatorPolicyFile link (\_ -> pure ())
    names <- listDirectory target
    pure (isLeft result && null names)

  collision <- withPrivateDirectory root "collision" $ \directory -> do
    let path = directory </> "validator-read-only.sb"
        sentinel = "caller-owned sentinel\n"
    writeFile path sentinel
    result <- withValidatorPolicyFile directory (\_ -> pure ())
    contents <- readBoundedText path (length sentinel + 1)
    names <- listDirectory directory
    verified <- evaluate (isLeft result && contents == Right sentinel
      && names == ["validator-read-only.sb"])
    pure verified

  callbackException <- withPrivateDirectory root "callback-exception" $ \directory -> do
    result <- try (withValidatorPolicyFile directory
      (\_ -> ioError (userError "test callback exception")))
      :: IO (Either IOException (Either String ()))
    empty <- directoryEmpty directory
    pure (case result of Left _ -> empty; Right _ -> False)

  results <- sequence
    [ check "normal callback sees verified 0400 fixed policy; owned file is removed" normal
    , check "relative, noncanonical and NUL directory paths refuse without writes" malformed
    , check "non-private directory mode refuses without writes" modeRefusal
    , check "symlink directory refuses without following or writing" linkRefusal
    , check "pre-existing policy collision is preserved" collision
    , check "callback exception propagates after owned policy cleanup" callbackException
    ]
  unless (and results) exitFailure
  hPutStrLn stderr ("BootValidatorPolicyFileCheck: " ++ show (length results) ++ " checks passed")
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
