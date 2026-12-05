-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Create the validator's fixed policy in a caller-owned private directory
-- for one callback, then remove only the regular file this call created.
--
-- The caller must provide a canonical, empty, owned mode-0700 directory
-- outside any snapshot stage. The callback must keep its child processes
-- supervised and reaped before returning, and must not move or replace the
-- supplied policy path or its parent directory. This helper does not use
-- file permissions as child-write protection; the sandbox policy enforces
-- that boundary.
module BootValidatorPolicyFile
  ( withValidatorPolicyFile
  ) where

import BootValidatorSandbox (validatorReadOnlyPolicy)
import Control.Exception (IOException, finally, mask, onException, throwIO, try)
import Data.Bits ((.&.))
import System.Directory (canonicalizePath, listDirectory, removeFile)
import System.FilePath (isAbsolute, normalise, takeFileName, (</>))
import System.IO
  ( Handle
  , SeekMode (AbsoluteSeek)
  , hClose
  , hFlush
  , hGetChar
  , hIsEOF
  , hPutStr
  , hSeek
  , hSetBinaryMode
  )
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.Posix.Files
  ( FileStatus
  , deviceID
  , fileID
  , fileMode
  , fileOwner
  , getFdStatus
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , setFileMode
  )
import System.Posix.IO
  ( OpenMode (ReadWrite)
  , closeFd
  , creat
  , defaultFileFlags
  , exclusive
  , fdToHandle
  , openFd
  )
import System.Posix.Types (DeviceID, FileID, FileMode, UserID)
import System.Posix.User (getEffectiveUserID)

data OwnedPolicy = OwnedPolicy
  { ownedPath :: !FilePath
  , ownedDevice :: !DeviceID
  , ownedFile :: !FileID
  }

policyName :: FilePath
policyName = "validator-read-only.sb"

policyMode :: FileMode
policyMode = 0o400

directoryMode :: FileMode
directoryMode = 0o700

-- B3: fused bound/NUL scan for the directory path. The old shape
-- traversed the path twice ('containsNul' then 'length'); this walk
-- rejects NUL in one left-to-right pass and the overlong tail in the
-- same walk, keeping the original refusal precedence (NUL first,
-- then length, then canonicity).
checkPolicyPath :: FilePath -> Either String ()
checkPolicyPath path = go (0 :: Int) path
  where
    go _ ('\0' : _) = Left "policy directory path is empty or contains NUL"
    go n _
      | n > 4096 = Left "policy directory path exceeds 4096 characters"
    go _ [] = if null path
      then Left "policy directory path is empty or contains NUL"
      else Right ()
    go n (_ : rest) = go (n + 1) rest

validateDirectory :: FilePath -> IO (Either String ())
validateDirectory path = case checkPolicyPath path of
  Left why -> pure (Left why)
  Right () -> validateDirectoryParts path

validateDirectoryParts :: FilePath -> IO (Either String ())
validateDirectoryParts path
  | not (isAbsolute path) || normalise path /= path || takeFileName path == "" =
      pure (Left "policy directory path must be canonical and absolute")
  | otherwise = do
      inspected <- try inspect :: IO (Either IOException (FileStatus, [FilePath], UserID, FilePath))
      pure $ case inspected of
        Left err -> Left ("cannot inspect policy directory: " ++ show err)
        Right (status, entries, owner, resolved)
          | isSymbolicLink status || not (isDirectory status) -> Left "policy path is not a real directory"
          | fileOwner status /= owner -> Left "policy directory is not owned by the current user"
          | fileMode status .&. 0o7777 /= directoryMode -> Left "policy directory mode must be exactly 0700"
          | not (null entries) -> Left "policy directory must be empty"
          | resolved /= path -> Left "policy directory path resolves through a noncanonical alias"
          | otherwise -> Right ()
  where
    inspect = do
      status <- getSymbolicLinkStatus path
      entries <- listDirectory path
      owner <- getEffectiveUserID
      resolved <- canonicalizePath path
      pure (status, entries, owner, resolved)

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = removeFile path `catchIOError` \err ->
  if isDoesNotExistError err then pure () else throwIO err

removeOwnedPolicy :: OwnedPolicy -> IO ()
removeOwnedPolicy owned = do
  current <- try (getSymbolicLinkStatus (ownedPath owned))
    :: IO (Either IOException FileStatus)
  case current of
    Left err
      | isDoesNotExistError err -> pure ()
      | otherwise -> throwIO err
    Right status
      | isRegularFile status
          && deviceID status == ownedDevice owned
          && fileID status == ownedFile owned -> removeIfPresent (ownedPath owned)
      | otherwise -> pure ()

readAtMost :: Int -> Handle -> IO (Either String String)
readAtMost limit handle = go limit []
  where
    go remaining chars = do
      eof <- hIsEOF handle
      if eof
        then pure (Right (reverse chars))
        else if remaining == 0
          then pure (Left "policy file exceeds the fixed policy size")
          else do
            char <- hGetChar handle
            go (remaining - 1) (char : chars)

createPolicy :: FilePath -> IO OwnedPolicy
createPolicy path = mask $ \_ -> do
  fd <- openFd path ReadWrite
    (defaultFileFlags { creat = Just policyMode, exclusive = True })
  let removePath = removeIfPresent path
  status <- getFdStatus fd `onException` (closeFd fd `finally` removePath)
  owner <- getEffectiveUserID `onException` (closeFd fd `finally` removePath)
  let owned = OwnedPolicy path (deviceID status) (fileID status)
      closeAndRemove = closeFd fd `finally` removeOwnedPolicy owned
  if not (isRegularFile status) || fileOwner status /= owner
    then do
      closeAndRemove
      ioError (userError "exclusive policy creation did not produce a regular file")
    else do
      handle <- fdToHandle fd `onException` (closeFd fd `finally` removeOwnedPolicy owned)
      let setup = writeAndVerify handle owned
      setup `onException` (closeQuietly handle `finally` removeOwnedPolicy owned)
      pure owned
  where
    closeQuietly handle = hClose handle `catchIOError` \_ -> pure ()

writeAndVerify :: Handle -> OwnedPolicy -> IO ()
writeAndVerify handle owned = do
  hSetBinaryMode handle True
  hPutStr handle validatorReadOnlyPolicy
  hFlush handle
  setFileMode (ownedPath owned) policyMode
  hSeek handle AbsoluteSeek 0
  actual <- readAtMost (length validatorReadOnlyPolicy + 1) handle
  case actual of
    Right bytes | bytes == validatorReadOnlyPolicy -> do
      status <- getSymbolicLinkStatus (ownedPath owned)
      if isRegularFile status
          && fileMode status .&. 0o7777 == policyMode
          && deviceID status == ownedDevice owned
          && fileID status == ownedFile owned
        then hClose handle
        else ioError (userError "created policy file failed identity or mode verification")
    _ -> ioError (userError "created policy file does not match the fixed policy bytes")

-- | Materialize and verify the fixed policy in the supplied private empty
-- directory for the dynamic extent of the callback. Existing files are never
-- overwritten, and cleanup compares the created inode before unlinking.
withValidatorPolicyFile :: FilePath -> (FilePath -> IO a) -> IO (Either String a)
withValidatorPolicyFile directory callback = do
  valid <- validateDirectory directory
  case valid of
    Left why -> pure (Left why)
    Right () -> mask $ \restore -> do
      let path = directory </> policyName
      created <- try (restore (createPolicy path)) :: IO (Either IOException OwnedPolicy)
      case created of
        Left err -> pure (Left ("cannot create verified validator policy: " ++ show err))
        Right owned -> do
          value <- restore (callback path) `finally` removeOwnedPolicy owned
          pure (Right value)
