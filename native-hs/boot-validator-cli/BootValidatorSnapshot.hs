-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Private bounded immutable snapshots for validator documents.
--
-- A caller path is never handed to the tool: each document is verified
-- (regular file, never a symlink, at most 'maxSnapshotBytes') and its
-- exact bytes are copied into one caller-owned staging file that the
-- tool reads instead. The copy is re-read and byte-compared before it
-- is trusted, so stale staging content can never pass. The digest
-- provider then identifies the snapshot bytes (not the caller path),
-- which closes transient mutate-and-restore and symlink retargeting
-- between the pre-check and the tool run: whatever the tool read is
-- exactly what was digested, and the post-run digest re-verifies it.
--
-- Honest limits: the lstat-then-open sequence is not atomic, so a
-- racing filesystem writer could swap bytes between the type check
-- and the read; the byte-equality re-read plus the digest pin bound
-- that window to denial (a swap fails the pin) rather than to a
-- silent wrong read. This is test-harness robustness, not a
-- security boundary. Permissions are whatever the caller staging
-- directory already enforces; nothing is chmodded here.
--
-- Closure needs base + directory + filepath + unix (same consumer set
-- as native-jar-check-build); this module is NOT in the base-only
-- validator-CLI contract check closure.
module BootValidatorSnapshot
  ( maxSnapshotBytes
  , SnapshotRefusal (..)
  , snapshotDocuments
  , cleanupSnapshots
  ) where

import Control.Exception (IOException, catch)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import System.Directory (removeFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hGetBuf, hPutBuf, withBinaryFile)
import System.Posix.Files
  ( fileSize
  , getSymbolicLinkStatus
  , isRegularFile
  , isSymbolicLink
  )

-- | Snapshot byte cap (64 MiB per document). This bounds the staging
-- copy only; it is not a claim about Java heap fit.
maxSnapshotBytes :: Int
maxSnapshotBytes = 64 * 1024 * 1024

-- | Snapshot refusal carries no verdict: nothing was executed.
newtype SnapshotRefusal = SnapshotRefusal String
  deriving (Eq, Show)

-- | Stage every document and return @(callerPath, snapshotPath,
-- expectedSha)@ triples in request order. Snapshot files are named
-- by position and pinned digest so two runs can never share one.
snapshotDocuments
  :: FilePath -> [(FilePath, String)] -> IO (Either SnapshotRefusal [(FilePath, FilePath, String)])
snapshotDocuments stageDir docs = catchBody (go 0 docs)
  where
    catchBody action = action `catch` ioRefusal
    ioRefusal :: IOException -> IO (Either SnapshotRefusal [(FilePath, FilePath, String)])
    ioRefusal err = return (Left (SnapshotRefusal ("snapshot IO failed: " ++ take 256 (show err))))
    go :: Int -> [(FilePath, String)] -> IO (Either SnapshotRefusal [(FilePath, FilePath, String)])
    go _ [] = return (Right [])
    go index ((caller, expected) : rest) = do
      staged <- stageOne stageDir index caller expected
      case staged of
        Left refusal -> return (Left refusal)
        Right triple -> do
          tailResult <- go (index + 1) rest
          return ((triple :) <$> tailResult)

-- | Best-effort removal of staging files. Failures are swallowed: a
-- leftover staging file is untracked clutter, never a verdict.
cleanupSnapshots :: [FilePath] -> IO ()
cleanupSnapshots paths = mapM_ remove paths
  where
    remove path = removeFile path `catch` ignore
    ignore :: IOException -> IO ()
    ignore _ = return ()

stageOne :: FilePath -> Int -> FilePath -> String -> IO (Either SnapshotRefusal (FilePath, FilePath, String))
stageOne stageDir index caller expected = do
  st <- getSymbolicLinkStatus caller
  if isSymbolicLink st
    then return (Left (SnapshotRefusal ("document is a symlink, refused: " ++ caller)))
    else if not (isRegularFile st)
      then return (Left (SnapshotRefusal ("document is not a regular file: " ++ caller)))
      else if fileSize st > fromIntegral maxSnapshotBytes
        then return (Left (SnapshotRefusal ("document exceeds snapshot cap: " ++ caller)))
        else case snapName index expected of
          Left reason -> return (Left (SnapshotRefusal reason))
          Right name -> do
            bytes <- readBounded caller
            case bytes of
              Left reason -> return (Left (SnapshotRefusal (reason ++ ": " ++ caller)))
              Right content -> do
                let snap = stageDir </> name
                writeBytesStrict snap content
                reread <- readBounded snap
                case reread of
                  Right again | again == content -> return (Right (caller, snap, expected))
                  _ -> return (Left (SnapshotRefusal ("staging copy failed verification: " ++ caller)))

-- | Snapshot file name carries the position and the pinned digest so
-- a stale file from an earlier run can never be mistaken for this
-- one's (the byte-equality re-read is the actual guard; the name
-- only keeps concurrent runs disjoint).
snapName :: Int -> String -> Either String FilePath
snapName index expected
  | null digestPart = Left "document digest expectation is empty"
  | otherwise = Right ("doc-" ++ show index ++ "-" ++ digestPart ++ ".jstg")
  where
    digestPart = take 16 (filter isHex expected)
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- | Strict exact-byte read refusing content past the snapshot cap
-- (the file may grow between the lstat size check and the read).
readBounded :: FilePath -> IO (Either String [Word8])
readBounded path =
  (withBinaryFile path ReadMode (\h -> go h 0 [])) `catch` ioLeft
  where
    ioLeft :: IOException -> IO (Either String [Word8])
    ioLeft err = return (Left ("byte read failed: " ++ take 256 (show err)))
    chunkBytes = 4096
    go h total acc = allocaBytes chunkBytes $ \buf -> do
      n <- hGetBuf h buf chunkBytes
      if n <= 0
        then do
          let out = concat (reverse acc)
              !forced = length out
          forced `seq` return (Right out)
        else do
          bytes <- peekArray n buf
          let !total' = total + n
          if total' > maxSnapshotBytes
            then return (Left "content exceeds snapshot cap during read")
            else do
              let !forced = length bytes
              forced `seq` go h total' (bytes : acc)

-- | Exact-byte write through raw buffers (no locale decoding on
-- either side, so the staging copy is byte-identical by construction;
-- the re-read in 'stageOne' still verifies it).
writeBytesStrict :: FilePath -> [Word8] -> IO ()
writeBytesStrict path bytes =
  withBinaryFile path WriteMode (\h -> mapM_ (putChunk h) (split 4096 bytes))
  where
    split _ [] = []
    split n xs = let (front, back) = splitAt n xs in front : split n back
    putChunk :: Handle -> [Word8] -> IO ()
    putChunk _ [] = return ()
    putChunk h chunk = withArrayLen chunk (\n buf -> hPutBuf h buf n)
