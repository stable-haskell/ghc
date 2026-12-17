-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Private bounded snapshots for validator documents.
--
-- A caller path is never handed to the tool: each document is verified
-- (regular file, never a symlink, at most 'maxSnapshotBytes') and its
-- exact bytes are copied into one caller-owned staging file that the
-- tool reads instead. The copy is re-read and byte-compared before it
-- is trusted, so stale staging content can never pass. The digest
-- provider then identifies the snapshot bytes (not the caller path),
-- which gives tamper-EVIDENCE between the pre-check and the tool run:
-- whatever the tool read is exactly what was digested, and the
-- post-run digest re-verifies it.
--
-- What this module does NOT claim: hashes alone are not immutability,
-- and modes alone are not enforcement. A racing writer with
-- staging-directory access could swap bytes between the lstat and the
-- read; that window ends in denial (the byte-equality re-read and the
-- digest pin fail), never in a silent wrong read. The 0400 snapshot
-- mode and the 0500 stage lock are tripwires, not a sandbox: a
-- same-uid child can chmod either back as owner, so modes never prove
-- a child could not write. Actual DENYWRITE enforcement belongs to
-- the caller sandbox/profile (owed, unwired); until it exists, the
-- post-run digests are tamper-evidence over a cooperative tool, and
-- no read-only-child claim is made. Running the consumer as root
-- voids even the tripwire; that configuration is refused nowhere here
-- and must not be used.
--
-- Staging preconditions (all enforced, all fail-closed): the stage
-- path itself is not a symlink, is a directory owned by the effective
-- uid, grants nothing to group/other, and is empty. Snapshot
-- destinations are created with O_CREAT|O_EXCL, so a pre-existing
-- file -- or a pre-existing symlink -- at the destination refuses
-- instead of being followed or truncated. Partial staging (a later
-- document fails after earlier ones were written) removes the earlier
-- copies on every failure and exception path.
--
-- Closure needs base + directory + filepath + unix (same consumer set
-- as native-jar-check-build); this module is NOT in the base-only
-- validator-CLI contract check closure.
module BootValidatorSnapshot
  ( maxSnapshotBytes
  , SnapshotRefusal (..)
  , snapshotDocuments
  , snapshotDocumentsTimed
  , cleanupSnapshots
  , exclusiveWriteBytes
  , lockStageForChild
  , readBounded
  , restoreStageWritable
  ) where

import Control.Exception (IOException, catch, evaluate, mask, onException)
import Data.Bits ((.&.))
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import System.Directory (canonicalizePath, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, hGetBuf, hPutBuf, withBinaryFile)
import System.Posix.Files
  ( fileMode
  , fileOwner
  , fileSize
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , setFileMode
  )
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (..)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
import System.Posix.User (getEffectiveUserID)
import PipelineTiming (Phase (BootSnapshotCompare, BootSnapshotRead, BootSnapshotReread, BootSnapshotWrite), Timing, noTiming, withPhase)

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
-- Any failure -- including an exception -- removes the copies
-- already written, so a failed staging never leaves partial state.
snapshotDocuments
  :: FilePath -> [(FilePath, String)] -> IO (Either SnapshotRefusal [(FilePath, FilePath, String)])
snapshotDocuments = snapshotDocumentsTimed noTiming

-- | Additive timing entry for the original snapshot algorithm. Timing is
-- observation only: the default entry above remains the exact noTiming
-- wrapper, and each phase includes the same read/write/reread/forced-compare
-- operation used by the original path.
snapshotDocumentsTimed
  :: Timing -> FilePath -> [(FilePath, String)]
  -> IO (Either SnapshotRefusal [(FilePath, FilePath, String)])
snapshotDocumentsTimed timing stageDir docs = do
  stagedRef <- newIORef []
  let note snap = modifyIORef' stagedRef (snap :)
      discard = readIORef stagedRef >>= cleanupSnapshots
  outcome <- ((verifyStage stageDir >>= stageAll timing note) `catch` ioRefusal) `onException` discard
  case outcome of
    Left refusal -> discard >> return (Left refusal)
    Right triples -> return (Right triples)
  where
    ioRefusal err = return (Left (SnapshotRefusal ("snapshot IO failed: " ++ take 256 (show (err :: IOException)))))
    stageAll _ _ (Left refusal) = return (Left refusal)
    stageAll phaseTiming track (Right cstage) = go phaseTiming track cstage 0 docs
    go _ _ _ _ [] = return (Right [])
    go phaseTiming note cstage index ((caller, expected) : rest) = do
      staged <- stageOne phaseTiming note cstage index caller expected
      case staged of
        Left refusal -> return (Left refusal)
        Right triple -> do
          tailResult <- go phaseTiming note cstage (index + 1) rest
          return ((triple :) <$> tailResult)

-- | Best-effort removal of staging files. Failures are swallowed: a
-- leftover staging file is untracked clutter, never a verdict.
cleanupSnapshots :: [FilePath] -> IO ()
cleanupSnapshots paths = mapM_ remove paths
  where
    remove path = removeFile path `catch` ignore
    ignore :: IOException -> IO ()
    ignore _ = return ()

-- | Enforce the staging preconditions and return the canonical stage
-- path, which is what all snapshot paths are built under (no symlink
-- component survives into what the tool receives).
verifyStage :: FilePath -> IO (Either SnapshotRefusal FilePath)
verifyStage stageDir = (do
  supplied <- getSymbolicLinkStatus stageDir
  if isSymbolicLink supplied
    then return (Left (SnapshotRefusal ("staging path is a symlink, refused: " ++ stageDir)))
    else do
      cstage <- canonicalizePath stageDir
      st <- getSymbolicLinkStatus cstage
      owner <- getEffectiveUserID
      entries <- listDirectory cstage
      let modeBits = fromIntegral (fileMode st) :: Int
      checkRest cstage st owner entries modeBits) `catch` ioRefusal
  where
    ioRefusal err = return (Left (SnapshotRefusal ("staging verification IO failed: " ++ take 256 (show (err :: IOException)))))
    checkRest cstage st owner entries modeBits =
      return (if isSymbolicLink st
        then Left (SnapshotRefusal ("staging path resolved to a symlink, refused: " ++ stageDir))
        else if not (isDirectory st)
      then Left (SnapshotRefusal ("staging path is not a directory: " ++ stageDir))
      else if fileOwner st /= owner
        then Left (SnapshotRefusal ("staging directory is not owned by the effective uid: " ++ stageDir))
        else if modeBits .&. 0o077 /= 0
          then Left (SnapshotRefusal ("staging directory grants group/other access, refused: " ++ stageDir))
          else if not (null entries)
            then Left (SnapshotRefusal ("staging directory is not empty, refused: " ++ stageDir))
            else Right cstage)

stageOne :: Timing -> (FilePath -> IO ()) -> FilePath -> Int -> FilePath -> String -> IO (Either SnapshotRefusal (FilePath, FilePath, String))
stageOne timing note cstage index caller expected = do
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
            bytes <- withPhase timing BootSnapshotRead (readBounded caller)
            case bytes of
              Left reason -> return (Left (SnapshotRefusal (reason ++ ": " ++ caller)))
              Right content -> do
                let snap = cstage </> name
                written <- withPhase timing BootSnapshotWrite
                  (exclusiveWriteBytes snap content (note snap))
                case written of
                  Left reason -> return (Left (SnapshotRefusal (reason ++ ": " ++ caller)))
                  Right () -> do
                    reread <- withPhase timing BootSnapshotReread (readBounded snap)
                    case reread of
                      Right again -> do
                        same <- withPhase timing BootSnapshotCompare
                          (evaluate (again == content))
                        if same
                          then return (Right (caller, snap, expected))
                          else return (Left (SnapshotRefusal ("staging copy failed verification: " ++ caller)))
                      Left _ -> return (Left (SnapshotRefusal ("staging copy failed verification: " ++ caller)))

-- | Snapshot file name carries the position and the pinned digest so
-- a stale file from an earlier run can never be mistaken for this
-- one's (exclusive creation plus the byte-equality re-read are the
-- actual guards; the name only keeps concurrent runs disjoint).
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The digest fragment is collected in one fused strict pass
-- ('takeHex16'): the old @take 16 (filter isHex expected)@ spelling
-- built the whole filtered digest before truncating. Names are
-- identical.
snapName :: Int -> String -> Either String FilePath
snapName index expected
  | null digestPart = Left "document digest expectation is empty"
  | otherwise = Right ("doc-" ++ show index ++ "-" ++ digestPart ++ ".jstg")
  where
    digestPart = takeHex16 expected
    takeHex16 = go (0 :: Int) id
      where
        go _ acc [] = acc []
        go n acc (c : rest)
          | n >= 16 = acc []
          | isHex c = go (n + 1) (acc . (c :)) rest
          | otherwise = go n acc rest
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- | Strict exact-byte read refusing content past the snapshot cap
-- (the file may grow between the lstat size check and the read).
-- One fused pass: the chunk count is forced alongside the byte
-- total, and the final assembly copies each byte once (see
-- Note [B3 Native Driver Boot Perf] above). The old spelling forced
-- the chunk spine and the assembled list in two separate traversals.
readBounded :: FilePath -> IO (Either String [Word8])
readBounded path =
  (withBinaryFile path ReadMode (\h -> go h (0 :: Int) (0 :: Int) id)) `catch` ioLeft
  where
    ioLeft err = return (Left ("byte read failed: " ++ take 256 (show (err :: IOException))))
    chunkBytes = 4096
    go h !total !chunks acc = allocaBytes chunkBytes $ \buf -> do
      n <- hGetBuf h buf chunkBytes
      if n <= 0
        then do
          let out = acc []
          chunks `seq` total `seq` return (Right out)
        else do
          bytes <- peekArray n buf
          let total' = total + n
              chunks' = chunks + 1
          if total' > maxSnapshotBytes
            then return (Left "content exceeds snapshot cap during read")
            else chunks' `seq` total' `seq` go h total' chunks' (acc . (bytes ++))

-- | Exact-byte write through a raw exclusive-created fd (O_CREAT|O_EXCL
-- at mode 0400): a pre-existing file or symlink at the destination
-- refuses instead of being followed or truncated, and no locale
-- decoding touches either side. The re-read in 'stageOne' still
-- verifies the copy.
--
-- 'onCreate' runs masked immediately after the exclusive create
-- succeeds and before any byte is written: the caller registers the
-- new path there, so a write/close failure -- or an asynchronous
-- exception mid-write -- can never leave an untracked file behind.
-- The handle closes exactly once on every path.
exclusiveWriteBytes :: FilePath -> [Word8] -> IO () -> IO (Either String ())
exclusiveWriteBytes path bytes onCreate =
  (mask $ \restore -> do
     h <- acquire
     onCreate `onException` hClose h
     restore (writeAll h) `onException` hClose h
     return (Right ())) `catch` ioLeft
  where
    ioLeft err = return (Left ("exclusive staging write failed: " ++ take 256 (show (err :: IOException))))
    -- A failed 'fdToHandle' closes the just-opened fd instead of
    -- leaking it; the outer catch turns the failure into a refusal.
    acquire = openFd path WriteOnly
      (defaultFileFlags { creat = Just 0o400, exclusive = True })
      >>= \fd -> fdToHandle fd `onException` closeFd fd
    writeAll h = mapM_ (putChunk h) (split 4096 bytes) >> hClose h
    split _ [] = []
    split n xs = let (front, back) = splitAt n xs in front : split n back
    putChunk :: Handle -> [Word8] -> IO ()
    putChunk _ [] = return ()
    putChunk h chunk = withArrayLen chunk (\n buf -> hPutBuf h buf n)

-- | Remove owner write on the stage directory for the duration of tool
-- invocations. With 0400 snapshots inside, a cooperative same-uid
-- non-root child that never chmods can then neither rewrite a
-- snapshot nor unlink/replace one -- but a chmod-capable child can
-- undo both modes as owner, so this is a tripwire for the post-run
-- digests, not enforcement. Call 'restoreStageWritable' before
-- cleanup removes the copies.
lockStageForChild :: FilePath -> IO (Either SnapshotRefusal ())
lockStageForChild stageDir =
  (setFileMode stageDir 0o500 >> return (Right ())) `catch` ioRefusal
  where
    ioRefusal err = return (Left (SnapshotRefusal ("stage lock IO failed: " ++ take 256 (show (err :: IOException)))))

-- | Restore owner write on the stage directory after invocations so
-- cleanup can remove the copies.
restoreStageWritable :: FilePath -> IO (Either SnapshotRefusal ())
restoreStageWritable stageDir =
  (setFileMode stageDir 0o700 >> return (Right ())) `catch` ioRefusal
  where
    ioRefusal err = return (Left (SnapshotRefusal ("stage restore IO failed: " ++ take 256 (show (err :: IOException)))))
