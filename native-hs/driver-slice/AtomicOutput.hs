-- SPDX-License-Identifier: Apache-2.0
-- | Atomic file publication for the driver slice (real I/O).
--
-- 'withAtomicOutput' publishes a file so observers never see a
-- partial artifact: the callback writes to an owned unique staging
-- file created in the same directory as the final path (hence the
-- same filesystem), and only on callback success is the staging file
-- atomically renamed onto the final path. On callback failure the
-- staging file is removed, the exception propagates, and any
-- pre-existing final artifact is left byte-identical.
--
-- Pinned toolchain: GHC 9.14 with provisioned boot packages
-- base-4.22.0.0 ('Control.Exception', 'System.IO'), directory-1.3.10.0
-- ('System.Directory' 'renameFile'\/'removeFile') and
-- filepath-1.5.4.0 ('System.FilePath'). No unix, no cabal, no extra
-- packages, no handwritten FFI.
module AtomicOutput
  ( withAtomicOutput
  ) where

import Control.Exception (SomeException, bracketOnError, catch)
import System.Directory (removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName, (<.>))
import System.IO (hClose, openTempFile)

-- | Run @action@ with an owned unique staging path next to @final@,
-- then atomically rename the staging file onto @final@.
--
-- * The staging file is created with 'openTempFile' in
--   @takeDirectory final@ (or @\".\"@ for a bare filename), so it
--   lives on the same filesystem as @final@ and 'renameFile' is
--   atomic.
-- * On @action@ success the rename publishes the result; observers
--   of @final@ see either the old bytes or the complete new bytes,
--   never a partial write.
-- * On @action@ exception (or rename failure) the staging file is
--   removed best-effort, the exception propagates, and a pre-existing
--   @final@ is untouched; a fresh publish leaves no @final@ behind.
-- * Paths containing spaces need no special handling: no shell is
--   involved.
withAtomicOutput :: FilePath -> (FilePath -> IO a) -> IO a
withAtomicOutput final action = bracketOnError acquire release run
  where
    dir :: FilePath
    dir =
      let d = takeDirectory final
      in if null d then "." else d

    acquire :: IO FilePath
    acquire = do
      (staging, h) <- openTempFile dir (takeFileName final <.> "atomic")
      hClose h
      pure staging

    -- Best-effort: the callback may have moved or removed the
    -- staging file itself before failing; the original exception
    -- must still propagate.
    release :: FilePath -> IO ()
    release staging =
      removeFile staging `catch` (\(_ :: SomeException) -> pure ())

    run staging = do
      r <- action staging
      renameFile staging final
      pure r
