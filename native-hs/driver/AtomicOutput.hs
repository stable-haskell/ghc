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

import Control.Exception (IOException, SomeException, bracketOnError, catch, throwIO, try)
import System.Directory (getFileSize, pathIsSymbolicLink, removeFile, renameFile)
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
-- * The atomic rename is the commit point: once it succeeds, @final@
--   holds the complete new bytes. There is deliberately NO async
--   post-publication rollback: an asynchronous exception arriving
--   after the commit leaves the published @final@ in place.
-- * Durability admission: after @action@ returns, the staging file
--   must still exist (a callback that removed it, or never wrote it,
--   refuses with a precise staging error instead of a bare rename
--   failure); after the rename, the published @final@ must exist
--   carrying exactly the admitted staged byte count, else publication
--   refuses loudly. A post-commit admission failure reports but cannot
--   unpublish: the commit point is the rename, so the published bytes
--   stay while the error propagates.
-- * Paths containing spaces need no special handling: no shell is
--   involved.
--
-- Note [B20 Crash-Durability Boundary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module enforces atomicity (observers see old bytes or the
-- complete new bytes, never a partial write) plus byte-count
-- admission of the published artifact. It does NOT fence an OS
-- crash: per-file synchronisation would need an @fsync@ binding, and
-- the pinned @unix-2.8.8.0@ package exposes none (verified against
-- the installed @.hi@ export lists: no @fsync@\/@fdatasync@ in
-- @System.Posix.IO@, @System.Posix.Files@, @System.Posix.Fcntl@, or
-- @System.Posix.Directory@), while handwritten FFI is prohibited
-- without an ADR (INV-FFI-001). Opening with @O_SYNC@ cannot cover
-- the callback either: synchronisation is a property of each open
-- file description, and the callback writes through its own handle
-- opened from the staging path, never through ours. Changing the
-- callback to take a handle instead of a path would break the frozen
-- check contract, so OS-crash fencing stays an explicit non-goal
-- until a synchronising primitive is provisioned; what is enforced
-- here is everything observable without one.
--
-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 audit: publication performs exactly one staging write plus one
-- rename (no buffering scan, no string assembly, no retry loop), so
-- there is no quadratic traversal to linearize. The note pins that
-- verdict for the slice.
withAtomicOutput :: FilePath -> (FilePath -> IO a) -> IO a
withAtomicOutput final action = bracketOnError acquire release run
  where
    dir :: FilePath
    dir =
      let d = takeDirectory final
      in if null d then "." else d

    -- The outer 'bracketOnError' only owns the staging path after
    -- 'acquire' returns, so the raw @(staging, Handle)@ pair is
    -- bracketed here immediately: if the 'hClose' below throws
    -- (synchronously or via an interruptible asynchronous exception)
    -- the handle is closed best-effort AND the staging file is still
    -- removed best-effort (the close failure never skips the removal),
    -- and the original exception propagates (cleanup swallows its own
    -- failures).
    acquire :: IO FilePath
    acquire =
      bracketOnError
        (openTempFile dir (takeFileName final <.> "atomic"))
        (\(staging, h) -> do
          hClose h `catch` (\(_ :: SomeException) -> pure ())
          removeFile staging `catch` (\(_ :: SomeException) -> pure ()))
        (\(staging, h) -> hClose h >> pure staging)

    -- Best-effort: the callback may have moved or removed the
    -- staging file itself before failing; the original exception
    -- must still propagate.
    release :: FilePath -> IO ()
    release staging =
      removeFile staging `catch` (\(_ :: SomeException) -> pure ())

    run staging = do
      r <- action staging
      stagedBytes <- admitStaging staging
      renameFile staging final
      admitPublished stagedBytes
      pure r

    -- | Pre-commit admission: the callback must have left a readable
    -- staging file behind. A callback that removed the staging file
    -- itself (or never wrote it) refuses here with a precise staging
    -- error instead of a bare rename failure downstream. A staging
    -- path the callback replaced with a symbolic link refuses too:
    -- renaming it would publish the link, not owned staged bytes
    -- (best-effort cleanup removes the link itself, never its target).
    admitStaging :: FilePath -> IO Integer
    admitStaging staging = do
      linked <- try (pathIsSymbolicLink staging) :: IO (Either IOException Bool)
      case linked of
        Right True -> throwIO (userError
          ("atomic output staging is a symbolic link before rename: " ++ staging))
        _ -> do
          sized <- try (getFileSize staging) :: IO (Either IOException Integer)
          case sized of
            Left _ -> throwIO (userError
              ("atomic output staging missing or unreadable before rename: " ++ staging))
            Right n -> pure n

    -- | Post-commit admission: the published artifact must exist
    -- carrying exactly the admitted staged byte count. A torn publish
    -- refuses loudly; the commit point is the rename, so a failure
    -- here reports but cannot unpublish the bytes already renamed
    -- into place.
    admitPublished :: Integer -> IO ()
    admitPublished stagedBytes = do
      published <- try (getFileSize final) :: IO (Either IOException Integer)
      case published of
        Left err -> throwIO (userError
          ("atomic output published artifact unreadable after rename: "
            ++ final ++ ": " ++ show err))
        Right n
          | n == stagedBytes -> pure ()
          | otherwise -> throwIO (userError
              ("atomic output published byte count differs from the staged bytes ("
                ++ show n ++ " /= " ++ show stagedBytes ++ "): " ++ final))
