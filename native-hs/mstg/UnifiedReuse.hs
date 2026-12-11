-- SPDX-License-Identifier: Apache-2.0
-- | Content-addressed object reuse for the unified driver
-- (@--reuse-abi@ \/ @--regen-codegen@, Track H).
--
-- One-shot compilations are always cold (there is no warm store
-- across processes; the warm @H_mstg@ cache lives in the @ghcd@
-- daemon, which honors the same flags): @--reuse-abi@ skips rewriting
-- object files whose bytes are already identical on disk and reports
-- the skip counts, while @--regen-codegen@ forces a rewrite. Skipping
-- a byte-identical rewrite is always sound (identical bytes are the
-- identical artifact) and keeps downstream build tools from seeing
-- spurious mtime changes.
--
-- INV-COMP-008: byte identity alone does not prove the on-disk
-- artifact was produced by the current compiler \/ RTS \/ CAS epoch.
-- 'writeBytesReuseStamped' therefore additionally requires the cached
-- and current epoch fingerprints to be well-formed, equal SHA256
-- digests; any drift or malformed fingerprint fails closed and the
-- artifact is emitted again instead of silently reused.
module UnifiedReuse
  ( ReuseReport (..)
  , emptyReuseReport
  , reuseReportText
  , isSha256
  , sameFingerprint
  , writeBytesReuse
  , writeBytesReuseStamped
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)

-- | Object write accounting: how many files were emitted versus
-- reused (byte-identical on disk, write skipped).
data ReuseReport = ReuseReport
  { rrEmitted :: !Int
  , rrReused :: !Int
  } deriving (Eq, Show)

-- | Zero counts.
emptyReuseReport :: ReuseReport
emptyReuseReport = ReuseReport 0 0

-- | One-line stderr rendering: @reuse-abi: 2\/3 up-to-date (1 emitted)@.
--
-- See Note [B3 Mstg Omni Perf]: right-nested 'ShowS' composition
-- (was a left-associated @(++)@ chain over five segments).
reuseReportText :: ReuseReport -> String
reuseReportText (ReuseReport emitted reused) =
  ( showString "reuse-abi: "
      . shows reused
      . showChar '/'
      . shows (emitted + reused)
      . showString " up-to-date ("
      . shows emitted
      . showString " emitted)\n"
  )
    ""

-- | A well-formed SHA256 fingerprint is exactly 32 bytes.
isSha256 :: BS.ByteString -> Bool
isSha256 digest = BS.length digest == 32

-- | Two epoch fingerprints match only when both are well-formed
-- SHA256 digests and equal. Equal empty or truncated values are
-- missing fingerprints, never a match (INV-COMP-008 fail closed).
sameFingerprint :: BS.ByteString -> BS.ByteString -> Bool
sameFingerprint cached current =
  isSha256 cached && isSha256 current && cached == current

-- | Stamped write (INV-COMP-008): like 'writeBytesReuse', but the
-- byte-identical skip additionally requires 'sameFingerprint' of the
-- cached (on-disk) and current epoch fingerprints. Any fingerprint
-- drift or malformed digest emits the artifact again.
writeBytesReuseStamped ::
  Bool -> BS.ByteString -> BS.ByteString -> FilePath -> BS.ByteString -> IO (Either String Bool)
writeBytesReuseStamped reuse cachedFp currentFp path bytes
  | reuse && sameFingerprint cachedFp currentFp = writeBytesReuse True path bytes
  | otherwise = writeBytesReuse False path bytes

-- | Write @bytes@ to @path@: @True@ reuses a byte-identical file
-- already on disk (the write is skipped), @False@ always writes.
-- Returns 'True' when the file was written, 'False' on reuse.
--
-- See Note [B3 Mstg Omni Perf]: one 'doesFileExist' stat plus at most
-- one read and one write per call; byte-identity isCompared with a
-- single 'ByteString' equality (no chunk-by-chunk walk).
{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the reuse-report path with byte-identical output and
zero new flags (INV-QUAL-006):

* 'reuseReportText' is right-nested 'ShowS' composition: the old
  left-associated @(++)@ chain rebuilt its prefix per segment.
* 'writeBytesReuse' stays one stat plus at most one load and one
  write; the equality is a single 'ByteString' comparison.
-}
writeBytesReuse :: Bool -> FilePath -> BS.ByteString -> IO (Either String Bool)
writeBytesReuse reuse path bytes
  | not reuse = write
  | otherwise = do
      haveResult <- try (doesFileExist path) :: IO (Either IOException Bool)
      case haveResult of
        Left ex -> return (Left ("cannot stat " ++ path ++ ": " ++ show ex))
        Right False -> write
        Right True -> do
          oldResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
          case oldResult of
            Left ex -> return (Left ("cannot read " ++ path ++ ": " ++ show ex))
            Right old
              | old == bytes -> return (Right False)
              | otherwise -> write
  where
    write = do
      result <- try (BS.writeFile path bytes) :: IO (Either IOException ())
      case result of
        Left ex -> return (Left ("cannot write " ++ path ++ ": " ++ show ex))
        Right () -> return (Right True)
