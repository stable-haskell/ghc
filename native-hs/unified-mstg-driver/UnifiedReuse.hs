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
module UnifiedReuse
  ( ReuseReport (..)
  , emptyReuseReport
  , reuseReportText
  , writeBytesReuse
  ) where

import Control.Exception (SomeException, try)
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
reuseReportText :: ReuseReport -> String
reuseReportText (ReuseReport emitted reused) =
  "reuse-abi: " ++ show reused ++ "/" ++ show (emitted + reused)
    ++ " up-to-date (" ++ show emitted ++ " emitted)\n"

-- | Write @bytes@ to @path@: @True@ reuses a byte-identical file
-- already on disk (the write is skipped), @False@ always writes.
-- Returns 'True' when the file was written, 'False' on reuse.
writeBytesReuse :: Bool -> FilePath -> BS.ByteString -> IO (Either String Bool)
writeBytesReuse reuse path bytes
  | not reuse = write
  | otherwise = do
      haveResult <- try (doesFileExist path) :: IO (Either SomeException Bool)
      case haveResult of
        Left ex -> return (Left ("cannot stat " ++ path ++ ": " ++ show ex))
        Right False -> write
        Right True -> do
          oldResult <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
          case oldResult of
            Left ex -> return (Left ("cannot read " ++ path ++ ": " ++ show ex))
            Right old
              | old == bytes -> return (Right False)
              | otherwise -> write
  where
    write = do
      result <- try (BS.writeFile path bytes) :: IO (Either SomeException ())
      case result of
        Left ex -> return (Left ("cannot write " ++ path ++ ": " ++ show ex))
        Right () -> return (Right True)
