-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | One bounded binary read followed by strict UTF-8 validation.
--
-- The caller supplies a trusted memory budget (the current pipeline uses
-- 64 MiB) and an owned producer regular file. At most cap+1 bytes are read;
-- there is no stat-then-read assumption. The result preserves the exact
-- observed bytes, decoded String and byte count. It does not establish that
-- a concurrently writable path stayed unchanged, authenticate an artifact,
-- or validate JSTG syntax/schema. Symlink/ownership policy belongs to caller.
--
-- Provisioned GHC 9.14 boot dependencies: bytestring-0.12.2.0 (BSD-3-Clause)
-- and text-2.1.3 (BSD-2-Clause), plus base-4.22. No codec, crypto or FFI is
-- implemented here. IOException is caught by type; AsyncException propagates
-- through withBinaryFile's handle cleanup.
module BoundedInput
  ( BoundedInput (..)
  , InputFailure (..)
  , pixelMaxJstgBytes
  , pixelMaxContainerWidth
  , readBoundedInput
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Text.Encoding.Error (UnicodeException)
import System.IO (IOMode (ReadMode), withBinaryFile)

-- Note [Pixel JSTG bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Valid pinned-frontend Pixel documents exceed the retired 1 MiB /
-- 32768-width ceilings (live P0: 7 valid Pixel tests refused with
-- 'InputTooLarge' at a 1048576 cap and the canonical width Uncovered
-- needle). The three JSTG admission modules share these exact
-- finite, fail-closed caps: 4194304 bytes (4 MiB) of source text and
-- 131072 commas per container (4x the retired ceilings, still a hard
-- cap enforced before any recursive parse, never truncation).
-- 'CanonicalValidate' and 'Jstg.Ast' carry the same literals with a
-- cross-reference to this Note; the numeric values must agree in all
-- three modules. Fuel scales with width (262144 opens+commas, so one
-- max-width container costs at most 131073 fuel) and stays finite.
pixelMaxJstgBytes :: Integer
pixelMaxJstgBytes = 4194304

pixelMaxContainerWidth :: Int
pixelMaxContainerWidth = 131072

data BoundedInput = BoundedInput
  { rawBytes :: !BS.ByteString
  , decodedText :: String
  , byteCount :: !Int
  }
  deriving (Eq, Show)

-- | Distinct synchronous refusals retain the established exception types.
-- Overflow records the actual bytes observed, not a racy file-size estimate.
data InputFailure
  = InvalidCap !Integer
  | InputIOFailure !FilePath !IOException
  | InputTooLarge !FilePath !Integer !Int
  | InputUtf8Failure !FilePath !UnicodeException
  deriving (Show)

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Audit: this reader is already single-pass.  At most @cap+1@ bytes
-- are read in one handle operation (no stat-then-read, no re-read),
-- and validation is one UTF-8 decode plus O(1) length probes
-- ('BS.length' is constant time); the decoded text is unpacked once.
-- No rewrite was needed.  See Note [B3 JSTG Frontend Perf] in
-- 'NativeUnlit' for the slice-wide linearization contract.
--
-- | Cap zero admits only empty input. Negative caps, or cap+1 that cannot
-- fit Int, refuse before opening a path. Within that representable range,
-- choosing an affordable cap remains the caller's resource-policy obligation.
readBoundedInput :: Integer -> FilePath -> IO (Either InputFailure BoundedInput)
readBoundedInput cap path
  | cap < 0 || cap >= toInteger (maxBound :: Int) =
      return (Left (InvalidCap cap))
  | otherwise = do
      result <- try (withBinaryFile path ReadMode (\handle -> BS.hGet handle (fromInteger cap + 1)))
        :: IO (Either IOException BS.ByteString)
      case result of
        Left err -> return (Left (InputIOFailure path err))
        Right bytes
          | toInteger (BS.length bytes) > cap ->
              return (Left (InputTooLarge path cap (BS.length bytes)))
          | otherwise -> case Encoding.decodeUtf8' bytes of
              Left err -> return (Left (InputUtf8Failure path err))
              Right text ->
                return (Right (BoundedInput bytes (Text.unpack text) (BS.length bytes)))
