-- SPDX-License-Identifier: Apache-2.0
-- | Optional ZIP integrity cost split for an installed production boot JAR.
-- Build with @ghc -O1 -inative-hs/codegen native-hs/codegen/JarWriterCrcCheck.hs@.
-- Pass @--profile-stored boot.jar@ to time the validated reader and then
-- the isolated cost of rechecking every entry on the same strict bytes.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)

import JarWriter (ZipEntryRaw (..), crc32, readZipEntriesRaw)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--profile-stored", jar] -> profileStored jar
    _ -> die "expected --profile-stored <production boot.jar>"

profileStored :: FilePath -> IO ()
profileStored jar = do
  input <- BS.readFile jar
  start <- getMonotonicTimeNSec
  rows <- either die pure (readZipEntriesRaw input)
  count <- evaluate (length rows)
  stop <- getMonotonicTimeNSec
  unless (count > 0 && all ((== 0) . zerMethod) rows) $
    die "expected a nonempty STORED archive"
  let total = sum (map (BS.length . zerPayload) rows)
  bytes <- evaluate total
  begin <- getMonotonicTimeNSec
  mapM_ check rows
  end <- getMonotonicTimeNSec
  putStrLn (unwords ["entries", show count, "bytes", show bytes,
                     "validated_ns", show (stop - start),
                     "recheck_ns", show (end - begin)])
  where
    check entry =
      unless (crc32 (zerPayload entry) == zerCrc32 entry) $
        die ("CRC mismatch in " ++ zerPath entry)
