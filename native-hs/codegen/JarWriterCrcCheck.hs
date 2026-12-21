-- SPDX-License-Identifier: Apache-2.0
-- | Optional ZIP integrity cost split for an installed production boot JAR.
-- Build with @ghc -O1 -inative-hs/codegen native-hs/codegen/JarWriterCrcCheck.hs@.
-- Pass @--profile-stored boot.jar@ to time the validated reader and then
-- the isolated cost of rechecking every entry on the same strict bytes.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)

import JarWriter (ZipEntryRaw (..), crc32, readZipEntriesRaw, writeJarRaw)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> checkCrc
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

-- Independent zlib.crc32 values. The reversed input exercises the same
-- octets in the opposite order, including the high-bit range.
checkCrc :: IO ()
checkCrc = do
  let octets = BS.pack [0 .. 255]
      slice = BS.take 254 (BS.drop 1 octets)
      long = BS.concat (replicate 8192 octets)
  forM_ [(BS.empty, 0), (octets, 0x29058c73), (BS.reverse octets, 0xda3ba10a),
         (slice, 0x7963003c), (long, 0xf2a904a4)] $ \(input, expected) ->
    unless (crc32 input == expected) (die "CRC disagreement with zlib")
  let row = ZipEntryRaw "payload" 0 0x29058c73 256 octets
  jar <- either die pure (writeJarRaw [row])
  restored <- either die pure (readZipEntriesRaw jar)
  unless (restored == [row]) (die "STORED payload did not round-trip")
  let (prefix, payload) = BS.breakSubstring octets jar
  unless (octets `BS.isPrefixOf` payload) (die "missing payload")
  let damaged = BS.append prefix (BS.cons 1 (BS.drop 1 payload))
      mismatch = Left "jar writer: STORED CRC mismatch"
  unless (readZipEntriesRaw damaged == mismatch) (die "damaged payload accepted")
  unless (writeJarRaw [row {zerCrc32 = 0}] == mismatch) (die "bad stored CRC accepted")
  putStrLn "ZIP CRC checks passed"
