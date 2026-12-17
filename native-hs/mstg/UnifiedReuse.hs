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
  , hiEpochFingerprint
  , checkHiEpoch
  , writeBytesReuse
  , writeBytesReuseStamped
  ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftR, xor)
import Data.List (sort)
import Data.Word (Word64)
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

-- | Epoch fingerprint over a set of @.hi@ digests (@H_sig@\/@H_sem@
-- byte strings): a 32-byte tag (so 'isSha256' accepts it and it can be
-- passed straight to 'writeBytesReuseStamped' \/ 'sameFingerprint')
-- computed over the digests sorted, deduplicated, and
-- u32-length-framed. Order-free and duplicate-free (the same digest
-- *set* tags identically however often a digest repeats), boundary-aware
-- (@["ab","c"]@ and @["a","bc"]@ tag differently), and total on every
-- input, including @[]@ (the empty framing). The tag is a deterministic
-- FNV-1a-64 fold in four lanes -- an integrity/epoch tag in the same
-- non-cryptographic sense as the legacy projector's checksum, never a
-- security claim; callers needing a cryptographic epoch digest pass
-- their own 32-byte SHA256 instead. See Note [Hi epoch fingerprint].
hiEpochFingerprint :: [BS.ByteString] -> BS.ByteString
hiEpochFingerprint digests =
  BS.pack (concatMap laneBytes [0 .. 3 :: Int])
  where
    framed = BS.concat (map frameDigest (dedupeSorted (sort digests)))
    -- Adjacent-duplicate removal over an already-sorted list: total,
    -- strict-accumulator recursion (one pass).
    dedupeSorted [] = []
    dedupeSorted (d : rest) = go d rest []
      where
        go prev [] acc = reverse (prev : acc)
        go prev (next : more) acc
          | next == prev = go prev more acc
          | otherwise = go next more (prev : acc)
    frameDigest bs =
      BS.pack [fromIntegral (BS.length bs `shiftR` (8 * k)) | k <- [0 .. 3 :: Int]] <> bs
    laneBytes laneIdx =
      [fromIntegral (foldLane laneIdx `shiftR` (8 * k)) | k <- [0 .. 7 :: Int]]
    foldLane laneIdx = go (fnvOffset `xor` ((fromIntegral laneIdx :: Word64) * fnvPrime)) 0
      where
        go acc i
          | i >= BS.length framed = acc
          | otherwise =
              let acc' = (acc `xor` fromIntegral (BS.index framed i)) * fnvPrime
               in acc' `seq` go acc' (i + 1)
    -- See Note [W310 FNV Offset Basis]: the FNV-1a 64 offset basis
    -- is 14695981039346656037; the retired truncated constant tagged
    -- every epoch with a nonstandard seed, so stamped caches minted
    -- under it fail closed as stale after this correction
    -- (INV-COMP-008: re-emit, never silently reuse).
    fnvOffset = 14695981039346656037 :: Word64
    fnvPrime = 1099511628211 :: Word64

-- | Freshness gate for a cached @.hi@ epoch (INV-COMP-008): refuse
-- unless the cached fingerprint is a well-formed 32-byte SHA256 tag
-- and 'hiEpochFingerprint' of the current digest set equals it
-- exactly. Returns the (matching) epoch on success. Current digests
-- may be any framed byte strings (e.g. 'LegacyHiProjector'\'s
-- per-record framings): their well-formedness is the projector\'s
-- validation domain, while the cached tag -- the stamp a previous
-- writer persisted -- must always be a full 32-byte tag. Any
-- malformed cached tag or stale mismatch is a 'Left' refusal --
-- never a silent reuse -- so a caller that only wants the
-- write-skip must use 'writeBytesReuseStamped', whose stale path
-- re-emits instead.
--
-- See Note [Hi epoch fingerprint set semantics].
checkHiEpoch :: BS.ByteString -> [BS.ByteString] -> Either String BS.ByteString
checkHiEpoch cached current
  | not (isSha256 cached) =
      Left
        ( "UnifiedReuse: malformed cached hi epoch fingerprint (expected 32 bytes, got "
            ++ show (BS.length cached)
            ++ ")"
        )
  | otherwise =
      let epoch = hiEpochFingerprint current
       in if epoch == cached
            then Right epoch
            else
              Left "UnifiedReuse: stale hi epoch digest (cached epoch does not match current records)"

{-
Note [Hi epoch fingerprint set semantics]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'hiEpochFingerprint' is documented as a tag over the digest *set*,
but the retired fold framed the sorted *list*, duplicates included:
the same set with one digest repeated tagged differently, so a
record duplicated by a buggy upstream pass looked like epoch drift
(false stale), and -- worse for the stamped writer -- any caller
comparing tags computed over differently-duplicated inputs could
not rely on set equality. Sorting plus adjacent deduplication makes
the tag a pure function of the set: for inputs without duplicates
the tag is byte-identical to the retired fold (same framing, same
lanes), so existing distinct-digest caches stay fresh. 'checkHiEpoch'
layers the fail-closed contract on top: a cached tag that is empty,
truncated, or simply from an older record set refuses with a named
diagnostic instead of being compared byte-wise into a reuse.
-}

{-
Note [Hi epoch fingerprint]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
'hiEpochFingerprint' bridges the .hi digest world and the stamped
reuse writer: a caller that persisted the tag of the digest set it
last emitted can let 'writeBytesReuseStamped' fail closed when the
current records' digests drift. Sorting before framing makes the tag
a function of the digest *set* (record order is canonicalised by the
projector already, but the epoch must not depend on caller order);
length framing keeps digest boundaries unambiguous, mirroring
Note [Hi digest framing] in 'LegacyHiProjector'. The empty digest
list tags the empty framing deterministically -- it is a valid tag,
and 'sameFingerprint' still refuses matching only when both sides are
well-formed 32-byte values, which this output always is.
-}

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
