-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0031 S0 preparation, queue C. UNRUN fixture source for -O0.
--
-- SOURCE ONLY: never compiled or executed in this preparation. The
-- first milestone compiles this fixture at -O0 through the actual
-- frontend and RTS and proves the declared export lanes; the O0/O1/O2
-- export shape is UNPROVED until then.
--
-- Fixture intent: nonzero-offset span round trip (destination length
-- 16, span offset 4, length 8) with outside-sentinel preservation.
-- This file is native-oracle ACCEPTANCE source, not a decoder sketch:
-- the positive path, every documented refusal code, and boundary
-- codes just outside the mapping are all asserted in code; the modeled
-- destination must carry the snapshot bytes with sentinels intact on
-- success and stay byte-identical on every refusal
-- (unchanged-on-refusal). Any failed check is reported on stderr and
-- the process exits non-zero. Native-oracle byte agreement is owed at
-- the compiled milestone.
module Fixture_O0 (main) where

import Data.Word (Word8)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.JVM.Internal.ManagedSpan
  ( S0Failure (..)
  , decodeRelease
  , decodeWriteback
  )

-- Destination geometry: length 16, nonzero-offset span off 4 len 8.
dstLen, spanOff, spanLen :: Int
dstLen = 16
spanOff = 4
spanLen = 8

sentinelByte, blankByte :: Word8
sentinelByte = 0xAA
blankByte = 0x00

-- | The 8 snapshot bytes a successful capture is specified to hold.
snapshotBytes :: [Word8]
snapshotBytes = [0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F, 0x60, 0x61]

-- | Destination before writeback: blanks under the span, sentinels
-- outside it.
initialDst :: [Word8]
initialDst =
  [ if i < spanOff || i >= spanOff + spanLen then sentinelByte else blankByte
  | i <- [0 .. dstLen - 1]
  ]

-- | Destination after a SUCCESSFUL writeback: snapshot bytes under the
-- span, sentinels intact outside it.
expectedDst :: [Word8]
expectedDst =
  [ if i < spanOff || i >= spanOff + spanLen
      then sentinelByte
      else snapshotBytes !! (i - spanOff)
  | i <- [0 .. dstLen - 1]
  ]

-- | Pure acceptance model of writeback: code 0 splices the snapshot
-- bytes at the span; any refusal code leaves every byte unchanged
-- (unchanged-on-refusal).
modelWriteback :: Int -> [Word8] -> [Word8]
modelWriteback 0 dst =
  take spanOff dst ++ snapshotBytes ++ drop (spanOff + spanLen) dst
modelWriteback _ dst = dst

-- | Pure acceptance model of release: invalidation is table-state only
-- and never touches payload bytes, on any code.
modelRelease :: Int -> [Word8] -> [Word8]
modelRelease _ dst = dst

-- | One named acceptance check: the 'Bool' must hold.
type Check = (String, Bool)

o0Checks :: [Check]
o0Checks =
  -- Positive path: the only success codes.
  [ ("writeback 0 is success", decodeWriteback 0 == Right ())
  , ("release 0 is success", decodeRelease 0 == Right ())
  -- Negative path: every documented writeback refusal decodes exactly.
  , ("writeback -1 length mismatch", decodeWriteback (-1) == Left S0LengthMismatch)
  , ("writeback -2 offset/bounds", decodeWriteback (-2) == Left S0OffsetBoundsNarrow)
  , ("writeback -3 frozen/mutability", decodeWriteback (-3) == Left S0FrozenOrMutability)
  , ("writeback -4 destination lifted", decodeWriteback (-4) == Left S0DestinationLifted)
  , ("writeback -5 stale/revoked", decodeWriteback (-5) == Left S0StaleRevoked)
  , ("writeback -6 realm mismatch/closed", decodeWriteback (-6) == Left S0RealmMismatchClosed)
  , ("writeback -7 busy", decodeWriteback (-7) == Left S0Busy)
  -- Negative path: every documented release refusal decodes exactly.
  , ("release -1 stale/repeated", decodeRelease (-1) == Left S0StaleRevoked)
  , ("release -2 realm mismatch/closed", decodeRelease (-2) == Left S0RealmMismatchClosed)
  , ("release -7 busy", decodeRelease (-7) == Left S0Busy)
  -- Boundary: codes just outside the documented mapping fail closed.
  , ("writeback 1 unknown", decodeWriteback 1 == Left (S0UnknownCode 1))
  , ("writeback -8 unknown", decodeWriteback (-8) == Left (S0UnknownCode (-8)))
  , ("writeback -99 unknown", decodeWriteback (-99) == Left (S0UnknownCode (-99)))
  , ("writeback maxBound unknown", decodeWriteback (maxBound :: Int) == Left (S0UnknownCode (maxBound :: Int)))
  , ("writeback minBound unknown", decodeWriteback (minBound :: Int) == Left (S0UnknownCode (minBound :: Int)))
  , ("release 1 unknown", decodeRelease 1 == Left (S0UnknownCode 1))
  , ("release -3 unknown (writeback-only code)", decodeRelease (-3) == Left (S0UnknownCode (-3)))
  , ("release -5 unknown (writeback-only code)", decodeRelease (-5) == Left (S0UnknownCode (-5)))
  , ("release -99 unknown", decodeRelease (-99) == Left (S0UnknownCode (-99)))
  -- Bytes: success splices the snapshot bytes with sentinels intact.
  , ("success bytes match", modelWriteback 0 initialDst == expectedDst)
  , ( "success sentinels intact"
    , take spanOff (modelWriteback 0 initialDst) == replicate spanOff sentinelByte
        && drop (spanOff + spanLen) (modelWriteback 0 initialDst)
          == replicate (dstLen - spanOff - spanLen) sentinelByte
    )
  -- Bytes: every refusal leaves the destination byte-identical.
  , ("refusal -1 leaves bytes unchanged", modelWriteback (-1) initialDst == initialDst)
  , ("refusal -2 leaves bytes unchanged", modelWriteback (-2) initialDst == initialDst)
  , ("refusal -3 leaves bytes unchanged", modelWriteback (-3) initialDst == initialDst)
  , ("refusal -4 leaves bytes unchanged", modelWriteback (-4) initialDst == initialDst)
  , ("refusal -5 leaves bytes unchanged", modelWriteback (-5) initialDst == initialDst)
  , ("refusal -6 leaves bytes unchanged", modelWriteback (-6) initialDst == initialDst)
  , ("refusal -7 leaves bytes unchanged", modelWriteback (-7) initialDst == initialDst)
  -- Bytes: release never touches payload bytes on any code.
  , ("release 0 leaves bytes unchanged", modelRelease 0 initialDst == initialDst)
  , ("release -1 leaves bytes unchanged", modelRelease (-1) initialDst == initialDst)
  ]

main :: IO ()
main = do
  let failures = [name | (name, holds) <- o0Checks, not holds]
  case failures of
    [] -> pure ()
    _ -> do
      hPutStrLn stderr ("Fixture_O0 FAILED (" ++ show (length failures) ++ " checks):")
      mapM_ (hPutStrLn stderr . ("  - " ++)) failures
      exitFailure
