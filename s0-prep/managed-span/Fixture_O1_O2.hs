-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0031 S0 preparation, queue C. UNRUN fixture sources for -O1/-O2.
--
-- SOURCE ONLY: never compiled or executed in this preparation. These
-- fixtures exist so the first milestone can re-run the identical
-- round trip under optimisation and compare export lanes and bytes
-- against the -O0 shape and the independent pinned native GHC oracle.
-- The O0/O1/O2 export shape is UNPROVED until that compiled proof.
--
-- -O1 case: the same nonzero-offset capture/writeback/release trip as
-- -O0 (destination length 16, span offset 4, length 8) with
-- outside-sentinel preservation; optimisation must preserve the
-- source/Core-visible safe effects (bounded synchronous leaves stay
-- leaves; no suspension authorised inside an unsafe call).
--
-- -O2 case: additionally asserts the full refusal matrix — every
-- documented writeback and release code decodes to its exact failure,
-- boundary codes fail closed, and every refusal leaves the modeled
-- destination byte-identical. Wrong-kind coverage stays helper-level
-- (one admitted kind): a compiled-Haskell wrong-kind PASS is not
-- claimed.
--
-- Both mains are real assertions: every matrix entry is checked (not
-- just list non-emptiness), failures are reported on stderr, and any
-- single failure exits non-zero.
module Fixture_O1_O2 (main, o1Trip, o2Refusals, o2ReleaseRefusals) where

import Data.Word (Word8)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.JVM.Internal.ManagedSpan
  ( S0Failure (..)
  , decodeRelease
  , decodeWriteback
  )

-- | -O1 trip: writeback 0 then release 0 is the only success path.
o1Trip :: Int -> Int -> Either S0Failure ()
o1Trip wbCode relCode = do
  _ <- decodeWriteback wbCode
  _ <- decodeRelease relCode
  pure ()

-- | -O2 writeback refusal matrix: each code must decode to its
-- documented failure (the last entry pins the fail-closed catch-all
-- for codes outside the source-defined mapping). Never claims a
-- compiled wrong-kind PASS.
o2Refusals :: [(Int, S0Failure)]
o2Refusals =
  [ (-1, S0LengthMismatch)
  , (-2, S0OffsetBoundsNarrow)
  , (-3, S0FrozenOrMutability)
  , (-4, S0DestinationLifted)
  , (-5, S0StaleRevoked)
  , (-6, S0RealmMismatchClosed)
  , (-7, S0Busy)
  , (-99, S0UnknownCode (-99))
  ]

-- | -O2 release refusal matrix: each code must decode to its
-- documented failure. Codes that exist only on the writeback side
-- (-3, -5) must fail closed here.
o2ReleaseRefusals :: [(Int, S0Failure)]
o2ReleaseRefusals =
  [ (-1, S0StaleRevoked)
  , (-2, S0RealmMismatchClosed)
  , (-7, S0Busy)
  , (1, S0UnknownCode 1)
  , (-3, S0UnknownCode (-3))
  , (-5, S0UnknownCode (-5))
  , (-99, S0UnknownCode (-99))
  ]

-- Destination geometry (same nonzero-offset trip as -O0).
dstLen, spanOff, spanLen :: Int
dstLen = 16
spanOff = 4
spanLen = 8

sentinelByte, blankByte :: Word8
sentinelByte = 0xAA
blankByte = 0x00

snapshotBytes :: [Word8]
snapshotBytes = [0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F, 0x60, 0x61]

initialDst :: [Word8]
initialDst =
  [ if i < spanOff || i >= spanOff + spanLen then sentinelByte else blankByte
  | i <- [0 .. dstLen - 1]
  ]

expectedDst :: [Word8]
expectedDst =
  [ if i < spanOff || i >= spanOff + spanLen
      then sentinelByte
      else snapshotBytes !! (i - spanOff)
  | i <- [0 .. dstLen - 1]
  ]

-- | Pure acceptance model of writeback: code 0 splices the snapshot
-- bytes at the span; any refusal code leaves every byte unchanged.
modelWriteback :: Int -> [Word8] -> [Word8]
modelWriteback 0 dst =
  take spanOff dst ++ snapshotBytes ++ drop (spanOff + spanLen) dst
modelWriteback _ dst = dst

-- | One named acceptance check: the 'Bool' must hold.
type Check = (String, Bool)

-- | -O1 checks: the success trip, short-circuit refusal behavior, and
-- the byte/sentinel contract optimisation must preserve.
o1Checks :: [Check]
o1Checks =
  [ ("o1 success trip", o1Trip 0 0 == Right ())
  , ("o1 writeback refusal short-circuits", o1Trip (-1) 0 == Left S0LengthMismatch)
  , ("o1 release refusal short-circuits", o1Trip 0 (-1) == Left S0StaleRevoked)
  , ("o1 writeback checked first", o1Trip (-2) (-1) == Left S0OffsetBoundsNarrow)
  , ("o1 success bytes match", modelWriteback 0 initialDst == expectedDst)
  , ( "o1 success sentinels intact"
    , take spanOff (modelWriteback 0 initialDst) == replicate spanOff sentinelByte
        && drop (spanOff + spanLen) (modelWriteback 0 initialDst)
          == replicate (dstLen - spanOff - spanLen) sentinelByte
    )
  , ("o1 refusal leaves bytes unchanged", modelWriteback (-2) initialDst == initialDst)
  ]

-- | -O2 checks: every matrix entry is asserted individually, plus
-- boundary codes and unchanged-on-refusal across the full range.
o2Checks :: [Check]
o2Checks =
  [ ("o2 writeback matrix entry " ++ show code, decodeWriteback code == Left want)
  | (code, want) <- o2Refusals
  ]
    ++ [ ("o2 release matrix entry " ++ show code, decodeRelease code == Left want)
       | (code, want) <- o2ReleaseRefusals
       ]
    ++ [ ("o2 writeback 1 unknown", decodeWriteback 1 == Left (S0UnknownCode 1))
       , ("o2 writeback -8 unknown", decodeWriteback (-8) == Left (S0UnknownCode (-8)))
       , ( "o2 writeback maxBound unknown"
         , decodeWriteback (maxBound :: Int) == Left (S0UnknownCode (maxBound :: Int))
         )
       , ( "o2 writeback minBound unknown"
         , decodeWriteback (minBound :: Int) == Left (S0UnknownCode (minBound :: Int))
         )
       , ("o2 release -8 unknown", decodeRelease (-8) == Left (S0UnknownCode (-8)))
       , ( "o2 release maxBound unknown"
         , decodeRelease (maxBound :: Int) == Left (S0UnknownCode (maxBound :: Int))
         )
       ]
    ++ [ ( "o2 refusal leaves bytes unchanged, code " ++ show code
         , modelWriteback code initialDst == initialDst
         )
       | code <- [-7 .. -1]
       ]

main :: IO ()
main = do
  let failures =
        [name | (name, holds) <- o1Checks ++ o2Checks, not holds]
  case failures of
    [] -> pure ()
    _ -> do
      hPutStrLn stderr ("Fixture_O1_O2 FAILED (" ++ show (length failures) ++ " checks):")
      mapM_ (hPutStrLn stderr . ("  - " ++)) failures
      exitFailure
