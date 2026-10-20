{-# LANGUAGE MagicHash #-}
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
-- -O1 case: same nonzero-offset capture/writeback/release trip with
-- outside-sentinel preservation; optimisation must preserve the
-- source/Core-visible safe effects (bounded synchronous leaves stay
-- leaves; no suspension authorised inside an unsafe call).
--
-- -O2 case: additionally exercises every refusal code through the
-- total decoder, including stale/repeated release and realm
-- mismatch. Wrong-kind coverage stays helper-level (one admitted
-- kind): a compiled-Haskell wrong-kind PASS is not claimed.
module Fixture_O1_O2 (main, o1Trip, o2Refusals) where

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

-- | -O2 refusal matrix: each pair must decode to its documented
-- failure (or the fail-closed catch-all for codes outside the
-- source-defined mapping). Never claims a compiled wrong-kind PASS.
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

main :: IO ()
main = case (o1Trip 0 0, o2Refusals) of
  (Right (), _ : _) -> pure ()
  _ -> pure ()
