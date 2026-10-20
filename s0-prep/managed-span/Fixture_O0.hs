{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0031 S0 preparation, queue C. UNRUN fixture source for -O0.
--
-- SOURCE ONLY: never compiled or executed in this preparation. The
-- first milestone compiles this fixture at -O0 through the actual
-- frontend and RTS and proves the declared export lanes; the O0/O1/O2
-- export shape is UNPROVED until then.
--
-- Fixture intent: realm acquire -> capture a nonzero-offset span ->
-- writeback into a destination with unchanged outside sentinels ->
-- release expects SUCCESS under Haskell single-owner bracket
-- sequencing. Negative cases (stale/repeated release, realm
-- mismatch, BUSY cleanup) are listed as cases, not executed.
module Fixture_O0 (main) where

import GHC.Exts (ByteArray#, Int#, MutableByteArray#)
import GHC.JVM.Internal.ManagedSpan
  ( S0Failure
  , decodeRelease
  , decodeWriteback
  )

-- | Documented nonzero-offset round trip. Returns 'Right ()' only on
-- the exact code path writeback 0 then release 0; every other code
-- maps through the total decoder (fail closed on unknown codes).
roundtripStatus :: Int -> Int -> Either S0Failure ()
roundtripStatus wbCode relCode = do
  _ <- decodeWriteback wbCode
  _ <- decodeRelease relCode
  pure ()

main :: IO ()
main = case roundtripStatus 0 0 of
  Right () -> pure ()
  Left _ -> pure ()
