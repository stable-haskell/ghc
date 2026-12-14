#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed pure JVM StablePtr identity, unlifted payloads and numeric copies.

The conversions below use the exact id of a live pointer. Adding an offset
would test an unknown id and miss W277's implicit numeric lookup.
"""

from tests.foundation.test_goal0037_production_nullverify302_triad import PointerFixture


ROUND_TRIP = """module Main where
import Foreign.StablePtr
main = do
  sp <- newStablePtr (42 :: Int)
  other <- newStablePtr (42 :: Int)
  let same = castPtrToStablePtr (castStablePtrToPtr sp) :: StablePtr Int
  print (same == sp, sp /= other)
  deRefStablePtr same >>= print
  freeStablePtr other
  freeStablePtr sp
"""

RECONSTRUCT = """{-# LANGUAGE MagicHash #-}
module Main where
import Foreign.Ptr (minusPtr, nullPtr, intPtrToPtr)
import Foreign.StablePtr
import GHC.Exts (Int(..), int2Addr#)
import GHC.Ptr (Ptr(..))
import System.IO (hFlush, stdout)

restore :: Int -> Ptr ()
restore = RESTORE

main = do
  sp <- newStablePtr ("SECRET316" :: String)
  let bits = castStablePtrToPtr sp `minusPtr` nullPtr
      copy = restore bits
  print (copy `minusPtr` nullPtr == bits)
  hFlush stdout
  deRefStablePtr (castPtrToStablePtr copy) >>= putStrLn
"""


class Unlift316Triad(PointerFixture):
    def test_positive_unlifted_pointer_keeps_payload_across_gc(self):
        src = self.tree() / "testsuite/tests/primops/should_run/UnliftedStablePtr.hs"
        res = self.run_hs("unlift316", src.read_text(encoding="utf-8"))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(res.stderr, b"")
        self.assertEqual(res.stdout, src.with_suffix(".stdout").read_bytes())

    def test_positive_pointer_cast_preserves_identity(self):
        res = self.run_hs("roundtrip316", ROUND_TRIP)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, b"(True,True)\n42\n", b""), res.stderr[-2000:])

    def test_regression_integer_copy_of_live_id_is_not_a_carrier(self):
        cases = [("address316", r"\(I# i) -> Ptr (int2Addr# i)"),
                 ("intptr316", "intPtrToPtr . fromIntegral")]
        for name, expr in cases:
            with self.subTest(name=name):
                res = self.run_hs(name, RECONSTRUCT.replace("RESTORE", expr))
                self.assertEqual(res.stdout, b"True\n", res.stderr[-2000:])
                self.assertNotEqual(res.returncode, 0)
                self.assertIn(b"REFUSED: non-StablePtr carrier", res.stderr)
                self.assertNotIn(b"SECRET316", res.stdout + res.stderr)
                self.assertNotIn(b"ClassCast", res.stderr)
