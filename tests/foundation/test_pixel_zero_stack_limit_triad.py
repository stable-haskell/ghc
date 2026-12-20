# SPDX-License-Identifier: Apache-2.0
"""Production JarMain can consume -K0 without a zero-slot Haskell stack."""
import unittest

from tests.foundation.test_pixel_w304_target_wrapper_triad import (
    LinkedHarness, marker,
)


class ZeroStackLimitTriad(unittest.TestCase):
    def harness(self, *markers):
        h = LinkedHarness(markers)
        self.addCleanup(h.cleanup)
        return h

    def test_regression_stack004(self):
        h = self.harness()
        args = ["+RTS", "-K0", "-RTS"]
        rc, err, seen, _ = h.run_main(args, h.prod_env)
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen), args)
        self.assertNotIn("-Dghcjvm.rts.stackLimit=0", h.rts_props(seen))

    def test_positive_overrides_environment_preserves_terminator(self):
        h = self.harness(marker("all"))
        args = ["first", "+RTS", "-K0", "--RTS", "+RTS", "-K1m"]
        rc, err, seen, _ = h.run_main(args, {**h.prod_env, "GHCRTS": "-K1m"})
        self.assertEqual(rc, "exec", err)
        self.assertEqual(h.after_jar(seen),
                         ["first", "+RTS", "-K0", "-RTS", "--RTS", "+RTS", "-K1m"])
        self.assertEqual(h.rts_props(seen), ["-Dghcjvm.rts.stackLimit="])

    def test_negative_duplicate_malformed_and_legacy(self):
        h = self.harness()
        for env, tokens in [(h.prod_env, ["-K0", "-K4m"]),
                            (h.prod_env, ["-K1m", "-K0"]),
                            (h.prod_env, ["-K-0"]),
                            (h.prod_env, ["-K0x"]),
                            (h.legacy_env, ["-K0"])]:
            with self.subTest(tokens=tokens):
                rc, err, seen, _ = h.run_main(["+RTS", *tokens, "-RTS"], env)
                self.assertEqual(rc, 2, err)
                self.assertIn("-K", err)
                self.assertEqual(seen, {})
