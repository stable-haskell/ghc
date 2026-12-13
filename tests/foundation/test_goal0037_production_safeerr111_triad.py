# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""SafeFlags13: flag-parse GhcExceptions render like upstream ghc, once."""
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


class SafeFlagErrors(InstalledCompilerFixture):
    def build(self, stem, src, ok=False, extra=()):
        land = self.workdir(stem)
        name = stem + ".hs"
        (land / name).write_text(src)
        argv = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", self.libexec / "boot.jar", "-c", name, "-v0",
                "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
                "-fprint-error-index-links=never", *extra, "-o", "Library.jar"]
        return self.compile(self.ghc, argv, "Library.jar", land, ok=ok)

    def assert_rendered_once(self, result, needle):
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stderr.count(needle), 1)
        self.assertIn(b"Usage: For basic information, try the `--help' option.", result.stderr)
        self.assertNotIn(b"ghc: refusing:", result.stderr)
        self.assertNotIn(b"usage: ghc", result.stderr)
        self.assertNotIn(b"usage: ghcd", result.stderr)

    def test_regression_safeflags13(self):
        # Exactly testsuite/tests/safeHaskell/flags/SafeFlags13.hs (GHC 9.14.1).
        result = self.build("SafeFlags13", """{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE Unsafe #-}
-- | Basic test to see if Safe flags compiles
module SafeFlags13 where

f :: Int
f = 1
""")
        self.assert_rendered_once(
            result,
            b"ghc: SafeFlags13.hs:2:14-19: Incompatible Safe Haskell flags! (Trustworthy, Unsafe)")

    def test_positive_single_trustworthy(self):
        result = self.build("GoodTrustworthy", """{-# LANGUAGE Trustworthy #-}
module GoodTrustworthy where
x :: Int
x = 1
""", ok=True)
        self.assertEqual(result.stderr, b"")

    def test_negative_reversed_safe_modes(self):
        # Same GhcException path, opposite pragma order: refusal must
        # come from the constructor, never from matching expected text.
        # Upstream combineSafeFlags (GHC/Driver/Session.hs) reports
        # (existing, new) at the new pragma's span: Trustworthy is
        # 11 cols at 2:14-24 (cf. SafeFlags30 Trustworthy at 28-38),
        # not Unsafe's 14-19 copied from SafeFlags13 above.
        result = self.build("SafeFlags13Rev", """{-# LANGUAGE Unsafe #-}
{-# LANGUAGE Trustworthy #-}
module SafeFlags13Rev where
f :: Int
f = 1
""")
        self.assert_rendered_once(
            result,
            b"ghc: SafeFlags13Rev.hs:2:14-24: Incompatible Safe Haskell flags! (Unsafe, Trustworthy)")
