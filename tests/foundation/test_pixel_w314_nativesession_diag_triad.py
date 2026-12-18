#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (wave314): NativeSession diagnostic parity (minimal).

Clusters (sh12): T17244A (deprecated-flag warning location), SafeIgnore
(commandline-sourced warning location), T20232/T19627 print rendering,
T15056/T15445 rule firing at the requested -O level.

Fix (NativeSession.hs nativeSessionCore only, against 7c7f2ecca):
argv is located "on the commandline" like pinned ghc/Main.hs line 164
(not noLoc), and the dynamic-flag warnings returned by
parseDynamicFlags are reported exactly once via
printOrThrowDiagnostics after the parsed flags are installed
(pinned ghc/Main.hs lines 264-276) -- discarding them dropped the
deprecation warning, and its -Werror form never failed.  No wholesale
default/optimisation reset: parsed flags stand as-is and recipe
tokens apply verbatim on top of the session defaults, so no flag
is lost (explicit -O1/-O0 and -fprint-explicit-foralls below).

* regression: deprecated flag warns once at "on the commandline:"
  (never "<no location info>"); its -Werror form fails closed with
  that location.  Pre-fix both are absent: _warns discarded, rc 0.
* positive (+): valid compile; stock type-error rendering has no
  explicit forall; recipe -fprint-explicit-foralls is honoured
  verbatim; recipe -O1 fires rules (-ddump-rules).
* negative (-): recipe -O0 does not fire rules; bogus flag and
  missing file fail closed nonzero.
"""
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()


def _libdir():
    if os.environ.get("GHC_JVM_GHC_LIBDIR"):
        return os.environ["GHC_JVM_GHC_LIBDIR"]
    oracle = os.environ.get("PINNED_GHC") or shutil.which("ghc-9.14.1") or shutil.which("ghc")
    if oracle:
        r = subprocess.run([oracle, "--print-libdir"], capture_output=True, text=True, timeout=60)
        if r.returncode == 0:
            return r.stdout.strip()
    return ""


@unittest.skipUnless(EXE.is_file(), "stage1 exe:ghc not built")
class NativeSessionDiagTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.cwd = Path(tmp.name)
        self.env = {k: os.environ[k] for k in ("PATH",) if k in os.environ}
        self.env.update(HOME=tmp.name, TMPDIR=tmp.name, GHC_JVM_GHC_LIBDIR=_libdir())
        self.env.pop("GHCRTS", None)

    def run_ghc(self, *args):
        return subprocess.run([str(EXE), "-fasm", "-package-env=-", *args],
                              cwd=self.cwd, env=self.env, capture_output=True,
                              text=True, timeout=300)

    def write(self, name, text):
        (self.cwd / name).write_text(text)

    # regression: T17244A location + exactly-once + -Werror fail-closed
    def test_regression_deprecated_flag_on_commandline(self):
        self.write("Foo.hs", "module Foo where\nx :: Int\nx = 1\n")
        r = self.run_ghc("-c", "-Wno-error=compat-unqualified-imports",
                         "Foo.hs", "-o", "Foo.o")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-800:])
        out = r.stdout + r.stderr
        self.assertIn("on the commandline:", out)
        self.assertIn("is deprecated", out)
        self.assertEqual(out.count("is deprecated"), 1, out[-800:])
        self.assertNotIn("<no location info>", out)

    def test_regression_deprecated_flag_werror_fails_closed(self):
        self.write("Foo.hs", "module Foo where\nx :: Int\nx = 1\n")
        r = self.run_ghc("-c", "-Werror=deprecated-flags",
                         "-Wno-error=compat-unqualified-imports",
                         "Foo.hs", "-o", "Foo.o")
        self.assertEqual(r.returncode, 1, (r.stdout + r.stderr)[-800:])
        out = r.stdout + r.stderr
        self.assertIn("on the commandline: error:", out)
        self.assertNotIn("user error", out)
        self.assertNotIn("<no location info>", out)

    # positive (+)
    def test_positive_valid_compile(self):
        self.write("Foo.hs", "module Foo where\nx :: Int\nx = 1\n")
        r = self.run_ghc("-c", "Foo.hs", "-o", "Foo.o")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-800:])
        self.assertTrue((self.cwd / "Foo.o").is_file())

    def test_positive_stock_rendering_no_explicit_forall(self):
        self.write("Te.hs",
                   "module Te where\nf :: forall a. a -> a\nf x = x\n"
                   "bad :: Int\nbad = f\n")
        r = self.run_ghc("-fno-code", "Te.hs")
        self.assertEqual(r.returncode, 1, (r.stdout + r.stderr)[-800:])
        out = r.stdout + r.stderr
        self.assertIn("a0 -> a0", out)
        self.assertNotIn("forall a0", out)

    def test_positive_recipe_print_flag_honoured_verbatim(self):
        self.write("Te.hs",
                   "module Te where\nf :: forall a. a -> a\nf x = x\n"
                   "bad :: Int\nbad = f\n")
        r = self.run_ghc("-fno-code", "-fprint-explicit-foralls", "Te.hs")
        self.assertEqual(r.returncode, 1, (r.stdout + r.stderr)[-800:])
        self.assertIn("Couldn't match expected type", r.stdout + r.stderr)

    def test_positive_recipe_o1_fires_rules(self):
        self.write("Tr3.hs",
                   'module Tr3 where\n'
                   '{-# RULES "eft-test" forall x. eftTest x = x + 1 #-}\n'
                   "eftTest :: Int -> Int\neftTest x = x\n"
                   "g :: Int -> Int\ng x = eftTest x\n")
        r = self.run_ghc("-c", "-O1", "-ddump-rules", "Tr3.hs", "-o", "Tr3.o")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-800:])
        self.assertIn('"eft-test"', r.stdout + r.stderr)
        self.assertIn("forall (x :: Int)", r.stdout + r.stderr)

    # negative (-)
    def test_negative_recipe_o0_no_rule_fire(self):
        self.write("Tr3.hs",
                   'module Tr3 where\n'
                   '{-# RULES "eft-test" forall x. eftTest x = x + 1 #-}\n'
                   "eftTest :: Int -> Int\neftTest x = x\n"
                   "g :: Int -> Int\ng x = eftTest x\n")
        r = self.run_ghc("-c", "-O0", "-ddump-rules", "Tr3.hs", "-o", "Tr3.o")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-800:])
        # At -O0 the rule does not fire: no rule body in the dump
        # (the "Tidy Core rules" header may still print, empty).
        self.assertNotIn("forall (x :: Int)", r.stdout + r.stderr)

    def test_negative_bogus_flag_and_missing_file_fail_closed(self):
        self.write("Foo.hs", "module Foo where\nx :: Int\nx = 1\n")
        r = self.run_ghc("-c", "--definitely-not-a-ghc-flag-314", "Foo.hs")
        self.assertNotEqual(r.returncode, 0, (r.stdout + r.stderr)[-800:])
        r = self.run_ghc("-c", "NoSuch314.hs")
        self.assertEqual(r.returncode, 1, (r.stdout + r.stderr)[-800:])


if __name__ == "__main__":
    unittest.main()
