#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (wave303): nativeSession exit status + formatting.

Regression (upstream SafeLang07 / Roles12 / tc266-class should-fail):
the generic `nativeSession` lane (not `-fno-code`) never wrapped the
session in `handleSourceError`/`printException`. `-c` oneShot type,
role/boot-interface and missing-module errors escaped as a thrown
`SourceError`, were flattened by `show` into
`user error (nativeSession: ...)` (no caret snippet, ASCII quotes),
and `--make` load failures appended that junk line after the real
diagnostic. Upstream ghc/Main wraps the business in
`handleSourceError printException >> exitWith 1` for oneShot and
make alike; the native door must do the same. SafeHaskell trust
failures (Check01/ImpSafe03 shape) ride the same paths.

* regression: SafeLang07-shaped missing module and Roles12-shaped
  .hs-boot role conflict fail `-c` (oneShot) with exit 1, a pretty
  caret diagnostic, and no `user error` wrapper;
* positive (+): a valid module compiles `-c` and a valid `--make`
  graph compiles, both exit 0 with outputs;
* negative (-): the Check01-shaped transitive trust failure under
  `--make -fpackage-trust -distrust base` exits 1 with the
  `required to be trusted` diagnostic and no junk line, and a
  missing input file still fails closed (nonzero, no hang/crash).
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
class HsBootRolesTriad(unittest.TestCase):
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

    def test_regression_safelang07_missing_module_formatting(self):
        self.write("SafeLang07.hs",
                   "{-# LANGUAGE Safe #-}\n"
                   "{-# LANGUAGE GeneralizedNewtypeDeriving #-}\n"
                   "module Main where\nimport SafeLang07_A\nmain = print (1 :: Int)\n")
        r = self.run_ghc("-c", "SafeLang07.hs")
        self.assertEqual(r.returncode, 1, r.stderr[-800:])
        self.assertIn("Could not find module", r.stderr)
        self.assertIn("^", r.stderr)  # pretty caret snippet, not flattened Show
        self.assertNotIn("user error", r.stderr)

    def test_regression_roles12_hsboot_conflict(self):
        self.write("Roles12.hs-boot", "module Roles12 where\ndata T a\n")
        self.write("Roles12a.hs", "module Roles12a where\nimport {-# SOURCE #-} Roles12\n")
        self.write("Roles12.hs", "module Roles12 where\nimport Roles12a\ndata T a\n")
        self.assertEqual(self.run_ghc("-c", "Roles12.hs-boot").returncode, 0)
        self.assertEqual(self.run_ghc("-c", "Roles12a.hs").returncode, 0)
        r = self.run_ghc("-c", "Roles12.hs")
        self.assertEqual(r.returncode, 1, r.stderr[-800:])
        self.assertIn("conflicting definitions", r.stderr)
        self.assertNotIn("user error", r.stderr)

    def test_positive_valid_compile_and_make(self):
        self.write("Ok.hs", "module Ok where\nanswer :: Int\nanswer = 42\n")
        r = self.run_ghc("-c", "Ok.hs")
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertTrue((self.cwd / "Ok.o").is_file())
        self.assertTrue((self.cwd / "Ok.hi").is_file())
        r = self.run_ghc("--make", "-c", "Ok.hs", "-fforce-recomp")
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertNotIn("user error", r.stderr)

    def test_negative_safehaskell_transitive_trust_make(self):
        # Upstream Check01 shape verbatim (renamed): CkA records
        # base/bytestring package deps in its interface, which is
        # what makes the transitive trust check fire at Ck.
        self.write("CkA.hs",
                   "{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Trustworthy #-}\n"
                   "module CkA (trace) where\n"
                   "import qualified Debug.Trace as D\n"
                   "import qualified Data.ByteString.Lazy.Char8 as BS\n"
                   "trace :: String -> a -> a\ntrace s = D.trace $ s ++ show a3\n"
                   "a3 :: BS.ByteString\na3 = BS.take 3 $ BS.repeat 'a'\n")
        self.write("CkB.hs",
                   "{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Safe #-}\n"
                   "module CkB where\nimport CkA\n"
                   "mainM :: Int -> Int\nmainM n = trace \"Allowed Leak\" $ n * 2\n")
        self.write("Ck.hs",
                   "{-# LANGUAGE Haskell2010 #-}\n{-# OPTIONS_GHC -fpackage-trust #-}\n"
                   "{-# LANGUAGE Unsafe #-}\nmodule Ck (main') where\n"
                   "import safe CkB\nmain' = do\n    let n = mainM 1\n    print $ n\n")
        self.assertEqual(self.run_ghc("-c", "CkA.hs").returncode, 0)
        self.assertEqual(self.run_ghc("-c", "-trust", "base", "CkB.hs").returncode, 0)
        r = self.run_ghc("--make", "-c", "Ck.hs", "-distrust", "base", "-fpackage-trust")
        self.assertEqual(r.returncode, 1, r.stderr[-800:])
        self.assertIn("required to be trusted", r.stderr)
        self.assertNotIn("compilation or linking failed", r.stderr)
        self.assertNotIn("user error", r.stderr)

    def test_negative_missing_file_fails_closed(self):
        r = self.run_ghc("-c", "NoSuch.hs")
        self.assertNotEqual(r.returncode, 0)
        self.assertFalse((self.cwd / "NoSuch.o").exists())


if __name__ == "__main__":
    unittest.main()
