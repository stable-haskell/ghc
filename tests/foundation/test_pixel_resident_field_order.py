# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Compare the installed resident compiler with fresh one-shot diagnostics."""
from contextlib import chdir
import os
from pathlib import Path
from types import SimpleNamespace
import subprocess
import tempfile
import unittest

from scripts import pixel_daemon as pool


class ResidentFields(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        required = ("GHC_JVM_EXE_GHC", "GHC_JVM_PRODUCTION_BOOT_JAR",
                    "GHC_JVM_TEST_COMPILER_PROFILE", "GHC_SRC", "PINNED_GHC")
        if not all(os.environ.get(k) for k in required):
            raise unittest.SkipTest("requires installed compiler and pinned GHC sources")
        cls.ghc, cls.boot, cls.profile, source, cls.native = map(os.environ.get, required)
        cls.tests = Path(source) / "testsuite/tests"
        cls.corpus = cls.tests / "overloadedrecflds/should_fail"

    def compare(self, source, name, code, constructors="C | MkS | B | MkR"):
        # Warm the process with a different constructor interning order.
        seed = f"module Earlier where\ndata Earlier = {constructors}\n"
        adapter = Path(pool.__file__).resolve().with_name("ghc_testsuite_compiler_adapter.py")
        args = SimpleNamespace(target="temurin-jar", hc=str(adapter), dry_run=False)
        sandbox = [pool.SANDBOX, "-f", self.profile]
        with tempfile.TemporaryDirectory() as work, chdir(work):
            Path("Earlier.hs").write_text(seed)
            Path(name).write_bytes(source)
            flags = ["-c", "-O0", name]
            env = dict(os.environ, PWD=str(Path.cwd()), GHC_JVM_PIXEL_DAEMON="1",
                       GHC_JVM_TEST_COMPILER=self.ghc, GHC_JVM_BACKEND_DRIVER="exe-ghc")
            ref = subprocess.run([*sandbox, self.native, *flags], env=env,
                                 timeout=90, capture_output=True)
            self.assertEqual(ref.returncode, 1, ref.stderr)
            self.assertIn(code, ref.stderr)
            with pool.managed_pixel_pool(args, env) as daemon:
                self.assertIn("GHC_JVM_PIXEL_ENDPOINT", daemon)
                prefix = [*sandbox, self.ghc, "--target=jvm", "--rts-abi=production",
                          "--boot-jar", self.boot]
                for src in ["Earlier.hs", name, name]:
                    result = pool.run_pixel_request(
                        [*prefix, "-c", "-O0", src], daemon, merged=False)
                    self.assertIsNotNone(result)
                    if src == "Earlier.hs":
                        self.assertEqual(result.returncode, 0, result.stderr)
                    else:
                        self.assertEqual(result.returncode, ref.returncode)
                        self.assertEqual(result.stderr, ref.stderr)

    def test_regression_reverse_interning(self):
        for name, code in [("NoParent.hs", b"GHC-88993"),
                           ("overloadedrecfldsfail02.hs", b"GHC-87543")]:
            with self.subTest(name=name):
                self.compare((self.corpus / name).read_bytes(), name, code)

    def test_positive_source_order_is_not_alphabetic(self):
        self.compare(b"""{-# LANGUAGE DuplicateRecordFields #-}
module Reverse (A(x)) where
data A = A
data Zebra = Zebra { x :: Int }
data Ant = Ant { x :: Char }
""", "Reverse.hs", b"GHC-88993")

    def test_negative_single_parent(self):
        self.compare(b"""module Single (A(x)) where
data A = A
data Only = Only { x :: Int }
""", "Single.hs", b"GHC-88993")

    def test_regression_update_parents_after_reverse_interning(self):
        for path in (self.tests / "typecheck/should_fail/T21444.hs",
                     self.corpus / "overloadedrecfldsfail01a.hs"):
            with self.subTest(path=path.name):
                self.compare(path.read_bytes(), path.name, b"GHC-99339",
                             constructors="MkT | MkR | MkS")

    def test_positive_update_uses_declaration_order_and_keeps_field_order(self):
        self.compare(b"""{-# LANGUAGE DuplicateRecordFields #-}
module Update where
data Zebra = MkR { left, right :: Int }
data Ant = MkS { left, right :: Int }
f x = x { right = 1, left = 2 }
""", "Update.hs", b"GHC-99339")

    def test_negative_no_common_update_parent(self):
        self.compare(b"""{-# LANGUAGE DuplicateRecordFields #-}
module Incompatible where
data Zebra = MkR { left :: Int }
data Ant = MkS { right :: Int }
f x = x { right = 1, left = 2 }
""", "Incompatible.hs", b"GHC-14392")
