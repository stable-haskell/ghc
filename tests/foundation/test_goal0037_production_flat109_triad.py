# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check flattened constructors at the real text and binary MSTG boundaries."""
import os
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/production-boot/boot.jar"))
# The application-only dump prunes bv and bs, which are not reachable
# from main in the upstream fixture. The production pipe freezes the
# complete module before entry selection and preserves both descriptors.
FLAGS = ["--rts-abi=production", f"--boot-jar={BOOT}", "--entry", "main"]
SRC = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/unboxedsums/unpack_sums_8.hs"


class Flat109Test(unittest.TestCase):
    def setUp(self):
        if not EXE.is_file() or not BOOT.is_file():
            self.skipTest("missing unified ghc or production boot jar")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)

    def invoke(self, args, stream=b"", ok=True):
        env = {k: os.environ[k] for k in ("HOME", "PATH", "TMPDIR", "LANG", "GHC_JVM_GHC_LIBDIR")
               if k in os.environ}
        r = subprocess.run([str(EXE), *args], input=stream, cwd=self.work, env=env,
                           capture_output=True, timeout=240)
        self.assertEqual(r.returncode == 0, ok, r.stderr[-1500:])
        if ok:
            self.assertTrue(r.stdout)
        else:
            self.assertEqual(r.stdout, b"")
        return r

    def emit(self, src):
        (self.work / "Main.hs").write_bytes(src)
        return self.invoke(["--dump-mstg", "-", *FLAGS, "Main.hs"]).stdout

    def resume(self, text, ok=True):
        return self.invoke(["--from-mstg", "-", "--dump-bmstg", "-", *FLAGS], text, ok)

    def descriptor(self, text, name, arity, fields):
        # In canonical MSTG a datacon has two identities, then tag,
        # representation arity and physical fields, in that order.
        row = re.search(rb'\(datacon\s+\(ident [^()]*"d" "' + re.escape(name) +
                        rb'" [^()]*\)\s+\(ident [^()]+\)\s+\d+\s+(\d+)\s+\(fields([^()]*)\)', text)
        self.assertIsNotNone(row, name)
        self.assertEqual(int(row[1]), arity)
        self.assertEqual(re.findall(rb'"([^"]+)"', row[2]), fields)
        return row.span(1)

    def upstream(self):
        if not SRC.is_file():
            self.skipTest("set GHC_SRC to the pinned source tree")
        return self.emit(SRC.read_bytes())

    def test_regression_boxs_flattened_arity(self):
        text = self.upstream()
        self.descriptor(text, b"BoxS", 2, [b"int", b"lifted"])
        # A non-strict uninhabited algebraic type is still lifted.
        self.descriptor(text, b"BoxVoid", 1, [b"lifted"])
        self.assertTrue(self.resume(text).stdout.startswith(b"BMSTG\x03"))

    def test_positive_void_and_tuple_fields(self):
        text = self.emit(b"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
data ZW = ZW (State# RealWorld) Int#
data UT = UT (# Int#, Int# #)
f (ZW _ n) (UT (# x, y #)) = I# (n +# x +# y)
main = print (f (ZW realWorld# 3#) (UT (# 4#, 5# #)))
""")
        self.descriptor(text, b"ZW", 2, [b"int"])
        self.descriptor(text, b"UT", 2, [b"int", b"int"])
        self.assertTrue(self.resume(text).stdout.startswith(b"BMSTG\x03"))

    def test_negative_malformed_arity(self):
        text = self.upstream()
        start, end = self.descriptor(text, b"BoxS", 2, [b"int", b"lifted"])
        for bad in (b"1", b"0"):
            with self.subTest(arity=bad):
                result = self.resume(text[:start] + bad + text[end:], ok=False)
                self.assertIn(b"constructor arity disagrees with field reps", result.stderr)
