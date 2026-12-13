# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check flattened constructors at the real text and binary MSTG boundaries.

Cold fixture built from scratch: installed route derives all asset
vars from PREFIX/libexec/ghc-jvm; validated stage1 forwards harness
assets (or .build/production-stage) and binds boot var to --boot-jar.
Shadow/stale vars are never copied; no guest is executed and pipes
run under a strict darwin sandbox when available. Missing skips.
"""
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))


def installed_root(exe):
    root = exe.resolve().parent.parent / "libexec/ghc-jvm"
    ok = (root / "boot.jar").is_file() and \
        (root / "rts-classes/ghcjvm/rts/JarMain.class").is_file()
    return root if ok else None


IROOT = installed_root(EXE)
BOOT = IROOT / "boot.jar" if IROOT else Path(os.environ.get(
    "GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/production-boot/boot.jar"))
ASSETS = ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
          "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")
SHADOW = ("BOOT_ARCHIVE_JAR", "ARCHIVE_BOOT_JAR", "GHC_JVM_RTS_JAR",
          "GHC_JVM_BOOT_ARCHIVE_JAR", "GHC_JVM_TEST_COMPILER_PROFILE",
          "GHC_JVM_TEST_RUNTIME_PROFILE", "GHC_JVM_SANDBOX_PROFILE", "EXE_GHC", "GHC_LIBDIR")
# Application-only dump prunes bv/bs (unreachable from main); the production
# pipe freezes the complete module before entry selection, preserving both.
FLAGS = ["--rts-abi=production", f"--boot-jar={BOOT}", "--entry", "main"]
SRC = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/unboxedsums/unpack_sums_8.hs"


class Flat109Test(unittest.TestCase):
    def setUp(self):
        if not EXE.is_file() or not BOOT.is_file():
            self.skipTest("missing unified ghc or production boot jar")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name).resolve()
        (self.work / "home").mkdir()
        env = {k: os.environ[k] for k in ("PATH", "LANG", "LC_ALL") if k in os.environ}
        env["PATH"] = env.get("PATH", "/usr/bin:/bin")
        env.update(HOME=str(self.work / "home"), TMPDIR=str(self.work),
                   GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if IROOT:
            env.update(GHC_JVM_GHC_LIBDIR=str(IROOT / "lib"),
                       GHC_JVM_RTS_CLASSES=str(IROOT / "rts-classes"),
                       GHC_JVM_BCPROV_JAR=str(IROOT / "deps/bcprov-jdk18on-1.83.jar"),
                       GHC_JVM_NATIVE_DIR=str(IROOT / "nativedir"),
                       GHC_JVM_LICENSES_DIR=str(IROOT / "licenses"))
        else:
            stage = ROOT / ".build/production-stage"
            derived = {"GHC_JVM_RTS_CLASSES": stage / "rts-classes",
                       "GHC_JVM_BCPROV_JAR": stage / "deps/bcprov-jdk18on-1.83.jar",
                       "GHC_JVM_NATIVE_DIR": stage / "nativedir",
                       "GHC_JVM_LICENSES_DIR": stage / "licenses"}
            for key in ASSETS:
                val = os.environ.get(key) or (str(derived[key]) if derived[key].exists() else "")
                if not val:
                    self.skipTest(f"missing {key} env asset (stage1 production pipe)")
                env[key] = val
            libdir = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
            derived = EXE.resolve().parent / "lib/ghc-9.14.1/lib"
            if not libdir and derived.is_dir():
                libdir = str(derived)
            if libdir:
                env["GHC_JVM_GHC_LIBDIR"] = libdir
        self.env = env

    def invoke(self, args, stream=b"", ok=True):
        cmd = [str(EXE), *args]
        if sys.platform == "darwin" and Path("/usr/bin/sandbox-exec").is_file():
            esc = str(self.work).replace("\\", "\\\\").replace('"', '\\"')
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{esc}") (literal "/dev/null"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        r = subprocess.run(cmd, input=stream, cwd=self.work, env=self.env,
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
        # Cold-env coherence: boot var matches --boot-jar, all four
        # snapshot assets present, no shadow/stale var inherited.
        self.assertEqual(self.env["GHC_JVM_PRODUCTION_BOOT_JAR"], str(BOOT))
        self.assertTrue(all(self.env.get(k) for k in ASSETS), self.env)
        self.assertFalse(any(k in self.env for k in SHADOW), sorted(self.env))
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
