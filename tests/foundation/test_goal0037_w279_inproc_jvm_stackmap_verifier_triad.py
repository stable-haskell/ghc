#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w279-s8d, rebased over w280-s8d): dead-leak verifier.
Regression: JvmEmitVerify accepted (a) a structurally complete class
whose StackMapTable attribute has zero entries (empty dead frame),
(b) a non-runtime class naming java/lang/Throwable (dead handler
leak), and (c) constant_pool_count 0 / oversize pools. Positive (+):
javac branching class (non-empty SMT), bridge/rt exemption for the
Utf8-only leak scan, legacy minimal header. Negative (-): the three
refusals, plus w280 preserved -- a direct CONSTANT_Class Throwable
ref is refused in every owner, even bridge/rt.
"""
from __future__ import annotations
import shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import JvmEmitVerify (emitPoolMax, poolCountOversize, verifyEmittedClasses)
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("pool" : _) -> print (emitPoolMax, poolCountOversize 0,
      poolCountOversize 1, poolCountOversize 65535, poolCountOversize 65536)
    (name : path : _) -> do
      bytes <- BS.readFile path
      case verifyEmittedClasses name [(name, bytes)] of
        Left e -> putStrLn ("LEFT " ++ e)
        Right r -> putStrLn ("RIGHT " ++ show r)
    _ -> putStrLn "usage"
'''
def u2(n): return struct.pack(">H", n)
def u4(n): return struct.pack(">I", n)
def utf8(s): b = s.encode(); return b"\x01" + u2(len(b)) + b
def synthetic(smt_body: bytes) -> bytes:
    pool = [utf8("BadSmt"), b"\x07" + u2(1), utf8("java/lang/Object"), b"\x07" + u2(3),
            utf8("Code"), utf8("m"), utf8("()V"), utf8("StackMapTable")]
    smt = u2(8) + u4(len(smt_body)) + smt_body
    code = u2(0) + u2(0) + u4(1) + b"\xb1" + u2(0) + u2(1) + smt
    return (b"\xca\xfe\xba\xbe" + u2(0) + u2(69) + u2(len(pool) + 1) + b"".join(pool)
            + u2(0x21) + u2(2) + u2(4) + u2(0) + u2(0) + u2(1)
            + u2(9) + u2(6) + u2(7) + u2(1) + u2(5) + u4(len(code)) + code + u2(0))
class StackmapVerifierTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-s8d-")
        cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        good = cls.work / "Good.java"; good.write_text(
            "public class Good { public static int f(int x){ return x > 0 ? 1 : 2; } }\n")
        bad = cls.work / "BadThr.java"; bad.write_text(
            "public class BadThr { public static int f(){ try { return 1; }"
            " catch (Throwable t) { return 2; } } }\n")
        lit = cls.work / "ThrLit.java"; lit.write_text(
            'public class ThrLit { public static String s(){'
            ' return "java/lang/Throwable"; } }\n')
        cls.classes = cached_javac([good, bad, lit])
        src = cls.work / "Harness.hs"; src.write_text(HARNESS)
        ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
        flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates"]
        proc = subprocess.run([ghc, "--make", "-O0", *flags, "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            f"-i{ROOT / 'native-hs/mstg'}", "-main-is", "Main", str(src),
            "-outputdir", str(cls.work / "obj"), "-o", str(cls.work / "harness")],
            capture_output=True, text=True, timeout=600)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.bin = str(cls.work / "harness")
    def run_gate(self, name, data: bytes) -> str:
        p = self.work / "case.class"; p.write_bytes(data)
        r = subprocess.run([self.bin, name, str(p)], capture_output=True,
                           text=True, timeout=60)
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        return r.stdout.strip()
    def javac_class(self, n): return (self.classes / f"{n}.class").read_bytes()
    def test_positive_real_and_exempt_and_legacy(self):
        out = self.run_gate("Good", self.javac_class("Good"))
        self.assertTrue(out.startswith("RIGHT"), out)
        lit = self.javac_class("ThrLit")  # Utf8-only Throwable name
        self.assertIn(b"java/lang/Throwable", lit)
        out = self.run_gate("bridge/rt/HsExn", lit)  # leak-scan exemption
        self.assertTrue(out.startswith("RIGHT"), out)
        legacy = b"\xca\xfe\xba\xbe\x00\x00\x00\x45\x00\x01"
        self.assertTrue(self.run_gate("M", legacy).startswith("RIGHT"))
        r = subprocess.run([self.bin, "pool"], capture_output=True, text=True, timeout=60)
        self.assertIn("(65535,True,False,False,True)", r.stdout, r.stdout)
    def test_regression_empty_dead_stackmap_refused(self):
        out = self.run_gate("BadSmt", synthetic(u2(0)))  # 0 entries, len 2
        self.assertTrue(out.startswith("LEFT"), out)
        self.assertIn("StackMapTable", out)
        ok = self.run_gate("BadSmt", synthetic(u2(1) + b"\x00"))  # 1 same_frame
        self.assertTrue(ok.startswith("RIGHT"), ok)
    def test_negative_throwable_leak_and_bad_pool(self):
        out = self.run_gate("BadThr", self.javac_class("BadThr"))
        self.assertTrue(out.startswith("LEFT"), out)
        self.assertIn("Throwable", out)
        out = self.run_gate("ThrLit", self.javac_class("ThrLit"))  # Utf8 leak
        self.assertTrue(out.startswith("LEFT"), out); self.assertIn("Throwable", out)
        # w280 preserved: direct Class ref refused even in bridge/rt.
        out = self.run_gate("bridge/rt/HsExn", self.javac_class("BadThr"))
        self.assertTrue(out.startswith("LEFT"), out); self.assertIn("Throwable", out)
        patched = bytearray(self.javac_class("Good")); patched[8:10] = b"\x00\x00"
        out = self.run_gate("Good", bytes(patched))
        self.assertTrue(out.startswith("LEFT"), out)
        self.assertIn("pool", out)
if __name__ == "__main__":
    unittest.main()
