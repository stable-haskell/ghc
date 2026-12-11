#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w286-g01): exact StackMapTable verification.
Regression: pre-fix gate accepted (a) truncated full_frame locals,
(b) reserved frame_type 200, (c) bad verification_type_info tag 9 --
all RIGHT from verifyEmittedClasses, all ClassFormatError under
HotSpot -Xverify:all (LoaderCheck oracle below). Positive (+):
javac branching class, synthetic multi-frame branching class, and a
straight-line no-SMT class all pass gate and HotSpot. Negative (-):
branching method with no SMT, handler-carrying method with no SMT,
frame off an instruction boundary, and empty dead SMT all LEFT.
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
import JvmEmitVerify (verifyEmittedClasses)
import System.Environment (getArgs)
main :: IO ()
main = do
  (name:path:_) <- getArgs
  bytes <- BS.readFile path
  case verifyEmittedClasses name [(name, bytes)] of
    Left e -> putStrLn ("LEFT " ++ e)
    Right r -> putStrLn ("RIGHT " ++ show r)
'''
LOADCHECK = r'''
import java.nio.file.*;
public class LoadCheck {
  static class CL extends ClassLoader {
    Class<?> d(String n, byte[] b) { return defineClass(n, b, 0, b.length); }
  }
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[1]));
    try { Class.forName(a[0], true, new CL().d(a[0], b).getClassLoader());
      System.out.println("LOAD-OK"); }
    catch (Throwable t) { System.out.println("LOAD-FAIL " + t); }
  }
}
'''
def u2(n): return struct.pack(">H", n)
def u4(n): return struct.pack(">I", n)
def utf8(s): b = s.encode(); return b"\x01" + u2(len(b)) + b
def synthetic(code: bytes, smt_body, handlers: bytes = b"") -> bytes:
    pool = [utf8("BadSmt"), b"\x07" + u2(1), utf8("java/lang/Object"), b"\x07" + u2(3),
            utf8("Code"), utf8("m"), utf8("()V"), utf8("StackMapTable")]
    attrs = u2(1) + u2(8) + u4(len(smt_body)) + smt_body if smt_body is not None else u2(0)
    c = u2(0) + u2(0) + u4(len(code)) + code + u2(len(handlers) // 8) + handlers + attrs
    return (b"\xca\xfe\xba\xbe" + u2(0) + u2(69) + u2(len(pool) + 1) + b"".join(pool)
            + u2(0x21) + u2(2) + u2(4) + u2(0) + u2(0) + u2(1)
            + u2(9) + u2(6) + u2(7) + u2(1) + u2(5) + u4(len(c)) + c + u2(0))
RET, GOTO5 = b"\xb1", b"\xa7\x00\x05\xb1\x00\xb1"
FULL = lambda d: b"\xff" + u2(d) + u2(0) + u2(0)  # full_frame, 0 locals/stack
class ExactStackMapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286-g01-")
        cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        good = cls.work / "Good.java"; load = cls.work / "LoadCheck.java"
        good.write_text("public class Good { public static int f(int x){ return x > 0 ? 1 : 2; } }\n")
        load.write_text(LOADCHECK)
        cls.classes = cached_javac([good, load])
        src = cls.work / "Harness.hs"; src.write_text(HARNESS)
        ghc, java = shutil.which("ghc"), shutil.which("java")
        assert ghc and java, "ghc/java not on PATH"
        flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
        proc = subprocess.run([ghc, "--make", "-O0", *flags, "-hide-all-packages", "-package", "base",
            "-package", "bytestring", f"-i{ROOT / 'native-hs/mstg'}", "-main-is", "Main", str(src),
            "-outputdir", str(cls.work / "obj"), "-o", str(cls.work / "harness")],
            capture_output=True, text=True, timeout=600)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.bin, cls.java = str(cls.work / "harness"), java
    def gate(self, name, data: bytes) -> str:
        p = self.work / "case.class"; p.write_bytes(data)
        r = subprocess.run([self.bin, name, str(p)], capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        return r.stdout.strip()
    def hotspot(self, name, data: bytes) -> str:
        p = self.work / "case.class"; p.write_bytes(data)
        r = subprocess.run([self.java, "-Xverify:all", "-cp", str(self.classes), "LoadCheck", name, str(p)],
                           capture_output=True, text=True, timeout=60)
        return r.stdout.strip().splitlines()[0] if r.stdout.strip() else r.stderr.strip()[:200]
    def agree(self, name, data: bytes, want_gate: str, want_load: str):
        out = self.gate(name, data)
        self.assertTrue(out.startswith(want_gate), out)
        self.assertTrue(self.hotspot(name, data).startswith(want_load), self.hotspot(name, data))
        return out
    def test_regression_malformed_smt_refused_like_hotspot(self):
        cases = {"truncated full_frame locals": u2(1) + b"\xff" + u2(0) + u2(3) + b"\x01",
                 "reserved frame_type": u2(1) + bytes([200]) + b"\x00\x00",
                 "bad vtype tag": u2(1) + b"\xff" + u2(0) + u2(1) + b"\x09" + u2(0)}
        for label, body in cases.items():
            with self.subTest(label=label):
                out = self.agree("BadSmt", synthetic(RET, body), "LEFT", "LOAD-FAIL")
                self.assertIn("StackMapTable", out)
    def test_positive_valid_smt_and_straightline(self):
        good = (self.classes / "Good.class").read_bytes()
        self.agree("Good", good, "RIGHT", "LOAD-OK")
        multi = synthetic(GOTO5, u2(3) + FULL(3) + b"\x00\x00")
        self.agree("BadSmt", multi, "RIGHT", "LOAD-OK")
        self.agree("BadSmt", synthetic(RET, None), "RIGHT", "LOAD-OK")
    def test_negative_branching_and_handler_without_smt(self):
        out = self.agree("BadSmt", synthetic(GOTO5, None), "LEFT", "LOAD-FAIL")
        self.assertIn("branching", out)
        handler = u2(0) + u2(1) + u2(0) + u2(0)  # start,end,target,catch
        out = self.agree("BadSmt", synthetic(RET, None, handler), "LEFT", "LOAD-FAIL")
        self.assertIn("branching", out)
        self.assertTrue(self.gate("BadSmt", synthetic(RET, u2(0))).startswith("LEFT"))
        off = self.gate("BadSmt", synthetic(RET, u2(1) + FULL(1)))  # frame @1 == code end
        self.assertTrue(off.startswith("LEFT"), off); self.assertIn("StackMapTable", off)
    def test_no_external_assembler_subprocess_in_haskell_gate(self):
        for f in ("native-hs/mstg/JvmEmitVerify.hs", "native-hs/mstg/MstgToJvmClass.hs"):
            text = (ROOT / f).read_text()
            for tok in ("readProcess", "callProcess", "rawSystem", "createProcess"):
                self.assertNotIn(tok, text, f"{tok} in {f}")
if __name__ == "__main__":
    unittest.main()
