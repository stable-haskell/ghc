#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (foreign): production ccall-unsafe foreign rows with real State#.
Regression: getMonotonicNSec / __hscore_get_errno / rtsSupportsBoundThreads
lacked production-CLI coverage through GHC unarisation (boot raw shapes:
(word64 / int32 / int results over the trailing void state token).
Positive (+): real CLI archive + Loader.check, genuine production Info via
Dispatcher on a Fiber: MonotonicClock.nowNanos elapsed >= 0 and
non-decreasing, DeviceErrno cell preset round-trips sign-extended,
ThreadLabelOps.rtsSupportsBoundThreads target-defined 0. Negative (-):
unknown label, wrong result rep, safe-safety and ill-typed sources refuse
with no jar; truncated jar rejected by Loader; absent binding missing.
No direct FFI: every call goes through the compiled Haskell foreign import.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}
module ForeignMod where
import GHC.Prim (State#, RealWorld, Int#, Word64#, Int32#)
import GHC.Types (IO(..), Int(..))
import GHC.Word (Word64(..))
import GHC.Int (Int32(..))
import Foreign.C.Types (CInt(..))
foreign import ccall unsafe "getMonotonicNSec"
  cMono :: IO Word64
foreign import ccall unsafe "__hscore_get_errno"
  cErrno :: IO CInt
foreign import ccall unsafe "rtsSupportsBoundThreads"
  cBound :: IO Int
{-# NOINLINE mono #-}
mono :: State# RealWorld -> (# State# RealWorld, Word64# #)
mono s = case cMono of
  IO f -> case f s of
    (# t, W64# x #) -> (# t, x #)
{-# NOINLINE errno #-}
errno :: State# RealWorld -> (# State# RealWorld, Int32# #)
errno s = case cErrno of
  IO f -> case f s of
    (# t, CInt (I32# x) #) -> (# t, x #)
{-# NOINLINE bound #-}
bound :: State# RealWorld -> (# State# RealWorld, Int# #)
bound s = case cBound of
  IO f -> case f s of
    (# t, I# x #) -> (# t, x #)
"""
UNKNOWN = """{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}
module BadMod where
import GHC.Prim (State#, RealWorld)
import GHC.Types (IO(..))
foreign import ccall unsafe "ghcjvm_no_such_label_xyz"
  cBad :: IO Int
{-# NOINLINE bad #-}
bad :: State# RealWorld -> (# State# RealWorld, Int #)
bad s = case cBad of IO f -> f s
"""
WRONGREP = """{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}
module BadMod where
import GHC.Prim (State#, RealWorld)
import GHC.Types (IO(..))
foreign import ccall unsafe "getMonotonicNSec"
  cBad :: IO Int
{-# NOINLINE bad #-}
bad :: State# RealWorld -> (# State# RealWorld, Int #)
bad s = case cBad of IO f -> f s
"""
SAFE = """{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface #-}
module BadMod where
import GHC.Prim (State#, RealWorld)
import GHC.Types (IO(..))
import Data.Word (Word64)
foreign import ccall safe "getMonotonicNSec"
  cBad :: IO Word64
{-# NOINLINE bad #-}
bad :: State# RealWorld -> (# State# RealWorld, Word64 #)
bad s = case cBad of IO f -> f s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (State#, RealWorld)
bad :: State# RealWorld -> (# State# RealWorld, Int #)
bad s = (# s, s #)
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class ForeignProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.ForeignMod").asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 32; ++k) { Info i; try { i = code.info(k); } catch (IndexOutOfBoundsException ex) { break; }
      if (i != null && ("ForeignMod." + a[0]).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING ForeignMod." + a[0]);
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    switch (a[0]) {
      case "mono" -> {
        long prev = -1;
        for (int t = 0; t < 2; ++t) {
          f.pushInfo(Stop.frame(1, 0)); f.next = info;
          ck(Dispatcher.run(f) == Abi.DONE, "mono DONE");
          ck(f.w[0] >= 0, "mono elapsed negative");
          ck(f.w[0] >= prev, "mono not non-decreasing"); prev = f.w[0]; } }
      case "errno" -> { long want = Long.parseLong(a[1]);
        f.deviceErrno = (int) want;
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "errno DONE");
        ck(f.w[0] == want, "errno cell mismatch: got " + f.w[0]); }
      case "bound" -> {
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "bound DONE");
        ck(f.w[0] == 0L, "bound must be target-defined 0, got " + f.w[0]); }
      default -> throw new AssertionError("INFO-MISSING ForeignMod." + a[0]);
    }
    System.out.println("FOREIGN-OK " + a[0]);
  }
}
"""


class ProductionForeignTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-foreign-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ForeignMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "ForeignProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "ForeignProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("ForeignMod.hs")
        with zipfile.ZipFile(cls.cwd / "foreign.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/ForeignMod.class"])
            rows = json.loads(jar.read("hs/main/ForeignMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue({"mono", "errno", "bound"} <= names, names)
            self.assertIn("LOADER-OK hs/main/ForeignMod", self.java("LoaderProbe", "foreign.jar", "hs/main/ForeignMod"))

    def compile(self, *inputs, ok=True, out="foreign.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:foreign.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def test_regression_monotonic_elapsed_nonnegative_nondecreasing(self):
        self.assertEqual(self.java("ForeignProbe", "mono").strip(), "FOREIGN-OK mono")

    def test_positive_errno_cell_roundtrip_sign_extended(self):
        for preset in ("42", "-7", "0"):
            with self.subTest(preset=preset):
                self.assertEqual(self.java("ForeignProbe", "errno", preset).strip(), "FOREIGN-OK errno")

    def test_positive_bound_threads_target_defined_zero(self):
        self.assertEqual(self.java("ForeignProbe", "bound").strip(), "FOREIGN-OK bound")

    def test_negative_unknown_wrongrep_safe_illtyped_refused(self):
        for src in (UNKNOWN, WRONGREP, SAFE):
            (self.cwd / "BadMod.hs").write_text(src, encoding="utf-8")
            self.compile("BadMod.hs", ok=False, out="bad.jar")
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8")
        self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")

    def test_negative_truncated_jar_and_absent_binding(self):
        good = (self.cwd / "foreign.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/ForeignMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("ForeignProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)


if __name__ == "__main__":
    unittest.main()
