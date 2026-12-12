#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (livesync): production blocking MVar# primops, real State#.
Regression: take/read/putMVar# lacked live production-CLI coverage
(newMVar# unused; probe supplies real MVar cells filled via RTS).
Positive (+): archive + Loader.check, -Xverify:all, Dispatcher/Fiber,
exact identity take (empties)/read (stays full)/put (tryRead same
object), bounded BLOCK on empty take, wake via second Fiber put.
Negative (-): ill-typed/malformed refuse, no jar; truncated jar and
absent binding refused/missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module MVarMod where
import GHC.Prim (Int#, MVar#, State#, takeMVar#, readMVar#, putMVar#, tryTakeMVar#, tryReadMVar#, tryPutMVar#)
tryTakeW :: MVar# s Int -> State# s -> (# State# s, Int#, Int #)
tryTakeW mv s = tryTakeMVar# mv s
tryReadW :: MVar# s Int -> State# s -> (# State# s, Int#, Int #)
tryReadW mv s = tryReadMVar# mv s
tryPutW :: MVar# s Int -> Int -> State# s -> (# State# s, Int# #)
tryPutW mv x s = tryPutMVar# mv x s
{-# NOINLINE takeW #-}
takeW :: MVar# s Int -> State# s -> (# State# s, Int #)
takeW mv s = takeMVar# mv s
{-# NOINLINE readW #-}
readW :: MVar# s Int -> State# s -> (# State# s, Int #)
readW mv s = readMVar# mv s
{-# NOINLINE putW #-}
putW :: MVar# s Int -> Int -> State# s -> State# s
putW mv v s = putMVar# mv v s
{-# NOINLINE takeTwice #-}
takeTwice :: MVar# s Int -> State# s -> (# State# s, Int #)
takeTwice mv s0 = case takeMVar# mv s0 of
  (# s1, x #) -> case putMVar# mv x s1 of s2 -> (# s2, x #)
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, MVar#, State#, putMVar#)
bad :: MVar# s Int -> State# s -> State# s
bad mv s = putMVar# mv (1# :: Int#) s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class MVarProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); return f; }
  static void fill(MVar mv, Object v) { Fiber pf = fiber(); pf.r[1] = v; ck(mv.put(pf) == Abi.CONTINUE, "fill put"); }
  static void ckFull(MVar mv, Object v, String tag) { Fiber pf = fiber(); ck(mv.tryRead(pf) == Abi.CONTINUE && pf.w[0] == 1 && pf.r[0] == v, tag); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.MVarMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 7; ++k) { Info i = code.info(k); if (i != null && ("MVarMod." + (a[0].equals("takeBlock") ? "takeW" : a[0])).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING MVarMod." + a[0]);
    Fiber f = fiber();
    switch (a[0]) {
      case "tryTakeW", "tryReadW", "tryPutW" -> {
        boolean put = a[0].equals("tryPutW");
        for (boolean full : new boolean[]{true, false}) {
          Object prior = new Object(), item = new Object();
          MVar mv = new MVar();
          if (full) fill(mv, prior);
          Fiber probe = fiber();
          probe.r[0] = mv;
          if (put) probe.r[1] = item;
          probe.w[0] = -1;
          probe.pushInfo(Stop.frame(1, put ? 0 : 1));
          probe.next = info;
          ck(Dispatcher.run(probe) == Abi.DONE && probe.blockedOn == null, "must never block");
          ck(probe.w[0] == (full == put ? 0 : 1), "wrong success flag");
          if (!put && full) ck(probe.r[0] == prior, "wrong read/take identity");
          if (put) ckFull(mv, full ? prior : item, "put must preserve an occupied cell");
          else if (a[0].equals("tryReadW") && full) ckFull(mv, prior, "read preserves contents");
          else ck(mv.isEmpty(), "take empties, empty cell stays empty");
        }
      }
      case "takeW" -> { Object v = new Object(); MVar mv = new MVar(); fill(mv, v);
        ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "take info");
        f.r[0] = mv; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "take DONE"); ck(f.r[0] == v, "take identity"); ck(mv.isEmpty(), "take empties"); }
      case "readW" -> { Object v = new Object(); MVar mv = new MVar(); fill(mv, v);
        ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "read info");
        f.r[0] = mv; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "read DONE"); ck(f.r[0] == v, "read identity"); ck(!mv.isEmpty(), "read keeps full"); ckFull(mv, v, "read cell"); }
      case "putW" -> { Object v = new Object(); MVar mv = new MVar();
        ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "put info");
        f.r[0] = mv; f.r[1] = v; f.pushInfo(Stop.frame(0, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "put DONE"); ck(!mv.isEmpty(), "put fills"); ckFull(mv, v, "put identity"); }
      case "takeTwice" -> { Object v = new Object(); MVar mv = new MVar(); fill(mv, v);
        ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "twice info");
        f.r[0] = mv; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "twice DONE"); ck(f.r[0] == v, "twice identity"); ckFull(mv, v, "twice refilled"); }
      case "takeBlock" -> { Object v = new Object(); MVar mv = new MVar();
        ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "block info");
        f.r[0] = mv; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.BLOCK, "empty take must BLOCK"); ck(f.blockedOn == mv, "blockedOn identity"); ck(mv.isEmpty(), "block keeps empty");
        fill(mv, v);
        ck(Dispatcher.run(f) == Abi.DONE, "woken take DONE"); ck(f.r[0] == v, "woken take identity"); }
      default -> throw new AssertionError("INFO-MISSING MVarMod." + a[0]);
    }
    System.out.println("MVAR-OK " + a[0]);
  }
}
"""

class LiveMVarTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-livesync-mvar-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "MVarMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "MVarProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "MVarProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("MVarMod.hs")
        with zipfile.ZipFile(cls.cwd / "mvar.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/MVarMod.class"])
            rows = json.loads(jar.read("hs/main/MVarMod.link.json"))["bindings"]
            self.assertCountEqual([r["id"]["name"] for r in rows if r["kind"] == "function"],
                                  ["takeW", "readW", "putW", "takeTwice", "tryTakeW", "tryReadW", "tryPutW"])
            self.assertIn("LOADER-OK hs/main/MVarMod", self.java("LoaderProbe", "mvar.jar", "hs/main/MVarMod"))
    def compile(self, *inputs, ok=True, out="mvar.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:mvar.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_take_exact_identity_and_empties(self):
        self.assertEqual(self.java("MVarProbe", "takeW").strip(), "MVAR-OK takeW")
    def test_positive_read_put_non_tail_and_bounded_block(self):
        for name in ("readW", "putW", "takeTwice", "takeBlock"):
            with self.subTest(name=name): self.assertEqual(self.java("MVarProbe", name).strip(), "MVAR-OK " + name)
    def test_nonblocking_cells(self):
        for name in ("tryTakeW", "tryReadW", "tryPutW"):
            with self.subTest(name=name):
                self.assertEqual(self.java("MVarProbe", name).strip(), "MVAR-OK " + name)

    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8")
        self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("MVarMod.hs", "MVarMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "mvar.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/MVarMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("MVarProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
