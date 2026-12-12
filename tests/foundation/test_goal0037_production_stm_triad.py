#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (stmlive): production STM primops (probe16 regression).
Positive: Loader/Dispatcher identity, distinct-cell isolation, catchRetry# rollback+alternative commit, retry# park rollback.
Negative: ill-typed/malformed refuse, retry# outside atomically# FAULT, truncated/absent refused."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StmMod where
import GHC.Prim (Int#, State#, TVar#, RealWorld, newTVar#, readTVar#, writeTVar#, readTVarIO#, atomically#, retry#, catchRetry#)
{-# NOINLINE newW #-}
newW :: Int -> State# RealWorld -> (# State# RealWorld, TVar# RealWorld Int #)
newW v s = newTVar# v s
{-# NOINLINE readIOW #-}
readIOW :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
readIOW tv s = readTVarIO# tv s
{-# NOINLINE readActW #-}
readActW :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
readActW tv s = readTVar# tv s
{-# NOINLINE writeActW #-}
writeActW :: TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
writeActW tv v s = case writeTVar# tv v s of s1 -> (# s1, v #)
{-# NOINLINE altActW #-}
altActW :: TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
altActW tv v s = case writeTVar# tv v s of s1 -> (# s1, v #)
{-# NOINLINE retryActW #-}
retryActW :: TVar# RealWorld Int -> TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
retryActW a b v s = case readTVar# a s of
  (# s1, _x #) -> case writeTVar# b v s1 of s2 -> retry# s2
{-# NOINLINE catchActW #-}
catchActW :: TVar# RealWorld Int -> TVar# RealWorld Int -> Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
catchActW a b vL vR s = catchRetry# (retryActW a b vL) (altActW a vR) s
{-# NOINLINE atomReadW #-}
atomReadW :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
atomReadW tv s = atomically# (readActW tv) s
{-# NOINLINE atomWriteW #-}
atomWriteW :: TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
atomWriteW tv v s = atomically# (writeActW tv v) s
{-# NOINLINE atomRetryW #-}
atomRetryW :: TVar# RealWorld Int -> TVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
atomRetryW a b v s = atomically# (retryActW a b v) s
{-# NOINLINE catchW #-}
catchW :: TVar# RealWorld Int -> TVar# RealWorld Int -> Int -> Int -> State# RealWorld -> (# State# RealWorld, Int #)
catchW a b vL vR s = atomically# (catchActW a b vL vR) s
{-# NOINLINE retryOutsideW #-}
retryOutsideW :: State# RealWorld -> (# State# RealWorld, Int #)
retryOutsideW s = retry# s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, TVar#, writeTVar#)
bad :: TVar# s Int -> State# s -> State# s
bad tv s = writeTVar# tv (1# :: Int#) s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class StmProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 4), "reserve"); return f; }
  static Info find(Code code, String name) { for (int k = 0; k < 12; ++k) { Info i = code.info(k); if (i != null && ("StmMod." + name).equals(i.name)) return i; } return null; }
  static int run(Fiber f, Info info) { f.pushInfo(Stop.frame(0, 1)); f.next = info; int rc = Dispatcher.run(f); if(rc != Abi.DONE) System.err.println(info.name+" rc="+rc+" fault="+f.faultMessage()); return rc; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.StmMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = find(code, a[0]); ck(info != null, "INFO-MISSING StmMod." + a[0]); Fiber f = fiber();
    switch (a[0]) {
      case "newW" -> { Object v1 = new Object(), v2 = new Object();
        ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "new info"); f.r[0] = v1;
        ck(run(f, info) == Abi.DONE && f.r[0] instanceof TVar && Stm.readTVarIO((TVar) f.r[0]) == v1, "new identity");
        TVar first = (TVar) f.r[0]; Fiber g = fiber(); g.r[0] = v2;
        ck(run(g, info) == Abi.DONE && g.r[0] != first && Stm.readTVarIO(first) == v1 && Stm.readTVarIO((TVar) g.r[0]) == v2, "distinct independent cells"); }
      case "readIOW" -> { Object v = new Object(); TVar tv = Stm.newTVar(v);
        f.r[0] = tv;
        ck(run(f, info) == Abi.DONE && f.r[0] == v && Stm.readTVarIO(tv) == v, "readIO identity+preserves"); }
      case "atomReadW" -> { Object va = new Object(), vb = new Object(); TVar ta = Stm.newTVar(va), tb = Stm.newTVar(vb);
        f.r[0] = ta;
        ck(run(f, info) == Abi.DONE && f.r[0] == va && Stm.readTVarIO(tb) == vb, "atomRead identity+distinct untouched"); }
      case "atomWriteW" -> { Object va = new Object(), vb = new Object(), vn = new Object(); TVar ta = Stm.newTVar(va), tb = Stm.newTVar(vb);
        ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "atomWrite info"); f.r[0] = ta; f.r[1] = vn;
        ck(run(f, info) == Abi.DONE && f.r[0] != null && Stm.readTVarIO(ta) == vn && Stm.readTVarIO(tb) == vb, "commit target only"); }
      case "catchW" -> { Object va = new Object(), vb = new Object(), vl = new Object(), vr = new Object(); TVar ta = Stm.newTVar(va), tb = Stm.newTVar(vb);
        ck(info.wordArgs == 0 && info.refArgs == 4 && info.formalArity == 5, "catch info"); f.r[0] = ta; f.r[1] = tb; f.r[2] = vl; f.r[3] = vr;
        ck(run(f, info) == Abi.DONE && f.r[0] == vr && Stm.readTVarIO(tb) == vb && Stm.readTVarIO(ta) == vr, "left rolled back, right committed"); }
      case "atomRetryW" -> { Object va = new Object(), vb = new Object(), vn = new Object(), va2 = new Object(); TVar ta = Stm.newTVar(va), tb = Stm.newTVar(vb);
        ck(info.wordArgs == 0 && info.refArgs == 3 && info.formalArity == 4, "retry info"); f.r[0] = ta; f.r[1] = tb; f.r[2] = vn;
        f.pushInfo(Stop.frame(0, 1)); f.next = info; ck(Dispatcher.run(f) == Abi.BLOCK, "retry must park BLOCK");
        ck(Stm.readTVarIO(tb) == vb && Stm.readTVarIO(ta) == va, "retry rolls back write");
        Fiber g = fiber(); g.r[0] = ta; g.r[1] = va2; ck(run(g, find(code, "atomWriteW")) == Abi.DONE && Stm.readTVarIO(ta) == va2, "wake write commits");
        ck(Dispatcher.run(f) != Abi.DONE && Stm.readTVarIO(tb) == vb, "re-entered retry re-parks, still rolled back"); }
      case "retryOutsideW" -> { f.pushInfo(Stop.frame(0, 1)); f.next = info; int st = Dispatcher.run(f); ck(st == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("retry# outside atomically#"), "retry outside FAULT+identifies"); }
      default -> throw new AssertionError("INFO-MISSING StmMod." + a[0]);
    }
    System.out.println("STM-OK " + a[0]);
  }
}
"""
class LiveStmTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-stmlive-stm-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "StmMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "StmProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "StmProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("StmMod.hs")
        with zipfile.ZipFile(cls.cwd / "stm.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/StmMod.class"])
            names = {r["id"]["name"] for r in json.loads(jar.read("hs/main/StmMod.link.json"))["bindings"] if r["kind"] == "function"}
            self.assertLessEqual({"newW", "readIOW", "atomReadW", "atomWriteW", "atomRetryW", "catchW", "retryOutsideW"}, names)
            self.assertIn("LOADER-OK hs/main/StmMod", self.java("LoaderProbe", "stm.jar", "hs/main/StmMod"))
    def compile(self, *inputs, ok=True, out="stm.jar"):
        target = self.cwd / out; target.unlink(missing_ok=True)
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:stm.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_and_positives(self):
        for name in ("catchW", "newW", "readIOW", "atomReadW", "atomWriteW", "atomRetryW"):
            with self.subTest(name=name): self.assertEqual(self.java("StmProbe", name).strip(), "STM-OK " + name)
    def test_negative_retry_outside_illtyped_malformed_truncated(self):
        self.assertEqual(self.java("StmProbe", "retryOutsideW").strip(), "STM-OK retryOutsideW")
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("StmMod.hs", "StmMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "stm.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/StmMod"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("StmProbe", "absent"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
