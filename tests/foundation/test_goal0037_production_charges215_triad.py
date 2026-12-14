#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 charges215: ordinary constructor allocation charging.
Regression: mkNil=[] is a static nullary constructor (kind "static"), not a function; exercised for real via forceNil->forceTail forcing the list spine, exact zero charge and C0 result. Via --make -c --boot-jar.
Positive (+): exact deltas mkCons 48 (2 cons @24B, tail forced via discriminating forceTail xs-vs-u via linkUnion; lazy tail observed), mkInt 16, mkPair 24, mkT3 32, mkW2 24. Negative (-): ill-typed/truncated refuse, absent and mkNil-as-function Linker-refused, one chargeAfterSuccess site in lowerConValue."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
HS = """{-# LANGUAGE MagicHash #-}
module ChargeMod where
import GHC.Exts (Int(I#), Int#)
data T3 = T3 Int Int Int
data W2 = W2 Int# Int#
{-# NOINLINE mkCons #-}
mkCons :: Int -> Int -> [Int]
mkCons x y = x : y : []
{-# NOINLINE forceTail #-}
forceTail :: [Int] -> [Int]
forceTail xs@[] = xs
forceTail xs@(_ : ts) = case ts of { [] -> xs; u@(_ : _) -> u }
{-# NOINLINE mkInt #-}
mkInt :: Int# -> Int
mkInt x = I# x
{-# NOINLINE mkNil #-}
mkNil :: [Int]
mkNil = []
{-# NOINLINE forceNil #-}
forceNil :: Int -> [Int]
forceNil _ = forceTail mkNil
{-# NOINLINE mkPair #-}
mkPair :: Int -> Int -> (Int, Int)
mkPair x y = (x, y)
{-# NOINLINE mkT3 #-}
mkT3 :: Int -> Int -> Int -> T3
mkT3 x y z = T3 x y z
{-# NOINLINE mkW2 #-}
mkW2 :: Int# -> Int# -> W2
mkW2 a b = W2 a b
"""
ILLTYPED = HS.replace("module ChargeMod", "module IllMod").replace("x : y : []", "x : y : True")
PROBE_JAVA = """
package ghcjvm.rts;
import java.util.List;
public class ChargeProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber run(Info info, long w0, long w1, Object r0, Object r1, Object r2) {
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 3), "reserve");
    f.w[0] = w0; f.w[1] = w1; f.r[0] = r0; f.r[1] = r1; f.r[2] = r2;
    f.pushInfo(Stop.frame(0, 1)); f.next = info;
    ck(Dispatcher.run(f) == Abi.DONE, "DONE " + info.name + " fault=" + f.faultMessage()); return f; }
  public static void main(String[] a) throws Exception {
    try (var jars = Main.LazyJar.scan("charges.jar", "boot.jar")) {
      Linker linker = new Linker(jars);
      switch (a[0]) {
        case "mkCons" -> { Info[] both = linker.linkUnion("ChargeMod", "mkCons", 2, List.of("lifted", "lifted"), List.of("lifted"), "ChargeMod", "forceTail", 1, List.of("lifted"), List.of("lifted")); Info i = both[0], ft = both[1];
          Object x = new Object(), y = new Object(); Fiber f = run(i, 0, 0, x, y, null); Con c = (Con) f.r[0];
          ck(c.ref(0) == x, "cons head identity");
          Fiber f2 = run(ft, 0, 0, c, null, null); Object tail = Thunk.unwrapIfCon(f2.r[0]);
          ck(f.allocCounter.get() + f2.allocCounter.get() == -48, "two forced cons cells must charge 48, got " + f.allocCounter.get() + "+" + f2.allocCounter.get());
          Fiber f3 = run(ft, 0, 0, tail, null, null); ck(Thunk.unwrapIfCon(f3.r[0]) == tail && f3.allocCounter.get() == 0, "empty-tail branch returns original list, no new cons");
          ck(tail instanceof Con && ((Con) tail).ref(0) == y && Thunk.unwrapIfCon(c.ref(1)) == tail, "forced tail identity"); }
        case "mkInt" -> { Info i = linker.link("ChargeMod", "mkInt", 1, List.of("int"), List.of("lifted"));
          for (long v : new long[] {3L, 1L << 40}) { Fiber f = run(i, v, 0, null, null, null); Con c = (Con) f.r[0];
            ck(f.allocCounter.get() == -16, "I# must charge 16 (cached or fresh), got " + f.allocCounter.get());
            ck(c.word(0) == v, "I# payload"); } }
        case "forceNil" -> { Info i = linker.link("ChargeMod", "forceNil", 1, List.of("lifted"), List.of("lifted")); Fiber f = run(i, 0, 0, new Object(), null, null);
          ck(f.allocCounter.get() == 0, "forced nullary static must not charge"); ck(Thunk.unwrapIfCon(f.r[0]) instanceof Con.C0, "nil is C0"); }
        case "mkPair" -> { Info i = linker.link("ChargeMod", "mkPair", 2, List.of("lifted", "lifted"), List.of("lifted"));
          Object x = new Object(), y = new Object(); Fiber f = run(i, 0, 0, x, y, null); Con c = (Con) f.r[0];
          ck(f.allocCounter.get() == -24, "pair must charge 24, got " + f.allocCounter.get()); ck(c.ref(0) == x && c.ref(1) == y, "pair identity"); }
        case "mkT3" -> { Info i = linker.link("ChargeMod", "mkT3", 3, List.of("lifted", "lifted", "lifted"), List.of("lifted"));
          Object x = new Object(), y = new Object(), z = new Object(); Fiber f = run(i, 0, 0, x, y, z); Con c = (Con) f.r[0];
          ck(f.allocCounter.get() == -32, "T3 make must charge 32, got " + f.allocCounter.get()); ck(c.ref(0) == x && c.ref(1) == y && c.ref(2) == z, "T3 identity"); }
        case "mkW2" -> { Info i = linker.link("ChargeMod", "mkW2", 2, List.of("int", "int"), List.of("lifted"));
          Fiber f = run(i, -7L, 9L, null, null, null); Con c = (Con) f.r[0];
          ck(f.allocCounter.get() == -24, "W2 must charge 24, got " + f.allocCounter.get()); ck(c.word(0) == -7 && c.word(1) == 9, "W2 payload"); }
        case "absent" -> { try { linker.link("ChargeMod", "absentBinding", 0, List.of(), List.of("lifted")); throw new AssertionError("absent binding linked"); }
          catch (Linker.Refused r) { ck("no exported binding ChargeMod.absentBinding".equals(r.getMessage()), "absent refusal: " + r.getMessage()); } try { linker.link("ChargeMod", "mkNil", 0, List.of(), List.of("lifted")); throw new AssertionError("static linked as function"); } catch (Linker.Refused r2) { ck("entry ChargeMod.mkNil is not a function".equals(r2.getMessage()), "static-as-function refusal: " + r2.getMessage()); } }
        default -> throw new AssertionError("INFO-MISSING ChargeMod." + a[0]);
      }
      System.out.println("CHARGES-OK " + a[0]);
    }
  }
}
"""
FUNCTIONS = ("mkCons", "forceTail", "forceNil", "mkInt", "mkPair", "mkT3", "mkW2")
class Charges215TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK")
        tmp = tempfile.TemporaryDirectory(prefix="g37-charges215-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ChargeMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "ChargeProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "LoaderProbe.java", "ChargeProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("ChargeMod.hs")
        with zipfile.ZipFile(cls.cwd / "charges.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/ChargeMod.class"])
            man = json.loads(jar.read("hs/main/ChargeMod.link.json")); rows = man["bindings"]
            kinds = {r["id"]["name"]: r["kind"] for r in rows}
            self.assertTrue(set(FUNCTIONS) <= {n for n, k in kinds.items() if k == "function"} and kinds.get("mkNil") == "static", f"function/static entries: {kinds}")
            ids = {(r["id"]["module"], r["id"]["name"]) for sec in ("imports", "constructors", "statics") for r in man.get(sec, [])}
            self.assertTrue({("GHC.Internal.Types", ":"), ("GHC.Internal.Types", "[]")} <= ids, f"boot constructors not in link descriptor: {sorted(ids)}")
        self.assertIn("LOADER-OK hs/main/ChargeMod", self.java("LoaderProbe", "charges.jar", "hs/main/ChargeMod"))
    def compile(self, *inputs, ok=True, out="charges.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--make", "-c", "--boot-jar", str(BOOT), "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.:boot.jar:charges.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_cons_cells_charge_counter_exactly(self): self.assertEqual(self.java("ghcjvm.rts.ChargeProbe", "mkCons").strip(), "CHARGES-OK mkCons")
    def test_positive_exact_counter_per_constructor_shape(self):
        for case in ("mkInt", "forceNil", "mkPair", "mkT3", "mkW2"):
            with self.subTest(case=case): self.assertEqual(self.java("ghcjvm.rts.ChargeProbe", case).strip(), f"CHARGES-OK {case}")
    def test_negative_refusals_and_single_charge_site(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "charges.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[:len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/ChargeMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        self.assertEqual(self.java("ghcjvm.rts.ChargeProbe", "absent").strip(), "CHARGES-OK absent")  # probe asserts exact Linker.Refused
        src = (ROOT / "native-hs/mstg/JvmProductionLower.hs").read_text(encoding="utf-8"); body = src[src.index("lowerConValue ::"):src.index("lowerConValue ::") + 9000]
        self.assertEqual(body.count('"chargeAfterSuccess"'), 1, "exactly one post-success charge site")
        self.assertLess(body.index("CStoreRef slot"), body.index('"chargeAfterSuccess"'), "spill before charge"); self.assertLess(body.index('"chargeAfterSuccess"'), body.index("CLoadRef slot ]"), "reload after charge")
if __name__ == "__main__": unittest.main()
