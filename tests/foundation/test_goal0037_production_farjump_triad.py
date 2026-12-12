#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise a real conditional branch over a large inner primitive case.

Check goto_w at an instruction boundary, then enter the verified class with
both branch outcomes. Reject broken input and truncated class bytes.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
N = 1850
def far_hs(n=N):
    arms = "\n".join(f"        {i}# -> {i * 3 + 1}#" for i in range(n))
    return ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule FarMod where\n"
      "import GHC.Prim (Int#, Word#, State#, RealWorld)\n"
      "{-# NOINLINE pick #-}\n"
      "pick :: Word# -> Int# -> Int#\n"
      "pick w b = case w of\n"
      "    1## -> case b of\n" + arms + "\n        _ -> 0#\n"
      "    _ -> 0#\n"
      "hitEarly :: State# RealWorld -> (# State# RealWorld, Int# #)\n"
      "hitEarly s = (# s, pick 1## 7# #)\n"
      "hitLate :: State# RealWorld -> (# State# RealWorld, Int# #)\n"
      f"hitLate s = (# s, pick 1## {n - 1}# #)\n"
      "miss :: State# RealWorld -> (# State# RealWorld, Int# #)\n"
      f"miss s = (# s, pick 2## {n - 1}# #)\n")
ILL = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\n"
  "import GHC.Prim (Int#, Word#, State#, RealWorld)\n"
  "bad :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "bad x s = (# s, case x of 1## -> 1#; _ -> 0# #)\n")
PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""
FAR_JAVA = """
import ghcjvm.rts.*;
public class FarProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.FarMod").asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 9000; ++k) { Info i;
      try { i = code.info(k); } catch (Throwable t) { break; }
      if (i == null) break;
      if (("FarMod." + a[0]).equals(i.name)) { info = i; break; } }
    ck(info != null, "INFO-MISSING FarMod." + a[0]);
    ck(info.wordArgs == 0 && info.refArgs == 0 && info.formalArity == 1, "entry info");
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    f.pushInfo(Stop.frame(1, 0)); f.next = info; ck(Dispatcher.run(f) == Abi.DONE, a[0] + " DONE");
    ck(f.w[0] == Long.parseLong(a[1]), a[0] + " result " + f.w[0]); ck(f.mask == 0, a[0] + " mask: " + f.mask);
    System.out.println("FARJUMP-OK " + a[0]);
  }
}
"""
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
ENTRIES = ("hitEarly", "hitLate", "miss")
class FarjumpTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-farjump-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "FarMod.hs").write_text(far_hs(), encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "FarProbe.java").write_text(FAR_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "FarProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("FarMod.hs")
        with zipfile.ZipFile(cls.cwd / "far.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/FarMod.class"])
            rows = json.loads(jar.read("hs/main/FarMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            cls_bytes = jar.read("hs/main/FarMod.class")
        self.assertGreater(len(cls_bytes), 32767, "generated class must span a far branch")
        dis = subprocess.run([str(cls.jdk / "javap"), "-c", "-p", "-classpath", "far.jar", "hs.main.FarMod"],
                             cwd=cls.cwd, capture_output=True, check=True, timeout=60).stdout
        self.assertRegex(dis, rb"(?m)^\s*\d+:\s+goto_w\s+\d+")
        self.assertIn("LOADER-OK hs/main/FarMod", self.java("LoaderProbe", "far.jar", "hs/main/FarMod"))
    def compile(self, *inputs, ok=True, out="far.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:far.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_miss_takes_widened_branch_over_far_body(self):
        self.assertEqual(self.java("FarProbe", "miss", "0").strip(), "FARJUMP-OK miss")
    def test_positive_hit_early_and_late_arms(self):
        self.assertEqual(self.java("FarProbe", "hitEarly", "22").strip(), "FARJUMP-OK hitEarly")
        self.assertEqual(self.java("FarProbe", "hitLate", str(3 * (N - 1) + 1)).strip(), "FARJUMP-OK hitLate")
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILL, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("FarMod.hs", "FarMod.hs", ok=False, out="bad.jar")
        with zipfile.ZipFile(self.cwd / "trunc.jar", "w") as z, zipfile.ZipFile(self.cwd / "far.jar") as src:
            z.writestr("hs/main/FarMod.class", src.read("hs/main/FarMod.class")[:-3])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/FarMod")
        self.assertEqual(res.returncode, 3, res.stderr); self.assertIn(b"LOADER-REJECT", res.stdout)
        res = self.java_raw("FarProbe", "absent", "0")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
