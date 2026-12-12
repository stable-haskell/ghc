#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""The pinned UTF8 decoder produced a 178180-byte method after join duplication.
Check shared nullary joins, both sides of a wide branch and exact results.
"""
from __future__ import annotations
import json, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
N = 3000
def far_src(n=N):
    arms = "\n".join(f"        {i}# -> {i * 3 + 1}#" for i in range(n))
    return ("{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}\nmodule Utf8FarMod where\n"
      "import GHC.Prim\n"
      "{-# NOINLINE pick #-}\npick :: Word# -> Int# -> Int#\n"
      "pick w b = case w of\n    1## -> case b of\n" + arms + "\n        _ -> 0#\n    _ -> 0#\n"
      "series :: Word# -> Int# -> Int# -> Int#\n"
      "series w i b = let go n = case n <# 0# of { 1# -> pick w b; _ -> case n ==# 1# of { 1# -> pick w b; _ -> go (n -# 1#) } } in go i\n"
      "seriesB :: Word# -> Int# -> Int# -> Int#\n"
      "seriesB w i b = let go n = case n <# 0# of { 1# -> pick w b; _ -> case n ==# 2# of { 1# -> pick w b; _ -> go (n -# 1#) } } in go i\n"
      "hitEarly :: State# RealWorld -> (# State# RealWorld, Int# #)\nhitEarly s = (# s, pick 1## 7# #)\n"
      f"hitLate :: State# RealWorld -> (# State# RealWorld, Int# #)\nhitLate s = (# s, pick 1## {n - 1}# #)\n"
      f"miss :: State# RealWorld -> (# State# RealWorld, Int# #)\nmiss s = (# s, pick 2## {n - 1}# #)\n"
      "seriesHit :: State# RealWorld -> (# State# RealWorld, Int# #)\nseriesHit s = (# s, series 1## 5# 7# #)\n"
      f"seriesLate :: State# RealWorld -> (# State# RealWorld, Int# #)\nseriesLate s = (# s, series 1## 5# {n - 1}# #)\n"
      f"seriesMiss :: State# RealWorld -> (# State# RealWorld, Int# #)\nseriesMiss s = (# s, series 2## 5# {n - 1}# #)\n"
      "seriesBHit :: State# RealWorld -> (# State# RealWorld, Int# #)\nseriesBHit s = (# s, seriesB 1## 9# 7# #)\n"
      "seriesBMiss :: State# RealWorld -> (# State# RealWorld, Int# #)\nseriesBMiss s = (# s, seriesB 2## 9# 7# #)\n")
SRC = far_src()
BAD_UNKNOWN = SRC.replace("-> pick w b", "-> pick w missing", 1)
ILL = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\n"
  "import GHC.Prim (Int#, Word#, State#, RealWorld)\n"
  "bad :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)\n"
  "bad x s = (# s, case x of 1## -> 1#; _ -> 0# #)\n")
FAR_JAVA = """
import ghcjvm.rts.*;
public class FarProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    // Use the real loader to populate every static, constructor and
    // import slot. Optimized entry wrappers can depend on local CAFs.
    var files = new java.util.HashMap<String, byte[]>();
    try (var jar = new java.util.jar.JarFile("utf8.jar")) {
      for (var e : jar.stream().toList()) {
        files.put(e.getName(), jar.getInputStream(e).readAllBytes());
      }
    }
    Info info = new Linker(files).link("Utf8FarMod", a[0], 1,
        java.util.List.of(), java.util.List.of("int"));
    ck(info != null, "INFO-MISSING Utf8FarMod." + a[0]);
    ck(info.wordArgs == 0 && info.refArgs == 0 && info.formalArity == 1, "entry info");
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    f.pushInfo(Stop.frame(1, 0)); f.next = info; ck(Dispatcher.run(f) == Abi.DONE, a[0] + " DONE");
    ck(f.w[0] == Long.parseLong(a[1]), a[0] + " result " + f.w[0]); ck(f.mask == 0, a[0] + " mask: " + f.mask);
    System.out.println("UTF8FAR-OK " + a[0]);
  }
}
"""
JOIN_RE = re.compile(r'\(closure\s+"jumped-to"\s+"[^"]*"\s+\(free\b(?:\s*\(ident [^()]*\))*\)\n(?P<i>[ ]*)\(args\)\n.*?\n(?P=i)\(reps((?: "[^"]*")*)\)', re.S)
def nullary_join_reps(dump: bytes):
    return [re.findall(r'"([^"]*)"', m.group(2)) for m in JOIN_RE.finditer(dump.decode("utf-8", "replace"))]
ENTRIES = ("hitEarly", "hitLate", "miss", "seriesHit", "seriesLate", "seriesMiss", "seriesBHit", "seriesBMiss")
class ProductionUtf8FarTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-utf8far-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Utf8FarMod.hs").write_text(SRC, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "FarProbe.java").write_text(FAR_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "FarProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); res = self.compile("Utf8FarMod.hs", dump=True)
        with zipfile.ZipFile(cls.cwd / "utf8.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/Utf8FarMod.class"])
            rows = json.loads(jar.read("hs/main/Utf8FarMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            cls_bytes = jar.read("hs/main/Utf8FarMod.class")
        self.assertGreater(len(cls_bytes), 65535, "generated class must span a far branch")
        reps = nullary_join_reps(res.stderr)
        self.assertGreaterEqual(len(reps), 2, f"expected repeated nullary joins in -O1 dump; census={reps}")
        self.assertIn(["int"], reps, f"no nullary single-word jumped-to join; census={reps}")
        dis = subprocess.run([str(cls.jdk / "javap"), "-c", "-p", "-classpath", "utf8.jar", "hs.main.Utf8FarMod"],
                             cwd=cls.cwd, capture_output=True, check=True, timeout=60).stdout
        self.assertRegex(dis, rb"(?m)^\s*\d+:\s+goto_w\s+\d+")
        self.assertIn("LOADER-OK hs/main/Utf8FarMod", self.java("LoaderProbe", "utf8.jar", "hs/main/Utf8FarMod"))
    def compile(self, *inputs, ok=True, out="utf8.jar", dump=False):
        target = self.cwd / out
        if target.exists(): target.unlink()
        flags = ["--target=jvm", "--rts-abi=production", "--boot-archive", "-O1"]
        if dump: flags.append("-ddump-mstg")
        res = subprocess.run([str(EXE), *flags, "-o", out, *inputs],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:4000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:utf8.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_miss_takes_widened_branch_over_far_body(self):
        self.assertEqual(self.java("FarProbe", "miss", "0").strip(), "UTF8FAR-OK miss")
        self.assertEqual(self.java("FarProbe", "seriesMiss", "0").strip(), "UTF8FAR-OK seriesMiss")
        self.assertEqual(self.java("FarProbe", "seriesBMiss", "0").strip(), "UTF8FAR-OK seriesBMiss")
    def test_positive_early_late_and_repeated_join_tails(self):
        self.assertEqual(self.java("FarProbe", "hitEarly", "22").strip(), "UTF8FAR-OK hitEarly")
        self.assertEqual(self.java("FarProbe", "hitLate", str(3 * (N - 1) + 1)).strip(), "UTF8FAR-OK hitLate")
        self.assertEqual(self.java("FarProbe", "seriesHit", "22").strip(), "UTF8FAR-OK seriesHit")
        self.assertEqual(self.java("FarProbe", "seriesLate", str(3 * (N - 1) + 1)).strip(), "UTF8FAR-OK seriesLate")
        self.assertEqual(self.java("FarProbe", "seriesBHit", "22").strip(), "UTF8FAR-OK seriesBHit")
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        self.assertNotEqual(BAD_UNKNOWN, SRC)
        (self.cwd / "Utf8FarMod.hs").write_text(BAD_UNKNOWN, encoding="utf-8")
        self.compile("Utf8FarMod.hs", ok=False, out="bad.jar")
        (self.cwd / "IllMod.hs").write_text(ILL, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        (self.cwd / "Utf8FarMod.hs").write_text(SRC, encoding="utf-8")
        self.compile("Utf8FarMod.hs", "Utf8FarMod.hs", ok=False, out="bad.jar")
        with zipfile.ZipFile(self.cwd / "trunc.jar", "w") as z, zipfile.ZipFile(self.cwd / "utf8.jar") as src:
            z.writestr("hs/main/Utf8FarMod.class", src.read("hs/main/Utf8FarMod.class")[:-3])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/Utf8FarMod")
        self.assertEqual(res.returncode, 3, res.stderr); self.assertIn(b"LOADER-REJECT", res.stdout)
        res = self.java_raw("FarProbe", "absent", "0")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"no exported binding Utf8FarMod.absent", res.stderr)
        self.assertEqual(self.java("FarProbe", "hitEarly", "22").strip(), "UTF8FAR-OK hitEarly")
if __name__ == "__main__":
    unittest.main()
