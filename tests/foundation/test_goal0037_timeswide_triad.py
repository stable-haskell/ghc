#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (timeswide): production timesInt2# through real CLI +
Loader.check + Dispatcher. Regression: pinned probe22 rejected
timesInt2# as unsupported multi scrutinee. Positive (+): signed
128-bit product lanes (flag, high, low) distinguishable at 64-bit
edges. Negative (-): ill-typed/ill-arity refuse with no jar,
truncated jar rejected by Loader, absent binding missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
TRIPLE = "Int# -> Int# -> (# Int#, Int#, Int# #)"
HS_SPECS = [("mulTail", TRIPLE, "x y = timesInt2# x y"),
            ("mulCase", TRIPLE, "x y = case timesInt2# x y of (# f, hi, lo #) -> (# f, hi, lo #)"),
            ("mulSame", "Int# -> (# Int#, Int#, Int# #)",
             "x = case timesInt2# x x of (# f, hi, lo #) -> (# f, hi, lo #)")]
HS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule MulMod where\n"
      "import GHC.Prim (Int#, timesInt2#)\n"
      + "".join(f"{{-# NOINLINE {n} #-}}\n{n} :: {t}\n{n} {b}\n" for n, t, b in HS_SPECS))
ILLS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\nimport GHC.Prim (Int#, Word#, timesInt2#)\nbad :: Word# -> Word# -> (# Int#, Int#, Int# #)\nbad x y = timesInt2# x y\n",
        "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllArity where\nimport GHC.Prim (Int#, timesInt2#)\nbad :: Int# -> (# Int#, Int#, Int# #)\nbad x = timesInt2# x\n")
PROBE_JAVA = """
import ghcjvm.rts.*;
public class MulProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber(Info info, int wr) { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); f.pushInfo(Stop.frame(wr, 0)); f.next = info; return f; }
  static Info find(Code code, String n) { for (int k = 0; k < NUM_BINDINGS; ++k) { Info i = code.info(k); if (i != null && ("MulMod." + n).equals(i.name)) return i; } return null; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.MulMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = find(code, a[0]); ck(info != null, "INFO-MISSING MulMod." + a[0]);
    if (a[0].equals("mulSame")) {
      ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 1, "same info");
      Fiber f = fiber(info, 3); f.w[0] = Long.parseLong(a[1]);
      ck(Dispatcher.run(f) == Abi.DONE, "same DONE");
      ck(f.w[0] == Long.parseLong(a[2]), "flag " + f.w[0]);
      ck(f.w[1] == Long.parseLong(a[3]), "high " + f.w[1]);
      ck(f.w[2] == Long.parseLong(a[4]), "low " + f.w[2]);
    } else {
      ck(info.wordArgs == 2 && info.refArgs == 0 && info.formalArity == 2, "triple info");
      Fiber f = fiber(info, 3); f.w[0] = Long.parseLong(a[1]); f.w[1] = Long.parseLong(a[2]);
      ck(Dispatcher.run(f) == Abi.DONE, "triple DONE");
      ck(f.w[0] == Long.parseLong(a[3]), "flag " + f.w[0] + " want " + a[3]);
      ck(f.w[1] == Long.parseLong(a[4]), "high " + f.w[1] + " want " + a[4]);
      ck(f.w[2] == Long.parseLong(a[5]), "low " + f.w[2] + " want " + a[5]);
    } System.out.println("MUL-OK " + a[0]);
  }
}
""".replace("NUM_BINDINGS", str(len(HS_SPECS)))
MAX, MIN, U64 = 9223372036854775807, -9223372036854775808, 18446744073709551615


def wrap(n): return ((n - MIN) % (U64 + 1)) + MIN


def times2(x, y):
    p = x * y; lo = wrap(p); hi = p >> 64
    return (int(hi != (lo >> 63)), hi, lo)


class TimesWideTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-timeswide-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "MulMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "MulProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "MulProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("MulMod.hs")
        with zipfile.ZipFile(cls.cwd / "mul.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/MulMod.class"])
            rows = json.loads(jar.read("hs/main/MulMod.link.json"))["bindings"]
            self.assertCountEqual([r["id"]["name"] for r in rows if r["kind"] == "function"], ["mulTail", "mulCase", "mulSame"])
            self.assertIn("LOADER-OK hs/main/MulMod", self.java("LoaderProbe", "mul.jar", "hs/main/MulMod"))

    def compile(self, *inputs, ok=True, out="mul.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:mul.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def triple(self, fn, x, y):
        want = times2(x, y)
        self.assertEqual(self.java("MulProbe", fn, str(x), str(y), *map(str, want)).strip(), f"MUL-OK {fn}")

    def test_regression_timesint2_tail_and_case_paths(self):
        cases = [(5, 7), (-5, 3), (-1, -1), (MAX, 2), (MIN, -1), (MIN, MIN),
                 (1 << 32, 1 << 32), (3037000500, 3037000500), (0, MIN), (MIN, 1)]
        for fn in ("mulTail", "mulCase"):
            for x, y in cases:
                self.triple(fn, x, y)

    def test_positive_same_operand_not_clobbered(self):
        for x in (MIN, MAX, -3037000500, 1 << 32, -1, 0):
            want = times2(x, x)
            self.assertEqual(self.java("MulProbe", "mulSame", str(x), *map(str, want)).strip(), "MUL-OK mulSame")

    def test_negative_illtyped_malformed_and_truncated_refused(self):
        for src, mod in zip(ILLS, ("IllMod.hs", "IllArity.hs")):
            (self.cwd / mod).write_text(src, encoding="utf-8"); self.compile(mod, ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar"); self.compile("MulMod.hs", "MulMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "mul.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/MulMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("MulProbe", "absent", "1", "1", "0", "0", "1")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)


if __name__ == "__main__":
    unittest.main()
