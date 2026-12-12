#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (floatlive): production Float#/Double# arithmetic, comparisons
and signed-int conversions through the real CLI. Regression: binary FP
refused on the word lane; comparisons/conversions had no CLI coverage.
Positive (+): raw IEEE lanes (binary32 zero-extended, binary64 64-bit),
signed zeros, infinities, NaN false except /=, ties-to-even int->FP,
truncating/saturating double->int (NaN -> 0). Negative (-): ill-typed
refuse with no jar, truncated jar rejected by Loader, absent missing."""
from __future__ import annotations
import json, math, os, shutil, struct, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
_F = "Float# -> Float# -> Float#"; _D = "Double# -> Double# -> Double#"; _FC = "Float# -> Float# -> Int#"; _DC = "Double# -> Double# -> Int#"
SPECS = [("fPow", _F, "x y = powerFloat# x y"), ("dPow", _D, "x y = (**##) x y"),
 ("fSqrt", "Float# -> Float#", "x = sqrtFloat# x"), ("dSqrt", "Double# -> Double#", "x = sqrtDouble# x"),
 ("w2f", "Word# -> Float#", "x = word2Float# x"), ("w2d", "Word# -> Double#", "x = word2Double# x"),
 ("fAdd", _F, "x y = plusFloat# x y"), ("fSub", _F, "x y = minusFloat# x y"), ("fMul", _F, "x y = timesFloat# x y"),
 ("fDiv", _F, "x y = divideFloat# x y"), ("dAdd", _D, "x y = (+##) x y"), ("dSub", _D, "x y = (-##) x y"),
 ("dMul", _D, "x y = (*##) x y"), ("dDiv", _D, "x y = (/##) x y"), ("fEq", _FC, "x y = eqFloat# x y"),
 ("fNe", _FC, "x y = neFloat# x y"), ("fLt", _FC, "x y = ltFloat# x y"), ("fLe", _FC, "x y = leFloat# x y"),
 ("fGt", _FC, "x y = gtFloat# x y"), ("fGe", _FC, "x y = geFloat# x y"), ("dEq", _DC, "x y = (==##) x y"),
 ("dNe", _DC, "x y = (/=##) x y"), ("dLt", _DC, "x y = (<##) x y"), ("dLe", _DC, "x y = (<=##) x y"),
 ("dGt", _DC, "x y = (>##) x y"), ("dGe", _DC, "x y = (>=##) x y"), ("i2f", "Int# -> Float#", "x = int2Float# x"),
 ("i2d", "Int# -> Double#", "x = int2Double# x"), ("d2i", "Double# -> Int#", "x = double2Int# x"),
 ("f2i", "Float# -> Int#", "x = float2Int# x"), ("f2d", "Float# -> Double#", "x = float2Double# x"),
 ("d2f", "Double# -> Float#", "x = double2Float# x")]
LABELS = [n for n, _, _ in SPECS]
HS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule FloatMod where\nimport GHC.Prim (Int#, Float#, Double#, Word#, powerFloat#, (**##), sqrtFloat#, sqrtDouble#, word2Float#, word2Double#, plusFloat#, minusFloat#, timesFloat#, divideFloat#, (+##), (-##), (*##), (/##), eqFloat#, neFloat#, ltFloat#, leFloat#, gtFloat#, geFloat#, (==##), (/=##), (<##), (<=##), (>##), (>=##), int2Float#, int2Double#, double2Int#, float2Int#, float2Double#, double2Float#)\n"
      + "".join(f"{{-# NOINLINE {n} #-}}\n{n} :: {t}\n{n} {b}\n" for n, t, b in SPECS))
ILLS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\nimport GHC.Prim (Int#, Float#, plusFloat#)\nbad :: Int# -> Int# -> Float#\nbad x y = plusFloat# x y\n",
        "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllConv where\nimport GHC.Prim (Int#, Double#, Float#, int2Float#, double2Int#, eqFloat#)\nbad :: Double# -> Float#\nbad x = int2Float# x\nbad2 :: Int# -> Int#\nbad2 x = double2Int# x\nbad3 :: Double# -> Double# -> Int#\nbad3 x y = eqFloat# x y\n")
PROBE_JAVA = """
package ghcjvm.rts;
public class FloatProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static void run(Info info, int in, long x, long y, long want) {
    ck(info.wordArgs == in && info.refArgs == 0 && info.formalArity == in, "info shape");
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    f.w[0] = x; if (in == 2) f.w[1] = y; f.pushInfo(Stop.frame(1, 0)); f.next = info;
    ck(Dispatcher.run(f) == Abi.DONE, "DONE"); ck(f.w[0] == want, "lane " + f.w[0] + " want " + want); }
  public static void main(String[] rows) throws Exception {
    if (Boolean.getBoolean("probe.nativeMath")) NativeMath.selectNativeProfile();
    for (String row : rows) probe(row.split(","));
  }
  static void probe(String[] a) throws Exception {
    Code code = Class.forName("hs.main.FloatMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null; for (int k = 0; k < 128; ++k) { Info i; try { i = code.info(k); } catch (Throwable t) { break; } if (i != null && ("FloatMod." + a[0]).equals(i.name)) { info = i; break; } }
    ck(info != null, "INFO-MISSING FloatMod." + a[0]);
    switch (a[0]) {
      case "fPow", "dPow", "fAdd", "fSub", "fMul", "fDiv", "fEq", "fNe", "fLt", "fLe", "fGt", "fGe" -> run(info, 2, Long.parseLong(a[1]), Long.parseLong(a[2]), Long.parseLong(a[3]));
      case "dAdd", "dSub", "dMul", "dDiv", "dEq", "dNe", "dLt", "dLe", "dGt", "dGe" -> run(info, 2, Long.parseLong(a[1]), Long.parseLong(a[2]), Long.parseLong(a[3]));
      case "fSqrt", "dSqrt", "w2f", "w2d", "i2f", "i2d", "d2i", "f2i", "f2d", "d2f" -> run(info, 1, Long.parseLong(a[1]), 0L, Long.parseLong(a[2]));
      default -> throw new AssertionError("INFO-MISSING FloatMod." + a[0]);
    } System.out.println("FLOAT-OK " + a[0]); }
}
"""
MAX, MIN, NAN, INF = 9223372036854775807, -9223372036854775808, float("nan"), float("inf")
def fb(x):  # double -> zero-extended binary32 bits; overflow packs to the inf pattern
    try: return struct.unpack(">I", struct.pack(">f", x))[0]
    except OverflowError: return 0xFF800000 if x < 0 else 0x7F800000
def fv(b): return struct.unpack(">f", struct.pack(">I", b))[0]
def db(x): return struct.unpack(">q", struct.pack(">d", x))[0]
def d2l(x):  # JVM d2l: NaN -> 0, saturate, truncate toward zero
    if math.isnan(x): return 0
    return MAX if x >= 9223372036854775808.0 else MIN if x < -9223372036854775808.0 else int(x)
def _div(a, b):  # IEEE division (Python's / raises on a zero denominator)
    if b == 0.0: return float("nan") if a == 0.0 or math.isnan(a) else math.copysign(INF, a) * math.copysign(1.0, b)
    return a / b
FOPS = {"fAdd": lambda a, b: a + b, "fSub": lambda a, b: a - b, "fMul": lambda a, b: a * b, "fDiv": _div}
DOPS = {"dAdd": FOPS["fAdd"], "dSub": FOPS["fSub"], "dMul": FOPS["fMul"], "dDiv": _div}
FCOPS = {"fEq": lambda a, b: a == b, "fNe": lambda a, b: a != b, "fLt": lambda a, b: a < b, "fLe": lambda a, b: a <= b, "fGt": lambda a, b: a > b, "fGe": lambda a, b: a >= b}
DCOPS = {"dEq": FCOPS["fEq"], "dNe": FCOPS["fNe"], "dLt": FCOPS["fLt"], "dLe": FCOPS["fLe"], "dGt": FCOPS["fGt"], "dGe": FCOPS["fGe"]}
FMAX = fv(0x7F7FFFFF)
CMPVALS = [(1.5, 2.5), (2.5, 1.5), (2.5, 2.5), (-0.0, 0.0), (0.0, -0.0), (NAN, 1.5), (1.5, NAN), (NAN, NAN), (-INF, INF), (INF, INF), (-1.5, -2.5)]
class FloatLiveTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-floatlive-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "FloatMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "FloatProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "-d", ".", "LoaderProbe.java", "FloatProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("FloatMod.hs")
        with zipfile.ZipFile(cls.cwd / "floats.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/FloatMod.class"])
            rows = json.loads(jar.read("hs/main/FloatMod.link.json"))["bindings"]; cls.labels = {r["id"]["name"]: r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertCountEqual(list(cls.labels), LABELS); self.assertIn("LOADER-OK hs/main/FloatMod", self.java("LoaderProbe", "floats.jar", "hs/main/FloatMod"))  # manifest labels drive code.info

    def compile(self, *inputs, ok=True, out="floats.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        if who == "FloatProbe":
            who = "ghcjvm.rts.FloatProbe"
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:floats.jar", who, *args]
        if who == "ghcjvm.rts.FloatProbe" and getattr(self, "native_math", False):
            cmd[1:1] = ["--enable-native-access=ALL-UNNAMED", "-Dprobe.nativeMath=true"]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def probe(self, fn, *args):
        if not hasattr(self, "rows"):
            self.rows = []
            self.addCleanup(self.check_rows)
        self.rows.append(",".join([self.labels[fn], *map(str, args)]))

    def check_rows(self):
        results = self.java("FloatProbe", *self.rows).splitlines()
        self.assertEqual(results, ["FLOAT-OK " + row.split(",")[0] for row in self.rows])

    def test_pure_profile_refuses_native_math(self):
        row = ",".join(map(str, ("fPow", fb(2.0), fb(3.0), fb(8.0))))
        res = self.java_raw("FloatProbe", row)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn(b"REFUSED: NativeMath powerFloat requires the native profile", res.stderr)

    def test_native_power(self):
        self.native_math = True
        for fmt, bits in (("f", fb), ("d", db)):
            self.probe(fmt + "Pow", bits(2.0), bits(3.0), bits(8.0))

    def test_sqrt_and_unsigned_conversions(self):
        for fmt, bits in (("f", fb), ("d", db)):
            self.probe(fmt + "Sqrt", bits(9.0), bits(3.0))
            for raw in (0, 1, -1, MIN, MIN + 1, MAX):
                self.probe("w2" + fmt, raw, bits(float(raw & ((1 << 64) - 1))))

    def test_float_conversions(self):
        for x in (0.0, -0.0, 3.99, -3.99, 1.125, 1e20, -1e20, INF, -INF):
            self.probe("d2f", db(x), fb(x))
            self.probe("f2d", fb(x), db(fv(fb(x))))
            self.probe("f2i", fb(x), d2l(fv(fb(x))))
        self.probe("f2i", fb(NAN), 0)

    def fbin(self, fn, rows):
        for a, b in rows: self.probe(fn, fb(a), fb(b), fb(FOPS[fn](fv(fb(a)), fv(fb(b)))))
    def dbin(self, fn, rows):
        for a, b in rows: self.probe(fn, db(a), db(b), db(DOPS[fn](a, b)))
    def test_regression_float_binary_raw_lanes(self):
        self.fbin("fAdd", [(1.5, 2.25), (-0.0, 0.0), (0.0, -0.0), (-0.0, -0.0), (INF, 1.0), (FMAX, FMAX)])
        self.fbin("fSub", [(5.5, 2.25), (-0.0, 0.0), (0.0, -0.0), (1.5, -2.5)])
        self.fbin("fMul", [(1.5, -2.5), (-0.0, 2.0), (-0.0, -2.0), (INF, -2.0), (FMAX, 2.0)])
        self.fbin("fDiv", [(7.5, 2.5), (1.0, 0.0), (-1.0, 0.0), (1.0, -0.0), (-0.0, 5.0), (5.0, 2.0)])
    def test_positive_double_binary_signed_zero_inf(self):
        self.dbin("dAdd", [(1.5, 2.25), (-0.0, 0.0), (0.0, -0.0), (INF, 1.0), (0.1, 0.2)])
        self.dbin("dSub", [(5.5, 2.25), (-0.0, 0.0), (0.0, -0.0)])
        self.dbin("dMul", [(1.5, -2.5), (-0.0, 2.0), (-0.0, -2.0), (INF, -2.0)])
        self.dbin("dDiv", [(7.5, 2.5), (1.0, 0.0), (-1.0, -0.0), (-0.0, 5.0), (0.1, 0.3)])
    def test_positive_float_comparisons_nan_signed_zero(self):
        for fn, op in FCOPS.items():
            for a, b in CMPVALS: self.probe(fn, fb(a), fb(b), int(op(fv(fb(a)), fv(fb(b)))))
    def test_positive_double_comparisons_nan_signed_zero(self):
        for fn, op in DCOPS.items():
            for a, b in CMPVALS: self.probe(fn, db(a), db(b), int(op(a, b)))
    def test_positive_signed_int_conversions(self):
        for x in (0, 1, -1, 16777215, 16777217, 16777219, -16777217, MAX, MIN): self.probe("i2f", x, fb(float(x)))
        for x in (0, 1, -1, 9007199254740992, 9007199254740993, 9007199254740995, -9007199254740993, MAX, MIN): self.probe("i2d", x, db(float(x)))
        for x in (3.99, -3.99, -0.0, 0.0, NAN, INF, -INF, 1e30, -1e30, 9223372036854775807.0, -9223372036854775808.0): self.probe("d2i", db(x), d2l(x))
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        for src, mod in zip(ILLS, ("IllMod.hs", "IllConv.hs")):
            (self.cwd / mod).write_text(src, encoding="utf-8"); self.compile(mod, ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Float# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar"); self.compile("FloatMod.hs", "FloatMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "floats.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/FloatMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("FloatProbe", "absent"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)


if __name__ == "__main__":
    unittest.main()
