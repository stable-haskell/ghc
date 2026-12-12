#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (livepairs): production quotRemInt#/quotRemWord#/addIntC#/
subIntC# and bare popCnt#/clz#/ctz# through real CLI + Loader.check +
Dispatcher. Regression: no such coverage. Positive (+): both ordered
w[] lanes distinguishable (signed/unsigned truncating division,
signed-overflow flag 0/1 at 64-bit edges, bit counts at 0/MIN).
Negative (-): MIN/-1 exact fault with lanes left at inputs, zero
divisor raises, ill-typed refuse with no jar, truncated jar rejected
by Loader, absent binding missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
_PAIR = "Int# -> Int# -> (# Int#, Int# #)"; _WORDPAIR = "Word# -> Word# -> (# Word#, Word# #)"
HS_SPECS = [("qrWide", "Word# -> " + _WORDPAIR, "hi lo d = quotRemWord2# hi lo d"), ("qrIntTail", _PAIR, "x y = quotRemInt# x y"), ("qrIntCase", _PAIR, "x y = case quotRemInt# x y of (# q, r #) -> (# q, r #)"),
 ("qrWordCase", _WORDPAIR, "x y = case quotRemWord# x y of (# q, r #) -> (# q, r #)"), ("addIntCTail", _PAIR, "x y = addIntC# x y"),
 ("addIntCCase", _PAIR, "x y = case addIntC# x y of (# r, c #) -> (# r, c #)"), ("subIntCCase", _PAIR, "x y = case subIntC# x y of (# r, c #) -> (# r, c #)"),
 ("popCntW", "Word# -> Word#", "x = popCnt# x"), ("clzW", "Word# -> Word#", "x = clz# x"), ("ctzW", "Word# -> Word#", "x = ctz# x")]
HS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule PairMod where\n"
      "import GHC.Prim (Int#, Word#, quotRemInt#, quotRemWord#, quotRemWord2#, addIntC#, subIntC#, popCnt#, clz#, ctz#)\n"
      + "".join(f"{{-# NOINLINE {n} #-}}\n{n} :: {t}\n{n} {b}\n" for n, t, b in HS_SPECS))
ILLS = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllMod where\nimport GHC.Prim (Int#, Word#, quotRemWord#)\nbad :: Int# -> Int# -> (# Word#, Word# #)\nbad x y = quotRemWord# x y\n", "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule IllArity where\nimport GHC.Prim (Int#, addIntC#)\nbad :: Int# -> (# Int#, Int# #)\nbad x = addIntC# x\n")
PROBE_JAVA = """
import ghcjvm.rts.*;
public class PairProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber(Info info, int wr) { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); f.pushInfo(Stop.frame(wr, 0)); f.next = info; return f; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.PairMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null; for (int k = 0; k < 10; ++k) { Info i = code.info(k); if (i != null && ("PairMod." + a[0].replace("z", "zz")).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING PairMod." + a[0]);
    switch (a[0]) {
      case "qrWide" -> {
        ck(info.wordArgs == 3 && info.refArgs == 0 && info.formalArity == 3, "wide pair info");
        Fiber f = fiber(info, 2);
        for (int i = 0; i < 3; ++i) f.w[i] = Long.parseUnsignedLong(a[i + 1]);
        int status = Dispatcher.run(f);
        if (a.length == 4) ck(status == Abi.FAULT, "invalid quotient accepted");
        else {
          ck(status == Abi.DONE, "wide division failed");
          ck(f.w[0] == Long.parseUnsignedLong(a[4]), "wide quotient " + Long.toUnsignedString(f.w[0]));
          ck(f.w[1] == Long.parseUnsignedLong(a[5]), "wide remainder " + Long.toUnsignedString(f.w[1]));
        }
      }
      case "qrIntTail", "qrIntCase", "qrWordCase", "addIntCTail", "addIntCCase", "subIntCCase" -> {
        ck(info.wordArgs == 2 && info.refArgs == 0 && info.formalArity == 2, "pair info");
        Fiber f = fiber(info, 2); f.w[0] = Long.parseLong(a[1]); f.w[1] = Long.parseLong(a[2]);
        if (a.length > 5) { boolean raised = false;
          try { raised = Dispatcher.run(f) == Abi.FAULT; } catch (ArithmeticException e) { ck("/ by zero".equals(e.getMessage()), "zero msg: " + e.getMessage()); raised = true; }
          ck(raised, "zero divisor not raised"); }
        else if (a.length == 4 && a[3].equals("fault")) { ck(Dispatcher.run(f) == Abi.FAULT, "overflow rc");
          ck("quotRemInt#: signed quotient overflow".equals(f.faultMessage()), "overflow msg");
          ck(f.w[0] == Long.parseLong(a[1]) && f.w[1] == Long.parseLong(a[2]), "fault stored a lane"); }
        else { ck(Dispatcher.run(f) == Abi.DONE, "pair DONE");
          ck(f.w[0] == Long.parseLong(a[3]), "lane0 " + f.w[0] + " want " + a[3]);
          ck(f.w[1] == Long.parseLong(a[4]), "lane1 " + f.w[1] + " want " + a[4]); } }
      case "popCntW", "clzW", "ctzW" -> {
        ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 1, "bitcnt info");
        Fiber f = fiber(info, 1); f.w[0] = Long.parseLong(a[1]);
        ck(Dispatcher.run(f) == Abi.DONE, "bitcnt DONE"); ck(f.w[0] == Long.parseLong(a[2]), "bitcnt " + f.w[0] + " want " + a[2]); }
      default -> throw new AssertionError("INFO-MISSING PairMod." + a[0]);
    } System.out.println("PAIR-OK " + a[0]);
  }
}
"""
MAX, MIN, U64 = 9223372036854775807, -9223372036854775808, 18446744073709551615


def wrap(n): return ((n - MIN) % (U64 + 1)) + MIN

def trunc_qr(x, y):
    q = abs(x) // abs(y); q = -q if (x < 0) != (y < 0) else q; return q, x - q * y

def carry(x, y, sub):
    want = x - y if sub else x + y; return wrap(want), int(wrap(want) != want)

class LivePairsTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-livepairs-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "PairMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "PairProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "PairProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("PairMod.hs")
        with zipfile.ZipFile(cls.cwd / "pairs.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/PairMod.class"])
            rows = json.loads(jar.read("hs/main/PairMod.link.json"))["bindings"]
            self.assertCountEqual([r["id"]["name"] for r in rows if r["kind"] == "function"], ["qrWide", "qrIntTail", "qrIntCase", "qrWordCase", "addIntCTail", "addIntCCase", "subIntCCase", "popCntW", "clzW", "ctzW"])
            self.assertIn("LOADER-OK hs/main/PairMod", self.java("LoaderProbe", "pairs.jar", "hs/main/PairMod"))

    def compile(self, *inputs, ok=True, out="pairs.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:pairs.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def pair(self, fn, x, y, want):
        self.assertNotEqual(want[0], want[1], f"{fn}{x},{y}: lanes not distinguishable")
        self.assertEqual(self.java("PairProbe", fn, str(x), str(y), str(want[0]), str(want[1])).strip(), f"PAIR-OK {fn}")

    def test_wide_word_division(self):
        # With the high bit of the remainder set, comparison after shifting
        # alone loses the carry and can skip a required subtraction.
        top = (1 << 64) - 1
        for hi, lo, d in ((1 << 63, 0, top), (top - 1, top, top),
                          (1, 0, 3), (0, top, 7), (35, 123, 97)):
            q, r = divmod((hi << 64) | lo, d)
            self.java("PairProbe", "qrWide", *map(str, (hi, lo, d, q, r)))
        for bad in ((0, 0, 0), (23, 7, 23), (top, 3, 11)):
            self.java("PairProbe", "qrWide", *map(str, bad))

    def test_regression_quotrem_truncating_both_paths(self):
        for fn in ("qrIntTail", "qrIntCase"):
            for x, y in [(-7, 2), (7, -2), (-7, -2), (100, 7), (MIN, 1), (MIN, 2), (MAX, -1), (MAX, MAX)]: self.pair(fn, x, y, trunc_qr(x, y))

    def test_positive_quotremword_unsigned_and_carry_flags(self):
        for x, y in ((U64, 2), (U64, U64), (1 << 63, 3), (MAX, 10), (5, 9)): self.pair("qrWordCase", wrap(x), wrap(y), (wrap(x // y), wrap(x % y)))
        for fn in ("addIntCTail", "addIntCCase"):
            for x, y in ((MAX, 1), (MIN, -1), (MIN, MIN), (MAX, MAX), (5, 7), (-5, 3)): self.pair(fn, x, y, carry(x, y, False))
        for x, y in ((MIN, 1), (MAX, -1), (MAX, MIN), (5, 7), (-5, 3), (0, MIN)): self.pair("subIntCCase", x, y, carry(x, y, True))

    def test_positive_bitcount_edges(self):
        for bits in (0, 1, MIN, MAX, -1, 6148914691236517205):
            u = bits & U64
            self.java("PairProbe", "popCntW", str(bits), str(bin(u).count("1")))
            self.java("PairProbe", "clzW", str(bits), str(64 - u.bit_length() if u else 64))
            self.java("PairProbe", "ctzW", str(bits), str((u & -u).bit_length() - 1 if u else 64))

    def test_negative_min_overflow_and_zero_divisor_fault(self):
        self.assertEqual(self.java("PairProbe", "qrIntCase", str(MIN), "-1", "fault").strip(), "PAIR-OK qrIntCase")
        self.assertEqual(self.java("PairProbe", "qrIntTail", str(MIN), "-1", "fault").strip(), "PAIR-OK qrIntTail")
        self.assertEqual(self.java("PairProbe", "qrIntCase", "5", "0", "x", "y", "zero").strip(), "PAIR-OK qrIntCase")

    def test_negative_illtyped_malformed_and_truncated_refused(self):
        for src, mod in zip(ILLS, ("IllMod.hs", "IllArity.hs")):
            (self.cwd / mod).write_text(src, encoding="utf-8"); self.compile(mod, ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar"); self.compile("PairMod.hs", "PairMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "pairs.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/PairMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("PairProbe", "absent"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)


if __name__ == "__main__":
    unittest.main()
