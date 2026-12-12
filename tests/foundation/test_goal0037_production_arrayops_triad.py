#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (primlive42): bootapp-flow production harness (GHC_JVM_PRODUCTION_BOOT_JAR,
--boot-archive --boot-jar) for compareByteArrays#, indexInt16Array#/writeInt16Array#,
writeWord8ArrayAsWord64#/readWord8ArrayAsWord64# in real runRW#, Int# via ghcjvm.rts.Main.
Regression: those primops end to end. Positive (+): unsigned memcmp sign (equal/less/greater
via entry byte0), Int16 sign extension (-1234), LE cross-byte Int16 (0x34,0x12 -> 4660), Word64
read-back equality at byte offsets 0, 1, 7. Negative (-): ill-typed args refused, no jar;
out-of-range Int16 index fails nonzero."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
V64 = 72623859790382856  # 0x0102030405060708; little-endian bytes 8,7,6,5,4,3,2,1
WANT64 = f"(int64ToWord64# (intToInt64# {V64}#))"
def build_hs():
    p, cur, n = [], ["s0"], [0]
    def bind(expr, pat):
        n[0] += 1; ns = f"s{n[0]}"
        p.append(f"case {expr(cur[0])} of {pat.replace('@', ns)} -> "); cur[0] = ns
    def new(v): bind(lambda o: f"newByteArray# 16# {o}", f"(# @, {v} #)")
    def w8(v, off, val): bind(lambda o: f"writeWord8Array# {v} {off}# (wordToWord8# (int2Word# {val})) {o}", "@")
    def freeze(v, fv): bind(lambda o: f"unsafeFreezeByteArray# {v} {o}", f"(# @, {fv} #)")
    def filled(v, fv, byte0):
        new(v); w8(v, 0, byte0)
        for i, val in enumerate((20, 30, 40, 50, 60, 70, 80), 1):
            w8(v, i, f"{val}#")
        if v == "a":
            bind(lambda o: f"writeInt16Array# a 4# (intToInt16# (-1234#)) {o}", "@")
        freeze(v, fv)
    filled("a", "fa", "x")
    filled("b", "fb", "x"); filled("c", "fc", "(x -# 1#)")
    new("g"); w8("g", 6, "52#"); w8("g", 7, "18#"); freeze("g", "fg")
    new("e"); bind(lambda o: f"writeWord8ArrayAsWord64# e 0# {WANT64} {o}", "@")
    bind(lambda o: "readWord8ArrayAsWord64# e 0# " + o, "(# @, w0 #)")
    for v, off, w in (("f1", 1, "w1"), ("f7", 7, "w7")):
        new(v)
        for i, b in enumerate((8, 7, 6, 5, 4, 3, 2, 1)):
            w8(v, off + i, f"{b}#")
        bind(lambda o, v=v, off=off: f"readWord8ArrayAsWord64# {v} {off}# {o}", f"(# @, {w} #)")
    def eq(w):
        return f"eqWord# (word64ToWord# {w}) (word64ToWord# {WANT64})"
    terms = ["sgn (compareByteArrays# fa 0# fb 0# 8#)",
             eq("w0") + " *# 10#", eq("w1") + " *# 100#", eq("w7") + " *# 1000#",
             "int16ToInt# (indexInt16Array# fa 4#) *# 10000#",
             "int16ToInt# (indexInt16Array# fg 3#) *# 1000000000#",
             "sgn (compareByteArrays# fa 0# fc 0# 8#) *# 10000000000000#",
             "sgn (compareByteArrays# fc 0# fa 0# 8#) *# 100000000000000#"]
    total = " +# ".join(f"({term})" for term in terms)
    p.append(f"(# {cur[0]}, {total} #)")
    body = "".join(p)
    return ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule Arrays42 where\n"
      "import GHC.Exts (Int#, State#, runRW#, newByteArray#, writeWord8Array#, writeInt16Array#,\n"
      " unsafeFreezeByteArray#, compareByteArrays#, indexInt16Array#, writeWord8ArrayAsWord64#,\n"
      " readWord8ArrayAsWord64#, wordToWord8#, int2Word#, intToInt16#, int16ToInt#, int64ToWord64#, intToInt64#,\n"
      " word64ToWord#, eqWord#, (+#), (*#), (-#), (>#), (<#))\n"
      "{-# NOINLINE sgn #-}\nsgn :: Int# -> Int#\nsgn c = (c ># 0#) -# (c <# 0#)\n"
      "{-# NOINLINE go #-}\ngo :: Int# -> State# s -> (# State# s, Int# #)\n"
      f"go x s0 = {body}\n"
      "{-# NOINLINE entry #-}\nentry :: Int# -> Int#\nentry x = case runRW# (go x) of (# _, y #) -> y\n")

def _mod(name, body):
    return ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule " + name + " where\n"
      "import GHC.Exts (Int#, State#, runRW#, newByteArray#, writeInt16Array#, writeWord8ArrayAsWord64#, indexInt16Array#, unsafeFreezeByteArray#, int16ToInt#)\n"
      "entry :: Int# -> Int#\nentry x = case runRW# (\\s0 -> " + body + ") of (# _, y #) -> y\n")
ILL16 = _mod("Ill16", "case newByteArray# 16# s0 of (# s1, a #) -> case writeInt16Array# a 0# 5# s1 of s2 -> (# s2, x #)")
ILL64 = _mod("Ill64", "case newByteArray# 16# s0 of (# s1, a #) -> case writeWord8ArrayAsWord64# a 0# 5# s1 of s2 -> (# s2, x #)")
BADIDX = _mod("BadIdx", "case newByteArray# 16# s0 of (# s1, a #) -> case unsafeFreezeByteArray# a s1 of (# s2, fa #) -> (# s2, int16ToInt# (indexInt16Array# fa 8#) #)")

def expected(x):
    a = [x & 0xFF, 20, 30, 40, 50, 60, 70, 80]; c = [(x - 1) & 0xFF, *a[1:]]
    def cmp(p, q):
        return next(((u > v) - (u < v) for u, v in zip(p, q) if u != v), 0)
    return (cmp(a, a) + 10 + 100 + 1000 - 1234 * 10000 + 0x1234 * 10**9
            + cmp(a, c) * 10**13 + cmp(c, a) * 10**14)

class ProductionArraysPrimlive42TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-primlive42-"); cls.addClassCleanup(tmp.cleanup); cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Arrays42.hs").write_text(build_hs(), encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)  # shims
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("Arrays42.hs")
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/Arrays42.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in jar.namelist()))
            self.assertIn("entry", [r["id"]["name"] for r in json.loads(jar.read("hs/main/Arrays42.link.json"))["bindings"] if r["kind"] == "function"])
        self.assertIn("LOADER-OK hs/main/Arrays42", self.java("LoaderProbe", "app.jar", "hs/main/Arrays42"))

    def compile(self, *inputs, ok=True, out="app.jar", env=None):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "--boot-jar", "boot.jar", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=env or self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, *args):
        res = self.java_raw(*args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def run_entry(self, x, jar="app.jar", entry="Arrays42.entry"):
        return self.java_raw("ghcjvm.rts.Main", "--boot-jar", "boot.jar", jar, entry, str(x))
    def test_regression_primops_in_runRW_end_to_end(self):
        res = self.run_entry(10); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); self.assertEqual(res.stdout.decode().strip(), str(expected(10)))

    def test_positive_compare_sign_and_cross_byte_exact(self):
        for x in (0, 1, 9, 10, 127, 255, -1, 256):
            with self.subTest(x=x):
                res = self.run_entry(x)
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
                self.assertEqual(res.stdout.decode().strip(), str(expected(x)))

    def test_negative_illtyped_refused_and_invalid_index_fails(self):
        for src, mod, out in ((ILL16, "Ill16.hs", "ill16.jar"), (ILL64, "Ill64.hs", "ill64.jar")):
            (self.cwd / mod).write_text(src, encoding="utf-8"); self.compile(mod, ok=False, out=out)
        (self.cwd / "BadIdx.hs").write_text(BADIDX, encoding="utf-8"); self.compile("BadIdx.hs", ok=True, out="badidx.jar")
        res = self.run_entry(0, jar="badidx.jar", entry="BadIdx.entry"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotEqual(res.stdout.decode().strip(), str(expected(0)))
if __name__ == "__main__":
    unittest.main()
