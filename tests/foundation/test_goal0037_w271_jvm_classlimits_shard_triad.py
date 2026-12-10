#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w271-s9c): MstgToJvmClass ClassLimits parity triad.
Stage-1 Codegen.ldcInt folds small ints to iconst/bipush/sipush (zero pool
entries); ClassLimits caps pool/methods/code at 65535 with sharded emission.
Regression: addIntC# lane emitted OLdcInt 32 (CpInt+ldc); 4000-bind chunks
ignored per-bind reference cost. Positive: real .hs -> jar runs under
-Xverify:all, javap shows bipush 42/32 + sipush 1000/-1000, no small-int
pool Integers, 4500-bind module shards to $C1/$C2 under caps (ClassFile
audit via cached_javac). Negative: unknown entry fails closed, no jar.
"""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w271-s9c", ROOT / ".build/w271-s9c/driver", ROOT / ".build/w271-s9c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in
         ("MstgToJvmClass.hs", "PureJvmBootLinker.hs", "InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
SMALL = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule Main where\nimport GHC.Exts (addIntC#, Int(I#))\n"
         "{-# NOINLINE f42 #-}\nf42 :: Int\nf42 = 42\n"
         "{-# NOINLINE f1000 #-}\nf1000 :: Int\nf1000 = 1000\n"
         "{-# NOINLINE fm1000 #-}\nfm1000 :: Int\nfm1000 = -1000\n"
         "{-# NOINLINE fbig #-}\nfbig :: Int\nfbig = 70000\n"
         "{-# NOINLINE fneg #-}\nfneg :: Int\nfneg = -129\n"
         "{-# NOINLINE sumLane #-}\nsumLane :: Int -> Int -> Int\n"
         "sumLane a b = case a of I# x -> case b of I# y -> "
         "case addIntC# x y of (# c, s #) -> I# c + I# s\n"
         "{-# NOINLINE carrySum #-}\ncarrySum :: Int\ncarrySum = sumLane 2000000000 100000000\n"
         "entry :: Int\nentry = f42 + f1000 + fm1000 + fbig + fneg + carrySum\n"
         "main :: IO ()\nmain = print entry\n")
NPART = 4500
AUDIT = ("import java.util.zip.ZipFile;\nimport java.lang.classfile.ClassFile;\n"
         "public class ClassLimitAudit {\n"
         "  public static void main(String[] a) throws Exception {\n"
         "    try (ZipFile zf = new ZipFile(a[0])) {\n"
         "      var es = zf.entries();\n"
         "      while (es.hasMoreElements()) {\n"
         "        var e = es.nextElement();\n"
         '        if (!e.getName().endsWith(".class")) { continue; }\n'
         "        var m = ClassFile.of().parse(zf.getInputStream(e).readAllBytes());\n"
         '        System.out.println("AUDIT " + e.getName() + " pool=" + m.constantPool().size()\n'
         '            + " methods=" + m.methods().size());\n'
         "      }\n    }\n  }\n}\n")
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
def run(cmd, cwd, timeout=600, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    cand = Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
    assert (cand / "javap").is_file(), "JDK 25 (java+javap) not found"
    return cand
def build_driver() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp:
        return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts",
                "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}",
                *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main",
                str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"),
                "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class ClassLimitsShardTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w271-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_driver(); cls.jdk = find_jdk()
        cls.libdir = run([pinned_ghc(), "--print-libdir"], ROOT, timeout=60).stdout.strip()
        cls.src = cls.work / "src"; cls.src.mkdir()
        (cls.src / "Main.hs").write_text(SMALL, encoding="utf-8")
        cls.small_jar = cls.drive("small", cls.src, "entry")
        nat = run([pinned_ghc(), "-O1", "Main.hs", "-o", str(cls.work / "native")], cls.src, timeout=300)
        assert nat.returncode == 0, nat.stderr[-1000:]
        cls.expected = run([str(cls.work / "native")], cls.work, timeout=60).stdout.strip()
        big = cls.work / "big"; big.mkdir()
        binds = "".join("{-# NOINLINE f%d #-}\nf%d :: Int\nf%d = %d\n" % (i, i, i, i) for i in range(NPART))
        gbinds = "".join("{-# NOINLINE g%d #-}\ng%d :: Int\ng%d = %s\n" % (k, k, k, " + ".join("f%d" % i for i in range(10 * k, 10 * k + 10))) for k in range(NPART // 10))
        terms = ["g%d" % k for k in range(NPART // 10)]
        while len(terms) > 1:
            terms = ["(%s + %s)" % p for p in zip(terms[0::2], terms[1::2])] + terms[-1:] * (len(terms) % 2)
        (big / "Main.hs").write_text("module Main where\n" + binds + gbinds +
            "entry :: Int\nentry = " + terms[0] + "\nmain :: IO ()\nmain = print entry\n", encoding="utf-8")
        cls.big_jar = cls.drive("big", big, "entry")
    @classmethod
    def drive(cls, tag: str, srcdir: Path, entry: str) -> Path:
        jar = cls.work / f"{tag}.jar"
        proc = run([str(cls.bin), "--work-dir", str(cls.work / f"wd-{tag}"), "--no-dmstg-lint", "--no-verify-commute",
                    "--ghc-libdir", cls.libdir, "--entry", entry, "-o", str(jar), "Main.hs"], srcdir, timeout=900)
        assert proc.returncode == 0, (tag, proc.stdout[-1000:], proc.stderr[-1500:])
        return jar
    def javap_main(self, jar: Path) -> str:
        with zipfile.ZipFile(jar) as zf:
            manifest = zf.read("META-INF/MANIFEST.MF").decode()
            main = re.search(r"Main-Class:\s*(\S+)", manifest).group(1).replace(".", "/") + ".class"
            data = zf.read(main)
        clsfile = self.work / "MainClass.class"; clsfile.write_bytes(data)
        out = run([str(self.jdk / "javap"), "-v", "-c", str(clsfile)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout
    def test_positive_jars_verify_and_run(self) -> None:
        for jar, expected in ((self.small_jar, self.expected), (self.big_jar, str(NPART * (NPART - 1) // 2))):
            out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(jar)], self.work, timeout=180)
            self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_small_int_compactness(self) -> None:
        text = self.javap_main(self.small_jar)
        for pat in (r"bipush\s+42\b", r"bipush\s+32\b", r"sipush\s+1000\b", r"sipush\s+-1000\b", r"sipush\s+-129\b"):
            self.assertRegex(text, pat)
        ints = set(re.findall(r"= Integer\s+(-?\d+)", text))
        self.assertTrue("70000" in ints and ints.isdisjoint({"42", "32", "1000", "-1000", "-129"}), ints)
    def test_sharding_under_classlimits(self) -> None:
        with zipfile.ZipFile(self.big_jar) as zf:
            names = zf.namelist()
            self.assertTrue(any("$C1" in n for n in names), names[:8])
            self.assertTrue(any("$C2" in n for n in names), "4500 binds must reach a third shard class")
            for n in names:
                if n.endswith(".class"):
                    d = zf.read(n); self.assertEqual(d[:4], b"\xca\xfe\xba\xbe", n)
                    self.assertEqual(int.from_bytes(d[6:8], "big"), 69, n)
        src = BUILD / "ClassLimitAudit.java"; BUILD.mkdir(parents=True, exist_ok=True); src.write_text(AUDIT, encoding="utf-8")
        cp = cached_javac([src], javac_bin=str(self.jdk / "javac"))
        for jar in (self.small_jar, self.big_jar):
            out = run([str(self.jdk / "java"), "-cp", str(cp), "ClassLimitAudit", str(jar)], self.work, timeout=180)
            self.assertEqual(out.returncode, 0, out.stderr[-1000:])
            rows = [ln for ln in out.stdout.splitlines() if ln.startswith("AUDIT ")]
            self.assertTrue(rows)
            for ln in rows:
                pool, methods = int(re.search(r"pool=(\d+)", ln).group(1)), int(re.search(r"methods=(\d+)", ln).group(1))
                self.assertLessEqual(pool, 65535, ln); self.assertLessEqual(methods, 65535, ln)
    def test_negative_unknown_entry_no_jar(self) -> None:
        jar = self.work / "bad.jar"
        proc = run([str(self.bin), "--work-dir", str(self.work / "wd-bad"), "--no-dmstg-lint",
                    "--ghc-libdir", self.libdir, "--entry", "nopeEntry", "-o", str(jar), "Main.hs"], self.src, timeout=300)
        self.assertNotEqual(proc.returncode, 0); self.assertFalse(jar.exists())
if __name__ == "__main__":
    unittest.main()
