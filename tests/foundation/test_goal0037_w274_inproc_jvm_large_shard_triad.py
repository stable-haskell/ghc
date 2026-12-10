#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w274-s9c): >300-function module through InTreeMstgDriverMain.
Regression: 4500 nullary binds shard (w271) but arity>0 functions each add a
worker+Fun class and direct static calls; dense f_i bodies (24 helper calls
plus an f_{i+1} chain call) must shard by bindCost so no class breaches the
65535 pool/method/field caps and cross-shard direct calls verify.
Positive: 360 NOINLINE functions (60 helpers + 300 chained) compile in-process
to a jar printing the native-oracle sum under -Xverify:all, $C shards exist,
javap shows invokestatic into a $C owner, Loader.check classifies every class.
Negative: unknown entry fails closed with no jar.
"""
from __future__ import annotations
import glob, hashlib, os, re, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w274-s9c", ROOT / ".build/w274-s9c/driver", ROOT / ".build/w274-s9c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in
         ("MstgToJvmClass.hs", "PureJvmBootLinker.hs", "InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
NA, NF, FAN = 60, 300, 24
def gen_src() -> tuple[str, str]:
    lines = []
    for i in range(NA):
        lines.append("{-# NOINLINE a%d #-}\na%d :: Int -> Int\na%d x = x + %d" % (i, i, i, i))
    for i in range(NF):
        terms = ["x"] + ["a%d x" % ((i + 7 * k) % NA) for k in range(FAN)]
        if i + 1 < NF:
            terms.append("f%d x" % (i + 1))
        lines.append("{-# NOINLINE f%d #-}\nf%d :: Int -> Int\nf%d x = %s" % (i, i, i, " + ".join(terms)))
    src = "module Main where\n" + "\n".join(lines) + \
        "\nentry :: Int\nentry = f0 3\nmain :: IO ()\nmain = print entry\n"
    expected = str(sum(25 * 3 + sum((i + 7 * k) % NA for k in range(FAN)) for i in range(NF)))
    return src, expected
AUDIT = ("import ghcjvm.rts.Loader;\nimport java.lang.classfile.ClassFile;\nimport java.util.zip.ZipFile;\n"
         "public class ShardAudit {\n  public static void main(String[] a) throws Exception {\n"
         "    int ok = 0;\n    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();\n"
         "      while (es.hasMoreElements()) { var e = es.nextElement();\n"
         '        if (!e.getName().endsWith(".class")) { continue; }\n'
         "        byte[] b = zf.getInputStream(e).readAllBytes();\n"
         "        String in = e.getName().substring(0, e.getName().length() - 6);\n"
         "        try { Loader.check(in, in, b); } catch (Loader.Rejected r) { System.out.println(\"LOADER-REJECT \" + in + \": \" + r.getMessage()); }\n"
         "        var m = ClassFile.of().parse(b);\n"
         '        System.out.println("AUDIT " + e.getName() + " pool=" + m.constantPool().size()\n'
         '            + " methods=" + m.methods().size() + " fields=" + m.fields().size()); ok++; } }\n'
         '    System.out.println("AUDIT-OK " + ok); } }\n')
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
_SDK = "/Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk"
SYSROOT = ["-optc-isysroot", f"-optc{_SDK}", "-optl-isysroot", f"-optl{_SDK}"] if Path(_SDK).is_dir() else []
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
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns",
                "-Wincomplete-record-updates", *SYSROOT, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main",
                str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"),
                "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class LargeShardTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w274s9c-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.bin = build_driver(); cls.jdk = find_jdk()
        cls.libdir = run([pinned_ghc(), "--print-libdir"], ROOT, timeout=60).stdout.strip()
        cls.src = cls.work / "src"; cls.src.mkdir()
        text, cls.expected = gen_src(); (cls.src / "Main.hs").write_text(text, encoding="utf-8")
        nat = run([pinned_ghc(), "-O1", *SYSROOT, "Main.hs", "-o", str(cls.work / "native")], cls.src, timeout=600)
        assert nat.returncode == 0, nat.stderr[-1500:]
        cls.native_out = run([str(cls.work / "native")], cls.work, timeout=120).stdout.strip()
        cls.jar = cls.drive("big", "entry")
    @classmethod
    def drive(cls, tag: str, entry: str) -> Path:
        jar = cls.work / f"{tag}.jar"
        proc = run([str(cls.bin), "--work-dir", str(cls.work / f"wd-{tag}"), "--no-dmstg-lint", "--no-verify-commute",
                    "--ghc-libdir", cls.libdir, "--entry", entry, "-o", str(jar), "Main.hs"], cls.src, timeout=1200)
        assert proc.returncode == 0, (tag, proc.stdout[-1000:], proc.stderr[-2000:])
        return jar
    def test_positive_jar_matches_native_and_verifies(self) -> None:
        self.assertEqual(self.native_out, self.expected)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-jar", str(self.jar)], self.work, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:]); self.assertEqual(out.stdout.strip(), self.expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_shards_under_caps_and_loader_check(self) -> None:
        with zipfile.ZipFile(self.jar) as zf:
            names = [n for n in zf.namelist() if re.match(r"bridge/MainMain(\$C\d+)?\.class$", n)]
            shards = [n for n in names if "$C" in n]
            self.assertGreaterEqual(len(names), 3, zf.namelist()[:10])
            self.assertTrue(any("$C1" in n for n in names) and any("$C2" in n for n in names), names)
            blobs = {n: zf.read(n) for n in names}
            ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        for n, d in blobs.items():
            self.assertEqual(d[:4], b"\xca\xfe\xba\xbe", n); self.assertEqual(int.from_bytes(d[6:8], "big"), 69, n)
        src = BUILD / "ShardAudit.java"; BUILD.mkdir(parents=True, exist_ok=True); src.write_text(AUDIT, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src],
                          extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")),
                          javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ShardAudit", str(self.jar)], self.work, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + out.stdout[-500:])
        self.assertIn(f"AUDIT-OK {ncls}", out.stdout)
        for ln in out.stdout.splitlines():
            if ln.startswith("LOADER-REJECT "):
                self.assertIn("superclass must be ghcjvm/rts/Code", ln, ln)  # bridge gate, cf. w270
        main_methods = 0
        for ln in out.stdout.splitlines():
            if not ln.startswith("AUDIT "):
                continue
            pool, meth, fld = (int(re.search(p, ln).group(1)) for p in (r"pool=(\d+)", r"methods=(\d+)", r"fields=(\d+)"))
            for v in (pool, meth, fld):
                self.assertLessEqual(v, 65535, ln)
            if "bridge/Main" in ln:
                main_methods += meth
        self.assertGreater(main_methods, NA + NF, "every function worker must be present across shards")
        jd = self.work / "javap"; jd.mkdir(exist_ok=True); direct = False
        for n, d in blobs.items():
            f = jd / Path(n).name; f.write_bytes(d)
            out2 = run([str(self.jdk / "javap"), "-c", str(f)], jd, timeout=120)
            self.assertEqual(out2.returncode, 0, out2.stderr[-1000:])
            direct = direct or bool(re.search(r"invokestatic[^\n]*\$C\d+", out2.stdout))
        self.assertTrue(direct, "cross-shard direct static calls (runDirect analogue) missing")
    def test_negative_unknown_entry_no_jar(self) -> None:
        jar = self.work / "bad.jar"
        proc = run([str(self.bin), "--work-dir", str(self.work / "wd-bad"), "--no-dmstg-lint",
                    "--ghc-libdir", self.libdir, "--entry", "nopeEntry", "-o", str(jar), "Main.hs"], self.src, timeout=600)
        self.assertNotEqual(proc.returncode, 0); self.assertFalse(jar.exists())
if __name__ == "__main__":
    unittest.main()
