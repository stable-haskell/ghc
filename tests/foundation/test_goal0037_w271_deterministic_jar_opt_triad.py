#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s9d deterministic-jar/-O-level triad (INV-TEST-004).
Regression: jar bytes followed input module/entry order (permuted resume
or .hs order -> different bytes); -O0/-O2 fell through as inert GHC
passthrough, so --opt-mstg selection was not driven by the level.
Positive (+): repeated/permuted builds byte-identical, manifest first,
all ZIP stamps fixed 1980-01-01, java -Xverify:all prints 42 at -O0/-O1/-O2.
Negative (-): -O3/-O9/--opt-mstg=O3/--opt-mstg= refuse, no jar written.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w271-s9d", ROOT / ".build/w271-s9d/driver", ROOT / ".build/w271-s9d/obj"
LINKER, DRIVER = ROOT / "native-hs/mstg/PureJvmBootLinker.hs", ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"
OWNED = [LINKER, DRIVER, ROOT / "native-hs/mstg/InTreeMstgPipeline.hs"]
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
LIB = ("module Lib where\ndata Tree = Leaf | Node Tree Int Tree\n"
       "{-# NOINLINE sumTree #-}\nsumTree :: Tree -> Int\nsumTree Leaf = 0\nsumTree (Node l x r) = sumTree l + x + sumTree r\n"
       "{-# NOINLINE addN #-}\naddN :: Int -> Int -> Int\naddN n m = n + m\n"
       "{-# NOINLINE sampleTree #-}\nsampleTree :: Tree\nsampleTree = Node (Node Leaf 1 Leaf) 2 (Node Leaf 3 Leaf)\n")
MAIN = ("module Main where\nimport Lib\n{-# NOINLINE entry #-}\nentry :: Int\nentry = sumTree sampleTree + addN 20 16\nmain :: IO ()\nmain = print entry\n")
def run(cmd, cwd, timeout=600, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> str:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp:
        return libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns",
                "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(DRIVER), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return libdir
class DeterministicJarOptTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w271-s9d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.src = cls.work / "src"; cls.src.mkdir()
        (cls.src / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.src / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.bm = cls.work / "bm"; cls.bm.mkdir()
        proc, jar = cls.drive("hs", ["--entry", "entry", "--bmstg-out", str(cls.bm), "-o", str(cls.work / "hs.jar"), "Lib.hs", "Main.hs"], cls.src)
        assert proc.returncode == 0 and jar.is_file(), (proc.stdout + proc.stderr)[-2000:]
        cls.lib_bm, cls.main_bm = str(cls.bm / "Lib.bmstg"), str(cls.bm / "Main.bmstg")
    @classmethod
    def drive(cls, tag, args, cwd):
        out = cls.work / f"{tag}.jar"
        proc = run([str(BIN), "--work-dir", str(cls.work / f"wd-{tag}"), "--ghc-libdir", cls.libdir, "--no-dmstg-lint", *args], cwd, timeout=600)
        return proc, out
    def resume(self, tag, extra, files=None):
        files = files or [self.lib_bm, self.main_bm]
        return self.drive(tag, ["--entry", "entry", "-x", "bmstg", *extra, "-o", str(self.work / f"{tag}.jar"), *files], self.work)
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def assert_canonical(self, jar: Path) -> None:
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist()
            self.assertEqual(names[0], "META-INF/MANIFEST.MF"); self.assertEqual(names[1:], sorted(names[1:]))
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            for info in zf.infolist():
                self.assertEqual(info.date_time, (1980, 1, 1, 0, 0, 0), info.filename)
                self.assertEqual(info.compress_type, zipfile.ZIP_STORED, info.filename)
    def test_regression_permuted_order_byte_identical(self) -> None:
        p1, j1 = self.drive("perm-hs", ["--entry", "entry", "-o", str(self.work / "perm-hs.jar"), "Main.hs", "Lib.hs"], self.src)
        self.assertEqual(p1.returncode, 0, (p1.stdout + p1.stderr)[-2000:])
        p2, j2 = self.resume("perm-ir", ["-O1"], [self.main_bm, self.lib_bm])
        self.assertEqual(p2.returncode, 0, (p2.stdout + p2.stderr)[-2000:])
        p3, j3 = self.resume("perm-ir2", ["-O1"])
        self.assertEqual(p3.returncode, 0, (p3.stdout + p3.stderr)[-2000:])
        self.assertEqual(j1.read_bytes(), j2.read_bytes()); self.assertEqual(j2.read_bytes(), j3.read_bytes())
        self.assert_canonical(j1)
    def test_positive_opt_levels_run(self) -> None:
        for tag, extra in (("o0", ["-O0"]), ("o1", ["-O1"]), ("o2", ["-O2"]), ("o2b", ["--opt-mstg=O2"]), ("o1b", ["--opt-mstg=all"]), ("o0b", ["--opt-mstg=none"])):
            with self.subTest(level=tag):
                proc, jar = self.resume(tag, extra)
                self.assertEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-1500:]))
                self.assertEqual(self.java_out(jar), "42"); self.assert_canonical(jar)
        _, o2 = self.resume("o2r", ["-O2"]); _, o2b = self.resume("o2s", ["-O2"])
        self.assertEqual(o2.read_bytes(), o2b.read_bytes())
        src = LINKER.read_text(encoding="utf-8") + DRIVER.read_text(encoding="utf-8")
        for needle in ("canonicaliseJarBytes", "writeJarWithManifestRaw", "optLevelPasses", '"-O0"', '"-O1"', '"-O2"'):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_bad_opt_level_no_jar(self) -> None:
        for tag, extra in (("bad-o3", ["-O3"]), ("bad-o9", ["-O9"]), ("bad-m3", ["--opt-mstg=O3"]), ("bad-empty", ["--opt-mstg="])):
            with self.subTest(case=tag):
                proc, jar = self.resume(tag, extra)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on refusal")
if __name__ == "__main__":
    unittest.main()
