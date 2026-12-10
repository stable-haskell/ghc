#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w271-s9b): STG join/unboxed/nested-case triad.

Real .hs -> in-process driver -> jar. Shapes: nested StgCase (Bool case
whose arms are Int cases returning shared nullary tops, consumed by an
AlgAlt I# case in entry), unboxed tuple (# Int#, Int# #) via MultiAlt,
unboxed sum (# Int# | Int# | Int# #) tag+payload workers, and a local
tail loop (contify join). Positive: java -Xverify:all prints the native
result. Regression: single-call entry (f 0 True) links and prints, and
.bmstg resume reproduces the output. Negative: bad entry, corrupt
.bmstg, missing file fail closed with no jar.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w271-s9b", ROOT / ".build/w271-s9b/driver", ROOT / ".build/w271-s9b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
SRC = ("{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule Main where\n"
       "import GHC.Exts (Int#, Int(I#), (+#), (*#))\n"
       "{-# NOINLINE heavy #-}\nheavy :: Int -> Int\nheavy x = x*x+x\n"
       "{-# NOINLINE f #-}\nf :: Int -> Bool -> Int\nf n b = case b of\n"
       "  True -> case n of 0 -> heavy 1; _ -> heavy 2\n"
       "  False -> case n of 0 -> heavy 1; _ -> heavy 2\n"
       "{-# NOINLINE count #-}\ncount :: Int -> Int\ncount n = go n 0\n"
       "  where go k acc = case k of 0 -> acc; _ -> go (k-1) (acc+k)\n"
       "{-# NOINLINE pairScore #-}\npairScore :: (# Int#, Int# #) -> Int#\npairScore (# a, b #) = a *# b +# a\n"
       "{-# NOINLINE sumScore #-}\nsumScore :: (# Int# | Int# | Int# #) -> Int#\n"
       "sumScore (# x | | #) = x +# 1#\nsumScore (# | y | #) = y +# 2#\nsumScore (# | | z #) = z +# 3#\n"
       "{-# NOINLINE entry #-}\nentry :: Int\n"
       "entry = f 0 True + heavy 3 + f 7 False + count 5 + I# (pairScore (# 3#, 4# #)) + I# (sumScore (# | 10# | #))\n"
       "main :: IO ()\nmain = print entry\n")
ENTRY1 = SRC.replace("entry = f 0 True + heavy 3 + f 7 False + count 5 + I# (pairScore (# 3#, 4# #)) + I# (sumScore (# | 10# | #))",
                     "entry = f 0 True")
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp:
        return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class StgJoinUnboxedSumTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w271-jar-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc()
        cls.srcdir = cls.work / "src"; cls.srcdir.mkdir()
        (cls.srcdir / "Main.hs").write_text(SRC, encoding="utf-8")
        cls.bmdir = cls.work / "bmstg"; cls.mstgdir = cls.work / "mstg"
        cls.hsproc, cls.jar = cls.driver(cls, "hs", ["--ghc-libdir", cls.libdir, "--entry", "entry", "--bmstg-out", str(cls.bmdir), "--mstg-out", str(cls.mstgdir), "-o", "hs.jar", "Main.hs"], cls.srcdir)
    def driver(self, tag: str, args: list[str], cwd: Path):
        out = self.work / f"{tag}.jar"; fixed = [str(out) if a.endswith(".jar") else a for a in args]
        return run([str(self.bin), "--work-dir", str(self.work / f"wd-{tag}"), "--no-dmstg-lint", *fixed], cwd, timeout=600), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def native_out(self, src: str, tag: str) -> str:
        d = self.work / tag; d.mkdir(exist_ok=True); (d / "Main.hs").write_text(src, encoding="utf-8")
        nat = run([self.ghc, "-O1", "Main.hs", "-o", str(d / "native")], d, timeout=300)
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        return run([str(d / "native")], self.work, timeout=60).stdout.strip()
    def test_positive_hs_jar_unboxed_nested_join(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        expected = self.native_out(SRC, "nat-main"); self.assertEqual(expected, "62")
        self.assertEqual(self.java_out(self.jar), expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        mstg = (self.mstgdir / "Main.mstg").read_text(encoding="utf-8")
        # Unarised unboxed tuple: pairScore takes two bare int args;
        # unboxed sum: sumScore takes (tag, payload) word args and
        # dispatches on the tag through word2Int#.
        self.assertIn('(primop "word2Int#")', mstg); self.assertIn('"pairScore"', mstg)
    def test_regression_single_call_entry_and_bmstg_resume(self) -> None:
        self.assertEqual(self.native_out(ENTRY1, "nat-entry1"), "2")
        d = self.work / "src1"; d.mkdir(exist_ok=True); (d / "Main.hs").write_text(ENTRY1, encoding="utf-8")
        proc, jar = self.driver("entry1", ["--ghc-libdir", self.libdir, "--entry", "entry", "-o", "entry1.jar", "Main.hs"], d)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), "2")
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        proc, jar = self.driver("resume", ["--entry", "entry", "-x", "bmstg", "-o", "resume.jar", str(self.bmdir / "Main.bmstg")], self.work)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), "62")
    def test_negative_fail_closed_no_jar(self) -> None:
        corrupt = self.work / "Main-corrupt.bmstg"
        data = bytearray((self.bmdir / "Main.bmstg").read_bytes()); data[0] ^= 0xFF; corrupt.write_bytes(bytes(data))
        cases = {"bad-entry": ["--entry", "nopeEntry", "-o", "bad-entry.jar", str(self.bmdir / "Main.bmstg")],
                 "corrupt-bmstg": ["--entry", "entry", "-o", "corrupt-bmstg.jar", str(corrupt)],
                 "missing-file": ["--entry", "entry", "-o", "missing-file.jar", str(self.work / "Nope.bmstg")]}
        for tag, args in cases.items():
            with self.subTest(case=tag):
                proc, jar = self.driver(tag, args, self.work)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__":
    unittest.main()
