#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w279-s8c): in-process JVM boot-207 representative smoke triad.

Regression: a program exercising the real boot-archive modules
``Data.List`` (``foldl'``), ``Data.Maybe`` (``fromMaybe``, ``catMaybes``)
and ``Data.Either`` (``either``, ``rights``) end-to-end through
``InTreeMstgPipeline``/``InTreeMstgDriverMain`` -- strict
(``strength-reduce`` turned ``(* 2)`` into a mislowered JVM shift:
``eitherScore (Left 3)`` ran to 0 instead of 6)
``-Wall -Werror`` build, poisoned PATH (zero subprocess), jar run --
did not reach a verified runnable jar. Positive: the jar prints the
native GHC result twice (fresh ``.hs`` compile and ``.bmstg`` resume);
``Loader.check`` (via ``cached_javac``) classifies every class (only
the boot-linker superclass rejects) and ``java -Xverify:all`` runs.
Negative: bad entry, missing input, missing
home unit, and a corrupt jar all fail closed with no jar / rejected.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w279-s8c", ROOT / ".build/w279-s8c/driver", ROOT / ".build/w279-s8c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
STRICT = ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
LIB = ("module Lib where\n"
       "import Data.List (foldl')\n"
       "import Data.Maybe (fromMaybe, catMaybes)\n"
       "import Data.Either (either, rights)\n"
       "{-# NOINLINE total #-}\ntotal :: [Int] -> Int\ntotal = foldl' (+) 0\n"
       "{-# NOINLINE pick #-}\npick :: Maybe Int -> Int\npick = fromMaybe 41\n"
       "{-# NOINLINE maybeTotal #-}\nmaybeTotal :: [Maybe Int] -> Int\nmaybeTotal = foldl' (+) 0 . catMaybes\n"
       "{-# NOINLINE eitherScore #-}\neitherScore :: Either Int Int -> Int\neitherScore = either (* 2) (+ 1)\n"
       "{-# NOINLINE rightsTotal #-}\nrightsTotal :: [Either Int Int] -> Int\nrightsTotal = foldl' (+) 0 . rights\n")
MAIN = ("module Main where\n"
        "import Lib (eitherScore, maybeTotal, pick, rightsTotal, total)\n"
        "{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = total [1, 2, 3] + pick Nothing + maybeTotal [Just 3, Nothing, Just 4] + eitherScore (Right 20) + eitherScore (Left 3) + rightsTotal [Right 5, Left 100, Right 6]\n"
        "main :: IO ()\nmain = print entry\n")
EXPECTED = "92"
PROBE = ("import ghcjvm.rts.Loader; import java.util.zip.ZipFile;\n"
         "public class LoaderProbe {\n"
         "  public static void main(String[] a) throws Exception { int ok = 0, rej = 0;\n"
         "    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(\".class\")) { continue; } String in = e.getName().substring(0, e.getName().length() - 6); try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; System.out.println(\"LOADER-REJECT \" + in + \": \" + r.getMessage()); } } }\n"
         "    System.out.println(\"LOADER-PROBE ok=\" + ok + \" rejected=\" + rej); } }\n")
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    cands = [os.environ.get("PINNED_GHC") or "", hits[-1] if hits else "", shutil.which("ghc") or ""]
    for c in cands:
        if c and "9.14" in run([c, "--version"], ROOT, 60).stdout: return c
    return next((c for c in cands if c and Path(c).is_file()), "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", *STRICT, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class InProcJvm207BootSmokeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-s8c-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            s = cls.shims / tool; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcdir = cls.work / "src"; cls.srcdir.mkdir()
        (cls.srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.bmdir = cls.work / "bmstg"
        cls.hsproc, cls.jar = cls.drive("hs", ["--ghc-libdir", cls.libdir, "--entry", "entry", "--bmstg-out", str(cls.bmdir), "-o", "hs.jar", "Lib.hs", "Main.hs"], cls.srcdir)
        nat = run([cls.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(cls.work / "native")], cls.srcdir, timeout=300); assert nat.returncode == 0, nat.stderr[-1000:]
        cls.expected = run([str(cls.work / "native")], cls.work, timeout=60).stdout.strip(); assert cls.expected == EXPECTED, cls.expected
    @classmethod
    def drive(cls, tag: str, args: list[str], cwd: Path):
        out = cls.work / f"{tag}.jar"; fixed = [str(out) if a.endswith(".jar") else a for a in args]
        return run([str(cls.bin), "--work-dir", str(cls.work / f"wd-{tag}"), "--no-dmstg-lint", *fixed], cwd, timeout=900, env=cls.env), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=180)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def loader_probe(self, jar: Path) -> str:
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=180)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:]); return probe.stdout
    def test_regression_boot207_e2e_jar(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process link")
        self.assertEqual(self.java_out(self.jar), self.expected)
        self.assertTrue((self.bmdir / "Lib.bmstg").is_file() and (self.bmdir / "Main.bmstg").is_file())
        proc, jar = self.drive("resume", ["-x", "bmstg", "-o", "resume.jar", str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")], self.work)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), self.expected)
    def test_positive_loadercheck_xverify_all(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm" + "/compiler/", owned.read_text(encoding="utf-8"))
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            classes = [n for n in zf.namelist() if n.endswith(".class")]; self.assertTrue(classes)
            for name in classes:
                data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        out = self.loader_probe(self.jar)
        for ln in out.splitlines():
            if ln.startswith("LOADER-REJECT"): self.assertIn("superclass must be ghcjvm/rts/Code", ln)
        line = next(ln for ln in out.splitlines() if ln.startswith("LOADER-PROBE"))
        ok = int(line.split("ok=")[1].split()[0]); rej = int(line.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, len(classes))
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = {"bad-entry": (["--ghc-libdir", self.libdir, "--entry", "nopeEntry", "-o", "bad-entry.jar", "Lib.hs", "Main.hs"], self.srcdir),
                 "missing-input": (["--ghc-libdir", self.libdir, "-o", "missing-input.jar", "Lib.hs", "Nope.hs"], self.srcdir),
                 "missing-unit": (["--entry", "entry", "-x", "bmstg", "-o", "missing-unit.jar", str(self.bmdir / "Main.bmstg")], self.work)}
        for tag, (args, cwd) in cases.items():
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, args, cwd)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
        bad = self.work / "corrupt.jar"; bad.write_bytes(bytes(self.jar.read_bytes()[:64] + b"\xff\xff" + self.jar.read_bytes()[66:]))
        out = run([self.java, "-Xverify:all", "-jar", str(bad)], self.work, timeout=120)
        self.assertNotEqual(out.returncode, 0, out.stdout[-500:])
if __name__ == "__main__":
    unittest.main()
