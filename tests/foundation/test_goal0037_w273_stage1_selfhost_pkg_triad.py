#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s5d: stage1 -> stage2 self-host package compile.

Regression: stage2 reused a stale dist-stage2 dir (not the claimed
clean rebuild), cabal.project.stage2 pinned -O1 only for ghcd, and
multi-module-check exercised only the stage1 exe:ghc, so a stage2
regression in the same closure shipped unnoticed.
Positive (+): make stage12-pkg-check builds stage1+stage2, stage1
and stage2 exe:ghc compile a real 3-module package (Main, Lib,
Sub.Deep) to byte-identical JVM jars printing 42; --make discovery
from Main alone matches the explicit file list.
Negative (-): bogus target, missing import, syntax error, and a
missing --make root all fail closed with no jar artifact.
No Java source is compiled (jars emitted by exe:ghc, run on
HotSpot): cached_javac n/a.
"""
from __future__ import annotations
import re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk/goal0037-stage12.mk"
P1, P2 = ROOT / "cabal.project.stage1", ROOT / "cabal.project.stage2"
BUILD = ROOT / "native-hs/ghcd/GhcdMain.hs"
B = ROOT / ".build/goal0037"
GHC1, GHC2 = B / "stage1/ghc", B / "stage2/ghc"
JAR1, JAR2 = B / "multi-module-pkg/app1.jar", B / "multi-module-pkg/app2.jar"
LIB = "module Lib where\nanswerBase :: Int\nanswerBase = 40\n"
DEEP = "module Sub.Deep where\ndeepVal :: Int\ndeepVal = 2\n"
MAIN = ("module Main where\nimport Lib\nimport Sub.Deep\n"
        "entry = Lib.answerBase + Sub.Deep.deepVal\n")

def run(cmd, cwd=ROOT, timeout=3600, env=None):
    import os
    return subprocess.run(cmd, capture_output=True, timeout=timeout,
                          cwd=str(cwd), env=env or os.environ.copy())

def noncomment(p: Path) -> str:
    return "\n".join(l for l in p.read_text(encoding="utf-8").splitlines()
                     if not l.lstrip().startswith(("#", "--")))

class Stage1SelfhostPkgTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for t in ("ghc", "cabal", "make", "java"):
            assert shutil.which(t), f"{t} not found (use pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s5d-"))
        (cls.tmp / "Sub").mkdir(parents=True)
        (cls.tmp / "Lib.hs").write_text(LIB, encoding="utf-8")
        (cls.tmp / "Sub/Deep.hs").write_text(DEEP, encoding="utf-8")
        (cls.tmp / "Main.hs").write_text(MAIN, encoding="utf-8")

    def ensure_stage2(self):
        fresh = [MK, P2, BUILD]
        if GHC2.is_file() and all(GHC2.stat().st_mtime >= p.stat().st_mtime
                                 for p in fresh) and JAR2.is_file():
            return
        r = run(["make", "-f", "mk/goal0037-stage12.mk", "stage12-pkg-check"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-3000:])

    def test_regression_static_stage2_clean_and_pkg_check(self):
        mk, p1, p2 = MK.read_text(encoding="utf-8"), P1.read_text(encoding="utf-8"), P2.read_text(encoding="utf-8")
        stage2 = mk.split("stage2: stage1", 1)[1].split("\n\n", 1)[0]
        self.assertLess(stage2.index('rm -rf "$(STAGE2_DIR)"'),
                        stage2.index('build $(CABAL_FLAGS_2)'))
        pkg = mk.split("stage12-pkg-check:", 1)[1].split("\n\n", 1)[0]
        self.assertIn("stage2", mk.split("stage12-pkg-check:")[1].splitlines()[0])
        for needle in ("$(STAGE2_GHC_BIN)", "$(STAGE1_GHC_BIN)", "Sub/Deep.hs",
                       "--make", "cmp ", "java -jar"):
            self.assertIn(needle, pkg, needle)
        pkgs = lambda t: re.search(r"packages:(.*?)\n\n", t, re.S).group(1)
        self.assertEqual(pkgs(p1), pkgs(p2))
        for name in ("ghcd", "ghc-jvm-umbrella", "pkg-cas", "cas-ghc-lib"):
            self.assertIn(f"package {name}", p2)
        self.assertGreaterEqual(noncomment(P2).count("ghc-options: -O1"), 4)
        for text in (noncomment(MK), noncomment(P2)):
            self.assertNotIn("hadrian/build", text.lower())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_stage1_stage2_jars_identical_and_run_42(self):
        self.ensure_stage2()
        self.assertTrue(GHC1.is_file() and GHC2.is_file())
        for jar in (JAR1, JAR2):
            self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar)
            self.assertEqual(jar.read_bytes()[:2], b"PK")
        self.assertEqual(JAR1.read_bytes(), JAR2.read_bytes())
        out = run(["java", "-jar", str(JAR2)], cwd=self.tmp, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        self.assertEqual(out.stdout.strip(), b"42")

    def test_plus_make_discovery_matches_explicit(self):
        self.ensure_stage2()
        made = self.tmp / "made.jar"
        r = run([str(GHC2), "--make", "--target=jvm", "-o", str(made), "Main.hs"],
                cwd=self.tmp, timeout=600)
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        self.assertEqual(made.read_bytes(), JAR2.read_bytes())

    def test_minus_fail_closed_no_artifact(self):
        self.ensure_stage2()
        bad = self.tmp / "bad.jar"
        cases = [
            [str(GHC2), "--target=bogus", "-o", str(bad), "Main.hs"],
            [str(GHC2), "--make", "--target=jvm", "-o", str(bad), "Missing.hs"],
        ]
        (self.tmp / "NoImp.hs").write_text(
            "module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        cases.append([str(GHC2), "--target=jvm", "-o", str(bad), "NoImp.hs"])
        (self.tmp / "Syn.hs").write_text("module Syn where\nentry = \n", encoding="utf-8")
        cases.append([str(GHC2), "--target=jvm", "-o", str(bad), "Syn.hs"])
        for cmd in cases:
            r = run(cmd, cwd=self.tmp, timeout=600)
            self.assertNotEqual(r.returncode, 0, cmd)
            self.assertFalse(bad.exists(), cmd)

if __name__ == "__main__":
    unittest.main()
