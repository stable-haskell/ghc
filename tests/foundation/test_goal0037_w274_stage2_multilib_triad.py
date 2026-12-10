#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s5c: stage1 multilib chain, Hadrian/Python-free.

Regression: no probe compiled a transitive 2-library chain
(LibA <- LibB <- Main, Main never imports LibA) with stage1
exe:ghc, and no gate refused an accidental hadrian/python step
in the stage1/2 build wiring.
Positive (+): make stage1-multilib-check builds stage1 exe:ghc
(Hadrian-free, cabal+make only) and compiles the chain to a JVM
jar printing 42; --make discovery from Main.hs alone (transitively
finding LibB then LibA) is byte-identical to the explicit list.
Negative (-): bogus target, syntax error in transitive LibA, and
LibB importing a missing module all fail closed with no jar.
No Java source is compiled (jar emitted by exe:ghc, run on
HotSpot): cached_javac n/a.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk/goal0037-stage12.mk"
P1, P2 = ROOT / "cabal.project.stage1", ROOT / "cabal.project.stage2"
MAIN_SRC = ROOT / "native-hs/ghcd/GhcdMain.hs"
B = ROOT / ".build/goal0037"
GHC1 = B / "stage1/ghc"
JAR = B / "multi-lib-chain/app.jar"
JAR_MAKE = B / "multi-lib-chain/app-make.jar"
LIBA = "module LibA where\nbaseVal :: Int\nbaseVal = 40\n"
LIBB = "module LibB where\nimport LibA\nmidVal :: Int\nmidVal = LibA.baseVal + 2\n"
MAIN = "module Main where\nimport LibB\nentry = LibB.midVal\n"

def run(cmd, cwd=ROOT, timeout=3600, env=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout,
                          cwd=str(cwd), env=env or os.environ.copy())

def noncomment(p: Path) -> str:
    return "\n".join(l for l in p.read_text(encoding="utf-8").splitlines()
                     if not l.lstrip().startswith(("#", "--")))

class Stage1MultilibTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for t in ("ghc", "cabal", "make", "java"):
            assert shutil.which(t), f"{t} not found (use pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s5c-"))
        for name, src in (("LibA.hs", LIBA), ("LibB.hs", LIBB), ("Main.hs", MAIN)):
            (cls.tmp / name).write_text(src, encoding="utf-8")

    def ensure_stage1(self):
        fresh = [MK, P1, P2, MAIN_SRC]
        if GHC1.is_file() and JAR.is_file() and all(
                GHC1.stat().st_mtime >= p.stat().st_mtime for p in fresh):
            return
        r = run(["make", "-f", "mk/goal0037-stage12.mk", "stage1-multilib-check"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-3000:])

    def test_regression_static_chain_and_no_hadrian_python(self):
        mk = MK.read_text(encoding="utf-8")
        tgt = mk.split("stage1-multilib-check:", 1)[1].split("\n\n", 1)[0]
        self.assertIn("stage1", tgt.splitlines()[0])
        for needle in ("LibA.hs", "LibB.hs", "Main.hs", "import LibA",
                       "import LibB", "--target=jvm", "--make", "cmp ",
                       "java -jar", "$(STAGE1_GHC_BIN)"):
            self.assertIn(needle, tgt, needle)
        # Main must reach LibA only transitively through LibB.
        self.assertNotIn("import LibA", MAIN)
        # Build wiring itself invokes neither hadrian nor python.
        for text in (noncomment(MK), noncomment(P1), noncomment(P2)):
            self.assertIsNone(re.search(r"\bhadrian\b", text, re.I), text[:200])
            self.assertIsNone(re.search(r"\bpython3?\b", text, re.I), text[:200])
        pkgs = lambda t: re.search(r"packages:(.*?)\n\n", t, re.S).group(1)
        self.assertEqual(pkgs(noncomment(P1)), pkgs(noncomment(P2)))
        self.assertIn("exe:ghc", noncomment(MK))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_stage1_exe_ghc_and_chain_jar(self):
        self.ensure_stage1()
        self.assertTrue(GHC1.is_file() and os.access(GHC1, os.X_OK))
        for args in (["--self-check"], ["--version"], ["--info"]):
            r = run([str(GHC1), *args], timeout=300)
            self.assertEqual(r.returncode, 0, (args, r.stderr[-500:]))
        self.assertTrue(JAR.is_file() and JAR.stat().st_size > 0)
        self.assertEqual(JAR.read_bytes()[:2], b"PK")
        out = run(["java", "-jar", str(JAR)], cwd=self.tmp, timeout=300)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        self.assertEqual(out.stdout.strip(), b"42")

    def test_plus_make_discovery_matches_explicit(self):
        self.ensure_stage1()
        for name, src in (("LibA.hs", LIBA), ("LibB.hs", LIBB), ("Main.hs", MAIN)):
            (self.tmp / name).write_text(src, encoding="utf-8")
        self.assertEqual(JAR.read_bytes(), JAR_MAKE.read_bytes())
        made = self.tmp / "made.jar"
        r = run([str(GHC1), "--make", "--target=jvm", "-o", str(made), "Main.hs"],
                cwd=self.tmp, timeout=600)
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        self.assertEqual(made.read_bytes(), JAR.read_bytes())

    def test_minus_fail_closed_no_artifact(self):
        self.ensure_stage1()
        bad = self.tmp / "bad.jar"
        srcs = ["Main.hs", "LibB.hs", "LibA.hs"]
        cases = [[str(GHC1), "--target=bogus", "-o", str(bad), *srcs],
                 [str(GHC1), "--make", "--target=jvm", "-o", str(bad), "Missing.hs"]]
        for cmd in cases:
            r = run(cmd, cwd=self.tmp, timeout=600)
            self.assertNotEqual(r.returncode, 0, cmd)
            self.assertFalse(bad.exists(), cmd)
        # Syntax error in the transitive (deepest) library fails closed.
        (self.tmp / "LibA.hs").write_text("module LibA where\nbaseVal :: Int\nbaseVal = \n", encoding="utf-8")
        r = run([str(GHC1), "--target=jvm", "-o", str(bad), *srcs], cwd=self.tmp, timeout=600)
        self.assertNotEqual(r.returncode, 0)
        self.assertFalse(bad.exists())
        # LibB importing a missing module fails closed.
        (self.tmp / "LibA.hs").write_text(LIBA, encoding="utf-8")
        (self.tmp / "LibB.hs").write_text(
            "module LibB where\nimport NoSuchModuleXYZ\nmidVal :: Int\nmidVal = 42\n", encoding="utf-8")
        r = run([str(GHC1), "--target=jvm", "-o", str(bad), *srcs], cwd=self.tmp, timeout=600)
        self.assertNotEqual(r.returncode, 0)
        self.assertFalse(bad.exists())

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.tmp, ignore_errors=True)

if __name__ == "__main__":
    unittest.main()
