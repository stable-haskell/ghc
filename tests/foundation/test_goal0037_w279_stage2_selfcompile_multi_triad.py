#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s7a: stage2 ``--make`` repeated-``--target`` multi-target chain.

Regression: on the ``--make`` door a second ``--target=B`` silently
overwrote the first (``mkTarget :: Maybe String``, last wins), so one
invocation could not build a library+binary chain for
``{jvm,llvm,clr,wasmgc}`` at once. Positive (+): repeated targets
accumulate (aliases collapse via the shared Daemon vocabulary):
``--make -c`` over the library root ``LibB`` (closure ``LibA<-LibB``)
writes per-target library artifacts + per-module ``.hi`` files, and
link-mode ``--make`` over ``Main`` writes ``entry.{jar,bc,dll,wasm}``
with correct magics; the jvm jar runs 42 and is byte-identical to the
single-target jar; lone ``--target=all`` keeps its pipeline meaning.
Negative (-): a bogus spelling among repeated targets, ``all`` mixed
with others, empty/missing operands, ``-c -o`` with two targets, and
missing imports fail closed with empty stdout and no artifacts.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; DAEMON = ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"; MK = ROOT / "mk/goal0037-stage12.mk"
GHCD = ROOT / "native-hs/ghcd"
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
             "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
BIN = None
ART = {"jvm": (".jar", b"PK"), "llvm": (".bc", b"BC\xc0\xde"),
       "clr": (".dll", b"MZ"), "wasmgc": (".wasm", b"\x00asm")}
MULTI = [f"--target={t}" for t in ("jvm", "llvm", "clr", "wasmgc")]

def env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=env()["PATH"])
    if not cabal: raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w279-s7a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    args = [cabal, "build", "exe:ghc", "--ghc-options=-Wno-missing-home-modules"]
    r = subprocess.run(args, capture_output=True, timeout=2400, env=env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

class Stage2SelfcompileMultiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w279-s7a-"))
        (cls.tmp / "poison").mkdir()
        (cls.tmp / "LibA.hs").write_text("module LibA where\nbaseVal = 40 + 2\n", encoding="utf-8")
        (cls.tmp / "LibB.hs").write_text("module LibB where\nimport LibA\nmidVal = LibA.baseVal\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport LibB\nentry = LibB.midVal\n", encoding="utf-8")

    def go(self, args):
        e = dict(os.environ); e["PATH"] = str(self.tmp / "poison")
        return subprocess.run([str(BIN), *args], capture_output=True, timeout=300, cwd=str(self.tmp), env=e)

    def ok(self, args):
        p = self.go(args); self.assertEqual(p.returncode, 0, (args, p.stderr[-2000:])); return p

    def refused(self, args, out=None) -> None:
        if out and (self.tmp / out).exists(): (self.tmp / out).unlink()
        p = self.go(args)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
        if out: self.assertFalse((self.tmp / out).exists(), args)

    def test_regression_wired(self) -> None:
        dtxt, text = DAEMON.read_text(encoding="utf-8"), MAIN.read_text(encoding="utf-8")
        for needle in ("accumulateTargetSpellings", "multiTargetBackends", "Note [W279"):
            self.assertIn(needle, dtxt, needle)
        for needle in ("mkTargetsRev", "resolveMakeTargets", "accumulateTargetSpellings"):
            self.assertIn(needle, text, needle)
        self.assertIn("stage2-multitarget-chain-check", MK.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)

    def test_plus_library_and_binary_four_targets(self) -> None:
        # Library: -c over LibB root, one artifact per repeated target.
        self.ok(["--make", "-c", *MULTI, "-hidir", "hi-lib", "-odir", "od-lib", "LibB.hs"])
        for tgt, (suf, magic) in ART.items():
            self.assertTrue((self.tmp / f"od-lib/LibB{suf}").read_bytes().startswith(magic), tgt)
        for mod in ("LibA", "LibB"):
            self.assertTrue((self.tmp / f"hi-lib/{mod}.hi").read_text(encoding="utf-8").startswith("GHCD-HI 1\n"), mod)
        # Binary: link mode over Main, entry artifact per repeated target.
        self.ok(["--make", *MULTI, "-hidir", "hi-bin", "-odir", "od-bin", "Main.hs"])
        for tgt, (suf, magic) in ART.items():
            self.assertTrue((self.tmp / f"od-bin/entry{suf}").read_bytes().startswith(magic), tgt)
        for mod in ("LibA", "LibB", "Main"):
            self.assertTrue((self.tmp / f"hi-bin/{mod}.hi").exists(), mod)
        # Determinism: multi-target jvm jar == single-target jvm jar;
        # alias spellings collapse (jvm + jvm25 build exactly jvm).
        self.ok(["--make", "--target=jvm", "-o", "single.jar", "Main.hs"])
        self.assertEqual((self.tmp / "od-bin/entry.jar").read_bytes(), (self.tmp / "single.jar").read_bytes())
        self.ok(["--make", "--target=jvm", "--target=jvm25", "-o", "alias.jar", "Main.hs"])
        self.assertEqual((self.tmp / "alias.jar").read_bytes(), (self.tmp / "single.jar").read_bytes())
        # Lone --target=all keeps its pipeline meaning (multi-artifact dir).
        self.ok(["--make", "--target=all", "-odir", "od-all", "Main.hs"])
        self.assertTrue((self.tmp / "od-all/entry.jar").read_bytes().startswith(b"PK"))
        java = str(Path(resolve_javac()).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        self.assertTrue(cached_javac([probe], extra_flags=()).is_dir())
        r = subprocess.run([java, "-jar", str(self.tmp / "od-bin/entry.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "--target=jvm", "--target=bogus", "-odir", "od-neg", "Main.hs"], out="od-neg/entry.jar")
        self.refused(["--make", "--target=all", "--target=jvm", "-odir", "od-neg", "Main.hs"], out="od-neg/entry.jar")
        self.refused(["--make", "--target=jvm", "--target=", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "--target"], out="neg.jar")
        self.refused(["--make", "-c", "--target=jvm", "--target=llvm", "-o", "neg.jar", "LibB.hs"], out="neg.jar")
        (self.tmp / "NoImp.hs").write_text("module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        self.refused(["--make", *MULTI, "-odir", "od-neg", "NoImp.hs"], out="od-neg/entry.jar")
        self.assertFalse((self.tmp / "od-neg/entry.jar").exists())

if __name__ == "__main__":
    unittest.main()
