#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s5b: stage12 multi-target ``--make -hidir/-odir`` triad.

Regression: ``exe:ghc --make -hidir DIR -odir DIR`` over a 2-module
package wrote only the FIRST module's ``.hi`` (the graph lowers as one
unit) and refused the attached ``-hidirDIR``/``-odirDIR`` spellings.
Positive (+): ``--make --target={jvm,llvm,clr,wasmgc} -hidir/-odir``
(poisoned PATH, no Python/Hadrian/subprocess) writes per-module
``GHCD-HI 1`` files (``Lib.hi``+``Main.hi``, abi-hash verified) and a
correct-magic artifact in ``-odir``; the jvm jar runs 42; attached and
pair spellings agree byte-for-byte; ``-c`` agrees. Negative (-):
bogus/empty targets, missing imports, missing operands and the
``-o``+``-odir`` combination fail closed with no stdout/artifact.
"""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; GHCD = ROOT / "native-hs/ghcd"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"; MK = ROOT / "mk/goal0037-stage12.mk"
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
             "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
BIN = None
ART = {"jvm": (".jar", b"PK"), "llvm": (".bc", b"BC\xc0\xde"),
       "clr": (".dll", b"MZ"), "wasmgc": (".wasm", b"\x00asm")}

def env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=env()["PATH"])
    if not cabal: raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w276-s5b/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc"], capture_output=True, timeout=2400, env=env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

class Stage2MultitargetMakeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-s5b-"))
        (cls.tmp / "poison-empty").mkdir()
        (cls.tmp / "Lib.hs").write_text("module Lib where\nanswer = 40 + 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport Lib\nentry = Lib.answer\n", encoding="utf-8")

    def go(self, args, inp=None):
        e = dict(os.environ); e["PATH"] = str(self.tmp / "poison-empty")
        return subprocess.run([str(BIN), *args], input=inp, capture_output=True, timeout=300, cwd=str(self.tmp), env=e)

    def ok(self, args, inp=None):
        p = self.go(args, inp); self.assertEqual(p.returncode, 0, (args, p.stderr[-2000:])); return p

    def refused(self, args, out=None) -> None:
        if out and (self.tmp / out).exists(): (self.tmp / out).unlink()
        p = self.go(args)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
        if out: self.assertFalse((self.tmp / out).exists(), args)

    def check_hi(self, hi: Path, mod: str, binders: str) -> None:
        lines = (hi / f"{mod}.hi").read_text(encoding="utf-8").splitlines()
        self.assertEqual(lines[:2], ["GHCD-HI 1", f"module: {mod}"], mod)
        self.assertEqual(lines[3], f"binders: {binders}", mod)
        expect = hashlib.sha256(("\n".join(lines[:4]) + "\n").encode()).hexdigest()
        self.assertEqual(lines[4], "abi-hash: " + expect, mod)

    def test_regression_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("emitMakeHiFiles", "topBindersOf", "modBinders", "hiTextForBinders",
                       "Note [W276 --make multi-target -hidir/-odir]"):
            self.assertIn(needle, text, needle)
        mk = MK.read_text(encoding="utf-8")
        for needle in ("make-multitarget-check", "--make", "-hidir", "-odir", "jvm llvm clr wasmgc"):
            self.assertIn(needle, mk, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)

    def test_plus_four_targets_pair_forms(self) -> None:
        for tgt, (suf, magic) in ART.items():
            hi, od = self.tmp / f"hi-{tgt}", self.tmp / f"od-{tgt}"
            self.ok(["--make", f"--target={tgt}", "-hidir", str(hi), "-odir", str(od), "Main.hs"])
            self.check_hi(hi, "Lib", "answer"); self.check_hi(hi, "Main", "entry")
            self.assertTrue((od / f"entry{suf}").read_bytes().startswith(magic), tgt)

    def test_plus_attached_pair_target_and_c_modes(self) -> None:
        self.ok(["--make", "--target=jvm", "-hidir", "hi-jvm", "-odir", "od-jvm", "Main.hs"])
        ref = (self.tmp / "od-jvm/entry.jar").read_bytes()
        hi2, od2 = self.tmp / "hi-att", self.tmp / "od-att"
        self.ok(["--make", "--target", "jvm", f"-hidir{hi2}", f"-odir{od2}", "Main.hs"])
        self.check_hi(hi2, "Lib", "answer"); self.check_hi(hi2, "Main", "entry")
        self.assertEqual((od2 / "entry.jar").read_bytes(), ref)
        hic, odc = self.tmp / "hi-c", self.tmp / "od-c"
        self.ok(["--make", "-c", "--target=llvm", "-hidir", str(hic), "-odir", str(odc), "Main.hs"])
        self.check_hi(hic, "Lib", "answer"); self.check_hi(hic, "Main", "entry")
        self.assertTrue((odc / "Main.bc").read_bytes().startswith(b"BC\xc0\xde"))

    def test_plus_jar_runs_42_via_cached_javac_jdk(self) -> None:
        javac = resolve_javac(); java = str(Path(javac).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        classes = cached_javac([probe], extra_flags=())
        r = subprocess.run([java, "-cp", str(classes), "Probe"], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"ok\n"), r.stderr)
        r = subprocess.run([java, "-jar", str(self.tmp / "od-jvm/entry.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)

    def test_negative_fail_closed(self) -> None:
        bad = self.tmp / "od-bogus/entry.jar"
        self.refused(["--make", "--target=bogus", "-hidir", "hi-bogus", "-odir", "od-bogus", "Main.hs"], out="od-bogus/entry.jar")
        self.assertFalse((self.tmp / "hi-bogus/Main.hi").exists())
        self.refused(["--make", "--target=", "-hidir", "hi-bogus", "-odir", "od-bogus", "Main.hs"])
        (self.tmp / "NoImp.hs").write_text("module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        self.refused(["--make", "--target=jvm", "-hidir", "hi-bogus", "-odir", "od-bogus", "NoImp.hs"], out="od-bogus/entry.jar")
        self.assertFalse(bad.exists())
        self.refused(["--make", "--target=jvm", "-hidir"])
        self.refused(["--make", "--target=jvm", "-o", "x.jar", "-odir", "od-bogus", "Main.hs"], out="x.jar")

if __name__ == "__main__":
    unittest.main()
