#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s7a: -ddump-stg-final/-ddump-mstg/--show-iface parity.

Regression: -ddump-stg-final was refused everywhere and -ddump-mstg
only meant the first-token dump-to-stdout stage door, so neither
could ride the --target=/--make compile doors; a later defect then
masqueraded MSTG as STG on the compile doors. Positive (+):
-ddump-mstg writes canonical text .mstg to stderr on both compile
doors (and --make -c); -ddump-stg-final forwards to the pinned
frontend, whose Final STG lands on stderr once per module (never
the fake header; Main has a real typed main beside typed entry (else GHC-67120); artifacts unchanged, jar runs 42); standalone
-ddump-stg-final is dump-only; --show-iface round-trips -hidir
files. Negative (-): =-forms, -ddump-stg-finalx, dangling dump
flags, bogus targets and missing imports fail closed. build()
honours an explicit absolute G37_INSTALLED_GHC bin/ghc, else builds exe:ghc.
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
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
BIN = None

def env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", ""); e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    inst = Path(os.environ.get("G37_INSTALLED_GHC", ""))
    if str(inst):
        if not (inst.is_absolute() and inst.name == "ghc" and inst.parent.name == "bin" and inst.is_file() and os.access(inst, os.X_OK)):
            raise AssertionError(f"G37_INSTALLED_GHC must be an absolute executable bin/ghc: {inst}")
        BIN = inst; return
    cabal = shutil.which("cabal", path=env()["PATH"])
    if not cabal: raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w280-s7a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        dst = pkg / src.name
        if (src.suffix != ".cabal" or src.name == "ghcd.cabal") and not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        if not (farm / d).is_symlink() and not (farm / d).exists(): (farm / d).symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc", "--ghc-options=-Wno-missing-home-modules"], capture_output=True, timeout=2400, env=env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

class UnifiedCliHiDumpTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w280-s7a-"))
        (cls.tmp / "poison").mkdir()
        (cls.tmp / "LibA.hs").write_text("module LibA where\nbaseVal :: Int\nbaseVal = 40\n", encoding="utf-8")
        (cls.tmp / "LibB.hs").write_text("module LibB where\nimport LibA\nmidVal :: Int\nmidVal = LibA.baseVal + 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport LibB\nentry :: Int\nentry = LibB.midVal\nmain :: IO ()\nmain = putStrLn (show entry)\n", encoding="utf-8")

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
        for needle in ("isDumpMstgFlag", "isDumpStgFinalFlag", "dumpFlagArgRefusal", "Note [W280"):
            self.assertIn(needle, dtxt, needle)
        for needle in ("ccDumpMstg", "emitDumpMstg", "withStgFinalFrontendFlag"):
            self.assertIn(needle, text, needle)
        self.assertNotIn("ccDumpStgFinal", text); self.assertNotIn("STG FINAL", text)
        self.assertIn("dump-stg-mstg-check", MK.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)

    def test_plus_compile_doors_and_show_iface(self) -> None:
        # --make multi-package: both dumps to stderr, jar unchanged, runs 42.
        p = self.ok(["--make", "-j2", "-ddump-stg-final", "-ddump-mstg", "--target=jvm",
                     "-hidir", "hi", "-o", "dumps.jar", "Main.hs"])
        self.assertEqual(p.stdout, b""); self.assertIn(b"Final STG:", p.stderr)
        self.assertNotIn(b"STG FINAL", p.stderr)
        self.assertEqual(p.stderr.count(b"Final STG:"), 3); self.assertIn(b"entry", p.stderr); self.assertIn(b"midVal", p.stderr)
        self.assertTrue((self.tmp / "dumps.jar").read_bytes().startswith(b"PK"))
        self.ok(["--make", "-j1", "--target=jvm", "-o", "plain.jar", "Main.hs"])
        self.assertEqual((self.tmp / "dumps.jar").read_bytes(), (self.tmp / "plain.jar").read_bytes())
        # --make -c library root with dumps (stage2 library parity).
        p = self.ok(["--make", "-c", "-ddump-stg-final", "--target=jvm", "-odir", "odc", "LibB.hs"])
        self.assertIn(b"Final STG:", p.stderr); self.assertEqual(p.stderr.count(b"Final STG:"), 2)
        self.assertTrue((self.tmp / "odc/LibB.jar").exists())
        # --target door: -ddump-mstg is our MSTG; -ddump-stg-final is the
        # pinned frontend's Final STG. Different bodies, same artifacts.
        m = self.ok(["--target=jvm", "-ddump-mstg", "-o", "m.jar", "Main.hs", "LibB.hs", "LibA.hs"])
        s = self.ok(["--target=jvm", "-ddump-stg-final", "-o", "s.jar", "Main.hs", "LibB.hs", "LibA.hs"])
        self.assertEqual(s.stdout, b""); self.assertEqual(m.stdout, b"")
        self.assertNotIn(b"Final STG:", m.stderr); self.assertGreater(len(m.stderr), 100)
        self.assertIn(b"==================== Final STG: ====================", s.stderr); self.assertNotIn(b"STG FINAL", s.stderr)
        self.assertEqual(s.stderr.count(b"Final STG:"), 3)
        self.assertNotEqual(s.stderr, m.stderr)
        self.assertEqual((self.tmp / "m.jar").read_bytes(), (self.tmp / "s.jar").read_bytes())
        # Standalone door: -ddump-mstg dumps MSTG to stdout; -ddump-stg-final
        # is dump-only (empty stdout, real Final STG on stderr, no JAR).
        dm = self.ok(["-ddump-mstg", "Main.hs", "LibB.hs", "LibA.hs"]).stdout; self.assertIn(b"midVal", dm)
        ds = self.ok(["-ddump-stg-final", "Main.hs", "LibB.hs", "LibA.hs"])
        self.assertEqual(ds.stdout, b""); self.assertEqual(ds.stderr.count(b"Final STG:"), 3); self.assertNotIn(b"STG FINAL", ds.stderr)
        # --show-iface pair and = forms round-trip -hidir files.
        for form in (["--show-iface", "hi/LibB.hi"], ["--show-iface=hi/LibB.hi"]):
            self.assertEqual(self.ok(form).stdout, (self.tmp / "hi/LibB.hi").read_bytes(), form)
        java = str(Path(resolve_javac()).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        self.assertTrue(cached_javac([probe], extra_flags=()).is_dir())
        r = subprocess.run([java, "-jar", str(self.tmp / "dumps.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "-ddump-stg-final=x", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--target=jvm", "-ddump-mstg=", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "-ddump-stg", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "-ddump-stg-finalx", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["-ddump-stg-final", "--to-target=jvm", "Main.hs"])
        self.refused(["-ddump-stg-final"])
        self.refused(["--make", "-ddump-stg-final", "--target=bogus", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--show-iface", "no-such.hi"])
        self.refused(["--show-iface="])
        (self.tmp / "NoImp.hs").write_text("module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        self.refused(["--make", "-ddump-mstg", "-ddump-stg-final", "--target=jvm", "-o", "neg.jar", "NoImp.hs"], out="neg.jar")

if __name__ == "__main__":
    unittest.main()
