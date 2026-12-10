#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w277-s5a: Stage12 bootstrap -j<N> / -ddump-hi triad.

Regression: ``exe:ghc`` refused ``-j2`` and ``-ddump-hi`` as unknown
flags on both compile doors, and ``--show-iface`` silently
re-rendered a GHCD-HI file whose presented ``abi-hash:`` had been
tampered with. Positive (+): ``--make``/``--target`` accept
``-j1``/``-j2``/``-j4``/bare ``-j`` with byte-identical jars (the
-j2 jar runs 42), ``-ddump-hi`` dumps per-module GHCD-HI 1 text to
stderr, and ``--show-iface`` round-trips a ``-hidir`` file.
Negative (-): ``-j0``/``-j65``/``-jx``, bogus targets under ``-j2``,
import cycles, tampered-hash and missing ``--show-iface`` files all
fail closed with empty stdout and no artifact.

Build note: HEAD's ghcd.cabal omits the pre-existing home module
WasmGcCallbackTable (w275-s6c), so the farm build passes
``-Wno-missing-home-modules``; every other -Wall/-Werror gate in
the .cabal file stays in force.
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

def env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=env()["PATH"])
    if not cabal: raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w277-s5a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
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

class ParBootstrapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277-s5a-"))
        (cls.tmp / "poison").mkdir()
        (cls.tmp / "Lib.hs").write_text("module Lib where\nanswer = 40 + 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport Lib\nentry = Lib.answer\n", encoding="utf-8")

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
        for needle in ("scheduleWaves", "parallelJobsOf", "isDumpHiFlag", "Note [W277"):
            self.assertIn(needle, dtxt, needle)
        for needle in ("ccJobs", "ccDumpHi", "loadMakeInputs", "mapParJobs", "resolveJobs"):
            self.assertIn(needle, text, needle)
        self.assertIn("parallel-dump-hi-check", MK.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_par_determinism_and_dump_hi(self) -> None:
        jars = {}
        for tag, j in (("j1", "-j1"), ("j2", "-j2"), ("j4", "-j4"), ("auto", "-j")):
            self.ok(["--make", j, "--target=jvm", "-hidir", f"hi-{tag}", "-o", f"{tag}.jar", "Main.hs"])
            jars[tag] = (self.tmp / f"{tag}.jar").read_bytes()
            self.assertTrue((self.tmp / f"hi-{tag}" / "Lib.hi").exists(), tag)
            self.assertTrue((self.tmp / f"hi-{tag}" / "Main.hi").exists(), tag)
        for tag in ("j2", "j4", "auto"): self.assertEqual(jars[tag], jars["j1"], tag)
        java = str(Path(resolve_javac()).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        self.assertTrue(cached_javac([probe], extra_flags=()).is_dir())
        r = subprocess.run([java, "-jar", str(self.tmp / "j2.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)
        p = self.ok(["--make", "-j2", "-ddump-hi", "--target=jvm", "-o", "dd.jar", "Main.hs"])
        self.assertEqual(p.stdout, b"")
        for needle in (b"GHCD-HI 1", b"module: Lib", b"module: Main"):
            self.assertIn(needle, p.stderr, needle)
        p = self.ok(["--target=jvm", "-j2", "-ddump-hi", "-o", "tx.jar", "Main.hs", "Lib.hs"])
        self.assertIn(b"module: Main", p.stderr)
        shown = self.ok(["--show-iface", "hi-j2/Lib.hi"])
        self.assertEqual(shown.stdout, (self.tmp / "hi-j2/Lib.hi").read_bytes())

    def test_negative_fail_closed(self) -> None:
        for j in ("-j0", "-j65", "-jx", "-j-1"):
            self.refused(["--make", j, "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
            self.refused(["--target=jvm", j, "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "-j2", "--target=bogus", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        (self.tmp / "CycA.hs").write_text("module CycA where\nimport CycB\nentryA = 1\n", encoding="utf-8")
        (self.tmp / "CycB.hs").write_text("module CycB where\nimport CycA\nentryB = 2\n", encoding="utf-8")
        self.refused(["--make", "-j2", "--target=jvm", "-o", "neg.jar", "CycA.hs"], out="neg.jar")
        self.ok(["--make", "-j2", "--target=jvm", "-hidir", "hi-neg", "-o", "neg-ok.jar", "Main.hs"])
        bad = (self.tmp / "hi-neg/Lib.hi").read_text(encoding="utf-8").replace(
            "abi-hash: ", "abi-hash: 0000000000000000", 1)
        # Normalise to a well-formed but wrong 64-hex hash.
        lines = bad.splitlines()
        lines[-1] = "abi-hash: " + "0" * 64
        (self.tmp / "bad.hi").write_text("\n".join(lines) + "\n", encoding="utf-8")
        self.refused(["--show-iface", "bad.hi"])
        self.refused(["--show-iface", "no-such.hi"])
        self.refused(["--show-iface="])

if __name__ == "__main__":
    unittest.main()
