#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w278-s7a: ``-dynamic-too``/``--show-iface``/``-haddock-opts``/``-j<N>`` parity.

Regression: ``exe:ghc`` refused ``-dynamic-too`` and ``-haddock-opts``
as unknown compile flags on both doors (``--show-iface``/``-j`` already
worked but had no shared Daemon vocabulary). Positive (+): both doors
accept ``-dynamic-too`` (companion ``<artifact>.dyn`` byte-identical to
the unchanged primary) and repeated ``-haddock-opts OPT``/``=OPT`` with
``-j2``, jars run 42, ``--show-iface``/``--show-iface=FILE`` round-trip a
``-hidir`` file. Negative (-): ``-dynamic-too`` to stdout, ``=arg``
forms, missing/empty ``-haddock-opts``, ``-j0``/``-jx``, tampered or
missing ``--show-iface`` targets fail closed, empty stdout, no artifact.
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
    farm = ROOT / ".build/w278-s7a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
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

class FlagParityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w278-s7a-"))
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
        for needle in ("isDynamicTooFlag", "isHaddockOptsFlag", "haddockOptOf", "showIfaceOf", "isShowIfaceFlag", "dynamicTooSuffix", "Note [W278"):
            self.assertIn(needle, dtxt, needle)
        for needle in ("ccDynamicToo", "ccHaddockOpts", "dynamicTooSuffix"):
            self.assertIn(needle, text, needle)
        self.assertIn("dynamic-haddock-check", MK.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_dynamic_haddock_j_and_show_iface(self) -> None:
        self.ok(["--make", "-j2", "-dynamic-too", "-haddock-opts", "--show-interface",
                 "-haddock-opts=--lib", "--target=jvm", "-hidir", "hi", "-o", "dyn.jar", "Main.hs"])
        primary = (self.tmp / "dyn.jar").read_bytes()
        self.assertTrue(primary.startswith(b"PK"))
        self.assertEqual((self.tmp / "dyn.jar.dyn").read_bytes(), primary)
        self.ok(["--make", "-j1", "--target=jvm", "-o", "plain.jar", "Main.hs"])
        self.assertEqual((self.tmp / "plain.jar").read_bytes(), primary)
        self.assertFalse((self.tmp / "plain.jar.dyn").exists())
        self.ok(["--target=jvm", "-j2", "-dynamic-too", "-haddock-opts", "x", "-odir", "od", "Main.hs", "Lib.hs"])
        self.assertEqual((self.tmp / "od/entry.jar.dyn").read_bytes(), (self.tmp / "od/entry.jar").read_bytes())
        self.ok(["--make", "-c", "-dynamic-too", "--target=jvm", "-o", "c-only.jar", "Main.hs"])
        self.assertEqual((self.tmp / "c-only.jar.dyn").read_bytes(), (self.tmp / "c-only.jar").read_bytes())
        java = str(Path(resolve_javac()).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        self.assertTrue(cached_javac([probe], extra_flags=()).is_dir())
        r = subprocess.run([java, "-jar", str(self.tmp / "dyn.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)
        shown = self.ok(["--show-iface", "hi/Lib.hi"])
        self.assertEqual(shown.stdout, (self.tmp / "hi/Lib.hi").read_bytes())
        shown = self.ok(["--show-iface=hi/Main.hi"])
        self.assertEqual(shown.stdout, (self.tmp / "hi/Main.hi").read_bytes())

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "-dynamic-too", "--target=jvm", "Main.hs"])
        self.refused(["--target=jvm", "-dynamic-too", "Main.hs", "Lib.hs"])
        self.refused(["--target=jvm", "-dynamic-too", "-o", "-", "Main.hs"], out="-")
        for bad in ("-dynamic-too=x", "--dynamic-too=x"):
            self.refused(["--make", bad, "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
            self.refused(["--target=jvm", bad, "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "-haddock-opts"], out="neg.jar")
        self.refused(["--make", "-haddock-opts=", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--target=jvm", "-haddock-opts=", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.refused(["--make", "-haddock-opts", "bad\x01opt", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        for j in ("-j0", "-jx"):
            self.refused(["--make", j, "-dynamic-too", "--target=jvm", "-o", "neg.jar", "Main.hs"], out="neg.jar")
        self.ok(["--make", "-j2", "-dynamic-too", "--target=jvm", "-hidir", "hi-neg", "-o", "neg-ok.jar", "Main.hs"])
        lines = (self.tmp / "hi-neg/Lib.hi").read_text(encoding="utf-8").splitlines()
        lines[-1] = "abi-hash: " + "0" * 64
        (self.tmp / "bad.hi").write_text("\n".join(lines) + "\n", encoding="utf-8")
        self.refused(["--show-iface", "bad.hi"])
        self.refused(["--show-iface", "no-such.hi"])
        self.refused(["--show-iface="])
        self.refused(["--show-iface", "hi/Lib.hi", "hi/Main.hi"])

if __name__ == "__main__":
    unittest.main()
