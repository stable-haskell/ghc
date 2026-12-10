#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274: ``-package-db``/``-package``/``-hide-all-packages`` in GhcdMain.

Regression: pre-slice every spelling refused (``unknown compile flag:
-package-db``; prefix forms hit the daemon classifier), so no compile
door routed package selection. Positive (+): pair and ``=`` forms on
the ``--target=``, ``--make`` and stage doors (including flags before
``--target=``) compile in-process under a poisoned PATH (no external
``ghc``/``ghc-pkg`` is invoked), and flagless compiles are unchanged.
Negative (-): missing/empty operands, whitespace or flag-like package
names, an argument to ``-hide-all-packages``, a nonexistent package
database, and package flags on the ``--version`` probe all fail closed
with empty stdout.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
GHCD = ROOT / "native-hs/ghcd"
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
             "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
SRC = "module Hello where\nentry = 1\n"
BIN = None

def build_env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=build_env()["PATH"])
    if not cabal:
        raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w274-s5a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():  # one-cabal symlink farm (sibling w271 pattern)
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc", "exe:ghcd"], capture_output=True, timeout=2400, env=build_env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=build_env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

def run(args, cwd):
    # Poisoned PATH: the binary must route in-process, never via ghc/ghc-pkg.
    env = dict(os.environ); env["PATH"] = str(Path(cwd) / "poison-empty")
    return subprocess.run([str(BIN), *args], capture_output=True, timeout=300, cwd=str(cwd), env=env)

class PackageDbTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s5a-"))
        (cls.tmp / "Hello.hs").write_text(SRC, encoding="utf-8")
        (cls.tmp / "pkgdb").mkdir()
        cls.db = str(cls.tmp / "pkgdb")

    def refused(self, args) -> None:
        p = run(args, self.tmp)
        self.assertNotEqual(p.returncode, 0, f"unexpected success: {args}")
        self.assertEqual(p.stdout, b"")
        self.assertNotEqual(p.stderr, b"")

    def test_regression_flags_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("ccPkgDbs", "ccPackages", "ccHideAll", "extractPkgFlags",
                       "validatePkgCfg", "pkgFlagOf",
                       "Note [W274 -package-db/-package/-hide-all-packages]"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_target_door_pair_eq_hide(self) -> None:
        p = run(["--target=jvm", "-package-db", self.db, "-package", "base",
                 "-hide-all-packages", "-package=containers", "-o", "out.jar", "Hello.hs"], self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertEqual(p.stdout, b"")
        self.assertTrue((self.tmp / "out.jar").read_bytes().startswith(b"PK"))
        # Flagless compile is unchanged.
        p = run(["--target=jvm", "-o", "plain.jar", "Hello.hs"], self.tmp)
        self.assertEqual((p.returncode, p.stdout), (0, b""), p.stderr)

    def test_plus_prefix_make_and_stage_doors(self) -> None:
        p = run(["-hide-all-packages", "-package", "base", f"-package-db={self.db}",
                 "--target=jvm", "-o", "pre.jar", "Hello.hs"], self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertTrue((self.tmp / "pre.jar").read_bytes().startswith(b"PK"))
        p = run(["--make", "-c", f"-package-db={self.db}", "-package", "base",
                 "-hide-all-packages", "Hello.hs"], self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertTrue((self.tmp / "Hello.jar").read_bytes().startswith(b"PK"))
        p = run(["--dump-mstg", "-", "-package", "base", "-hide-all-packages", "Hello.hs"], self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertIn(b"entry", p.stdout)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--target=jvm", "-o", "x.jar", "Hello.hs", "-package-db"])
        self.refused(["--target=jvm", "-package-db=", "Hello.hs"])
        self.refused(["--target=jvm", "-o", "x.jar", "Hello.hs", "-package"])
        self.refused(["--target=jvm", "-package=", "Hello.hs"])
        self.refused(["--target=jvm", "-package", "bad pkg", "Hello.hs"])
        self.refused(["--target=jvm", "-hide-all-packages=x", "Hello.hs"])
        self.refused(["--target=jvm", "-package-db", str(self.tmp / "no-such-db"), "Hello.hs"])
        self.refused(["--make", "-package=", "Hello.hs"])
        self.refused(["--make", "-hide-all-packages=x", "Hello.hs"])
        self.refused(["--dump-mstg", "-", "-package=", "Hello.hs"])
        self.refused(["--version", "-package", "base"])
        self.refused(["-package-db", self.db])

if __name__ == "__main__":
    unittest.main()
