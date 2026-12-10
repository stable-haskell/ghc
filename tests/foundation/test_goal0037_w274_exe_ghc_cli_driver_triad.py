#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274: ``exe:ghc`` CLI driver probes and compile door.

Regression: pre-slice ``--numeric-version`` and ``--print-libdir``
fell through to the daemon classifier and refused, so no GHC-shaped
identity probe beyond ``--version``/``--info`` worked. Positive (+):
``--version``, ``--numeric-version`` (byte-identical to the pinned
real ``ghc``), ``--info`` and ``--print-libdir`` exit 0 in-process
(poisoned PATH), and ``-c``/``-o``/``--make`` compile to jars.
Negative (-): extra operands, ``=`` forms, single-dash spellings,
missing ``-o`` arguments, ``-c -o -`` and multi-root ``-c -o`` all
fail closed with empty stdout.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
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
BIN = None

def build_env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=build_env()["PATH"])
    if not cabal:
        raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w274-s5e/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():  # one-cabal symlink farm (sibling w274 pattern)
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc"], capture_output=True, timeout=2400, env=build_env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=build_env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

def run(args, cwd):
    # Poisoned PATH: every leg must route in-process, never via ghc.
    env = dict(os.environ); env["PATH"] = str(Path(cwd) / "poison-empty")
    return subprocess.run([str(BIN), *args], capture_output=True, timeout=300, cwd=str(cwd), env=env)

class ExeGhcCliTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s5e-"))
        (cls.tmp / "poison-empty").mkdir()
        (cls.tmp / "Hello.hs").write_text("module Hello where\nentry = 1\n", encoding="utf-8")
        (cls.tmp / "Other.hs").write_text("module Other where\nentry = 2\n", encoding="utf-8")

    def refused(self, args) -> None:
        p = run(args, self.tmp)
        self.assertNotEqual(p.returncode, 0, f"unexpected success: {args}")
        self.assertEqual(p.stdout, b"")
        self.assertNotEqual(p.stderr, b"")

    def test_regression_probes_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("ghcNumericVersion", "printLibdirMain", "libdirCandidates",
                       "cProjectVersion", "GHC_JVM_GHC_LIBDIR",
                       "Note [W274 exe:ghc --numeric-version/--print-libdir probes]"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_identity_probes(self) -> None:
        p = run(["--version"], self.tmp)
        self.assertEqual((p.returncode, p.stderr), (0, b""), p.stderr)
        self.assertIn(b"ghcd 0.1.0.0", p.stdout); self.assertIn(b"GHC 9.14", p.stdout)
        ghc = shutil.which("ghc", path=build_env()["PATH"])
        if ghc:
            real = subprocess.run([ghc, "--numeric-version"], capture_output=True, timeout=120, env=build_env())
            self.assertEqual(real.returncode, 0, real.stderr)
            self.assertEqual(run(["--numeric-version"], self.tmp).stdout, real.stdout)
        p = run(["--numeric-version"], self.tmp)
        self.assertEqual((p.returncode, p.stderr), (0, b""), p.stderr)
        self.assertRegex(p.stdout.decode(), r"^\d+\.\d+\.\d+\n$")
        p = run(["--info"], self.tmp)
        self.assertEqual((p.returncode, p.stderr), (0, b""), p.stderr)
        for needle in (b"backends: ncg llvm jvm clr wasmgc", b"--numeric-version", b"--print-libdir", b"os:", b"arch:"):
            self.assertIn(needle, p.stdout)
        p = run(["--print-libdir"], self.tmp)
        self.assertEqual((p.returncode, p.stderr), (0, b""), p.stderr)
        lib = p.stdout.decode()
        self.assertRegex(lib, r"^/[^\n]+\n$"); self.assertEqual(lib.count("\n"), 1)
        if ghc:  # differential + env override, both in-process
            real_lib = subprocess.run([ghc, "--print-libdir"], capture_output=True, timeout=120, env=build_env())
            self.assertEqual(real_lib.returncode, 0, real_lib.stderr)
            env = build_env()
            p = subprocess.run([str(BIN), "--print-libdir"], capture_output=True, timeout=300, cwd=str(self.tmp), env=env)
            self.assertEqual(p.stdout, real_lib.stdout)
            env["GHC_JVM_GHC_LIBDIR"] = real_lib.stdout.decode().strip()
            p = subprocess.run([str(BIN), "--print-libdir"], capture_output=True, timeout=300, cwd=str(self.tmp), env=env)
            self.assertEqual(p.stdout, real_lib.stdout)

    def test_plus_c_o_make(self) -> None:
        for args, out in ((["--make", "-o", "linked.jar", "Hello.hs"], "linked.jar"),
                          (["-c", "Hello.hs"], "Hello.jar"),
                          (["-c", "-o", "only.jar", "Hello.hs"], "only.jar"),
                          (["--make", "-c", "-o", "mko.jar", "Hello.hs"], "mko.jar"),
                          (["--make", "-c", "-ohi.jar", "Hello.hs"], "hi.jar")):
            p = run(args, self.tmp)
            self.assertEqual((p.returncode, p.stdout), (0, b""), (args, p.stderr))
            self.assertTrue((self.tmp / out).read_bytes().startswith(b"PK"), (args, out))
        p = run(["--make", "Hello.hs"], self.tmp)  # link mode: single target to stdout
        self.assertEqual(p.returncode, 0, p.stderr); self.assertTrue(p.stdout.startswith(b"PK"))

    def test_negative_fail_closed(self) -> None:
        self.refused(["--numeric-version", "extra"]); self.refused(["--numeric-version="])
        self.refused(["--numeric-version=9.14.1"]); self.refused(["-numeric-version"])
        self.refused(["--print-libdir", "extra"]); self.refused(["--print-libdir=/x"])
        self.refused(["-print-libdir"]); self.refused(["--version", "extra"])
        self.refused(["--info", "extra"]); self.refused(["-c"]); self.refused(["--make"])
        self.refused(["--make", "-o"]); self.refused(["-c", "-o", "-", "Hello.hs"])
        self.refused(["-c", "-o", "x.jar", "Hello.hs", "Other.hs"])
        self.refused(["--make", "--bogus", "Hello.hs"])

if __name__ == "__main__":
    unittest.main()
