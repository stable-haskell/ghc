#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w271: ``-O0/-O1/-O2`` + ``--opt-mstg`` parity in GhcdMain.

Regression: pre-slice ``--target=jvm -O1 Hello.hs`` refused with
``unknown compile flag: -O1`` and stage ``-O*`` flags were refused by
the shared pipe parser, while bare ``--opt-mstg`` silently meant on.
Positive (+): ``-O0``/``--opt-mstg=none`` equal the no-flag artifact,
``-O``/``-O1``/``-O2``/``--opt-mstg``/``--opt-mstg=all`` all equal the
optimized artifact (and differ from unoptimized on an opt-sensitive
source), on both the ``--target=`` door and the pipe stages; the last
opt flag wins. Negative (-): ``-O3``/``-O9``/``-Ox``/``-O2x``,
``--opt-mstg=bogus`` and ``--opt-mstg=`` fail closed with empty stdout.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
BIN = ROOT / ".build/w271-s5d/bin/ghc"
OBJ = ROOT / ".build/w271-s5d/obj"
FAST_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
DIRS = ("ghcd", "codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc")
SRC = "module Hello where\nentry = if True then 1 else 2\n"  # opt-sensitive: dead branch
# Strict cabal flags replicated for the direct build (cabal adds
# -Wno-name-shadowing for two imported closure modules outside scope).
STRICT = "-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -Wno-name-shadowing".split()

def ghc_bin() -> str:
    for cand in (FAST_GHC, shutil.which("ghc") or ""):
        if cand and Path(cand).is_file():
            return cand
    raise unittest.SkipTest("no GHC available")

def build() -> None:
    owned = [MAIN, CABAL]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    ghc = ghc_bin()
    lib = BIN.parent.parent / "lib"
    if not lib.exists():
        lib.symlink_to(subprocess.run([ghc, "--print-libdir"], capture_output=True, text=True, check=True).stdout.strip())
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix", "ghc", "ghc-boot") for x in ("-package", p)]
    cmd = [ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs,
           *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], str(MAIN), "-outputdir", str(OBJ), "-o", str(BIN)]
    r = subprocess.run(cmd, capture_output=True, timeout=3600, cwd=str(ROOT))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")

def run(args, inp=None, cwd=None):
    return subprocess.run([str(BIN), *args], capture_output=True, timeout=300, input=inp, cwd=str(cwd or ROOT))

class OptFlagParityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s5d-"))
        (cls.tmp / "Hello.hs").write_text(SRC, encoding="utf-8")

    def compile_jvm(self, extra) -> bytes:
        p = run(["--target=jvm", *extra, "Hello.hs"], cwd=self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertTrue(p.stdout.startswith(b"PK"), p.stdout[:16])
        return p.stdout

    def refused(self, args, inp=None) -> subprocess.CompletedProcess:
        p = run(args, inp=inp, cwd=self.tmp)
        self.assertNotEqual(p.returncode, 0, f"unexpected success: {args}")
        self.assertEqual(p.stdout, b"")
        self.assertNotEqual(p.stderr, b"")
        return p

    def test_regression_opt_parser_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("optFlagLevel", "isOptFlagLike", "ccOptLevel",
                       '("-O0", 0)', '("-O1", 1)', '("-O2", 2)',
                       "Note [W271 -O / --opt-mstg parity]"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_target_door_parity(self) -> None:
        off = self.compile_jvm([])
        self.assertEqual(off, self.compile_jvm(["-O0"]))
        self.assertEqual(off, self.compile_jvm(["--opt-mstg=none"]))
        on = self.compile_jvm(["-O1"])
        self.assertEqual(on, self.compile_jvm(["-O2"]))
        self.assertEqual(on, self.compile_jvm(["-O"]))
        self.assertEqual(on, self.compile_jvm(["--opt-mstg"]))
        self.assertEqual(on, self.compile_jvm(["--opt-mstg=all"]))
        self.assertEqual(on, self.compile_jvm(["--opt-mstg=peephole"]))
        self.assertNotEqual(off, on)  # opt actually ran on this source

    def test_plus_last_flag_wins_and_stage_doors(self) -> None:
        off, on = self.compile_jvm(["-O0"]), self.compile_jvm(["-O1"])
        self.assertEqual(off, self.compile_jvm(["-O1", "-O0"]))
        self.assertEqual(on, self.compile_jvm(["-O0", "--opt-mstg"]))
        self.assertEqual(off, self.compile_jvm(["--opt-mstg", "-O0"]))
        dump = run(["--dump-bmstg", "-", "-O2", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(dump.returncode, 0, dump.stderr)
        plain = run(["--dump-bmstg", "-", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(plain.stdout, dump.stdout)
        via_o1 = run(["--from-mstg", "-", "-O1", "--to-target=jvm"], inp=dump.stdout, cwd=self.tmp)
        via_flag = run(["--from-mstg", "-", "--opt-mstg", "--to-target=jvm"], inp=dump.stdout, cwd=self.tmp)
        via_o0 = run(["--from-mstg", "-", "-O0", "--to-target=jvm"], inp=dump.stdout, cwd=self.tmp)
        for p in (via_o1, via_flag, via_o0):
            self.assertEqual(p.returncode, 0, p.stderr)
        self.assertEqual(via_o1.stdout, via_flag.stdout)
        self.assertEqual(via_o1.stdout, on)
        self.assertEqual(via_o0.stdout, off)

    def test_negative_bad_opt_flags_fail_closed(self) -> None:
        for bad in ("-O3", "-O9", "-Ox", "-O2x", "--opt-mstg=bogus", "--opt-mstg="):
            with self.subTest(flag=bad):
                self.refused(["--target=jvm", bad, "Hello.hs"])
        self.refused(["--dump-bmstg", "-", "-O3", "Hello.hs"])
        self.refused(["--dump-bmstg", "-", "--opt-mstg=bogus", "Hello.hs"])
        dump = run(["--dump-bmstg", "-", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(dump.returncode, 0, dump.stderr)
        self.refused(["--from-mstg", "-", "-O9", "--to-target=jvm"], inp=dump.stdout)

if __name__ == "__main__":
    unittest.main()
