#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w273: ``-hidir``/``-odir``/``--show-iface``/``--abi-hash`` in GhcdMain.

Regression: pre-slice every spelling refused (``unknown compile flag:
-hidir``; queries hit the daemon classifier), no interface written.
Positive (+): ``-odir`` routes artifacts off
stdout, ``-hidir`` writes a normalized ``GHCD-HI 1`` file whose
``abi-hash`` is the SHA-256 of its header lines, ``--show-iface``
re-renders that file (and canonical .mstg text), ``--abi-hash`` is the
FNV-1a64 content digest of exactly one file. Negative (-): missing or
empty directory/file arguments, ``-odir`` combined with ``-o`` /
``--out-dir``, zero/two ``--abi-hash`` inputs, missing/garbage/``.hs``
``--show-iface`` targets all fail closed with empty stdout.
"""
from __future__ import annotations
import hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
BIN = ROOT / ".build/w273-s5c/bin/ghc"
OBJ = ROOT / ".build/w273-s5c/obj"
FAST_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
DIRS = ("ghcd", "codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc")
SRC = "module Hello where\nentry = 1\n"
STRICT = "-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -Wno-name-shadowing -Wno-identities".split()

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

def fnv1a64(data: bytes) -> str:
    h = 14695981039346656037
    for b in data:
        h = ((h ^ b) * 1099511628211) & (2**64 - 1)
    return f"{h:016x}"

class HiAbiFlagsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s5c-"))
        (cls.tmp / "Hello.hs").write_text(SRC, encoding="utf-8")

    def refused(self, args) -> subprocess.CompletedProcess:
        p = run(args, cwd=self.tmp)
        self.assertNotEqual(p.returncode, 0, f"unexpected success: {args}")
        self.assertEqual(p.stdout, b"")
        self.assertNotEqual(p.stderr, b"")
        return p

    def test_regression_flags_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("ccObjDir", "ccHiDir", "GHCD-HI 1", "emitHiFiles",
                       "showIfaceMain", "abiHashMain",
                       "Note [W273 -hidir/-odir/--show-iface/--abi-hash]"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_odir_hidir_target_door(self) -> None:
        od, hi = self.tmp / "obj", self.tmp / "hi"
        p = run(["--target=jvm", "-odir", str(od), "-hidir", str(hi), "Hello.hs"], cwd=self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertEqual(p.stdout, b"")
        jar = od / "entry.jar"
        self.assertTrue(jar.read_bytes().startswith(b"PK"), jar)
        lines = (hi / "Hello.hi").read_text(encoding="utf-8").splitlines()
        self.assertEqual(lines[0], "GHCD-HI 1")
        self.assertEqual(lines[1], "module: Hello")
        self.assertEqual(lines[3], "binders: entry")
        expect = hashlib.sha256(("\n".join(lines[:4]) + "\n").encode()).hexdigest()
        self.assertEqual(lines[4], "abi-hash: " + expect)
        # No -hidir: no interface file appears in the cwd.
        p2 = run(["--target=jvm", "-o", "plain.jar", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(p2.returncode, 0, p2.stderr.decode("utf-8", "replace"))
        self.assertFalse((self.tmp / "Hello.hi").exists())

    def test_plus_make_c_and_eq_forms(self) -> None:
        od, hi = self.tmp / "obj2", self.tmp / "hi2"
        p = run(["--make", "-c", f"-odir={od}", f"--hidir={hi}", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertTrue((od / "Hello.jar").read_bytes().startswith(b"PK"))
        self.assertTrue((hi / "Hello.hi").is_file())

    def test_plus_show_iface_and_abi_hash(self) -> None:
        hi = self.tmp / "hi" / "Hello.hi"
        p = run(["--show-iface", str(hi)], cwd=self.tmp)
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace"))
        self.assertEqual(p.stdout, hi.read_bytes())
        dump = run(["--dump-mstg", "-", "Hello.hs"], cwd=self.tmp)
        self.assertEqual(dump.returncode, 0, dump.stderr)
        (self.tmp / "Hello.mstg").write_bytes(dump.stdout)
        p = run(["--show-iface=Hello.mstg"], cwd=self.tmp)
        self.assertEqual((p.returncode, p.stdout), (0, dump.stdout), p.stderr)
        blob = b"ghcd-abi\n" * 7
        (self.tmp / "blob.bin").write_bytes(blob)
        for tgt, blob in (("blob.bin", blob), ("blob.bin", blob), (str(hi), hi.read_bytes())):
            p = run(["--abi-hash", tgt], cwd=self.tmp)
            self.assertEqual(p.stdout.decode().strip(), fnv1a64(blob))

    def test_negative_fail_closed(self) -> None:
        self.refused(["--target=jvm", "-hidir"])
        self.refused(["--target=jvm", "-hidir=", "Hello.hs"])
        self.refused(["--target=jvm", "-odir"])
        self.refused(["--target=jvm", "-odir", "o", "--out-dir", "d", "Hello.hs"])
        self.refused(["--target=jvm", "-o", "x.jar", "-odir", "o", "Hello.hs"])
        self.refused(["--make", "-c", "-hidir"])
        self.refused(["--abi-hash"])
        self.refused(["--abi-hash", "Hello.hs", "Hello.hs"])
        self.refused(["--abi-hash=x", "Hello.hs"])
        self.refused(["--abi-hash", "missing.bin"])
        self.refused(["--show-iface"])
        self.refused(["--show-iface", "missing.hi"])
        self.refused(["--show-iface", "Hello.hs"])
        (self.tmp / "junk.hi").write_bytes(b"not an interface\n")
        self.refused(["--show-iface", "junk.hi"])

if __name__ == "__main__":
    unittest.main()
