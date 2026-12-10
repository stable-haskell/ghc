#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w272-s5b: ``exe:ghc --make`` source-graph + ``-c``/``-o`` routing.

Regression: ``--make``/``-c`` refused as unknown modes; ``--target=`` needed
every module spelled out. Positive (+): discovery of Helper+Sub.Deep from
Main alone (also via ``-i``), link ``-o`` equals legacy compile, ``-c``
per-root per-target files with empty stdout, incl. poisoned-PATH run.
Negative (-): missing/cyclic/no roots, bogus target, ``-c -o -``/multi,
unknown flag, serialized root fail closed with empty stdout.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
BIN = ROOT / ".build/w272-s5b/bin/ghc"
OBJ = ROOT / ".build/w272-s5b/obj"
FAST_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
DIRS = ("ghcd", "codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc")
STRICT = "-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates".split()
MAIN_HS = "module Main where\nimport Helper\nimport Sub.Deep\nentry = Helper.helperVal + Sub.Deep.deepVal\n"
HELPER_HS = "module Helper where\nhelperVal :: Int\nhelperVal = 40\n"
DEEP_HS = "module Sub.Deep where\ndeepVal :: Int\ndeepVal = 2\n"
LIB_HS = "module Lib where\nthing = 7\n"
MAGIC = {"Main.jar": b"PK\x03\x04", "Main.dll": b"MZ", "Main.wasm": b"\x00asm",
         "Main.macho": b"\xcf\xfa\xed\xfe"}

def ghc_bin() -> str:
    for cand in (FAST_GHC, shutil.which("ghc") or ""):
        if cand and Path(cand).is_file():
            return cand
    raise unittest.SkipTest("no GHC available")

def build() -> None:
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in (MAIN, CABAL)):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    ghc = ghc_bin(); lib = BIN.parent.parent / "lib"
    if not lib.exists():
        lib.symlink_to(subprocess.run([ghc, "--print-libdir"], capture_output=True, text=True, check=True).stdout.strip())
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix", "ghc", "ghc-boot") for x in ("-package", p)]
    cmd = [ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs,
           *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], str(MAIN), "-outputdir", str(OBJ), "-o", str(BIN)]
    r = subprocess.run(cmd, capture_output=True, timeout=3600, cwd=str(ROOT))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")

def run(args, cwd=None, env=None, inp=None):
    return subprocess.run([str(BIN), *args], capture_output=True, timeout=600, cwd=str(cwd or ROOT), env=env, input=inp)

class GhcMakeMultimodTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-s5b-"))
        cls.proj = cls.tmp / "proj"; (cls.proj / "Sub").mkdir(parents=True)
        (cls.proj / "Main.hs").write_text(MAIN_HS); (cls.proj / "Helper.hs").write_text(HELPER_HS)
        (cls.proj / "Sub/Deep.hs").write_text(DEEP_HS); (cls.proj / "Lib.hs").write_text(LIB_HS)
        cyc = cls.tmp / "cyc"; cyc.mkdir()
        (cyc / "CycA.hs").write_text("module CycA where\nimport CycB\nentry = CycB.bVal\n")
        (cyc / "CycB.hs").write_text("module CycB where\nimport CycA\nbVal = 1\n")
        cls.cyc = cyc

    def ok(self, args, cwd=None, env=None):
        p = run(args, cwd=cwd or self.proj, env=env)
        self.assertEqual(p.returncode, 0, (args, p.stderr.decode("utf-8", "replace")))
        return p

    def refused(self, args, cwd=None):
        p = run(args, cwd=cwd or self.proj)
        self.assertNotEqual(p.returncode, 0, f"unexpected success: {args}")
        self.assertEqual(p.stdout, b"")
        self.assertNotEqual(p.stderr, b"")
        return p

    def test_regression_make_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("parseMakeOpts", "discoverMakeGraph", "makeCompileOnlyMain",
                       "Note [W272 --make source-graph dispatch]", "isMakeArgs"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_link_discovery_and_o_routing(self) -> None:
        out = self.tmp / "linked.jar"
        p = self.ok(["--make", "--target=jvm", "-o", str(out), "Main.hs"])
        self.assertEqual(p.stdout, b"")
        self.assertTrue(out.read_bytes().startswith(b"PK\x03\x04"))
        legacy = self.ok(["--target=jvm", "-o", "-", "Helper.hs", "Sub/Deep.hs", "Main.hs"])
        self.assertEqual(legacy.stdout, out.read_bytes())
        self.assertEqual(self.ok(["--make", "Main.hs"]).stdout, out.read_bytes())
        attached = self.tmp / "attached.jar"; self.ok(["--make", "--target=jvm", f"-o{attached}", "Main.hs"])
        self.assertEqual(attached.read_bytes(), out.read_bytes())

    def test_plus_c_per_root_per_target_and_i_dir(self) -> None:
        objs = self.tmp / "objs"
        for tgt, (name, magic) in zip(("jvm-jar", "cil-dll", "wasm-gc", "arm64-macho"), MAGIC.items()):
            p = self.ok(["--make", f"--target={tgt}", "-c", "--out-dir", str(objs), "Main.hs"])
            self.assertEqual(p.stdout, b"")
            self.assertTrue((objs / name).read_bytes().startswith(magic), name)
        self.assertEqual((objs / "Main.jar").read_bytes(), self.ok(["--make", "Main.hs"]).stdout)
        both = self.tmp / "both"; self.ok(["-c", "--target=jvm", "--out-dir", str(both), "Main.hs", "Lib.hs"])
        self.assertTrue((both / "Main.jar").read_bytes().startswith(b"PK\x03\x04"))
        self.assertTrue((both / "Lib.jar").read_bytes().startswith(b"PK\x03\x04"))
        single = self.tmp / "single.jar"; self.ok(["--make", "--target=jvm", "-c", "-o", str(single), "Main.hs"])
        self.assertEqual(single.read_bytes(), (both / "Main.jar").read_bytes())
        via_i = self.tmp / "via-i"; via_i.mkdir(exist_ok=True)
        self.ok(["--make", "--target=jvm", "-c", "-i", str(self.proj), "-o", str(via_i / "x.jar"),
                 str(self.proj / "Main.hs")], cwd=self.tmp)
        self.assertEqual((via_i / "x.jar").read_bytes(), single.read_bytes())
        if (self.proj / "Lib.jar").exists():
            (self.proj / "Lib.jar").unlink()
        p = self.ok(["--make", "--target=jvm", "-c", "Lib.hs"])  # cwd-default routing
        self.assertEqual(p.stdout, b"")
        self.assertTrue((self.proj / "Lib.jar").read_bytes().startswith(b"PK\x03\x04"))

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "--target=jvm", "Missing.hs"]); self.refused(["--make", "--target=jvm"])
        self.refused(["--make", "--target=bogus", "Main.hs"])
        self.refused(["--make", "--target=jvm", "-c", "-o", "-", "Main.hs"])
        self.refused(["--make", "--target=all", "-c", "-o", str(self.tmp / "x"), "Main.hs"])
        self.refused(["--make", "--target=jvm", "-c", "-o", str(self.tmp / "x"), "Main.hs", "Lib.hs"])
        self.refused(["--make", "--target=jvm", "--bogus", "Main.hs"])
        self.refused(["--make", "--target=jvm", "-c", "-o", str(self.tmp / "y"), "--out-dir", str(self.tmp / "d"), "Main.hs"])
        bad = self.tmp / "probe.bmstg"; bad.write_bytes(b"BMSTG junk"); self.refused(["--make", "--target=jvm", str(bad)])
        self.refused(["--make", "--target=jvm", "CycA.hs"], cwd=self.cyc); self.refused(["--make", "--target=jvm", "-"])

    def test_plus_poisoned_path_zero_python(self) -> None:
        shim = self.tmp / "poison"; shim.mkdir(exist_ok=True)
        marker = self.tmp / "python-invoked"
        for name in ("python", "python3"):
            f = shim / name
            f.write_text(f"#!/bin/sh\ntouch {marker}\nexit 99\n"); f.chmod(0o755)
        env = dict(os.environ, PATH=str(shim)); out = self.tmp / "poisoned.jar"
        self.ok(["--make", "--target=jvm", "-o", str(out), "Main.hs"], env=env)
        self.assertTrue(out.read_bytes().startswith(b"PK\x03\x04")); self.ok(["--version"], env=env)
        self.assertFalse(marker.exists(), "unified ghc invoked python under poisoned PATH")

if __name__ == "__main__":
    unittest.main()
